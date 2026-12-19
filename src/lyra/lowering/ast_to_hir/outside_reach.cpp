#include "lyra/lowering/ast_to_hir/outside_reach.hpp"

#include <algorithm>
#include <cstddef>
#include <iterator>
#include <optional>
#include <string>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/types/AllTypes.h>

#include "lyra/base/hash.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/pattern_visitor.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/profiling/time_trace.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// Reads what one instance's own body reaches outside itself: every name it
// writes that leaves it and where each lands, the classes another instance
// declares that its types hold, and the parameters of another instance it
// reads. It visits the body's text the way the body's lowering translates it,
// so the lowering finds each of these here.
struct ReachedOutside : PatternVisitor<ReachedOutside> {
  explicit ReachedOutside(const slang::ast::InstanceBodySymbol& body)
      : body(&body) {
  }

  const slang::ast::InstanceBodySymbol* body;
  std::vector<LeavingName> leaving;
  std::vector<const slang::ast::Scope*> class_scopes;
  std::vector<const slang::ast::ParameterSymbol*> foreign_parameters;
  std::unordered_set<const slang::ast::ClassType*> classes_noted;
  std::unordered_set<const slang::ast::Scope*> class_scopes_noted;
  std::unordered_set<const slang::ast::ParameterSymbol*>
      foreign_parameters_noted;

  using PatternVisitor::handle;

  // Only a block the elaboration built is lowered as a body; what selects it is
  // lowered with the construct whichever block it selected.
  void handle(const slang::ast::GenerateBlockSymbol& block) {
    VisitSelection(block);
    if (block.isUninstantiated) return;
    visitDefault(block);
  }

  // A class the body declares reaches what its declaration names, whether or
  // not anything in the body names the class (LRM 8.13, 8.26.2).
  void handle(const slang::ast::ClassType& cls) {
    NoteType(cls);
    visitDefault(cls);
  }

  void handle(const slang::ast::ParameterSymbol& param) {
    NoteType(param.getType());
    PatternVisitor::handle(param);
  }

  void handle(const slang::ast::NamedValueExpression& e) {
    NoteType(*e.type);
    Note(e.symbol, {});
    visitDefault(e);
  }

  void handle(const slang::ast::HierarchicalValueExpression& e) {
    NoteType(*e.type);
    Note(e.symbol, e.ref);
    visitDefault(e);
  }

  void handle(const slang::ast::ArbitrarySymbolExpression& e) {
    NoteType(*e.type);
    Note(*e.symbol, e.hierRef);
    visitDefault(e);
  }

  // A sequence or property reached by a hierarchical name leaves the instance
  // the way any other name does, and what its body names beside it is reached
  // from where that name landed (LRM 16.8).
  void handle(const slang::ast::AssertionInstanceExpression& e) {
    NoteType(*e.type);
    if (e.hierRef.target != nullptr) Note(e.symbol, e.hierRef);
    visitDefault(e);
  }

  void handle(const slang::ast::CallExpression& e) {
    NoteType(*e.type);
    if (const auto* const* subroutine =
            std::get_if<const slang::ast::SubroutineSymbol*>(&e.subroutine)) {
      Note(**subroutine, e.hierRef);
    }
    visitDefault(e);
  }

  // Every other node: the type a declaration states or an expression has.
  template <typename T>
  void handle(const T& node) {
    if constexpr (requires { node.getType(); }) {
      NoteType(node.getType());
    }
    if constexpr (requires { node.type; }) {
      if (node.type != nullptr) NoteType(*node.type);
    }
    visitDefault(node);
  }

  void Note(
      const slang::ast::Symbol& found,
      const slang::ast::HierarchicalReference& written) {
    NoteDeclaration(found);
    std::optional<ClimbAnchor> landing = ClimbOutOf(found, written, *body);
    if (!landing.has_value()) return;
    std::vector<const slang::ast::Symbol*> path;
    path.reserve(written.path.size());
    for (const auto& element : written.path) {
      path.push_back(element.symbol);
    }
    leaving.push_back(
        LeavingName{
            .name = {.found = &found, .path = std::move(path)},
            .landing = *std::move(landing)});
  }

  // A parameter another instance declares, and the class a member another
  // instance's class declares belongs to.
  void NoteDeclaration(const slang::ast::Symbol& found) {
    const slang::ast::Scope* holder = found.getParentScope();
    if (holder == nullptr) return;
    if (const auto* param = found.as_if<slang::ast::ParameterSymbol>();
        param != nullptr && InAnotherInstance(*holder) &&
        foreign_parameters_noted.insert(param).second) {
      foreign_parameters.push_back(param);
    }
    if (const auto* cls = holder->asSymbol().as_if<slang::ast::ClassType>()) {
      NoteType(*cls);
    }
  }

  void NoteType(const slang::ast::Type& type) {
    const slang::ast::Type& canonical = type.getCanonicalType();
    if (canonical.isClass() || canonical.isCovergroup()) {
      const slang::ast::Scope& scope = ReplicatingScope(canonical);
      if (InAnotherInstance(scope) &&
          class_scopes_noted.insert(&scope).second) {
        class_scopes.push_back(&scope);
      }
      // A class reaches the instance of what it extends and of each interface
      // class it names (LRM 6.22, 8.26.2), which may be another's. Interface
      // classes may extend one another along many paths to one (LRM
      // 8.26.6.3), so each class is gone into once.
      if (const auto* cls = canonical.as_if<slang::ast::ClassType>();
          cls != nullptr && classes_noted.insert(cls).second) {
        if (const slang::ast::Type* base = cls->getBaseClass()) {
          NoteType(*base);
        }
        for (const slang::ast::Type* iface : cls->getDeclaredInterfaces()) {
          NoteType(*iface);
        }
      }
      return;
    }
    if (const slang::ast::Type* element = canonical.getArrayElementType()) {
      NoteType(*element);
    }
    if (const auto* assoc = canonical.as_if<slang::ast::AssociativeArrayType>();
        assoc != nullptr && assoc->indexType != nullptr) {
      NoteType(*assoc->indexType);
    }
    if (const auto* record =
            canonical.as_if<slang::ast::UnpackedStructType>()) {
      for (const slang::ast::FieldSymbol* field : record->fields) {
        NoteType(field->getType());
      }
    }
  }

  // Whether `scope` stands in an instance other than the one whose body is
  // walked; a namespace's scope stands in none.
  [[nodiscard]] auto InAnotherInstance(const slang::ast::Scope& scope) const
      -> bool {
    const slang::ast::InstanceBodySymbol* holding =
        scope.getContainingInstance();
    return holding != nullptr && holding != body;
  }
};

}  // namespace

auto WrittenName::Hash::operator()(const WrittenName& name) const
    -> std::size_t {
  std::size_t seed = 0;
  base::HashField(seed, name.found);
  for (const slang::ast::Symbol* step : name.path) {
    base::HashField(seed, step);
  }
  return seed;
}

auto InstancesHeldIn(const slang::ast::Scope& scope)
    -> std::vector<const slang::ast::InstanceSymbol*> {
  std::vector<const slang::ast::InstanceSymbol*> held;
  for (const slang::ast::Symbol& member : MembersOf(scope)) {
    if (const auto* inst = member.as_if<slang::ast::InstanceSymbol>()) {
      held.push_back(inst);
    } else if (
        const auto* array = member.as_if<slang::ast::InstanceArraySymbol>()) {
      std::ranges::move(InstancesHeldIn(*array), std::back_inserter(held));
    } else if (
        const auto* block = member.as_if<slang::ast::GenerateBlockSymbol>()) {
      if (!block->isUninstantiated) {
        std::ranges::move(InstancesHeldIn(*block), std::back_inserter(held));
      }
    } else if (
        const auto* loop =
            member.as_if<slang::ast::GenerateBlockArraySymbol>()) {
      for (const slang::ast::GenerateBlockSymbol* entry : loop->entries) {
        std::ranges::move(InstancesHeldIn(*entry), std::back_inserter(held));
      }
    }
  }
  return held;
}

auto OutsideReach::OwnLandings() const -> std::vector<ClimbAnchor> {
  std::vector<ClimbAnchor> landings;
  landings.reserve(leaving.size());
  for (const LeavingName& name : leaving) {
    landings.push_back(name.landing);
  }
  return landings;
}

auto OutsideReachOf(const slang::ast::InstanceSymbol& inst) -> OutsideReach {
  // The front end shares a body only between instances every name leaving it
  // resolves alike from, so what the shared body states holds for every
  // instance read through it, and is read off the instance it was elaborated
  // for.
  const slang::ast::InstanceSymbol& own = CanonicalInstanceOf(inst);
  ReachedOutside reached(own.body);
  {
    const profiling::TimeTraceScope traced(
        "read instance context", [&] { return std::string{own.name}; });
    own.body.visit(reached);
  }
  return OutsideReach{
      .leaving = std::move(reached.leaving),
      .class_scopes = std::move(reached.class_scopes),
      .foreign_parameters = std::move(reached.foreign_parameters)};
}

auto LandingsOf(
    const slang::ast::InstanceSymbol& inst, LandingsByInstance& known)
    -> const std::vector<ClimbAnchor>& {
  const slang::ast::InstanceSymbol& own = CanonicalInstanceOf(inst);
  if (const auto kept = known.find(&own); kept != known.end()) {
    return kept->second;
  }
  std::vector<ClimbAnchor> landings = OutsideReachOf(own).OwnLandings();
  for (const slang::ast::InstanceSymbol* held : InstancesHeldIn(own.body)) {
    // A name stops at the instance it lands in and concerns none above it.
    for (const ClimbAnchor& name : LandingsOf(*held, known)) {
      if (name.instance != &own.body) landings.push_back(name);
    }
  }
  return known.emplace(&own, std::move(landings)).first->second;
}

}  // namespace lyra::lowering::ast_to_hir
