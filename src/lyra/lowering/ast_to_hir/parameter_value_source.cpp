// Where each value parameter and specparam of an instance's body takes its
// value from for the objects built from it, and which of those values every
// object of a unit holds alike.
//
// Every parameter is read: by the body's code, or by a reader reaching the
// design by name, which asks each object for the value its own parameter has
// (LRM 37.28 detail 1). A value the object may be handed is a value it is built
// with, so specializations handed different values come out as the same code;
// one worked out from such a value is worked out by each object; every other
// is the constant elaboration settled it to. Where the language requires a
// constant -- a range, a width, a type -- the front end has already settled
// it, and that is what every declaration reads.

#include "lyra/lowering/ast_to_hir/parameter_value_source.hpp"

#include <algorithm>
#include <concepts>
#include <cstddef>
#include <iterator>
#include <optional>
#include <span>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>

#include "lyra/hir/constant_value.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/constant_value.hpp"
#include "lyra/lowering/ast_to_hir/hierarchy_override.hpp"
#include "lyra/lowering/ast_to_hir/pattern_visitor.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// Declarations of value parameters and specparams, each by where it is written,
// which every copy the front end makes of it shares and no other declaration
// does.
using ParameterSet = std::unordered_set<slang::SourceLocation>;

// One copy of each such declaration, by where it is written.
using ParameterDeclarations =
    std::unordered_map<slang::SourceLocation, const slang::ast::ValueSymbol*>;

// Calls `visit` with every copy of each constant `scope` declares anywhere
// inside it -- its own, header ones included, and those its blocks and
// subroutines declare -- which are the ones a reference inside it can name. A
// child instance is no scope of this one, so its constants, which are its own,
// are not reached.
template <std::invocable<const slang::ast::ValueSymbol&> Visit>
void VisitDeclaredConstants(
    const slang::ast::Scope& scope, const Visit& visit) {
  for (const auto& member : MembersOf(scope)) {
    if (const auto* constant = DeclaredConstant(member)) {
      visit(*constant);
    } else if (const auto* inner = member.as_if<slang::ast::Scope>()) {
      VisitDeclaredConstants(*inner, visit);
    }
  }
}

auto ParameterDeclarationsOf(const slang::ast::InstanceBodySymbol& body)
    -> ParameterDeclarations {
  ParameterDeclarations out;
  VisitDeclaredConstants(body, [&](const slang::ast::ValueSymbol& param) {
    out.try_emplace(param.location, &param);
  });
  return out;
}

// Whether `param` is declared in a class or in one of its methods. Its value is
// of the class's type (LRM 8.25), so no object of the design hierarchy is built
// with it.
auto DeclaredInAClass(const slang::ast::ValueSymbol& param) -> bool {
  for (const slang::ast::Scope* level = param.getParentScope();
       level != nullptr; level = level->asSymbol().getParentScope()) {
    const slang::ast::SymbolKind kind = level->asSymbol().kind;
    if (kind == slang::ast::SymbolKind::ClassType) return true;
    if (kind == slang::ast::SymbolKind::InstanceBody) return false;
  }
  return false;
}

// The parameters of `own`, the declarations of `body`, an expression reads:
// every name of one it holds.
struct ReadsOfParameters : PatternVisitor<ReadsOfParameters> {
  ReadsOfParameters(
      const ParameterDeclarations& own,
      const slang::ast::InstanceBodySymbol& body)
      : own(&own), body(&body) {
  }

  const ParameterDeclarations* own;
  const slang::ast::InstanceBodySymbol* body;
  ParameterSet read;

  // A child instance of the body's own definition holds copies written where
  // the body's are, and a name of one of those is no read of the body's.
  void Note(const slang::ast::ValueExpressionBase& e) {
    const slang::ast::ValueSymbol* param = DeclaredConstant(e.symbol);
    if (param == nullptr || !own->contains(param->location)) return;
    const slang::ast::Scope* holder = param->getParentScope();
    if (holder == nullptr || holder->getContainingInstance() != body) return;
    read.insert(param->location);
  }

  using PatternVisitor::handle;

  void handle(const slang::ast::NamedValueExpression& e) {
    Note(e);
    visitDefault(e);
  }

  void handle(const slang::ast::HierarchicalValueExpression& e) {
    Note(e);
    visitDefault(e);
  }
};

// The parameters of `own`, the declarations of `body`, named by the value
// `param`'s declaration writes.
auto InitializerReads(
    const slang::ast::ValueSymbol& param, const ParameterDeclarations& own,
    const slang::ast::InstanceBodySymbol& body) -> ParameterSet {
  ReadsOfParameters reads(own, body);
  if (const slang::ast::Expression* declared =
          ValueWrittenAtDeclaration(param)) {
    declared->visit(reads);
  }
  return std::move(reads.read);
}

auto DeclaredByAGenerateBlock(const slang::ast::ParameterSymbol& param)
    -> bool {
  const slang::ast::Scope* declaring = param.getParentScope();
  return declaring != nullptr &&
         declaring->asSymbol().kind == slang::ast::SymbolKind::GenerateBlock;
}

// Whether an object built from the scope declaring `param` may be handed its
// value: a parameter its instantiation may assign (LRM 23.10), which a
// specparam never is (LRM 6.20.5). The index a loop's block is built at is
// handed by the loop instead (LRM 27.4).
auto CanBeSupplied(const slang::ast::ValueSymbol& param) -> bool {
  const auto* parameter = param.as_if<slang::ast::ParameterSymbol>();
  return parameter != nullptr && !parameter->isLocalParam() &&
         !DeclaredByAGenerateBlock(*parameter) && !DeclaredInAClass(param);
}

// Whether `inst` is a top with a value parameter given a value elsewhere, which
// the design root, handing every top nothing, cannot hand it.
auto IsBuiltByTheRoot(const slang::ast::InstanceSymbol& inst) -> bool {
  return inst.isTopLevel() &&
         std::ranges::any_of(
             InstantiationArguments(inst.body),
             [&](const slang::ast::ParameterSymbolBase* argument) {
               const auto* value =
                   argument->symbol.as_if<slang::ast::ParameterSymbol>();
               return value != nullptr && GivenAValue(*value);
             });
}

}  // namespace

// What a body's text says of its parameters is one answer for every instance
// that body serves; what an instance adds is which of them it was given a
// value for, and whether anything builds it. So the text is asked of the body
// the instance is read through, and the rest of the instance itself, a
// parameter of the one standing for the parameter of the other declared at the
// same place.
auto ParametersOf(const slang::ast::InstanceSymbol& inst)
    -> ParametersOfInstance {
  const slang::ast::InstanceBodySymbol& read_through = CanonicalBodyOf(inst);
  const ParameterDeclarations own = ParameterDeclarationsOf(read_through);
  const auto declared = read_through.getParameters();
  const auto handed = inst.body.getParameters();
  std::unordered_map<
      const slang::ast::ValueSymbol*, const slang::ast::ParameterSymbol*>
      of_instance;
  for (std::size_t at = 0; at < declared.size(); ++at) {
    const auto* value =
        declared[at]->symbol.as_if<slang::ast::ParameterSymbol>();
    if (value == nullptr) continue;
    of_instance.emplace(
        value, &handed[at]->symbol.as<slang::ast::ParameterSymbol>());
  }
  const auto as_handed = [&](const slang::ast::ParameterSymbol& param) {
    const auto its = of_instance.find(&param);
    return its == of_instance.end() ? &param : its->second;
  };
  // A value given anywhere is one value the instance is handed rather than one
  // its declaration writes.
  const auto given_a_value = [&](const slang::ast::ValueSymbol& param) {
    const auto* parameter = param.as_if<slang::ast::ParameterSymbol>();
    return parameter != nullptr && GivenAValue(*as_handed(*parameter));
  };

  // Every parameter an instantiation may assign is one each object is handed,
  // whether its code reads it or not, since a reader reaching the design by
  // name reads it too (LRM 37.28 detail 1). The design root builds a top as a
  // parent leaving every parameter to its default does. A top a value was given
  // to elsewhere has nothing to hand it that value, so its values are compiled
  // in; the front end gives such a top a body of its own, so no instance the
  // source instantiates lowers with it. A parameter holding `$` holds no value
  // an object could be handed, and one written from it is `$` as a whole, so
  // none is worked out either (LRM 6.20.2.1): the code is compiled for its
  // being unbounded.
  ParametersOfInstance out;
  const auto supplied_here = [&](const slang::ast::ValueSymbol& param) {
    const auto* parameter = param.as_if<slang::ast::ParameterSymbol>();
    return parameter != nullptr &&
           (parameter->isFromGenvar() ||
            (CanBeSupplied(param) && !IsBuiltByTheRoot(inst) &&
             !as_handed(*parameter)->getValue().isUnbounded()));
  };
  for (const slang::ast::ParameterSymbolBase* base : declared) {
    const auto* param = base->symbol.as_if<slang::ast::ParameterSymbol>();
    if (param != nullptr && !param->isFromGenvar() && supplied_here(*param)) {
      out.supplied.push_back(as_handed(*param));
    }
  }
  // A parameter whose declaration writes it from a value an object is handed
  // is worked out by each object, and one written from no such value is the
  // constant it was settled to. Found by spreading from each handed value to
  // the declarations reading it, and from those to the ones reading them.
  std::unordered_map<slang::SourceLocation, std::vector<slang::SourceLocation>>
      read_by;
  std::vector<slang::SourceLocation> spreading;
  for (const auto& [at, param] : own) {
    if (supplied_here(*param)) spreading.push_back(at);
    if (CanBeSupplied(*param) || given_a_value(*param) ||
        DeclaredInAClass(*param)) {
      continue;
    }
    for (const slang::SourceLocation read :
         InitializerReads(*param, own, read_through)) {
      read_by[read].push_back(at);
    }
  }
  ParameterSet varying;
  while (!spreading.empty()) {
    const slang::SourceLocation at = spreading.back();
    spreading.pop_back();
    if (!varying.insert(at).second) continue;
    if (const auto readers = read_by.find(at); readers != read_by.end()) {
      std::ranges::copy(readers->second, std::back_inserter(spreading));
    }
  }
  for (const auto& [at, param] : own) {
    if (supplied_here(*param)) {
      out.sources.emplace(at, ParameterValueSource::kSuppliedAtConstruction);
    } else if (varying.contains(at)) {
      out.sources.emplace(at, ParameterValueSource::kComputedAtConstruction);
    }
  }

  return out;
}

auto ParametersOfInstance::ValueSourceOf(
    const slang::ast::ValueSymbol& param) const -> ParameterValueSource {
  const auto found = sources.find(param.location);
  return found == sources.end() ? ParameterValueSource::kSettledAtElaboration
                                : found->second;
}

// Every copy of a declaration is merged in, since the front end makes a loop's
// index anew in each block it builds (LRM 27.4), each holding the value of
// that block. The copies are read off the body the instance is read through,
// which the front end shares only between instances given the same values.
void ParametersHeldAlike::MergeIn(const slang::ast::InstanceSymbol& inst) {
  const ParametersOfInstance parameters = ParametersOf(inst);
  VisitDeclaredConstants(
      CanonicalBodyOf(inst), [&](const slang::ast::ValueSymbol& param) {
        switch (parameters.ValueSourceOf(param)) {
          case ParameterValueSource::kSettledAtElaboration:
            return;
          case ParameterValueSource::kSuppliedAtConstruction:
          case ParameterValueSource::kComputedAtConstruction:
            break;
        }
        MergeInValueOf(param);
      });
}

void ParametersHeldAlike::MergeIn(const slang::ast::ClassType& specialization) {
  VisitDeclaredConstants(
      specialization,
      [&](const slang::ast::ValueSymbol& param) { MergeInValueOf(param); });
}

// A value with no compiled form cannot be compared as one, so it is merged in
// as differing.
void ParametersHeldAlike::MergeInValueOf(const slang::ast::ValueSymbol& param) {
  auto value = MakeConstantValue(
      SettledValueOf(param), param.getType(), source::SpanId{});
  std::optional<hir::ConstantValue> held =
      value ? std::optional{*std::move(value)} : std::nullopt;
  const auto [kept, first] = values_.try_emplace(param.location, held);
  if (!first && kept->second != held) kept->second = std::nullopt;
}

auto ParametersHeldAlike::HoldsAlike(const slang::ast::ValueSymbol& param) const
    -> bool {
  const auto kept = values_.find(param.location);
  return kept != values_.end() && kept->second.has_value();
}

}  // namespace lyra::lowering::ast_to_hir
