#include "lyra/lowering/ast_to_hir/declared_design.hpp"

#include <algorithm>
#include <condition_variable>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <memory>
#include <mutex>
#include <optional>
#include <span>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

#include <slang/ast/ASTVisitor.h>
#include <slang/ast/Compilation.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/work_counter.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/unit_signatures.hpp"
#include "lyra/lowering/ast_to_hir/bodies.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/coverage_library.hpp"
#include "lyra/lowering/ast_to_hir/declaration_scopes.hpp"
#include "lyra/lowering/ast_to_hir/name_in_a_path.hpp"
#include "lyra/lowering/ast_to_hir/parameter_value_source.hpp"
#include "lyra/lowering/ast_to_hir/pattern_visitor.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/sensitivity.hpp"
#include "lyra/lowering/ast_to_hir/std_classes.hpp"
#include "lyra/lowering/ast_to_hir/unconnected_input.hpp"
#include "lyra/lowering/ast_to_hir/unit_definition.hpp"
#include "lyra/lowering/ast_to_hir/unit_grouping.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/support/lowering_policy.hpp"
#include "lyra/support/parameter_propagation.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// Collects the lowerings reachable from the tops: one per body the front end
// elaborated, lowered for the instance that body was elaborated for. slang
// owns the structural descent: visiting an instance recurses into its body,
// and every container (generate blocks, instance arrays) is a Scope the
// visitor walks through, so an instance nested in a generate block is reached
// without this code knowing the container taxonomy.
//
// An instance the front end left pointing at an earlier instance's body is
// lowered with that one: the front end shares a body only where the
// definition, every parameter and every interface port agree and nothing
// reaches the body from outside it (an override at or below it, a bind, a
// name leaving it upward), so what the shared body states holds for both. It
// is not descended into, since what is below it was collected under the
// instance the body was elaborated for.
//
// A virtual interface's type names an interface together with its parameters
// (LRM 25.9), and code reaching through one compiles against that unit's
// signature whether or not any instance of it exists -- a declaration of a
// parameterization no instance has is legal, only never assignable. So the
// instance the front end makes to stand for the type is collected too, for the
// unit it is of. Only declarations are read for it, which is what the walk
// reaches anyway.
struct UnitCollector : slang::ast::ASTVisitor<UnitCollector> {
  // The bodies met so far. An instance met again -- through a second virtual
  // interface naming it, or as the occurrence its body was elaborated for --
  // adds nothing.
  std::unordered_set<const slang::ast::InstanceBodySymbol*> bodies;
  std::vector<const slang::ast::InstanceSymbol*> lowered;

  // Every declared variable, class property and subroutine argument.
  void handle(const slang::ast::VariableSymbol& variable) {
    CollectInterfacesNamedBy(variable.getType());
  }

  // A function's result is declared by its return type, which no variable
  // carries.
  void handle(const slang::ast::SubroutineSymbol& subroutine) {
    CollectInterfacesNamedBy(subroutine.getReturnType());
    visitDefault(subroutine);
  }

  void CollectInterfacesNamedBy(const slang::ast::Type& type) {
    const slang::ast::Type& canonical = type.getCanonicalType();
    if (const auto* handle_type =
            canonical.as_if<slang::ast::VirtualInterfaceType>()) {
      handle(handle_type->iface);
      return;
    }
    if (canonical.isUnpackedArray()) {
      CollectInterfacesNamedBy(*canonical.getArrayElementType());
      return;
    }
    if (const auto* record =
            canonical.as_if<slang::ast::UnpackedStructType>()) {
      for (const slang::ast::FieldSymbol* field : record->fields) {
        CollectInterfacesNamedBy(field->getType());
      }
    }
  }

  void handle(const slang::ast::InstanceSymbol& inst) {
    const slang::ast::InstanceBodySymbol& body = CanonicalBodyOf(inst);
    if (!bodies.insert(&body).second) return;
    const slang::ast::InstanceSymbol& lowered_for = InstantiationOf(body);
    lowered.push_back(&lowered_for);
    visitDefault(lowered_for);
  }
};

auto CollectLowerings(const LowerCompilationFacts& facts)
    -> std::vector<const slang::ast::InstanceSymbol*> {
  const auto& root = facts.Compilation().getRoot();
  UnitCollector collector;
  for (const auto* top : root.topInstances) {
    top->visit(collector);
  }
  // A class a package or the `$unit` scope declares is under no instance, and
  // what it declares may name an interface too.
  for (const auto* package : facts.Compilation().getPackages()) {
    package->visit(collector);
  }
  for (const auto* cu : root.compilationUnits) {
    cu->visit(collector);
  }
  return std::move(collector.lowered);
}

// The lowerings the units are declared and lowered from: every instance of the
// design, and one of what the front end made to stand for a virtual interface's
// type, or holds inside that, for each unit no instance is of. What a unit
// publishes is written out by a lowering of it, and a handle of the type
// compiles against that whether or not an object exists; nothing standing in
// is an object, so where an instance exists it adds nothing.
auto LoweringsOfUnits(
    const std::vector<const slang::ast::InstanceSymbol*>& collected,
    const UnitNames& names) -> std::vector<const slang::ast::InstanceSymbol*> {
  const auto stands_in = [](const slang::ast::InstanceSymbol* inst) {
    return VirtualInterfaceStandInOf(*inst) != nullptr;
  };
  std::unordered_set<std::string> lowered_units;
  for (const slang::ast::InstanceSymbol* inst : collected) {
    if (!stands_in(inst)) lowered_units.insert(names.NameOf(*inst));
  }
  std::vector<const slang::ast::InstanceSymbol*> lowerings;
  for (const slang::ast::InstanceSymbol* inst : collected) {
    if (!stands_in(inst) || lowered_units.insert(names.NameOf(*inst)).second) {
      lowerings.push_back(inst);
    }
  }
  return lowerings;
}

// A virtual interface's type holds any instance of its interface under the
// same parameters (LRM 25.9), and code holding one compiles against what the
// type's unit publishes, so each such instance is of that unit.
void RequireOneUnitPerVirtualInterfaceType(
    const std::vector<const slang::ast::InstanceSymbol*>& collected,
    const UnitNames& names) {
  for (const slang::ast::InstanceSymbol* stand_in : collected) {
    if (VirtualInterfaceStandInOf(*stand_in) != stand_in) continue;
    const std::string unit = names.NameOf(*stand_in);
    for (const slang::ast::InstanceSymbol* held : collected) {
      if (held->body.hasSameType(stand_in->body) &&
          names.NameOf(*held) != unit) {
        throw InternalError(
            std::format(
                "'{}' may be held by a virtual interface of '{}' and is of "
                "another unit -- please report this as a bug",
                held->getHierarchicalPath(), DefinitionNameOf(*stand_in)));
      }
    }
  }
}

auto CollectPackages(const LowerCompilationFacts& facts)
    -> std::vector<const slang::ast::PackageSymbol*> {
  // `getPackages` includes the built-in `std` package (LRM 26.7), which the
  // front end declares with no body; what its classes do is either the
  // runtime's or Lyra's own definitions compiled in its name, so the built-in
  // is never lowered. `std` can not be declared in source, so matching the
  // name excludes exactly the built-in.
  std::vector<const slang::ast::PackageSymbol*> packages;
  for (const auto* package : facts.Compilation().getPackages()) {
    if (package->name != "std") {
      packages.push_back(package);
    }
  }
  return packages;
}

// Whether a compilation-unit scope declares a member that becomes namespace
// content -- storage, a subroutine, a type alias, or a class. A file whose only
// scope members are design elements (a module or package declaration) and
// imports manifests no `$unit` unit, so it is not collected. A covergroup is a
// class the compiler writes (LRM 19.3), and so content as a class is.
//
// A class declared here is namespace content like any other: whoever names it
// names it through this scope's unit (LRM 3.12.1), so a scope holding one has
// to become a unit for that name to reach a definition. So is what an
// anonymous program declares, since it opens no scope of its own (LRM 24.6).
auto HasUnitScopeContent(const slang::ast::Scope& scope) -> bool {
  for (const auto& member : MembersOf(scope)) {
    switch (member.kind) {
      case slang::ast::SymbolKind::Variable:
      case slang::ast::SymbolKind::Net:
      case slang::ast::SymbolKind::Subroutine:
      case slang::ast::SymbolKind::TypeAlias:
      case slang::ast::SymbolKind::ClassType:
      case slang::ast::SymbolKind::GenericClassDef:
      case slang::ast::SymbolKind::CovergroupType:
        return true;
      case slang::ast::SymbolKind::AnonymousProgram:
        if (HasUnitScopeContent(
                member.as<slang::ast::AnonymousProgramSymbol>())) {
          return true;
        }
        break;
      default:
        break;
    }
  }
  return false;
}

auto CollectCompilationUnits(const LowerCompilationFacts& facts)
    -> std::vector<const slang::ast::CompilationUnitSymbol*> {
  // The `$unit` file-set scope (LRM 3.12.1) is modeled as an anonymous
  // namespace unit. slang exposes one `CompilationUnitSymbol` per
  // compilation-unit input (one per file, or one for all files under
  // `--single-unit`); only those declaring namespace-level content manifest a
  // unit, so a file holding only a design element contributes none.
  std::vector<const slang::ast::CompilationUnitSymbol*> units;
  for (const auto* cu : facts.Compilation().getRoot().compilationUnits) {
    if (HasUnitScopeContent(*cu)) {
      units.push_back(cu);
    }
  }
  return units;
}

// Binds the text one body writes, which is what its lowering translates; the
// body of an instance inside it is one of the collected ones and is bound in
// its turn.
struct BindsEveryExpression : PatternVisitor<BindsEveryExpression> {
  // Every covergroup a body declares, for the classes it is written over.
  std::vector<const slang::ast::CovergroupType*> covergroups;

  using PatternVisitor::handle;

  void handle(const slang::ast::CovergroupType& covergroup) {
    covergroups.push_back(&covergroup);
    visitDefault(covergroup);
  }
};

// The front end makes a specialization where an expression naming it is first
// bound, and an instance body it judged a duplicate of another is bound only
// when something reads it. So every body a unit is lowered from is bound before
// specializations are collected; otherwise one appears only once its unit is
// already lowering, after the scope replicating it has settled what it holds.
// Answers every covergroup the bodies, the packages and the `$unit` scopes
// declare, whose coverpoints each need a specialization of their own (LRM
// 19.5).
auto BindEveryBody(
    const LowerCompilationFacts& facts,
    const std::vector<const slang::ast::InstanceSymbol*>& lowered)
    -> std::vector<const slang::ast::CovergroupType*> {
  BindsEveryExpression binder;
  for (const slang::ast::InstanceSymbol* inst : lowered) {
    inst->body.visit(binder);
  }
  for (const slang::ast::PackageSymbol* package : CollectPackages(facts)) {
    package->visit(binder);
  }
  for (const slang::ast::CompilationUnitSymbol* cu :
       CollectCompilationUnits(facts)) {
    cu->visit(binder);
  }
  return std::move(binder.covergroups);
}

// Binds what one class of Lyra's own SystemVerilog holds, and notes whether the
// front end refused any of it. The front end reports what it refuses once,
// before any definition is specialized, so a definition it cannot elaborate
// for the parameters a design gave it would otherwise reach lowering as a
// placeholder with nothing said.
struct BindsADefinition
    : slang::ast::ASTVisitor<
          BindsADefinition,
          slang::ast::VisitFlags::AllGood | slang::ast::VisitFlags::Bad> {
  bool refused = false;

  template <typename T>
  void handle(const T& node) {
    if constexpr (requires { node.bad(); }) {
      refused = refused || node.bad();
    }
    if constexpr (requires { node.getType().isError(); }) {
      refused = refused || node.getType().isError();
    }
    visitDefault(node);
  }
};

// Lyra's definition of each class of `std` a design names, and the coverage
// library's coverpoint class at each coverpoint's type, are specialized once
// every body is bound, so each is bound in its turn before specializations are
// collected, as any body naming one is. Both are Lyra's own text, so one the
// front end refuses is Lyra's defect.
void BindDefinition(const slang::ast::ClassType& definition) {
  BindsADefinition binder;
  definition.visit(binder);
  if (binder.refused) {
    throw InternalError(
        std::format(
            "Lyra's definition of '{}' does not elaborate for the parameters "
            "a design gave it",
            definition.toString()));
  }
}

void BindEveryDefinition(
    const StdDefinitions& definitions,
    const std::optional<CoverageLibrary>& coverage) {
  for (const auto& [_, definition] : definitions) {
    BindDefinition(*definition);
  }
  if (coverage.has_value()) {
    for (const auto& [_, definition] : coverage->integral_coverpoints) {
      BindDefinition(*definition);
    }
  }
}

// Every specialization of a generic class a namespace declares, each a unit of
// its own: its parameters are written wherever it is named (LRM 8.25), so the
// namespace declaring the generic fixes none of them, and whichever instances
// the types it is given belong to, its code is what its declarations make of
// them, the instances being the run's to supply. Two whose types differ only
// in the instances their parts belong to are named alike and are one unit,
// which the walk visits once, as it does for the unit declaring them.
auto CollectSpecializationUnits(
    const LowerCompilationFacts& facts, const InstanceNames& names)
    -> std::vector<const slang::ast::ClassType*> {
  std::vector<const slang::ast::ClassType*> units;
  const auto visit = [&](const slang::ast::Symbol& member) {
    const auto* cls = member.as_if<slang::ast::ClassType>();
    if (cls == nullptr || cls->genericClass == nullptr) return;
    if (&UnitHomeOf(*cls) == cls) units.push_back(cls);
  };
  const auto name_of = [&](const slang::ast::ClassType& cls) {
    return UnitName(cls, names);
  };
  // This is the one walk that finds every specialization that is a unit of its
  // own, so it enters all of them.
  const auto every = [](const slang::ast::ClassType&) { return true; };
  for (const auto* package : CollectPackages(facts)) {
    WalkDeclarationScopes(*package, visit, name_of, every);
  }
  for (const auto* cu : facts.Compilation().getRoot().compilationUnits) {
    WalkDeclarationScopes(*cu, visit, name_of, every);
  }
  // Specializations of several generics meet in one list, so it is taken in
  // the order of their names.
  std::ranges::sort(units, {}, [&](const slang::ast::ClassType* cls) {
    return CompilationUnitName(*cls, names);
  });
  return units;
}

// The two port kinds IEEE 1800 forbids leaving unconnected. Every other
// direction has a defined meaning with no connection -- an input takes its
// declared default and an output drives nothing -- so only these two decide
// whether a module can stand alone.
enum class PortConnectionRule : std::uint8_t { kInterfacePort, kRefPort };

struct PortRequiringConnection {
  const slang::ast::Symbol* port;
  PortConnectionRule rule;
};

auto FindPortRequiringConnection(const slang::ast::InstanceBodySymbol& body)
    -> std::optional<PortRequiringConnection> {
  for (const auto* port : body.getPortList()) {
    if (port->kind == slang::ast::SymbolKind::InterfacePort) {
      return PortRequiringConnection{
          .port = port, .rule = PortConnectionRule::kInterfacePort};
    }
    const slang::ast::ArgumentDirection direction =
        port->kind == slang::ast::SymbolKind::MultiPort
            ? port->as<slang::ast::MultiPortSymbol>().direction
            : port->as<slang::ast::PortSymbol>().direction;
    if (direction == slang::ast::ArgumentDirection::Ref) {
      return PortRequiringConnection{
          .port = port, .rule = PortConnectionRule::kRefPort};
    }
  }
  return std::nullopt;
}

auto WhyItMustBeConnected(PortConnectionRule rule) -> base::DiagMessage {
  switch (rule) {
    // LRM 23.3.3.4.
    case PortConnectionRule::kInterfacePort:
      return base::DiagMessage("an interface port cannot be left unconnected");
    // LRM 23.3.3.2.
    case PortConnectionRule::kRefPort:
      return base::DiagMessage("a 'ref' port cannot be left unconnected");
  }
  throw InternalError(
      "WhyItMustBeConnected: a port connection rule the language does not "
      "state");
}

// An input of a top, and the part of its type that the pull its definition
// gives unconnected inputs (LRM 22.9) places no value on.
struct PulledInputWithoutBits {
  const slang::ast::PortSymbol* port;
  const slang::ast::Type* missed;
};

// The first input of a top that the pull its definition gives unconnected
// inputs misses a part of, if any. An input with a default takes it, as every
// input a top omits does (LRM 23.2.2.4), so no pull reaches it.
auto FindPulledInputWithoutBits(const slang::ast::InstanceBodySymbol& body)
    -> std::optional<PulledInputWithoutBits> {
  const support::UnconnectedDrive pull =
      UnconnectedDriveOf(body.getDefinition().unconnectedDrive);
  const auto misses = [&](const slang::ast::PortSymbol& port)
      -> std::optional<PulledInputWithoutBits> {
    if (port.direction != slang::ast::ArgumentDirection::In ||
        port.hasInitializer()) {
      return std::nullopt;
    }
    const slang::ast::Type* missed = PartThePullMisses(pull, port.getType());
    if (missed == nullptr) return std::nullopt;
    return PulledInputWithoutBits{.port = &port, .missed = missed};
  };
  for (const auto* port : body.getPortList()) {
    if (const auto* single = port->as_if<slang::ast::PortSymbol>()) {
      if (auto found = misses(*single)) return found;
    } else if (const auto* multi = port->as_if<slang::ast::MultiPortSymbol>()) {
      for (const auto* part : multi->ports) {
        if (auto found = misses(*part)) return found;
      }
    }
  }
  return std::nullopt;
}

// Why the design's tops cannot stand where they are, if they cannot. A top is
// where the design begins, so nothing instantiates it and its ports are
// connected to nothing, which two kinds of port may not be, and which an input
// its definition pulls can be only where the pull reaches every position. No
// lowering has run yet, so the refusal numbers the port it stands at in
// `numbering`, under the top's definition.
auto TopsStandAlone(
    const LowerCompilationFacts& facts, source::SpanTableBuilder& numbering)
    -> diag::Result<void> {
  for (const auto* inst : facts.Compilation().getRoot().topInstances) {
    const source::OwnerId owner =
        numbering.Enter(frontend::PointSpanOf(inst->getDefinition().location))
            .owner;
    const auto at = [&](const slang::ast::Symbol& port) {
      return numbering.Intern(owner, frontend::PointSpanOf(port.location));
    };
    if (const auto required = FindPortRequiringConnection(inst->body)) {
      return std::unexpected(
          diag::Make(
              at(*required->port),
              diag::DiagCode::kErrorTopLevelPortMustBeConnected,
              "'{}' cannot be a simulation top because nothing "
              "instantiates a top to connect its ports, and {}",
              inst->name, WhyItMustBeConnected(required->rule).Text())
              .WithNote(
                  "instantiate '{}' from a module that connects this port, "
                  "and make that module the top",
                  inst->name));
    }
    if (const auto found = FindPulledInputWithoutBits(inst->body)) {
      return std::unexpected(
          PullOfAValueWithoutBits(
              at(*found->port), *found->port, *found->missed)
              .WithNote(
                  "instantiate '{}' from a module that connects this input "
                  "and make that module the top, or define '{}' after "
                  "'nounconnected_drive'",
                  inst->name, inst->getDefinition().name));
    }
  }
  return {};
}

// The design's tops, each by the unit it is an object of and the lowering it
// is built from.
auto TopLevelUnits(
    const LowerCompilationFacts& facts, const InstanceNames& names,
    const GenerateConstructs& generates) -> std::vector<TopLevelUnit> {
  std::vector<TopLevelUnit> tops;
  for (const auto* inst : facts.Compilation().getRoot().topInstances) {
    tops.emplace_back(
        TopLevelUnit{
            .instance_name = std::string{inst->name},
            .name_in_a_path = NameInAPath(*inst),
            .instantiated =
                DesignElementKindOf(inst->getDefinition().definitionKind),
            .unit_name = names.NameOf(*inst),
            .lowering = LoweringNameOf(*inst, generates),
            .span = frontend::PointSpanOf(inst->getDefinition().location)});
  }
  return tops;
}

// Hands out turns in index order, to threads that may ask for them out of it,
// so what each does in its turn happens in the same order on every run.
class IndexOrder {
 public:
  // Index `at`'s turn, held for as long as this lives, the next index's
  // starting once it ends.
  class Turn {
   public:
    Turn(IndexOrder& turns, std::size_t at) : turns_(&turns) {
      std::unique_lock lock(turns_->mutex_);
      turns_->advanced_.wait(lock, [&] { return turns_->next_ == at; });
    }
    Turn(const Turn&) = delete;
    auto operator=(const Turn&) -> Turn& = delete;
    Turn(Turn&&) = delete;
    auto operator=(Turn&&) -> Turn& = delete;
    ~Turn() {
      {
        const std::scoped_lock lock(turns_->mutex_);
        ++turns_->next_;
      }
      turns_->advanced_.notify_all();
    }

   private:
    IndexOrder* turns_;
  };

 private:
  std::mutex mutex_;
  std::condition_variable advanced_;
  std::size_t next_ = 0;
};

}  // namespace

// What the design's units hold between declaring and lowering their bodies.
// Everything a unit reads is here and outlives the unit reading it: the AST is
// declared first, so it is released after every lowerer pointing into it, and
// the sensitivity analysis, the instances, the units their lowerings were
// grouped into and where each class specialization is held are built beside
// the facts that point at them rather than handed in.
struct DeclaredDesign::Units {
  std::unique_ptr<slang::ast::Compilation> front_end;
  SensitivityAnalyzer sensitivity;
  support::LoweringPolicy policy;
  ElaboratedInstances instances;
  GenerateConstructs generates;
  StdDefinitions std_classes;
  std::optional<CoverageLibrary> coverage;
  std::vector<const slang::ast::ClassType*> specialization_units;
  std::unique_ptr<UnitNames> unit_names;
  std::optional<LoweringFacts> facts;
  std::vector<TopLevelUnit> tops;
  std::vector<std::unique_ptr<UnitLowerer>> lowerers;
  hir::UnitSignatures signatures;
  // The parameters every object of each unit holds alike, by the unit's name,
  // where the policy reads such a parameter as its value; and what a unit
  // missing there reads, which holds nothing alike.
  std::unordered_map<std::string, ParametersHeldAlike> held_alike;
  ParametersHeldAlike nothing_held_alike;
  // The front end is read in the design's order, one lowering at a time: it
  // elaborates on first read.
  IndexOrder reading_front_end;
  // The bodies the lowerings of the unit being read came out as.
  Bodies bodies;

  Units(
      std::unique_ptr<slang::ast::Compilation> elaborated,
      support::LoweringPolicy policy)
      : front_end(std::move(elaborated)), policy(std::move(policy)) {
  }

  // What the lowering of `instance` publishes, declared in `names`, or
  // nothing where it fails to declare, which is reported to `sink`.
  [[nodiscard]] auto DeclaredIn(
      const slang::ast::InstanceSymbol& instance, const InstanceNames& names,
      diag::DiagnosticSink& sink) -> std::optional<hir::UnitSignature> {
    const LoweringFacts facts_in(
        sensitivity, policy, names, instances, generates, std_classes,
        coverage);
    UnitLowerer lowerer(
        facts_in, instance.body, instances.EnvironmentOf(instance),
        hir::LoweringRef{
            .unit = names.NameOf(instance),
            .lowering = LoweringNameOf(instance, generates)});
    if (!lowerer.DescribeForGrouping(sink)) {
      return std::nullopt;
    }
    return lowerer.TakeSignature();
  }

  // The lowerer of the body elaborated for `lowered`, named by its unit and by
  // the hierarchical path of `lowered`.
  [[nodiscard]] auto LowererOf(const slang::ast::InstanceSymbol& lowered) const
      -> std::unique_ptr<UnitLowerer> {
    return std::make_unique<UnitLowerer>(
        *facts, lowered.body, instances.EnvironmentOf(lowered),
        hir::LoweringRef{
            .unit = unit_names->NameOf(lowered),
            .lowering = LoweringNameOf(lowered, generates)});
  }

  // Declares every unit the design has in the units grouping found. Every
  // lowering of a unit publishes what the unit does, and the unit takes in the
  // class of each generate block only a later one built; one stating
  // anything else means grouping compared less than a lowering publishes,
  // which is this compiler's defect, and every compile looks for it. Whether
  // any failed is the sink's answer.
  void DeclareEveryUnit(
      const LowerCompilationFacts& front_end_facts,
      const std::vector<const slang::ast::InstanceSymbol*>& lowered,
      diag::DiagnosticSink& sink) {
    for (const auto* package : CollectPackages(front_end_facts)) {
      lowerers.push_back(
          std::make_unique<UnitLowerer>(
              *facts, *package, Environment{},
              hir::LoweringRef::OfNamespace(package->name)));
    }
    for (const auto* cu : CollectCompilationUnits(front_end_facts)) {
      lowerers.push_back(
          std::make_unique<UnitLowerer>(
              *facts, *cu, Environment{},
              hir::LoweringRef::OfNamespace(
                  CompilationUnitName(*cu, *unit_names))));
    }
    for (const slang::ast::ClassType* spec : specialization_units) {
      lowerers.push_back(
          std::make_unique<UnitLowerer>(
              *facts, *spec, Environment{},
              hir::LoweringRef::OfNamespace(
                  CompilationUnitName(*spec, *unit_names))));
    }
    // The lowerings of one unit stand side by side, in the design's order,
    // so whatever holds what one of them came out as, to tell whether a later
    // one came out the same, holds it only until the unit's last one has been
    // lowered.
    std::vector<std::unique_ptr<UnitLowerer>> of_design_elements;
    of_design_elements.reserve(lowered.size());
    for (const slang::ast::InstanceSymbol* found : lowered) {
      of_design_elements.push_back(LowererOf(*found));
    }
    std::ranges::stable_sort(
        of_design_elements, {},
        [](const std::unique_ptr<UnitLowerer>& l) { return l->Unit().name; });
    for (auto& lowerer : of_design_elements) {
      lowerers.push_back(std::move(lowerer));
    }
    // Every instance of a unit is among the lowerings here, or shares the
    // body, and so the values, of one that is.
    switch (policy.parameters) {
      case support::ParameterPropagation::kNone:
        break;
      case support::ParameterPropagation::kWhereEveryObjectAgrees:
        for (const slang::ast::InstanceSymbol* found : lowered) {
          held_alike[unit_names->NameOf(*found)].MergeIn(
              instances.ParametersOf(*found));
        }
        break;
    }

    // Every unit declares before any unit lowers a body, because a body may
    // reference another unit and cannot reference what has not been declared.
    // This is the design-scope reading of the same ordering a single unit
    // already applies to its own declarations. A declaration reads only its own
    // unit, so nothing orders this pass and no cycle among units can arise.
    std::vector<hir::UnitSignature> published;
    for (const auto& lowerer : lowerers) {
      if (!lowerer->Declare(sink)) {
        continue;
      }
      signatures.PublishValues(lowerer->LoweringName(), lowerer->TakeValues());
      published.push_back(lowerer->TakeSignature());
    }
    signatures.PublishSignatures(std::move(published));
  }
};

// Nothing else reads the frontend until this returns, so it is read without
// taking turns.
auto DeclaredDesign::Declare(
    std::unique_ptr<slang::ast::Compilation> front_end,
    support::LoweringPolicy policy, diag::DiagnosticSink& sink)
    -> std::optional<DeclaredDesign> {
  const base::WorkStage stage("hir");
  auto units = std::make_unique<Units>(std::move(front_end), policy);
  const LowerCompilationFacts facts(*units->front_end, policy.assertions);

  source::SpanTableBuilder numbering;
  if (auto stand = TopsStandAlone(facts, numbering); !stand) {
    sink.Report(numbering.Table(), std::move(stand.error()));
    return std::nullopt;
  }
  const std::vector<const slang::ast::InstanceSymbol*> lowered =
      CollectLowerings(facts);
  const std::vector<const slang::ast::CovergroupType*> covergroups =
      BindEveryBody(facts, lowered);
  units->std_classes = DefineStdClasses(facts.Compilation());
  units->coverage = DefineCoverageClasses(facts.Compilation(), covergroups);
  BindEveryDefinition(units->std_classes, units->coverage);
  const DeclareLowering declare =
      [&units, &sink](
          const slang::ast::InstanceSymbol& instance,
          const InstanceNames& names) {
        return units->DeclaredIn(instance, names, sink);
      };
  units->unit_names =
      GroupLowerings(units->instances, units->generates, lowered, declare);
  if (sink.HasErrors()) {
    return std::nullopt;
  }
  RequireOneUnitPerVirtualInterfaceType(lowered, *units->unit_names);
  units->specialization_units =
      CollectSpecializationUnits(facts, *units->unit_names);
  units->facts.emplace(
      units->sensitivity, policy, *units->unit_names, units->instances,
      units->generates, units->std_classes, units->coverage);

  units->DeclareEveryUnit(
      facts, LoweringsOfUnits(lowered, *units->unit_names), sink);
  if (sink.HasErrors()) {
    return std::nullopt;
  }
  units->tops = TopLevelUnits(facts, *units->unit_names, units->generates);
  return DeclaredDesign(std::move(units));
}

DeclaredDesign::DeclaredDesign(std::unique_ptr<Units> units)
    : units_(std::move(units)) {
}
DeclaredDesign::DeclaredDesign(DeclaredDesign&&) noexcept = default;
auto DeclaredDesign::operator=(DeclaredDesign&&) noexcept
    -> DeclaredDesign& = default;
DeclaredDesign::~DeclaredDesign() = default;

auto DeclaredDesign::Tops() const -> std::span<const TopLevelUnit> {
  return units_->tops;
}

auto DeclaredDesign::LoweringCount() const -> std::size_t {
  return units_->lowerers.size();
}

// Which of the published signatures a unit depends on is the set its bodies
// read: a name first reached from inside a body is reached after any set fixed
// in advance, and whether a name is on a signature does not depend on who
// asked.
auto DeclaredDesign::LowerAt(std::size_t index, diag::DiagnosticSink& sink)
    -> std::optional<hir::Lowering> {
  const base::WorkStage stage("hir");
  const IndexOrder::Turn reading(units_->reading_front_end, index);
  std::unique_ptr<UnitLowerer> lowerer = std::move(units_->lowerers[index]);
  if (lowerer == nullptr) {
    throw InternalError(
        "DeclaredDesign::LowerAt: a specialization is lowered "
        "once, and this one has been");
  }
  const auto held = units_->held_alike.find(lowerer->Unit().name);
  return lowerer->LowerBodies(
      units_->signatures, units_->bodies,
      held == units_->held_alike.end() ? units_->nothing_held_alike
                                       : held->second,
      sink);
}

void DeclaredDesign::PassOver(std::size_t index) {
  const IndexOrder::Turn reading(units_->reading_front_end, index);
  units_->lowerers[index].reset();
}

auto DeclaredDesign::Signatures() const -> const hir::UnitSignatures& {
  return units_->signatures;
}

}  // namespace lyra::lowering::ast_to_hir
