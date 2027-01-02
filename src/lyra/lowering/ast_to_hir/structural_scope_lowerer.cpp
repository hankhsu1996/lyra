#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <iterator>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Compilation.h>
#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/Statement.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/CheckerSymbols.h>
#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/SpecifySymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/NetType.h>
#include <slang/numeric/Time.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/clocking_block.hpp"
#include "lyra/hir/continuous_assign.hpp"
#include "lyra/hir/described_data_object.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/typespec.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/ast_to_hir/accesses.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/clocking_block.hpp"
#include "lyra/lowering/ast_to_hir/constant_value.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_answer.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_parameter.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/generate_construct.hpp"
#include "lyra/lowering/ast_to_hir/hierarchy_override.hpp"
#include "lyra/lowering/ast_to_hir/instance_array_shape.hpp"
#include "lyra/lowering/ast_to_hir/integral_constant.hpp"
#include "lyra/lowering/ast_to_hir/name_in_a_path.hpp"
#include "lyra/lowering/ast_to_hir/net_overlay.hpp"
#include "lyra/lowering/ast_to_hir/net_type.hpp"
#include "lyra/lowering/ast_to_hir/parameter_value_source.hpp"
#include "lyra/lowering/ast_to_hir/port_direction.hpp"
#include "lyra/lowering/ast_to_hir/port_expression.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/statement/assertions.hpp"
#include "lyra/lowering/ast_to_hir/statement/timing.hpp"
#include "lyra/lowering/ast_to_hir/strength.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/time_resolution.hpp"
#include "lyra/lowering/ast_to_hir/typespec.hpp"
#include "lyra/lowering/ast_to_hir/unit_definition.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/profiling/time_trace.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// Whether `value` is among what this scope stores (LRM 21.7.1.2, 37.17): a
// variable of static lifetime, since one of automatic lifetime lives in a
// frame, or a net of a net type a keyword names.
auto IsStoredObject(const slang::ast::ValueSymbol& value) -> bool {
  if (const auto* net = value.as_if<slang::ast::NetSymbol>()) {
    switch (net->netType.netKind) {
      case slang::ast::NetType::Wire:
      case slang::ast::NetType::UWire:
      case slang::ast::NetType::Tri:
      case slang::ast::NetType::WAnd:
      case slang::ast::NetType::TriAnd:
      case slang::ast::NetType::WOr:
      case slang::ast::NetType::TriOr:
      case slang::ast::NetType::Tri0:
      case slang::ast::NetType::Tri1:
      case slang::ast::NetType::Supply0:
      case slang::ast::NetType::Supply1:
      case slang::ast::NetType::TriReg:
        return true;
      case slang::ast::NetType::Interconnect:
      case slang::ast::NetType::UserDefined:
      case slang::ast::NetType::Unknown:
        return false;
    }
    return false;
  }
  const auto* variable = value.as_if<slang::ast::VariableSymbol>();
  return variable != nullptr && HasStaticStorage(*variable);
}

// How `value` is declared as a constant (LRM 37.28), none for what is not one;
// a loop's index is a localparam of each block the loop builds (LRM 27.4). A
// constant whose declaration writes neither a type nor a range takes its range
// from its value (LRM 6.20.2), so it declares none of its own.
auto DeclaredParameterOf(const slang::ast::ValueSymbol& value)
    -> std::optional<support::DeclaredParameter> {
  const bool range_from_value = value.getDeclaredType()->isInferred();
  if (value.kind == slang::ast::SymbolKind::Specparam) {
    return support::DeclaredParameter{
        .kind = support::ParameterKind::kSpecparam,
        .range_from_value = range_from_value};
  }
  const auto* parameter = value.as_if<slang::ast::ParameterSymbol>();
  if (parameter == nullptr) return std::nullopt;
  return support::DeclaredParameter{
      .kind = parameter->isLocalParam() || parameter->isFromGenvar()
                  ? support::ParameterKind::kLocalparam
                  : support::ParameterKind::kParameter,
      .range_from_value = range_from_value};
}

// The body of `instance`, or of the first instance an array of them holds,
// each element of which an instantiation's parameter assignments reach alike
// (LRM 23.3.2); none for an array holding no instance of a design element.
auto BodyOfFirstInstance(const slang::ast::Symbol& instance)
    -> const slang::ast::InstanceBodySymbol* {
  if (const auto* single = instance.as_if<slang::ast::InstanceSymbol>()) {
    return &single->body;
  }
  const auto* array = instance.as_if<slang::ast::InstanceArraySymbol>();
  if (array == nullptr || array->elements.empty()) return nullptr;
  return BodyOfFirstInstance(*array->elements.front());
}

// Each port `scope` declares, by the net or variable inside the instance it
// connects, with its name, its direction and its position among the ports in
// the order the declaration gives them -- a port written as a concatenation
// being one position for each part, each under the port's name, or under the
// part's own where the port was given none (LRM 21.7.4.2, 23.2.2.1). Two ports
// connecting one object are each listed for it. A port connecting nothing
// inside describes no object.
auto DescribedPortsOf(const slang::ast::Scope& scope) -> DescribedPorts {
  DescribedPorts ports;
  const auto* body = scope.asSymbol().as_if<slang::ast::InstanceBodySymbol>();
  if (body == nullptr) {
    return ports;
  }
  std::uint32_t position = 0;
  const auto take = [&](const slang::ast::PortSymbol& port,
                        std::string_view name) {
    const auto joined = PeelPort(port);
    if (!joined.has_value()) return;
    for (const PeeledPortExpression& part : *joined) {
      ports[part.base].push_back(
          support::DescribedPort{
              .name = NameInAPath(
                  name.empty() ? part.base->name : name,
                  scope.getCompilation()),
              .direction = PortDirectionOf(port),
              .position = position++});
    }
  };
  for (const slang::ast::Symbol* port : body->getPortList()) {
    if (const auto* single = port->as_if<slang::ast::PortSymbol>()) {
      take(*single, single->name);
    } else if (const auto* multi = port->as_if<slang::ast::MultiPortSymbol>()) {
      for (const slang::ast::PortSymbol* part : multi->ports) {
        take(*part, multi->name);
      }
    }
  }
  return ports;
}

// Whether `type`, or the type of any member or element a value of it holds,
// satisfies `leaf`.
template <typename Leaf>
auto HoldsType(const slang::ast::Type& type, const Leaf& leaf) -> bool {
  const slang::ast::Type& canonical = type.getCanonicalType();
  if (leaf(canonical)) {
    return true;
  }
  const auto any_field =
      [&](std::span<const slang::ast::FieldSymbol* const> fields) {
        return std::ranges::any_of(
            fields, [&](const slang::ast::FieldSymbol* field) {
              return HoldsType(field->getType(), leaf);
            });
      };
  if (const auto* overlay = canonical.as_if<slang::ast::UnpackedUnionType>()) {
    return any_field(overlay->fields);
  }
  if (const auto* product = canonical.as_if<slang::ast::UnpackedStructType>()) {
    return any_field(product->fields);
  }
  if (const auto* array =
          canonical.as_if<slang::ast::FixedSizeUnpackedArrayType>()) {
    return HoldsType(array->elementType, leaf);
  }
  return false;
}

// An unpacked tagged union, which LRM 6.7.1 admits in a net's data type, and
// whose drivers no resolution is carried out for.
auto IsTaggedUnion(const slang::ast::Type& type) -> bool {
  const auto* overlay = type.as_if<slang::ast::UnpackedUnionType>();
  return overlay != nullptr && overlay->isTagged;
}

// A value whose size the running program decides, or an event: a net of one
// is what an input port written with no port kind is (LRM 23.2.2.3), and a
// net holding one is not yet carried out.
auto IsDynamicOrEvent(const slang::ast::Type& type) -> bool {
  return type.isQueue() || type.isAssociativeArray() ||
         type.as_if<slang::ast::DynamicArrayType>() != nullptr ||
         type.isEvent();
}

// The keyword of a timing check's kind, '$setup' and the like (LRM 31.2).
auto TimingCheckName(const slang::ast::SystemTimingCheckSymbol& check)
    -> std::string_view {
  using Kind = slang::ast::SystemTimingCheckKind;
  switch (check.timingCheckKind) {
    case Kind::Setup:
      return "$setup";
    case Kind::Hold:
      return "$hold";
    case Kind::SetupHold:
      return "$setuphold";
    case Kind::Recovery:
      return "$recovery";
    case Kind::Removal:
      return "$removal";
    case Kind::RecRem:
      return "$recrem";
    case Kind::Skew:
      return "$skew";
    case Kind::TimeSkew:
      return "$timeskew";
    case Kind::FullSkew:
      return "$fullskew";
    case Kind::Period:
      return "$period";
    case Kind::Width:
      return "$width";
    case Kind::NoChange:
      return "$nochange";
    case Kind::Unknown:
      break;
  }
  throw InternalError(
      "TimingCheckName: the front end refuses a timing check of no kind it "
      "knows");
}

// Where one parameter an instance takes at construction gets its value: the
// expression its instantiation wrote (LRM 23.10.2); a value given elsewhere --
// a defparam, a configuration (LRM 23.10.1, 33.4.3) -- which is handed as the
// constant it settled to; or none at all, which leaves it to the default its
// declaration states (LRM 23.10.2.2).
//
// Two sources are equal where they build elements of one instantiation alike.
// The instantiation writes one assignment for every element (LRM 23.3.2), so
// two written arguments are the same expression and two left to the default
// are the same default, while a value given elsewhere is told apart by the
// constant it settled to.
struct WrittenAtInstantiation {
  auto operator==(const WrittenAtInstantiation&) const -> bool = default;
};
struct GivenElsewhere {
  std::string settled;

  auto operator==(const GivenElsewhere&) const -> bool = default;
};
struct LeftToDefault {
  auto operator==(const LeftToDefault&) const -> bool = default;
};
using ArgumentFrom =
    std::variant<WrittenAtInstantiation, GivenElsewhere, LeftToDefault>;
struct ArgumentSource {
  const slang::ast::ParameterSymbol* parameter;
  ArgumentFrom from;
};

// How one instance is built: the unit and the lowering it is made as, and
// where each parameter it takes at construction gets its value, in the unit's
// own order.
struct InstanceConstruction {
  hir::LoweringRef made;
  std::vector<ArgumentSource> arguments;
};

auto ConstructionOf(
    const slang::ast::InstanceSymbol& instance, const InstanceNames& names,
    const GenerateConstructs& generates) -> InstanceConstruction {
  InstanceConstruction built{
      .made =
          hir::LoweringRef{
              .unit = names.NameOf(instance),
              .lowering = LoweringNameOf(instance, generates)},
      .arguments = {}};
  const ParametersOfInstance parameters = ParametersOf(instance);
  for (const slang::ast::ParameterSymbol* param : parameters.supplied) {
    ArgumentSource source{.parameter = param, .from = LeftToDefault{}};
    if (ValueWrittenAtInstantiation(*param) != nullptr) {
      source.from = WrittenAtInstantiation{};
    } else if (GivenAValue(*param)) {
      source.from = GivenElsewhere{.settled = ValueIdentity(param->getValue())};
    }
    built.arguments.push_back(std::move(source));
  }
  return built;
}

// The type each value `child`'s instantiation hands is handed at, as the
// child's unit published it, in this unit's types: what the child's object
// entry is declared with.
auto HandedTypes(
    UnitLowerer& owner, const InstanceConstruction& built,
    const slang::ast::InstanceSymbol& child) -> std::vector<hir::TypeId> {
  const hir::UnitSignature& signature =
      owner.Signatures().Instantiated(built.made.unit);
  const std::vector<hir::TypeId>& handed =
      hir::DesignElementOf(signature).handed;
  if (handed.size() != built.arguments.size()) {
    throw InternalError(
        std::format(
            "ast_to_hir: '{}' is built with {} values where its unit publishes "
            "{} -- please report this as a bug",
            child.name, built.arguments.size(), handed.size()));
  }
  std::vector<hir::TypeId> types;
  types.reserve(handed.size());
  for (const hir::TypeId type : handed) {
    types.push_back(owner.ImportSignatureType(signature, type));
  }
  return types;
}

// What the code building an element of one instantiation is: a call of an
// object entry taking values of these types, handed from these places. Which
// unit and which specialization an element makes is the object's construction
// and no part of that code. Each element has parameters of its own, so its
// arguments are told by where each gets its value, and two elements with equal
// code are built by one alternative.
struct AlternativeKey {
  std::vector<hir::TypeId> types;
  std::vector<ArgumentFrom> sources;

  auto operator==(const AlternativeKey&) const -> bool = default;

  struct Hash {
    auto operator()(const AlternativeKey& code) const -> std::size_t {
      std::size_t seed = 0;
      for (const hir::TypeId type : code.types) {
        base::HashField(seed, type.value);
      }
      for (const ArgumentFrom& from : code.sources) {
        base::HashField(seed, from.index());
        if (const auto* given = std::get_if<GivenElsewhere>(&from)) {
          base::HashField(seed, given->settled);
        }
      }
      return seed;
    }
  };
};

auto AlternativeKeyOf(
    const InstanceConstruction& built, std::vector<hir::TypeId> types)
    -> AlternativeKey {
  AlternativeKey code{.types = std::move(types), .sources = {}};
  code.sources.reserve(built.arguments.size());
  for (const ArgumentSource& argument : built.arguments) {
    code.sources.push_back(argument.from);
  }
  return code;
}

// What `child`'s instantiation says of each parameter it takes at
// construction, as `built` says, each at the type `types` gives it. The front
// end binds the instantiation's own assignment where it is written (LRM
// 23.10.2), so that is lowered here, against this scope's names. A value given
// elsewhere was written in another scope and is part of what this unit is, so
// it is handed as the constant it settled to. A default is the child's own
// expression, so for one this scope states only that no value was assigned.
auto LowerParameterAssignments(
    StructuralScopeLowerer& lowerer, const InstanceConstruction& built,
    std::span<const hir::TypeId> types, const slang::ast::InstanceSymbol& child,
    WalkFrame frame)
    -> diag::Result<std::vector<hir::ParameterValueAssignment>> {
  const auto span = frontend::PointSpanOf(child.location);
  std::vector<hir::ParameterValueAssignment> assignments;
  for (std::size_t i = 0; i < built.arguments.size(); ++i) {
    const ArgumentSource& source = built.arguments[i];
    const hir::TypeId type = types[i];
    auto value = std::visit(
        Overloaded{
            [&](const WrittenAtInstantiation&)
                -> diag::Result<std::optional<hir::ExprId>> {
              auto lowered = lowerer.LowerExpr(
                  *ValueWrittenAtInstantiation(*source.parameter), frame);
              if (!lowered) return std::unexpected(std::move(lowered.error()));
              return frame.Exprs().Add(*std::move(lowered));
            },
            [&](const GivenElsewhere&)
                -> diag::Result<std::optional<hir::ExprId>> {
              auto constant = MakeConstantValueExpr(
                  frame, source.parameter->getValue(),
                  source.parameter->getType(), type, span);
              if (!constant) {
                return std::unexpected(std::move(constant.error()));
              }
              return frame.Exprs().Add(*std::move(constant));
            },
            [](const LeftToDefault&)
                -> diag::Result<std::optional<hir::ExprId>> {
              return std::nullopt;
            }},
        source.from);
    if (!value) return std::unexpected(std::move(value.error()));
    assignments.push_back(
        hir::ParameterValueAssignment{.type = type, .value = *value});
  }
  return assignments;
}

// Whether `member` names the declarations of its scope rather than declaring
// any: a process, a continuous assignment, a primitive instance, and an alias
// of nets.
auto NamesDeclarations(const slang::ast::Symbol& member) -> bool {
  if (const auto* array = member.as_if<slang::ast::InstanceArraySymbol>()) {
    return HoldsPrimitives(*array);
  }
  return member.kind == slang::ast::SymbolKind::ProceduralBlock ||
         member.kind == slang::ast::SymbolKind::ContinuousAssign ||
         member.kind == slang::ast::SymbolKind::NetAlias ||
         member.kind == slang::ast::SymbolKind::PrimitiveInstance;
}

}  // namespace

// The declaration of the child objects `elements` are, in row-major order of
// their positions, under the name `declared` was given; `dims` carries the
// range each dimension of an array declares, a scalar instance being the empty
// case rather than a shape of its own.
//
// Every element is described by how it is built, and elements built alike are
// one alternative. Each alternative's assignments are lowered once and stored
// among this scope's expressions, which is where the construction reads them;
// which unit and which specialization each element makes is this object's
// construction.
auto StructuralScopeLowerer::BuildInstanceMember(
    const slang::ast::Symbol& declared,
    std::span<const slang::ast::InstanceSymbol* const> elements,
    std::vector<hir::UnpackedRange> dims, WalkFrame frame)
    -> diag::Result<BuiltInstanceMember> {
  BuiltInstanceMember built_member{
      .member =
          hir::InstanceMemberDecl{
              .instance_name = NameInAPath(declared),
              .instantiated = DesignElementKindOf(
                  elements.front()->getDefinition().definitionKind),
              .array_dims = std::move(dims),
              .alternatives = {},
              .taken = {}},
      .made = {}};
  hir::InstanceMemberDecl& member = built_member.member;
  member.taken.reserve(elements.size());
  std::unordered_map<AlternativeKey, std::uint32_t, AlternativeKey::Hash>
      alternative_of;
  for (const slang::ast::InstanceSymbol* element : elements) {
    InstanceConstruction built =
        ConstructionOf(*element, Owner().Names(), Owner().Generates());
    built_member.made.push_back(built.made);
    std::vector<hir::TypeId> types = HandedTypes(Owner(), built, *element);
    const auto [known, first] = alternative_of.try_emplace(
        AlternativeKeyOf(built, types),
        static_cast<std::uint32_t>(member.alternatives.size()));
    member.taken.push_back(known->second);
    if (!first) continue;
    auto assignments =
        LowerParameterAssignments(*this, built, types, *element, frame);
    if (!assignments) return std::unexpected(std::move(assignments.error()));
    member.alternatives.push_back(
        hir::InstanceAlternative{.assignments = *std::move(assignments)});
  }
  return built_member;
}

void StructuralScopeLowerer::Refuse(diag::Diagnostic refused) {
  refused_ = true;
  Owner().Report(std::move(refused));
}

auto StructuralScopeLowerer::Run(WalkFrame parent_frame)
    -> std::optional<BuiltScope> {
  const profiling::TimeTraceScope traced("lower scope", [this] {
    return slang_scope_->asSymbol().getHierarchicalPath();
  });
  hir::StructuralScope scope;
  const auto [scope_owner, declared_at] =
      Owner().EnterOwner(slang_scope_->asSymbol());
  scope.span = declared_at;
  const diag::FailureContext at(declared_at);
  Owner().BeginScope(frame_, *this, scope);
  // Filling a declaration is defining the identity a peer may already hold,
  // which is why this scope takes the pools rather than growing its own.
  ScopeDeclarations declarations = Owner().TakeScopeDeclarations(*slang_scope_);
  scope.structural_data_objects =
      std::move(declarations.structural_data_objects);
  scope.structural_subroutines = std::move(declarations.structural_subroutines);
  scope.processes = std::move(declarations.processes);
  scope.generates = std::move(declarations.generates);
  construction_.generates.resize(scope.generates.size());
  scope.instance_members = std::move(declarations.instance_members);
  construction_.instances.resize(scope.instance_members.size());
  scope.interface_ports = std::move(declarations.interface_ports);
  scope.procedural_scopes = std::move(declarations.procedural_scopes);
  scope.clocking_blocks = std::move(declarations.clocking_blocks);
  const WalkFrame frame =
      parent_frame
          .WithStructuralFrame(
              frame_, slang_scope_, &scope, scope_owner,
              hir::RootsAnObject(Owner().Unit().definition)
                  ? &construction_.elaboration_constants
                  : nullptr)
          .WithProceduralScopeOwner(slang_scope_, &scope.procedural_scopes);
  StateTimeResolution(*slang_scope_, scope);

  // Declared before anything else so that a name reaching one during the walk
  // below resolves to the declaration rather than folding to what one
  // elaboration gave it; any member may name one, so one refused stops the walk
  // before them.
  DeclareDifferingParameters(scope, frame);
  std::vector<hir::DescribedDataObject> written =
      DefineWrittenStatics(declarations.written_statics, frame);
  if (refused_) return std::nullopt;
  Owner().DefineHandedScopes(*slang_scope_, scope);

  // Structural members (variables, instances, generates, subroutine bodies)
  // are lowered before the members that name them (processes, continuous
  // assigns, gates, and the aliases that state which of this scope's nets are
  // one physical net), so such a member resolves a reference to a declaration
  // it textually precedes -- declarations are scope-wide (LRM 27).
  for (const auto& member : Owner().OwnMembersOf(*slang_scope_)) {
    if (NamesDeclarations(member)) {
      continue;
    }
    if (auto r = PopulateMember(member, Owner().MemberFrame(member, frame));
        !r) {
      Refuse(std::move(r.error()));
    }
  }

  // A definition reaches the interface through a port or an instance, either
  // of which the source may declare after it, so it is recorded once both are.
  for (const auto& member : Owner().OwnMembersOf(*slang_scope_)) {
    const auto* subroutine = member.as_if<slang::ast::SubroutineSymbol>();
    if (subroutine == nullptr ||
        subroutine->getInterfaceQualifier() == nullptr) {
      continue;
    }
    if (auto r = RecordExternDefinition(*subroutine, frame); !r) {
      Refuse(std::move(r.error()));
    }
  }

  // The classes this scope replicates, lowered where a process of the scope
  // is: every declaration a class body may name is bound by now, and the
  // references it records against this scope are recorded before the scope
  // takes them.
  scope.replicated_classes =
      Owner().PopulateClassBodiesReplicatedBy(*slang_scope_);
  scope.replicated_covergroups =
      Owner().PopulateCovergroupsReplicatedBy(*slang_scope_);

  for (const auto& member : Owner().OwnMembersOf(*slang_scope_)) {
    if (!NamesDeclarations(member)) {
      continue;
    }
    if (auto r = PopulateMember(member, Owner().MemberFrame(member, frame));
        !r) {
      Refuse(std::move(r.error()));
    }
  }

  // A variable port connection is an implied continuous assignment
  // (LRM 23.3.3), synthesized after every variable and instance binding
  // exists so its source and child-side endpoint resolve regardless of source
  // order.
  PopulatePortConnections(*slang_scope_, frame);

  if (auto loaded = Owner().LoadSpecializationsNamedIn(
          *slang_scope_, frame,
          frontend::PointSpanOf(slang_scope_->asSymbol().location));
      !loaded) {
    Refuse(std::move(loaded.error()));
  }

  // What follows reads every declaration of the scope as defined, which a
  // refused member may have left undefined.
  if (refused_) return std::nullopt;

  // A scope a reader by name reaches -- an instance, or a package or the
  // compilation unit's scope, each one object of the run (LRM 37.10) --
  // describes what it declares, the statics and constants its bodies write
  // among them; a class lowered alone and a text of the tool's are reached by
  // no name.
  if (hir::RootsAnObject(Owner().Unit().definition) ||
      hir::IsNamespaceObject(Owner().Unit().definition)) {
    DescribeScope(
        scope, DescribedPortsOf(*slang_scope_), declarations.written_constants,
        frame);
    if (refused_) return std::nullopt;
    std::ranges::move(written, std::back_inserter(scope.described));
  }

  scope.routes = Owner().TakeRoutesForFrame(frame_);
  scope.published = Owner().TakePublication(*slang_scope_);
  scope.elaboration_constant_count =
      static_cast<std::uint32_t>(construction_.elaboration_constants.size());
  return BuiltScope{
      .scope = std::move(scope), .construction = std::move(construction_)};
}

// The parameters and specparams of this scope each object built from it is
// handed or works out, each a declaration of the scope. One supplied at
// construction -- a parameter an instantiation may assign, or the index a
// loop's block was built at -- is a value the construction fills, and the scope
// declares them in the order a construction supplies them. One computed from
// those holds the expression the source wrote for it. Every other one is read
// as the constant this specialization settled it to.
//
// An expression naming the index resolves to the declaration the construction
// fills, so every block a loop counts out states the same thing whatever index
// it was built at.
void StructuralScopeLowerer::DeclareDifferingParameters(
    hir::StructuralScope& scope, WalkFrame frame) {
  const auto declare =
      [&](const slang::ast::ValueSymbol& parameter) -> diag::Result<void> {
    switch (Owner().ValueSourceOf(parameter)) {
      case ParameterValueSource::kSettledAtElaboration:
        return {};
      case ParameterValueSource::kSuppliedAtConstruction: {
        auto kind = SuppliedDeclarationOf(
            parameter.as<slang::ast::ParameterSymbol>(), frame);
        if (!kind) return std::unexpected(std::move(kind.error()));
        return DeclareSettledValue(scope, parameter, *std::move(kind));
      }
      case ParameterValueSource::kComputedAtConstruction: {
        // Only a parameter a declaration writes is computed, so there is
        // always the expression it was written with.
        const slang::ast::Expression* initializer =
            ValueWrittenAtDeclaration(parameter);
        if (initializer == nullptr) {
          throw InternalError(
              "StructuralScopeLowerer::DeclareDifferingParameters: a parameter "
              "its declaration writes states no expression");
        }
        auto lowered = LowerExpr(*initializer, frame);
        if (!lowered) return std::unexpected(std::move(lowered.error()));
        return DeclareSettledValue(
            scope, parameter,
            hir::StructuralLocalparamDecl{
                .initializer = frame.Exprs().Add(*std::move(lowered))});
      }
    }
    std::unreachable();
  };
  const auto declare_members_of = [&](const auto& self,
                                      const slang::ast::Scope& within) -> void {
    for (const auto& member : Owner().OwnMembersOf(within)) {
      // A specify block opens no scope, so its specparams are this scope's
      // (LRM 30.3).
      if (const auto* specify =
              member.template as_if<slang::ast::SpecifyBlockSymbol>()) {
        self(self, *specify);
        continue;
      }
      const slang::ast::ValueSymbol* parameter = DeclaredConstant(member);
      if (parameter == nullptr) continue;
      if (auto declared = declare(*parameter); !declared) {
        Refuse(std::move(declared.error()));
      }
    }
  };
  declare_members_of(declare_members_of, *slang_scope_);
}

// What a parameter the construction supplies is declared as: a loop's index,
// which the loop always hands (LRM 27.4), or a parameter an instantiation
// assigns or leaves to the default it is declared with (LRM 6.20.1, 23.10.2).
// The default is the declaration's whichever value this body's instantiation
// gave, lowered here against this scope's names, so one written from an
// earlier parameter reads the value this object holds. One that is not valid
// here is one no instance of this unit is left to, since what makes it invalid
// -- a type, a value something compiled holds -- is part of which unit it is.
// A default of `$` is no value to hand an object (LRM 6.20.2.1), and an
// instance left to it is of another unit, one handed nothing here.
auto StructuralScopeLowerer::SuppliedDeclarationOf(
    const slang::ast::ParameterSymbol& parameter, WalkFrame frame)
    -> diag::Result<hir::StructuralDataObjectKind> {
  if (parameter.isFromGenvar()) return hir::StructuralConstructionValueDecl{};
  const slang::ast::Expression* declared = ValueWrittenAtDeclaration(parameter);
  if (declared == nullptr || IsUnbounded(*declared)) {
    return hir::StructuralParameterDecl{.default_value = std::nullopt};
  }
  auto lowered = LowerExpr(*declared, frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return hir::StructuralParameterDecl{
      .default_value = frame.Exprs().Add(*std::move(lowered))};
}

// Fills the declaration of a value the scope settles before its walk begins,
// which every name reaching the symbol resolves to rather than to what one
// elaboration gave it.
auto StructuralScopeLowerer::DeclareSettledValue(
    hir::StructuralScope& scope, const slang::ast::ValueSymbol& value,
    hir::StructuralDataObjectKind kind) -> diag::Result<void> {
  const auto span = frontend::PointSpanOf(value.location);
  auto type_or = Owner().InternType(value.getType(), span);
  if (!type_or) return std::unexpected(std::move(type_or.error()));
  auto typed_name = TypedNameOf(Owner(), value, span);
  if (!typed_name) return std::unexpected(std::move(typed_name.error()));
  scope.structural_data_objects.Define(
      Owner().ReservedDataObject(value),
      hir::StructuralDataObjectDecl{
          .name = std::string{value.name},
          .type = *type_or,
          .kind = std::move(kind),
          .lexical_scope = std::nullopt,
          .typed_name = *std::move(typed_name)});
  return {};
}

// Total over slang's symbol kinds with no `default`: a member that carries
// behavior must not vanish into a catch-all -- the failure mode that let a
// checker's entire body disappear without a word. Listing every kind forces a
// deliberate classification of each -- lowered here, deliberately nothing, or
// reported -- and a kind added by a future slang release fails to compile
// until it is classified.
auto StructuralScopeLowerer::PopulateMember(
    const slang::ast::Symbol& member, WalkFrame frame) -> diag::Result<void> {
  using slang::ast::SymbolKind;
  const diag::FailureContext at(
      frame.InternSpan(frontend::PointSpanOf(member.location)));
  switch (member.kind) {
    case SymbolKind::Variable:
      return PopulateVariableMember(
          member.as<slang::ast::VariableSymbol>(), frame);
    case SymbolKind::Net:
      return PopulateNetMember(member.as<slang::ast::NetSymbol>(), frame);
    case SymbolKind::Subroutine: {
      const auto& sub = member.as<slang::ast::SubroutineSymbol>();
      if (sub.flags.has(slang::ast::MethodFlags::DPIImport)) {
        return PopulateForeignImportMember(sub, frame);
      }
      return PopulateSubroutineMember(sub, frame);
    }
    case SymbolKind::Modport:
      return PopulateModportMember(
          member.as<slang::ast::ModportSymbol>(), frame);
    case SymbolKind::ProceduralBlock:
      return PopulateProceduralBlockMember(
          member.as<slang::ast::ProceduralBlockSymbol>(), frame);
    case SymbolKind::ContinuousAssign:
      return PopulateContinuousAssignMember(
          member.as<slang::ast::ContinuousAssignSymbol>(), frame);
    case SymbolKind::NetAlias:
      return PopulateNetAliasMember(
          member.as<slang::ast::NetAliasSymbol>(), frame);
    case SymbolKind::GenerateBlockArray:
      return PopulateGenerateArrayMember(
          member.as<slang::ast::GenerateBlockArraySymbol>(), frame);
    case SymbolKind::GenerateBlock:
      return PopulateGenerateBlockMember(
          member.as<slang::ast::GenerateBlockSymbol>(), frame);

    case SymbolKind::Instance:
      return PopulateInstanceMember(
          member.as<slang::ast::InstanceSymbol>(), frame);
    case SymbolKind::InstanceArray: {
      const auto& array = member.as<slang::ast::InstanceArraySymbol>();
      if (HoldsPrimitives(array)) {
        return PopulatePrimitiveArrayMember(array, frame);
      }
      return PopulateInstanceArrayMember(array, frame);
    }
    case SymbolKind::PrimitiveInstance:
      return PopulatePrimitiveMember(
          member.as<slang::ast::PrimitiveInstanceSymbol>(), frame);

    // An anonymous program and a specify block open no scope: what each
    // declares is a member of this one (LRM 24.6, 30.3). Neither holds a
    // process, so all of it belongs to the walk that lays out declarations.
    case SymbolKind::AnonymousProgram:
      return PopulateTransparentScopeMembers(
          member.as<slang::ast::AnonymousProgramSymbol>(), frame);
    case SymbolKind::SpecifyBlock:
      return PopulateTransparentScopeMembers(
          member.as<slang::ast::SpecifyBlockSymbol>(), frame);

    // A named sequence or property declares no storage and no behavior: what
    // an instance of one stands for is its body with the actual arguments
    // substituted, and the front end hands over that expansion at the instance
    // (LRM 16.8, 16.12). So the declaration itself needs nothing here, and its
    // ports and local variables are members of its own scope rather than of
    // this one.
    // A checker declaration is the same: what it holds exists in each instance
    // of it (LRM 17.3).
    case SymbolKind::Sequence:
    case SymbolKind::Property:
    case SymbolKind::Checker:
      return {};

    // What a checker instance holds -- its body, the formals and the
    // assertions' local variables -- stands in the instance's own scope (LRM
    // 17.3).
    case SymbolKind::CheckerInstanceBody:
    case SymbolKind::AssertionPort:
    case SymbolKind::LocalAssertionVar:
      throw InternalError(
          "PopulateMember: what a checker instance holds is no member of the "
          "scope instantiating it -- please report this as a bug");

    // An instance a procedure makes is a statement of that procedure, which the
    // front end also lists here.
    case SymbolKind::CheckerInstance:
      if (member.as<slang::ast::CheckerInstanceSymbol>().body.isProcedural) {
        return {};
      }
      return diag::Fail(
          frame.InternSpan(frontend::PointSpanOf(member.location)),
          diag::DiagCode::kUnsupportedStructuralMember,
          "a checker instantiation is not yet supported");

    // A production is a member of the block its `randsequence` opens (LRM
    // 18.17).
    case SymbolKind::RandSeqProduction:
      throw InternalError(
          "PopulateMember: a production is no member of a design's scope -- "
          "please report this as a bug");

    // An option of the front end's admits an instance of a definition the
    // design does not have, which leaves nothing for the instance to run.
    case SymbolKind::UninstantiatedDef:
      return std::unexpected(
          diag::Make(
              frame.InternSpan(frontend::PointSpanOf(member.location)),
              diag::DiagCode::kErrorInvalidFrontendSemantics,
              "instance '{}' cannot be simulated, since the design has no "
              "definition of '{}'",
              member.name,
              member.as<slang::ast::UninstantiatedDefSymbol>().definitionName));

    // Naming a type creates no structure. Whatever declares an object of it
    // interns the type at its own declaration.
    case SymbolKind::PredefinedIntegerType:
    case SymbolKind::ScalarType:
    case SymbolKind::FloatingType:
    case SymbolKind::EnumType:
    case SymbolKind::EnumValue:
    case SymbolKind::PackedArrayType:
    case SymbolKind::FixedSizeUnpackedArrayType:
    case SymbolKind::DynamicArrayType:
    case SymbolKind::DPIOpenArrayType:
    case SymbolKind::AssociativeArrayType:
    case SymbolKind::QueueType:
    case SymbolKind::PackedStructType:
    case SymbolKind::UnpackedStructType:
    case SymbolKind::PackedUnionType:
    case SymbolKind::UnpackedUnionType:
    case SymbolKind::CovergroupType:
    case SymbolKind::VoidType:
    case SymbolKind::NullType:
    case SymbolKind::CHandleType:
    case SymbolKind::StringType:
    case SymbolKind::EventType:
    case SymbolKind::UnboundedType:
    case SymbolKind::TypeRefType:
    case SymbolKind::UntypedType:
    case SymbolKind::SequenceType:
    case SymbolKind::PropertyType:
    case SymbolKind::VirtualInterfaceType:
    case SymbolKind::TypeAlias:
    case SymbolKind::ErrorType:
    case SymbolKind::ForwardingTypedef:
    case SymbolKind::NetType:
    case SymbolKind::TypeParameter:
      return {};

    // A class the scope declares is one of the scopes it declares (LRM 37.12),
    // a parameterized one as much as any; its code is built where the design
    // uses it. One of no parameters that is a type of this instance has its
    // static properties initialized before any procedure starts whether or not
    // anything names it (LRM 10.5), so the scope makes its run-time class.
    case SymbolKind::ClassType: {
      auto made = Owner().RunTimeClassOf(
          member.as<slang::ast::ClassType>(), frame,
          frontend::PointSpanOf(member.location));
      if (!made) return std::unexpected(std::move(made.error()));
      frame.current_structural_scope->declared_classes.push_back(
          NameInAPath(member));
      return {};
    }
    case SymbolKind::GenericClassDef:
      frame.current_structural_scope->declared_classes.push_back(
          NameInAPath(member));
      return {};

    // Nothing to build at the walk. A parameter that varies per block or per
    // instance is already a declaration, settled before this walk began so that
    // the members below reach it; any other is part of the scope's own
    // specialization, which makes reading its value cost nothing. A genvar and
    // an import contribute to the members that read them and nothing of their
    // own.
    case SymbolKind::Parameter:
    case SymbolKind::Specparam:
    case SymbolKind::DefParam:
    case SymbolKind::Genvar:
    case SymbolKind::ExplicitImport:
    case SymbolKind::WildcardImport:
    case SymbolKind::Attribute:
    case SymbolKind::ConfigBlock:
    case SymbolKind::ElabSystemTask:
      return {};

    // An interface port is its own declaration: no separate internal name
    // stands behind it the way one stands behind a data port, so the member
    // the scope holds for it is built here (LRM 25.3).
    case SymbolKind::InterfacePort:
      return PopulateInterfacePortMember(
          member.as<slang::ast::InterfacePortSymbol>(), frame);

    // A subroutine an interface leaves to a connected module is one of the
    // interface's subroutines with no body (LRM 25.7).
    case SymbolKind::MethodPrototype:
      return PopulateSubroutineMember(
          *member.as<slang::ast::MethodPrototypeSymbol>().getSubroutine(),
          frame);

    case SymbolKind::Port:
      return PopulatePortMember(member.as<slang::ast::PortSymbol>(), frame);

    // The scope's own boundary and its enclosing containers, reached as
    // members but describing where this scope sits rather than what it does.
    case SymbolKind::MultiPort:
    case SymbolKind::ModportPort:
    case SymbolKind::ModportClocking:
    case SymbolKind::InstanceBody:
    case SymbolKind::Package:
    case SymbolKind::CompilationUnit:
    case SymbolKind::Root:
    case SymbolKind::Definition:
      return {};

    // Owned by a different scope -- a subroutine's arguments, a class's
    // fields, a covergroup's bins -- and lowered with that scope if at all.
    case SymbolKind::Unknown:
    case SymbolKind::DeferredMember:
    case SymbolKind::TransparentMember:
    case SymbolKind::EmptyMember:
    case SymbolKind::StatementBlock:
    case SymbolKind::FormalArgument:
    case SymbolKind::Field:
    case SymbolKind::ClassProperty:
    case SymbolKind::Iterator:
    case SymbolKind::PatternVar:
    case SymbolKind::ConstraintBlock:
    case SymbolKind::CovergroupBody:
    case SymbolKind::Coverpoint:
    case SymbolKind::CoverCross:
    case SymbolKind::CoverCrossBody:
    case SymbolKind::CoverageBin:
      return {};

    // A user-defined primitive's definition and its ports describe what an
    // instance of it does; the instance is where that behavior arises.
    case SymbolKind::Primitive:
    case SymbolKind::PrimitivePort:
      return {};

    // A module path delays every change at its source on the way to its
    // destination (LRM 30.4, 30.5), and a timing check reports each violation
    // and toggles its notifier (LRM 31.6), so a design without them behaves
    // otherwise.
    case SymbolKind::TimingPath:
      return diag::Fail(
          frame.InternSpan(frontend::PointSpanOf(member.location)),
          diag::DiagCode::kUnsupportedStructuralMember,
          "a module path delay is not yet supported");
    case SymbolKind::SystemTimingCheck:
      return diag::Fail(
          frame.InternSpan(frontend::PointSpanOf(member.location)),
          diag::DiagCode::kUnsupportedStructuralMember,
          "the timing check '{}' is not yet supported",
          TimingCheckName(member.as<slang::ast::SystemTimingCheckSymbol>()));

    // A pulse style or showcancelled declaration, like a PATHPULSE$
    // specparam, governs only the pulses at a module path's destination
    // (LRM 30.7), so where the module declares no path it governs nothing, and
    // where it declares one the path is refused.
    case SymbolKind::PulseStyle:
      return {};

    case SymbolKind::ClockingBlock:
      return PopulateClockingMember(
          member.as<slang::ast::ClockingBlockSymbol>(), frame);

    // Declarations whose effect happens where they are used, not where they
    // are written, so the use site is what has to support them.
    case SymbolKind::ClockVar:
    case SymbolKind::LetDecl:
      return {};
  }
  throw InternalError(
      "StructuralScopeLowerer::PopulateMember: unknown slang "
      "SymbolKind");
}

auto StructuralScopeLowerer::PopulateTransparentScopeMembers(
    const slang::ast::Scope& transparent, WalkFrame frame)
    -> diag::Result<void> {
  for (const auto& item : Owner().OwnMembersOf(transparent)) {
    auto r = PopulateMember(item, frame);
    if (!r) return std::unexpected(std::move(r.error()));
  }
  return {};
}

auto StructuralScopeLowerer::PopulateVariableMember(
    const slang::ast::VariableSymbol& var, WalkFrame frame)
    -> diag::Result<void> {
  if (var.lifetime != slang::ast::VariableLifetime::Static) {
    throw InternalError(
        "PopulateVariableMember: the front end admits an automatic variable "
        "only in a procedural context -- please report this as a bug");
  }
  auto type_id_or =
      Owner().InternType(var.getType(), frontend::PointSpanOf(var.location));
  if (!type_id_or) return std::unexpected(std::move(type_id_or.error()));
  // Slang rejects `void` in any variable-declaration position before
  // elaboration, so a void-typed VariableSymbol can only reach this path
  // via a slang/Lyra integration bug.
  if (Owner().Unit().types.Get(*type_id_or).Is<hir::VoidType>()) {
    throw InternalError(
        "StructuralScopeLowerer::PopulateVariableMember: variable declaration "
        "produced "
        "void type");
  }
  hir::StructuralDataObjectKind kind = hir::StructuralVariableDecl{};
  if (Owner().IsRefPortVariable(var)) {
    kind = hir::StructuralReferenceDecl{};
  } else if (Owner().IsDrivenVariable(var)) {
    kind = hir::StructuralDrivenVariableDecl{};
  } else if (const auto* init = var.getInitializer(); init != nullptr) {
    auto init_or = LowerExpr(*init, frame);
    if (!init_or) return std::unexpected(std::move(init_or.error()));
    kind = hir::StructuralVariableDecl{
        .initializer = frame.Exprs().Add(*std::move(init_or))};
  }
  auto typed_name =
      TypedNameOf(Owner(), var, frontend::PointSpanOf(var.location));
  if (!typed_name) return std::unexpected(std::move(typed_name.error()));
  frame.current_structural_scope->structural_data_objects.Define(
      Owner().ReservedDataObject(var),
      hir::StructuralDataObjectDecl{
          .name = std::string{var.name},
          .type = *type_id_or,
          .kind = std::move(kind),
          .lexical_scope = std::nullopt,
          .typed_name = *std::move(typed_name),
          .may_be_taken_over = Owner().MayBeTakenOver(var)});
  return {};
}

auto StructuralScopeLowerer::PopulateInterfacePortMember(
    const slang::ast::InterfacePortSymbol& port, WalkFrame frame)
    -> diag::Result<void> {
  // How many instances the port stands for is the range it declares (LRM 25.3),
  // outermost first; a port standing for one declares none, which is the same
  // answer with nothing in it.
  const auto declared = port.getDeclaredRange();
  if (!declared.has_value()) {
    throw InternalError(
        "PopulateInterfacePortMember: the port's range evaluated where the "
        "signature was published, so it evaluates here too");
  }
  frame.current_structural_scope->interface_ports.Define(
      Owner().ReservedInterfacePort(port),
      hir::InterfacePortDecl{
          .name = std::string{port.name},
          .array_dims = DeclaredRanges(*declared)});
  return {};
}

auto StructuralScopeLowerer::PopulateNetMember(
    const slang::ast::NetSymbol& net, WalkFrame frame) -> diag::Result<void> {
  const auto written = frontend::PointSpanOf(net.location);
  // A package, and the compilation-unit scope as one, may declare a net (LRM
  // 26.2, 3.12.1).
  const slang::ast::SymbolKind holder = net.getParentScope()->asSymbol().kind;
  if (holder == slang::ast::SymbolKind::Package ||
      holder == slang::ast::SymbolKind::CompilationUnit) {
    return diag::Fail(
        frame.InternSpan(written), diag::DiagCode::kUnsupportedStructuralMember,
        "a net declared in a package is not yet supported");
  }
  auto type_id_or = Owner().InternType(net.getType(), written);
  if (!type_id_or) return std::unexpected(std::move(type_id_or.error()));
  auto declared = NetDeclOf(net, frame.InternSpan(written));
  if (!declared) return std::unexpected(std::move(declared.error()));

  // A delay on a net declaration that does not assign is a net delay: the time
  // a change any driver makes takes to reach the net (LRM 10.3.3, 28.16), and
  // on a `trireg` its third component is how long a stored charge lasts (LRM
  // 6.6.4.2). Neither is modelled, and dropping one answers at the wrong time
  // rather than refusing. On a declaration that assigns, the delay is that
  // assignment's own.
  const auto* init = net.getInitializer();
  if (net.getDelay() != nullptr && init == nullptr) {
    return diag::Fail(
        frame.InternSpan(written), diag::DiagCode::kUnsupportedTypeKind,
        "a net delay is not yet supported");
  }
  if (HoldsType(net.getType(), IsTaggedUnion)) {
    // LRM 6.7.1, 7.3.2.
    return diag::Fail(
        frame.InternSpan(written), diag::DiagCode::kUnsupportedTypeKind,
        "a net holding a tagged union is not yet supported");
  }
  if (HoldsType(net.getType(), IsDynamicOrEvent)) {
    // LRM 23.2.2.3, 6.6.7.
    return diag::Fail(
        frame.InternSpan(written), diag::DiagCode::kUnsupportedTypeKind,
        "an input port with no port kind holding a dynamic array, a queue, an "
        "associative array or an event is a net, which is not yet supported; "
        "'input var' declares the variable port");
  }

  auto typed_name = TypedNameOf(Owner(), net, written);
  if (!typed_name) return std::unexpected(std::move(typed_name.error()));
  frame.current_structural_scope->structural_data_objects.Define(
      Owner().ReservedDataObject(net),
      hir::StructuralDataObjectDecl{
          .name = std::string{net.name},
          .type = *type_id_or,
          .kind = *declared,
          .lexical_scope = std::nullopt,
          .typed_name = *std::move(typed_name),
          .may_be_taken_over = Owner().MayBeTakenOver(net)});

  // A net-declaration assignment (`wire w = expr;`, LRM 6.5) is a single
  // continuous driver of the net. slang carries it as the net's initializer
  // rather than a separate continuous-assignment item, so synthesize the
  // equivalent continuous assignment here; it lands on the same driver path an
  // explicit `assign` does, with the net as the symbol holding it.
  if (init != nullptr) {
    auto rhs_or = LowerExpr(*init, frame);
    if (!rhs_or) return std::unexpected(std::move(rhs_or.error()));
    // The net is this scope's own, so the driver reaches it over the route
    // that climbs no edges, and writes the whole of it.
    auto net_ref = Owner().MakeRoutedValueRef(
        net, frame_, ScopeRoute::Enclosing({}), written);
    if (!net_ref) return std::unexpected(std::move(net_ref.error()));
    const source::SpanId span = frame.InternSpan(written);
    auto assign = BuildContinuousAssign(
        span, frame.Exprs().Add(hir::MakeRefExpr(*net_ref, *type_id_or, span)),
        {hir::StaticPrefix{
            .cell = hir::ValueTarget{*net_ref}, .part = hir::WholeCell{}}},
        *std::move(rhs_or), *init, net,
        TranslateDriveStrength(net.getDriveStrength()), net.getDelay(), frame);
    if (!assign) return std::unexpected(std::move(assign.error()));
    frame.current_structural_scope->continuous_assigns.Add(*std::move(assign));
  }
  return {};
}

// The subroutine this scope evaluates `expr`, which `holder` holds, in as
// `result_type`, for a caller that asks for `answer` and hands it
// `parameters`.
auto StructuralScopeLowerer::DefineEvaluator(
    const slang::ast::Symbol& holder, std::string name,
    const slang::ast::Expression& expr, EvaluatorAnswer answer,
    hir::TypeId result_type, hir::ParamDirection result_direction,
    std::span<const EvaluatorParameter> parameters, WalkFrame frame)
    -> diag::Result<void> {
  auto evaluator = LowerEvaluatorDecl(
      Owner(), holder, std::move(name), expr, answer, result_type,
      result_direction, parameters, frame);
  if (!evaluator) return std::unexpected(std::move(evaluator.error()));
  frame.current_structural_scope->structural_subroutines.Define(
      Owner().EvaluatorOf(expr), *std::move(evaluator));
  return {};
}

// A name a view gives a computed value (LRM 25.5.4): a module written against
// the view asks this interface for it. Every other name a view offers
// designates storage the referrer reaches, so it has nothing to build here.
auto StructuralScopeLowerer::PopulateModportMember(
    const slang::ast::ModportSymbol& modport, WalkFrame frame)
    -> diag::Result<void> {
  for (const auto& item : MembersOf(modport)) {
    const auto* port = item.as_if<slang::ast::ModportPortSymbol>();
    if (port == nullptr || !ViewDefinesTheName(*port)) continue;
    if (ViewNameDesignatesStorage(*port)) continue;
    auto type = Owner().InternDeclaredType(*port);
    if (!type) return std::unexpected(std::move(type.error()));
    auto defined = DefineEvaluator(
        *port, ModportReadName(modport.name, port->name),
        ViewExpressionOf(*port), EvaluatorAnswer::kValue, *type,
        hir::ParamDirection::kInput, EvaluatorParametersOf(*port), frame);
    if (!defined) return std::unexpected(std::move(defined.error()));
  }
  return {};
}

namespace {

// Every bit 'z, at `type`, the 4-state packed type `declared` interns as:
// what a driver a clocking block creates holds until a drive sets it (LRM
// 14.16).
auto HighImpedanceOf(
    const slang::ast::Type& declared, hir::TypeId type, source::SpanId span)
    -> hir::Expr {
  return MakeIntegralLiteralExpr(
      slang::SVInt::createFillZ(
          static_cast<slang::bitwidth_t>(declared.getBitWidth()),
          declared.isSigned()),
      type, span);
}

// A variable a clocking block holds (LRM 14.10, 14.13, 14.16), declared in the
// scope declaring the block.
void DefineBlockVariable(
    hir::StructuralScope& scope, hir::StructuralDataObjectId id,
    std::string name, hir::TypeId type,
    std::optional<hir::ExprId> initializer) {
  scope.structural_data_objects.Define(
      id, hir::StructuralDataObjectDecl{
              .name = std::move(name),
              .type = type,
              .kind = hir::StructuralVariableDecl{.initializer = initializer},
              .lexical_scope = std::nullopt});
}

// A clockvar, the type its value interns as, and where it is written.
struct TypedClockvar {
  const slang::ast::ClockVarSymbol* symbol = nullptr;
  hir::TypeId type;
  source::Span span;
};

// The delay a skew writes, as the source wrote it (LRM 14.4).
auto SkewDelayOf(
    StructuralScopeLowerer& lowerer, WalkFrame frame,
    const slang::ast::TimingControl& control)
    -> diag::Result<hir::DelayControl> {
  auto amount =
      lowerer.LowerExpr(control.as<slang::ast::DelayControl>().expr, frame);
  if (!amount) return std::unexpected(std::move(amount.error()));
  return hir::DelayControl{.duration = frame.Exprs().Add(*std::move(amount))};
}

// The input half of `clockvar`, which samples into `sample` (LRM 14.13).
auto ClockvarInputOf(
    StructuralScopeLowerer& lowerer, WalkFrame frame,
    const TypedClockvar& clockvar, hir::StructuralDataObjectId sample)
    -> diag::Result<hir::ClockingInput> {
  DefineBlockVariable(
      *frame.current_structural_scope, sample,
      std::string{clockvar.symbol->name}, clockvar.type, {});
  auto skew = std::visit(
      Overloaded{
          // `#1step`, written or taken for want of any skew (LRM 14.3), reads
          // the signal's sampled value (LRM 16.5.1).
          [](const OneStepSkewed&) -> diag::Result<hir::ClockingInputSkew> {
            return hir::OneStepSkew{};
          },
          [&](const DelaySkewed& delayed)
              -> diag::Result<hir::ClockingInputSkew> {
            auto delay = SkewDelayOf(lowerer, frame, *delayed.delay);
            if (!delay) return std::unexpected(std::move(delay.error()));
            return hir::DelaySkew{.delay = *delay};
          },
          [](const EdgeSkewed&) -> diag::Result<hir::ClockingInputSkew> {
            throw InternalError(
                "ClockvarInputOf: an input not carried holds no variable of "
                "the block");
          }},
      InputSkewOf(*clockvar.symbol));
  if (!skew) return std::unexpected(std::move(skew.error()));
  return hir::ClockingInput{.sample = sample, .skew = *std::move(skew)};
}

// The output half of `clockvar`, which every drive of it writes into `driving`
// (LRM 14.16). `signal` is the signal the clockvar names, as lowered.
auto ClockvarOutputOf(
    StructuralScopeLowerer& lowerer, WalkFrame frame,
    const TypedClockvar& clockvar, hir::ExprId signal,
    hir::StructuralDataObjectId driving) -> diag::Result<hir::ClockingOutput> {
  auto skew = std::visit(
      Overloaded{
          [](const Unskewed&) -> diag::Result<hir::ClockingOutputSkew> {
            return hir::NoSkew{};
          },
          [&](const DelaySkewed& delayed)
              -> diag::Result<hir::ClockingOutputSkew> {
            auto delay = SkewDelayOf(lowerer, frame, *delayed.delay);
            if (!delay) return std::unexpected(std::move(delay.error()));
            return hir::DelaySkew{.delay = *delay};
          },
          [&](const EdgeSkewed& edge) -> diag::Result<hir::ClockingOutputSkew> {
            std::optional<hir::DelayControl> after;
            if (edge.delay != nullptr) {
              auto delay = SkewDelayOf(lowerer, frame, *edge.delay);
              if (!delay) return std::unexpected(std::move(delay.error()));
              after = *delay;
            }
            return hir::EdgeSkew{
                .edge = LowerEventEdge(edge.edge), .delay = after};
          },
          [](const OneStepSkewed&) -> diag::Result<hir::ClockingOutputSkew> {
            throw InternalError(
                "ClockvarOutputOf: an output not carried is landed by "
                "nothing");
          }},
      OutputSkewOf(*clockvar.symbol));
  if (!skew) return std::unexpected(std::move(skew.error()));
  hir::StructuralScope& scope = *frame.current_structural_scope;
  const std::string name = DrivingVariableNamingOf(*clockvar.symbol).name;
  auto landed = std::visit(
      Overloaded{
          // LRM 14.16: the net's driver is updated as if by a continuous
          // assignment from the variable inside the block, at (strong1,
          // strong0), and is 'z until a drive sets it.
          [&](const NetSignal&) -> diag::Result<hir::ClockingOutputSignal> {
            auto writes = CellsOfDrivenTarget(
                lowerer, frame, *clockvar.symbol->getInitializer(),
                frame.reader_scope->asSymbol(), signal);
            if (!writes) return std::unexpected(std::move(writes.error()));
            DefineBlockVariable(
                scope, driving, name, clockvar.type,
                frame.Exprs().Add(HighImpedanceOf(
                    clockvar.symbol->getType(), clockvar.type,
                    frame.InternSpan(clockvar.span))));
            const hir::Expr read = lowerer.Owner().MakeRoutedMemberRef(
                frame.Current(),
                hir::ValueRoute{
                    .base = hir::InUnitBase{.hops = {}},
                    .steps = {},
                    .leaf =
                        hir::StructuralDataObjectLeaf{
                            .object = driving,
                            .storage = hir::VariableStorage{},
                            .type = clockvar.type}},
                frame.InternSpan(clockvar.span));
            const auto& read_ref = std::get<hir::RoutedValueRef>(
                std::get<hir::PrimaryExpr>(read.data).data);
            return hir::NetSignal{
                .driving = frame.Exprs().Add(read),
                .reads = {hir::StaticPrefix{
                    .cell = hir::ValueTarget{read_ref},
                    .part = hir::WholeCell{}}},
                .writes = *std::move(writes)};
          },
          // LRM 14.16.2: what the outputs onto a variable put onto it is taken
          // from the variable itself as each pass driving it ends, so this one
          // never shows a value of its own. Every output onto the variable
          // shares it, so the first of them declares it.
          [&](const VariableSignal&)
              -> diag::Result<hir::ClockingOutputSignal> {
            if (!scope.structural_data_objects.IsDefined(driving)) {
              DefineBlockVariable(scope, driving, name, clockvar.type, {});
            }
            return hir::VariableSignal{};
          },
          [](const UncarriedSignal&)
              -> diag::Result<hir::ClockingOutputSignal> {
            throw InternalError(
                "ClockvarOutputOf: an output not carried holds no variable of "
                "the block");
          }},
      OutputSignalOf(*clockvar.symbol));
  if (!landed) return std::unexpected(std::move(landed.error()));
  return hir::ClockingOutput{
      .skew = *std::move(skew),
      .driving = driving,
      .signal = *std::move(landed)};
}

}  // namespace

// A named clocking block's clocking event clocks a sequence or property it
// declares wherever the declaration is instantiated (LRM 14.13, 16.16), so a
// unit instantiating it from elsewhere asks this scope for the value of each
// event's operand and whether each qualifier holds (LRM 9.4.2.3), each the
// subroutine this unit published for it.
auto StructuralScopeLowerer::PopulateClockingEvaluators(
    const slang::ast::ClockingBlockSymbol& block, WalkFrame frame)
    -> diag::Result<void> {
  for (const auto* clocking : Owner().ClockingExpressionsOf(block)) {
    auto type = Owner().InternClockingAnswerType(*clocking);
    if (!type) return std::unexpected(std::move(type.error()));
    if (auto r = DefineEvaluator(
            block, clocking->name, *clocking->expression, clocking->answer,
            *type, hir::ParamDirection::kInput, {}, frame);
        !r) {
      return r;
    }
  }
  return {};
}

// A clocking block holds each clockvar's signal as the scope declaring the
// block writes it (LRM 14.3), each half's skew as written or as LRM 14.3
// defaults it, and the variables the block holds: what each input last
// sampled (LRM 14.13), the event its name stands for (LRM 14.10), and the
// variable inside the block every drive of an output writes, which drives a
// net output's nets and is 'z until a drive sets it (LRM 14.16, 14.16.2). What
// samples the inputs, keeps a skewed input's copy, puts that variable onto the
// signal and lands a drive is no statement the source wrote, so it is built a
// layer down from these.
auto StructuralScopeLowerer::PopulateClockingMember(
    const slang::ast::ClockingBlockSymbol& block, WalkFrame frame)
    -> diag::Result<void> {
  if (auto r = PopulateClockingEvaluators(block, frame); !r) return r;
  if (block.isGlobal) return {};
  const auto span = frontend::PointSpanOf(block.location);
  const DeclaredClocking& declared = Owner().DeclaredClockingOf(block);
  hir::StructuralScope& scope = *frame.current_structural_scope;
  DefineBlockVariable(
      scope, declared.block_event, std::string(ClockingBlockEventName()),
      Owner().Unit().types.Intern(hir::Type{hir::EventType{}}), {});
  auto event = LowerEventControl(*this, frame, block.getEvent(), span);
  if (!event) return std::unexpected(std::move(event.error()));
  std::vector<hir::Clockvar> clockvars;
  clockvars.reserve(declared.clockvars.size());
  for (const auto& clockvar :
       MembersOfType<slang::ast::ClockVarSymbol>(block)) {
    const auto written = frontend::PointSpanOf(clockvar.location);
    const source::SpanId written_at = frame.InternSpan(written);
    const diag::FailureContext at(written_at);
    const DeclaredClockvar& parts = declared.clockvars.at(&clockvar);
    auto type = Owner().InternType(clockvar.getType(), written);
    if (!type) return std::unexpected(std::move(type.error()));
    const slang::ast::Expression* signal = clockvar.getInitializer();
    if (signal == nullptr) {
      throw InternalError(
          "PopulateClockingMember: the front end binds every clockvar to the "
          "signal it names or refuses the block");
    }
    auto lowered = LowerExpr(*signal, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    const hir::ExprId signal_expr = frame.Exprs().Add(*std::move(lowered));
    auto signal_reads = CellsOfWaitedExpression(
        *this, frame, *signal, signal_expr, support::EventEdge::kAnyChange);
    if (!signal_reads) return std::unexpected(std::move(signal_reads.error()));
    const TypedClockvar typed{
        .symbol = &clockvar, .type = *type, .span = written};
    std::optional<hir::ClockingInput> input;
    if (parts.sample.has_value()) {
      auto half = ClockvarInputOf(*this, frame, typed, *parts.sample);
      if (!half) return std::unexpected(std::move(half.error()));
      input = *std::move(half);
    }
    std::optional<hir::ClockingOutput> output;
    if (parts.driving.has_value()) {
      auto half =
          ClockvarOutputOf(*this, frame, typed, signal_expr, *parts.driving);
      if (!half) return std::unexpected(std::move(half.error()));
      output = *std::move(half);
    }
    clockvars.push_back(
        hir::Clockvar{
            .name = std::string{clockvar.name},
            .span = written_at,
            .signal = signal_expr,
            .signal_reads = *std::move(signal_reads),
            .input = std::move(input),
            .output = std::move(output)});
  }
  // The positions the declaration pass gave the clockvars are the order the
  // block declares them in, which is the order they were taken in here.
  const std::size_t count = clockvars.size();
  scope.clocking_blocks.Define(
      declared.id, hir::ClockingBlockDecl{
                       .name = NameInAPath(block),
                       .span = frame.InternSpan(span),
                       .event = *std::move(event),
                       .block_event = declared.block_event,
                       .clockvars = {count, std::move(clockvars)}});
  return {};
}

// A port's default (LRM 23.2.2.4) is evaluated in this scope, not in the
// instantiator's, so an instance leaving the port unconnected asks this unit
// for it. A port with no default has nothing to build here.
auto StructuralScopeLowerer::PopulatePortMember(
    const slang::ast::PortSymbol& port, WalkFrame frame) -> diag::Result<void> {
  const slang::ast::Expression* initializer = port.getInitializer();
  if (initializer == nullptr) return {};
  auto type = Owner().InternDeclaredType(port);
  if (!type) return std::unexpected(std::move(type.error()));
  return DefineEvaluator(
      port, PortDefaultName(port.name), *initializer, EvaluatorAnswer::kValue,
      *type, hir::ParamDirection::kInput, {}, frame);
}

// A subroutine this scope defines for an interface (LRM 25.7) is handed to that
// interface's object: the route to it is the one a call written through the
// same name takes, and what it defines is the subroutine that object's class
// leaves to a connected module.
auto StructuralScopeLowerer::RecordExternDefinition(
    const slang::ast::SubroutineSymbol& definition, WalkFrame frame)
    -> diag::Result<void> {
  const auto span = frontend::PointSpanOf(definition.location);
  const slang::ast::SubroutineSymbol& defined =
      *definition.getPrototype()->getSubroutine();
  const slang::ast::Symbol* prefix = definition.getInterfaceQualifier();
  const std::array<slang::ast::HierarchicalReference::Element, 2> path{
      slang::ast::HierarchicalReference::Element{*prefix},
      slang::ast::HierarchicalReference::Element{defined}};
  // The prefix is an instance or a port of this module, so the name starts at
  // the module.
  const RouteOrigin origin{
      .start = FromReader{},
      .written = StepsOf(path, frame.expansion_stack.size())};
  auto walked = Owner().RouteToScopeOrRefuse(
      frame, *defined.getParentScope(), origin, defined.name, span);
  if (!walked) return std::unexpected(std::move(walked.error()));
  const auto* on = std::get_if<InPublishedScope>(&walked->place);
  if (on == nullptr || !on->within.empty()) {
    throw InternalError(
        "RecordExternDefinition: the interface a definition is written through "
        "is no object of a published class -- please report this as a bug");
  }
  const hir::ScopeClassId scope_class = on->scope_class;
  const hir::ScopeClassSignature& published =
      Owner().Unit().scope_classes.Signature(scope_class);
  const std::optional<hir::PublishedCallableId> callable =
      published.callables.IdOf(std::string{defined.name});
  const std::optional<hir::PublishedExternId> extern_id =
      callable.has_value() ? published.externs.IdOf(*callable) : std::nullopt;
  if (!extern_id.has_value()) {
    throw InternalError(
        "RecordExternDefinition: the interface publishes no subroutine it "
        "leaves to a connected module under the defined name -- please report "
        "this as a bug");
  }
  const auto binding = Owner().LookupSubroutineBinding(definition);
  if (!binding.has_value()) {
    throw InternalError(
        "RecordExternDefinition: the definition was not minted by the "
        "declaration pass -- please report this as a bug");
  }
  const hir::RoutedObjectRef target = Owner().MakeRoutedObjectRef(
      frame.Current(), *std::move(walked),
      Owner().ScopeClassTypeOf(scope_class));
  frame.current_structural_scope->extern_definitions.push_back(
      hir::ExternDefinition{
          .definition = binding->subroutine_id,
          .target = target,
          .scope_class = scope_class,
          .of = *extern_id});
  return {};
}

// Each formal's default is evaluated here, in the scope declaring the
// subroutine, for every call that omits it (LRM 13.5.3).
auto StructuralScopeLowerer::PopulateArgumentDefaults(
    const slang::ast::SubroutineSymbol& sym, WalkFrame frame)
    -> diag::Result<void> {
  for (const slang::ast::FormalArgumentSymbol* formal : sym.getArguments()) {
    const slang::ast::Expression* default_value = formal->getDefaultValue();
    if (default_value == nullptr) continue;
    auto type = Owner().InternDefaultType(
        *formal, frontend::PointSpanOf(formal->location));
    if (!type) return std::unexpected(std::move(type.error()));
    auto defined = DefineEvaluator(
        *formal, ArgumentDefaultName(SubroutineNameOf(sym), formal->name),
        *default_value, EvaluatorAnswer::kValue, *type,
        ParamDirectionOf(*formal), EvaluatorParametersOf(sym, *formal), frame);
    if (!defined) return std::unexpected(std::move(defined.error()));
  }
  return {};
}

auto StructuralScopeLowerer::PopulateSubroutineMember(
    const slang::ast::SubroutineSymbol& sym, WalkFrame frame)
    -> diag::Result<void> {
  auto decl_or = LowerSubroutineDecl(Owner(), sym, frame);
  if (!decl_or) return std::unexpected(std::move(decl_or.error()));

  const auto binding = Owner().LookupSubroutineBinding(sym);
  if (!binding.has_value()) {
    throw InternalError(
        "StructuralScopeLowerer::PopulateSubroutineMember: the subroutine was "
        "not minted by the declaration pass");
  }
  frame.current_structural_scope->structural_subroutines.Define(
      binding->subroutine_id, *std::move(decl_or));

  if (auto defaults = PopulateArgumentDefaults(sym, frame); !defaults) {
    return defaults;
  }

  // An `export "DPI-C"` (LRM 35.5) names a subroutine of its own scope, so the
  // exported subroutine reaches this ordinary body path and the export is
  // additionally recorded here to drive a foreign-linkage entry.
  if (sym.isDPIExport()) {
    auto export_or = LowerForeignExport(
        Owner(), sym, binding->subroutine_id, sym.getDPICIdentifier());
    if (!export_or) return std::unexpected(std::move(export_or.error()));
    frame.current_structural_scope->foreign_exports.push_back(
        *std::move(export_or));
  }
  return {};
}

auto StructuralScopeLowerer::PopulateForeignImportMember(
    const slang::ast::SubroutineSymbol& sym, WalkFrame frame)
    -> diag::Result<void> {
  // The declaration is classified here even when nothing in this unit calls it,
  // so a signature outside the DPI-C type mapping (LRM 35.5.6) is reported
  // against the declaration that wrote it rather than against a call site far
  // away, or nowhere at all.
  auto id_or = Owner().EnsureForeignImport(sym);
  if (!id_or) return std::unexpected(std::move(id_or.error()));
  frame.current_structural_scope->declared_imports.push_back(*id_or);
  return PopulateArgumentDefaults(sym, frame);
}

auto StructuralScopeLowerer::PopulateProceduralBlockMember(
    const slang::ast::ProceduralBlockSymbol& proc, WalkFrame frame)
    -> diag::Result<void> {
  if (const StaticConcurrentAssertion found = StaticConcurrentAssertionOf(proc);
      found.assertion != nullptr) {
    ProcessLowerer assertion_lowerer(Owner(), proc);
    auto decl = assertion_lowerer.RunConcurrentAssertion(
        proc, *found.assertion, found.named_block, frame);
    if (!decl) return std::unexpected(std::move(decl.error()));
    if (decl->has_value()) {
      frame.current_structural_scope->concurrent_assertions.Add(
          **std::move(decl));
    }
    return {};
  }
  ProcessLowerer proc_lowerer(Owner(), proc);
  auto p = proc_lowerer.Run(proc, frame);
  if (!p) return std::unexpected(std::move(p.error()));
  const auto reserved = Owner().LookupProcessBinding(proc);
  if (!reserved.has_value()) {
    throw InternalError(
        "StructuralScopeLowerer::PopulateProceduralBlockMember: the process "
        "was not minted by the declaration pass");
  }
  frame.current_structural_scope->processes.Define(*reserved, *std::move(p));
  return {};
}

auto StructuralScopeLowerer::PopulateContinuousAssignMember(
    const slang::ast::ContinuousAssignSymbol& sym, WalkFrame frame)
    -> diag::Result<void> {
  auto ca = LowerContinuousAssign(sym, frame);
  if (!ca) return std::unexpected(std::move(ca.error()));
  frame.current_structural_scope->continuous_assigns.Add(*std::move(ca));
  return {};
}

auto StructuralScopeLowerer::PopulatePrimitiveMember(
    const slang::ast::PrimitiveInstanceSymbol& primitive, WalkFrame frame)
    -> diag::Result<void> {
  auto lowered = LowerGateInstance(primitive, frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  frame.current_structural_scope->gate_instances.Add(*std::move(lowered));
  return {};
}

// The front end has already handed each element the bits of each terminal its
// position takes (LRM 28.3.6), so the elements are primitive instances as
// independent as any two written apart.
auto StructuralScopeLowerer::PopulatePrimitiveArrayMember(
    const slang::ast::InstanceArraySymbol& array, WalkFrame frame)
    -> diag::Result<void> {
  for (const slang::ast::Symbol* element : array.elements) {
    auto populated =
        element->kind == slang::ast::SymbolKind::InstanceArray
            ? PopulatePrimitiveArrayMember(
                  element->as<slang::ast::InstanceArraySymbol>(), frame)
            : PopulatePrimitiveMember(
                  element->as<slang::ast::PrimitiveInstanceSymbol>(), frame);
    if (!populated) return populated;
  }
  return {};
}

// An alias states that the bits of the signals it lists are the same physical
// nets (LRM 10.11). Each member is one side of the overlay, and the list is one
// statement about all of them.
//
// What the standard demands of the members is decided over the elaborated
// design and reported there: one net type across the list, sides of equal
// width, no variable and no hierarchical reference, and no pair stated twice.
auto StructuralScopeLowerer::PopulateNetAliasMember(
    const slang::ast::NetAliasSymbol& alias, WalkFrame frame)
    -> diag::Result<void> {
  const source::Span span = frontend::PointSpanOf(alias.location);
  // LRM 10.11 overlays the bits of an alias's members as a packed union's,
  // which no unpacked aggregate can be a member of, so where a member is one
  // the standard gives its bits no order against a net of another type. Nets
  // of equivalent types (LRM 6.22.2) overlay part by part, whatever order the
  // type gives them.
  const std::span<const slang::ast::Expression* const> members =
      alias.getNetReferences();
  const auto aggregate = [](const slang::ast::Expression* member) {
    return !member->type->isIntegral();
  };
  if (std::ranges::any_of(members, aggregate) &&
      !std::ranges::all_of(members, [&](const slang::ast::Expression* member) {
        return member->type->isEquivalent(*members.front()->type);
      })) {
    return std::unexpected(
        diag::Make(
            frame.InternSpan(span), diag::DiagCode::kErrorAliasAcrossTypes,
            base::DiagMessage(
                "an alias names a net of an unpacked aggregate type beside a "
                "net of another type, whose bits the standard gives no order "
                "against each other"))
            .WithNote(
                "alias nets of one type, or members of them that are "
                "vectors"));
  }
  std::vector<hir::ExprId> sides;
  for (const slang::ast::Expression* member : members) {
    auto side =
        NetSideOfLvalue(*this, slang_scope_->asSymbol(), *member, span, frame);
    if (!side) return std::unexpected(std::move(side.error()));
    sides.push_back(*std::move(side));
  }
  frame.current_structural_scope->net_joins.push_back(
      hir::NetJoin{.span = frame.InternSpan(span), .sides = std::move(sides)});
  return {};
}

auto StructuralScopeLowerer::DescribedEntryOf(
    const slang::ast::ValueSymbol& value, const DescribedPorts& ports,
    WalkFrame frame) -> diag::Result<std::optional<hir::DescribedDataObject>> {
  if (DeclaredConstant(value) == nullptr && !IsStoredObject(value)) {
    return std::nullopt;
  }
  const auto span = frontend::PointSpanOf(value.location);
  auto typespec = TypespecOf(Owner(), value.getType(), span);
  if (!typespec) return std::unexpected(std::move(typespec.error()));
  if (!typespec->has_value()) return std::nullopt;
  auto type = Owner().InternType(value.getType(), span);
  if (!type) return std::unexpected(std::move(type.error()));
  // A namespace's variables are named by the namespace wherever they are read
  // (LRM 26.2, 6.21); a design element's are storage of this scope's object.
  diag::Result<hir::ValueTarget> cell =
      !hir::RootsAnObject(Owner().Unit().definition)
          ? Owner().ResolveValueTarget(
                frame, value, RouteOrigin{.start = FromReader{}, .written = {}},
                span)
          : Owner()
                .MakeRoutedValueRef(
                    value, frame_, ScopeRoute::Enclosing({}), span)
                .transform([](hir::RoutedValueRef ref) {
                  return hir::ValueTarget{ref};
                });
  if (!cell) return std::unexpected(std::move(cell.error()));
  const auto connecting = ports.find(&value);
  const auto* variable = value.as_if<slang::ast::VariableSymbol>();
  return hir::DescribedDataObject{
      .object =
          hir::DescribedStorage{
              .cell = *std::move(cell),
              .type = *type,
              .ports = connecting != ports.end()
                           ? connecting->second
                           : std::vector<support::DescribedPort>{},
              .constant =
                  variable != nullptr &&
                  variable->flags.has(slang::ast::VariableFlags::Const)},
      .parameter = DeclaredParameterOf(value)};
}

auto StructuralScopeLowerer::DescribedConstantOf(
    const slang::ast::ValueSymbol& value,
    std::optional<hir::ProceduralScopeId> lexical_scope, WalkFrame frame)
    -> diag::Result<std::optional<hir::DescribedDataObject>> {
  const slang::ConstantValue& settled = SettledValueOf(value);
  const auto span = frontend::PointSpanOf(value.location);
  // A parameter given `$` and declared with no type has no type VPI describes,
  // so it is described with the one an operator over it takes it at.
  const slang::ast::Type& declared =
      value.getType().isUnbounded()
          ? value.getParentScope()->getCompilation().getIntType()
          : value.getType();
  auto typespec = TypespecOf(Owner(), declared, span);
  if (!typespec) return std::unexpected(std::move(typespec.error()));
  if (!typespec->has_value()) return std::nullopt;
  // A reader finds the constant whatever type VPI describes it with; only a
  // read of the value of one of a type no constant is formed of yet goes
  // unanswered.
  std::optional<hir::SettledValue> held;
  if (settled.isUnbounded()) {
    held = hir::UnboundedValue{};
  } else if (
      auto formed =
          MakeConstantValue(settled, declared, frame.InternSpan(span))) {
    held = *std::move(formed);
  }
  return hir::DescribedDataObject{
      .object =
          hir::DescribedConstant{
              .typed_name =
                  {.name = NameInAPath(value), .typespec = **typespec},
              .lexical_scope = lexical_scope,
              .value = std::move(held)},
      .parameter = DeclaredParameterOf(value)};
}

auto StructuralScopeLowerer::DescribedTypeParameterOf(
    const slang::ast::TypeParameterSymbol& parameter,
    std::optional<hir::ProceduralScopeId> lexical_scope)
    -> diag::Result<hir::DescribedTypeParameter> {
  const auto span = frontend::PointSpanOf(parameter.location);
  auto typespec = TypespecOf(Owner(), parameter.targetType.getType(), span);
  if (!typespec) return std::unexpected(std::move(typespec.error()));
  // A default an instantiation overrode is not checked against the types the
  // other parameters were given, so one that does not hold there has no type
  // to describe.
  std::optional<hir::TypespecId> default_typespec;
  if (const slang::ast::Type* declared = parameter.getDefaultType();
      declared != nullptr && !declared->isError()) {
    auto described = TypespecOf(Owner(), *declared, span);
    if (!described) return std::unexpected(std::move(described.error()));
    default_typespec = *described;
  }
  return hir::DescribedTypeParameter{
      .name = NameInAPath(parameter),
      .lexical_scope = lexical_scope,
      .typespec = *typespec,
      .default_typespec = default_typespec,
      .local = parameter.isLocalParam()};
}

auto StructuralScopeLowerer::DescribedDefParamOf(
    const slang::ast::DefParamSymbol& def_param) const
    -> hir::DescribedDefParam {
  const std::string target = def_param.getTarget()->getHierarchicalPath();
  const std::string declaring =
      slang_scope_->asSymbol().getHierarchicalPath() + ".";
  const bool from_declaring = target.starts_with(declaring);
  return hir::DescribedDefParam{
      .target = from_declaring ? target.substr(declaring.size()) : target,
      .from_declaring = from_declaring};
}

auto StructuralScopeLowerer::DescribeParamAssigns(
    const slang::ast::Symbol& instance, hir::StructuralScope& scope)
    -> diag::Result<void> {
  const slang::ast::InstanceBodySymbol* body = BodyOfFirstInstance(instance);
  if (body == nullptr) return {};
  const hir::InstanceMemberId id = Owner().InstanceMemberIdOf(instance);
  const auto span = frontend::PointSpanOf(instance.location);
  for (const slang::ast::ParameterSymbolBase* parameter :
       body->getParameters()) {
    bool by_name = false;
    switch (parameter->getAssignmentStyle()) {
      case slang::ast::ParameterAssignmentStyle::None:
        continue;
      case slang::ast::ParameterAssignmentStyle::Ordered:
        break;
      case slang::ast::ParameterAssignmentStyle::Named:
        by_name = true;
        break;
    }
    std::variant<hir::AssignedExpression, hir::AssignedType> assigned;
    if (const auto* overridden =
            parameter->symbol.as_if<slang::ast::TypeParameterSymbol>()) {
      auto described =
          TypespecOf(Owner(), overridden->targetType.getType(), span);
      if (!described) return std::unexpected(std::move(described.error()));
      assigned = hir::AssignedType{.typespec = *described};
    }
    scope.described_param_assigns.push_back(
        hir::DescribedParamAssign{
            .instance = id,
            .parameter = std::string{parameter->symbol.name},
            .by_name = by_name,
            .assigned = assigned});
  }
  return {};
}

auto StructuralScopeLowerer::DescribeMember(
    const slang::ast::Symbol& member,
    std::optional<hir::ProceduralScopeId> lexical_scope,
    const DescribedPorts& ports, hir::StructuralScope& scope, WalkFrame frame)
    -> diag::Result<void> {
  const auto take =
      [&](diag::Result<std::optional<hir::DescribedDataObject>> entry)
      -> diag::Result<void> {
    if (!entry) return std::unexpected(std::move(entry.error()));
    if (entry->has_value()) scope.described.push_back(**std::move(entry));
    return {};
  };
  if (const auto* type = member.as_if<slang::ast::TypeParameterSymbol>()) {
    auto described = DescribedTypeParameterOf(*type, lexical_scope);
    if (!described) return std::unexpected(std::move(described.error()));
    scope.described_type_parameters.push_back(*std::move(described));
    return {};
  }
  if (const auto* def_param = member.as_if<slang::ast::DefParamSymbol>()) {
    scope.described_def_params.push_back(DescribedDefParamOf(*def_param));
    return {};
  }
  // A specify block opens no scope, so its specparams are this scope's (LRM
  // 30.3).
  if (const auto* specify = member.as_if<slang::ast::SpecifyBlockSymbol>()) {
    for (const slang::ast::Symbol& item : Owner().OwnMembersOf(*specify)) {
      if (auto r = DescribeMember(item, lexical_scope, ports, scope, frame);
          !r) {
        return r;
      }
    }
    return {};
  }
  // A parameter or specparam every object of the unit holds alike is read as
  // the constant it settled to, as the body's own code reads it.
  if (const slang::ast::ValueSymbol* parameter = DeclaredConstant(member);
      parameter != nullptr && (!Owner().HeldByEachObject(*parameter) ||
                               Owner().HeldAlike(*parameter))) {
    return take(DescribedConstantOf(*parameter, lexical_scope, frame));
  }
  if (member.kind == slang::ast::SymbolKind::Instance ||
      member.kind == slang::ast::SymbolKind::InstanceArray) {
    return DescribeParamAssigns(member, scope);
  }
  if (const auto* value = member.as_if<slang::ast::ValueSymbol>()) {
    return take(DescribedEntryOf(*value, ports, frame));
  }
  return {};
}

void StructuralScopeLowerer::DescribeScope(
    hir::StructuralScope& scope, const DescribedPorts& ports,
    std::span<const WrittenConstant> written, WalkFrame frame) {
  for (const slang::ast::Symbol& member : Owner().OwnMembersOf(*slang_scope_)) {
    if (auto r = DescribeMember(
            member, std::nullopt, ports, scope,
            Owner().MemberFrame(member, frame));
        !r) {
      Refuse(std::move(r.error()));
    }
  }
  for (const WrittenConstant& constant : written) {
    if (auto r = DescribeMember(
            *constant.symbol,
            Owner().LookupProceduralScope(*constant.lexical_scope), {}, scope,
            frame);
        !r) {
      Refuse(std::move(r.error()));
    }
  }
}

auto StructuralScopeLowerer::DefineWrittenStatics(
    std::span<const WrittenStatic> statics, WalkFrame frame)
    -> std::vector<hir::DescribedDataObject> {
  std::vector<hir::DescribedDataObject> described;
  for (const WrittenStatic& written : statics) {
    if (auto entry = DefineWrittenStatic(written, frame); !entry) {
      Refuse(std::move(entry.error()));
    } else if (entry->has_value()) {
      described.push_back(**std::move(entry));
    }
  }
  return described;
}

auto StructuralScopeLowerer::DefineWrittenStatic(
    const WrittenStatic& written, WalkFrame frame)
    -> diag::Result<std::optional<hir::DescribedDataObject>> {
  const slang::ast::ValueSymbol& value = *written.symbol;
  const auto span = frontend::PointSpanOf(value.location);
  auto type = Owner().InternType(value.getType(), span);
  if (!type) return std::unexpected(std::move(type.error()));
  const slang::ast::Expression* init = value.getInitializer();
  std::optional<hir::ExprId> initializer;
  if (init != nullptr) {
    auto lowered = LowerExpr(*init, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    initializer = frame.Exprs().Add(*std::move(lowered));
  }
  hir::StructuralDataObjectKind kind =
      hir::StructuralVariableDecl{.initializer = initializer};
  if (value.kind == slang::ast::SymbolKind::Parameter) {
    if (!initializer.has_value()) {
      throw InternalError(
          "StructuralScopeLowerer::DefineWrittenStatic: a constant each "
          "object works out states no expression it is written from");
    }
    kind = hir::StructuralLocalparamDecl{.initializer = *initializer};
  }
  const hir::ProceduralScopeId scope =
      Owner().LookupProceduralScope(*written.lexical_scope);
  auto typed_name = TypedNameOf(Owner(), value, span);
  if (!typed_name) return std::unexpected(std::move(typed_name.error()));
  frame.current_structural_scope->structural_data_objects.Define(
      written.id, hir::StructuralDataObjectDecl{
                      .name = std::string{value.name},
                      .type = *type,
                      .kind = std::move(kind),
                      .lexical_scope = scope,
                      .typed_name = *std::move(typed_name),
                      .may_be_taken_over = Owner().MayBeTakenOver(value)});
  return DescribedEntryOf(value, {}, frame);
}

auto StructuralScopeLowerer::PopulateGenerateArrayMember(
    const slang::ast::GenerateBlockArraySymbol& array, WalkFrame frame)
    -> diag::Result<void> {
  auto g = BuildGenerateFromArray(array, frame);
  if (!g) return std::unexpected(std::move(g.error()));
  const hir::GenerateId id = Owner().GenerateIdOf(array);
  frame.current_structural_scope->generates.Define(id, std::move(g->generate));
  construction_.generates[id.value] = std::move(g->blocks);
  return {};
}

auto StructuralScopeLowerer::PopulateGenerateBlockMember(
    const slang::ast::GenerateBlockSymbol& block, WalkFrame frame)
    -> diag::Result<void> {
  // A conditional generate is one construct however many alternatives it holds
  // (LRM 27.5), so it is built once, where the first of them stands; a block
  // no conditional produced is its own construct and the same rule reaches it.
  if (!Owner().Generates().OpensItsConstruct(block)) return {};
  auto g = BuildGenerateFromBlock(block, frame);
  if (!g) return std::unexpected(std::move(g.error()));
  const hir::GenerateId id = Owner().GenerateIdOf(block);
  frame.current_structural_scope->generates.Define(id, std::move(g->generate));
  construction_.generates[id.value] = std::move(g->blocks);
  return {};
}

auto StructuralScopeLowerer::PopulateInstanceMember(
    const slang::ast::InstanceSymbol& inst, WalkFrame frame)
    -> diag::Result<void> {
  const std::array<const slang::ast::InstanceSymbol*, 1> one{&inst};
  auto built = BuildInstanceMember(inst, one, {}, frame);
  if (!built) return std::unexpected(std::move(built.error()));
  const hir::InstanceMemberId id = Owner().InstanceMemberIdOf(inst);
  frame.current_structural_scope->instance_members.Define(
      id, std::move(built->member));
  construction_.instances[id.value] = std::move(built->made);
  return {};
}

auto StructuralScopeLowerer::PopulateInstanceArrayMember(
    const slang::ast::InstanceArraySymbol& array, WalkFrame frame)
    -> diag::Result<void> {
  auto shape = ResolveInstanceArrayShape(array);
  if (!shape) {
    return {};
  }
  auto built = BuildInstanceMember(
      array, shape->elements, DeclaredRanges(shape->ranges), frame);
  if (!built) return std::unexpected(std::move(built.error()));
  const hir::InstanceMemberId id = Owner().InstanceMemberIdOf(array);
  frame.current_structural_scope->instance_members.Define(
      id, std::move(built->member));
  construction_.instances[id.value] = std::move(built->made);
  return {};
}

}  // namespace lyra::lowering::ast_to_hir
