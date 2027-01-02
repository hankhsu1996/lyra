#include "lyra/hir/dump.hpp"

#include <cstddef>
#include <cstdint>
#include <format>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/array_iterator_method.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/clocking_block.hpp"
#include "lyra/hir/clocking_block_id.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/continuous_assign.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/covergroup.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/delay3.hpp"
#include "lyra/hir/derived_part.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/hir/enum_method.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/foreign_export.hpp"
#include "lyra/hir/foreign_import_id.hpp"
#include "lyra/hir/gate_instance.hpp"
#include "lyra/hir/inc_dec_op.hpp"
#include "lyra/hir/instance_position.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/lowering.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_scope_ref.hpp"
#include "lyra/hir/randomization_hook.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/hir/real_bits.hpp"
#include "lyra/hir/resolved_method.hpp"
#include "lyra/hir/run_time_class_reference.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/scope_construction.hpp"
#include "lyra/hir/signature_reads.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/stated_run_time_class.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_hops.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/access_summary.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/dpi_abi.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/imported_library_class.hpp"
#include "lyra/support/port_direction.hpp"
#include "lyra/support/scope_kind.hpp"
#include "lyra/support/strength_level.hpp"
#include "lyra/support/system_subroutine.hpp"
#include "lyra/support/takeover_level.hpp"

namespace lyra::hir {

namespace {

// A range of elements as the source wrote it: two ends, or a start and a width
// counted up or down.
auto RangeBoundsText(const RangeBounds& bounds) -> std::string {
  return std::visit(
      Overloaded{
          [](const RangeConstantBounds& b) {
            return std::format(
                "kind=Constant left=Expr[{}] right=Expr[{}]",
                b.left_bound.value, b.right_bound.value);
          },
          [](const RangeIndexedUpBounds& b) {
            return std::format(
                "kind=IndexedUp base_index=Expr[{}] width=Expr[{}]",
                b.base_index.value, b.width.value);
          },
          [](const RangeIndexedDownBounds& b) {
            return std::format(
                "kind=IndexedDown base_index=Expr[{}] width=Expr[{}]",
                b.base_index.value, b.width.value);
          }},
      bounds);
}

auto StrengthLevelLabel(support::StrengthLevel level) -> std::string_view {
  switch (level) {
    case support::StrengthLevel::kHighImpedance:
      return "highz";
    case support::StrengthLevel::kSmall:
      return "small";
    case support::StrengthLevel::kMedium:
      return "medium";
    case support::StrengthLevel::kWeak:
      return "weak";
    case support::StrengthLevel::kLarge:
      return "large";
    case support::StrengthLevel::kPull:
      return "pull";
    case support::StrengthLevel::kStrong:
      return "strong";
    case support::StrengthLevel::kSupply:
      return "supply";
  }
  throw InternalError("StrengthLevelLabel: unknown strength level");
}

auto ForkJoinModeLabel(JoinMode mode) -> std::string_view {
  switch (mode) {
    case JoinMode::kAll:
      return "join";
    case JoinMode::kAny:
      return "join_any";
    case JoinMode::kNone:
      return "join_none";
  }
  throw InternalError("ForkJoinModeLabel: unknown hir::JoinMode");
}

auto ProceduralScopeKindLabel(ProceduralScopeKind kind) -> std::string_view {
  switch (kind) {
    case ProceduralScopeKind::kProcessRoot:
      return "process-root";
    case ProceduralScopeKind::kTask:
      return "task";
    case ProceduralScopeKind::kFunction:
      return "function";
    case ProceduralScopeKind::kConstraintBlock:
      return "constraint";
    case ProceduralScopeKind::kCovergroup:
      return "covergroup";
    case ProceduralScopeKind::kBegin:
      return "begin";
    case ProceduralScopeKind::kForkJoin:
      return "fork-join";
    case ProceduralScopeKind::kForkJoinAny:
      return "fork-join_any";
    case ProceduralScopeKind::kForkJoinNone:
      return "fork-join_none";
    case ProceduralScopeKind::kFor:
      return "for";
    case ProceduralScopeKind::kForeach:
      return "foreach";
    case ProceduralScopeKind::kImplicit:
      return "implicit";
  }
  throw InternalError(
      "ProceduralScopeKindLabel: unknown hir::ProceduralScopeKind");
}

auto PullLabel(support::UnconnectedDrive pull) -> std::string_view {
  switch (pull) {
    case support::UnconnectedDrive::kNone:
      return "";
    case support::UnconnectedDrive::kPull0:
      return " pull0";
    case support::UnconnectedDrive::kPull1:
      return " pull1";
  }
  throw InternalError("PullLabel: unknown support::UnconnectedDrive");
}

// A type or a declaration goes by where the unit's pool placed it, which the
// dump lists under that number, for someone following a lowering.
auto FormatTypeId(TypeId id) -> std::string {
  return std::format("Type[{}]", id.value);
}

auto FormatClassId(ClassId id) -> std::string {
  return std::format("Class[{}]", id.value);
}

auto FormatCovergroupId(CovergroupId id) -> std::string {
  return std::format("Covergroup[{}]", id.value);
}

auto FormatScopeClassId(ScopeClassId id) -> std::string {
  return std::format("ScopeClass[{}]", id.value);
}

auto FormatNamespaceId(NamespaceId id) -> std::string {
  return std::format("Namespace[{}]", id.value);
}

auto FormatBitAtom(BitAtom a) -> std::string_view {
  switch (a) {
    case BitAtom::kBit:
      return "bit";
    case BitAtom::kLogic:
      return "logic";
  }
  throw InternalError("FormatBitAtom: unknown BitAtom");
}

auto FormatSignedness(Signedness s) -> std::string_view {
  return s == Signedness::kSigned ? "signed" : "unsigned";
}

// An aggregate's members in declaration order, which is the only thing that
// positions them: where a packed one's members land in its vector is projected
// downstream, so there is nothing positional to print here.
template <typename Field>
auto FormatAggregateFields(const std::vector<Field>& fields) -> std::string {
  std::string out;
  for (std::size_t i = 0; i < fields.size(); ++i) {
    if (i > 0) out += ", ";
    out += std::format("{}:{}", fields[i].name, FormatTypeId(fields[i].type));
  }
  return out;
}

auto FormatPackedArray(const PackedArrayType& p) -> std::string {
  return std::format(
      "PackedArray(dim=[{}:{}], elem={}, signed={})", p.dim.left, p.dim.right,
      FormatTypeId(p.element_type), FormatSignedness(p.signedness));
}

// The unit `key` names something of, with which of its specializations it means
// where it says so.
template <typename Key>
auto FormatUnitOf(const Key& key) -> std::string {
  const std::optional<std::string> specialization = TextOf(key.specialization);
  return specialization.has_value()
             ? std::format("{} as {}", key.unit_name, *specialization)
             : key.unit_name;
}

auto FormatTypeDeclaration(const TypeDeclarationRef& declaration)
    -> std::string {
  return std::format(
      "{}::{}", FormatUnitOf(declaration),
      support::DisplayOf(declaration.path));
}

auto FormatType(const Type& t) -> std::string {
  return t.Visit(
      Overloaded{
          [](const ScalarBitType& s) -> std::string {
            return std::format("ScalarBit(atom={})", FormatBitAtom(s.atom));
          },
          [&](const PackedArrayType& p) -> std::string {
            return FormatPackedArray(p);
          },
          [&](const PackedStructType& s) -> std::string {
            return std::format(
                "PackedStruct(signed={}, fields=[{}])",
                FormatSignedness(s.signedness),
                FormatAggregateFields(s.fields));
          },
          [&](const PackedUnionType& u) -> std::string {
            return std::format(
                "PackedUnion(signed={}, tagged={}, fields=[{}])",
                FormatSignedness(u.signedness), u.tagged,
                FormatAggregateFields(u.fields));
          },
          [](const EnumType& e) -> std::string {
            return std::format(
                "Enum({})", FormatTypeDeclaration(e.declaration));
          },
          [](const UnpackedStructType& s) -> std::string {
            return std::format(
                "UnpackedStruct({})", FormatTypeDeclaration(s.declaration));
          },
          [](const UnpackedUnionType& u) -> std::string {
            return std::format(
                "UnpackedUnion({})", FormatTypeDeclaration(u.declaration));
          },
          [&](const UnpackedArrayType& u) -> std::string {
            return std::format(
                "UnpackedArray(elem={}, dim=[{}:{}])",
                FormatTypeId(u.element_type), u.dim.left, u.dim.right);
          },
          [&](const DynamicArrayType& d) -> std::string {
            return std::format(
                "DynamicArray(elem={})", FormatTypeId(d.element_type));
          },
          [&](const QueueType& q) -> std::string {
            if (q.max_bound.has_value()) {
              return std::format(
                  "Queue(elem={}, max={})", FormatTypeId(q.element_type),
                  *q.max_bound);
            }
            return std::format("Queue(elem={})", FormatTypeId(q.element_type));
          },
          [&](const AssociativeArrayType& a) -> std::string {
            return std::format(
                "AssociativeArray(elem={}, key={})",
                FormatTypeId(a.element_type), FormatTypeId(a.key_type));
          },
          [](const WildcardIndexType&) -> std::string {
            return "WildcardIndexType";
          },
          [](const StringType&) -> std::string { return "StringType"; },
          [](const EventType&) -> std::string { return "EventType"; },
          [](const RealType&) -> std::string { return "RealType"; },
          [](const ShortRealType&) -> std::string { return "ShortRealType"; },
          [](const RealTimeType&) -> std::string { return "RealTimeType"; },
          [](const ChandleType&) -> std::string { return "ChandleType"; },
          [&](const ClassHandleType& c) -> std::string {
            return std::format(
                "ClassHandleType(class={})", FormatClassId(c.class_id));
          },
          [](const ImportedClassHandleType& c) -> std::string {
            return std::format(
                "ImportedClassHandleType(class={})",
                support::ImportedLibraryClassName(c.klass));
          },
          [&](const WeakHandleType& w) -> std::string {
            return std::format(
                "WeakHandleType(handle={})", FormatTypeId(w.handle));
          },
          [&](const CovergroupHandleType& c) -> std::string {
            return std::format(
                "CovergroupHandleType(covergroup={})",
                FormatCovergroupId(c.covergroup));
          },
          [&](const UnitObjectType& u) -> std::string {
            return std::format(
                "UnitObjectType(scope_class={})",
                FormatScopeClassId(u.scope_class));
          },
          [](const UnitObjectsType& u) -> std::string {
            std::string ranges;
            for (const UnpackedRange& range : u.ranges) {
              ranges += std::format("[{}:{}]", range.left, range.right);
            }
            return std::format("UnitObjectsType{}", ranges);
          },
          [&](const VirtualInterfaceType& v) -> std::string {
            return std::format(
                "VirtualInterfaceType(scope_class={})",
                FormatScopeClassId(v.scope_class));
          },
          [](const NullType&) -> std::string { return "NullType"; },
          [](const DynamicType&) -> std::string { return "DynamicType"; },
          [](const VoidType&) -> std::string { return "VoidType"; },
      });
}

auto FormatAssignments(std::span<const ParameterValueAssignment> assignments)
    -> std::string {
  std::string out;
  for (std::size_t i = 0; i < assignments.size(); ++i) {
    if (i != 0) out += ", ";
    out += std::format("{} ", FormatTypeId(assignments[i].type));
    out += assignments[i].value.has_value()
               ? std::format("Expr[{}]", assignments[i].value->value)
               : std::string{"default"};
  }
  return std::format("arguments({})", out);
}

// The identifier a declaration answers to, quoted, or nothing at all where the
// source gave it none. Printing the absence as an empty string rather than a
// stand-in is the point: what a reader learns from this dump is which
// declarations the design wrote, and a stand-in spelled out of ordinary
// identifier characters is one a design may also write.
auto FormatName(const std::optional<std::string>& name) -> std::string {
  return name.has_value() ? std::format(" \"{}\"", *name) : std::string{};
}

auto FormatPublishedStorage(const PublishedStorage& storage) -> std::string {
  return std::visit(
      Overloaded{
          [](const VariableStorage&) { return std::string{}; },
          [](const ConstantStorage&) { return std::string{" constant"}; },
          [](const DrivenVariableStorage&) { return std::string{" driven"}; },
          [](const NetStorage&) { return std::string{" net"}; },
          [](const ReferenceStorage&) { return std::string{" ref"}; },
          [](const OwnedInstanceStorage&) { return std::string{" instance"}; },
          [](const InterfacePortStorage&) {
            return std::string{" interface-port"};
          }},
      storage);
}

auto FormatExternForm(ExternForm form) -> std::string_view {
  switch (form) {
    case ExternForm::kExtern:
      return "";
    case ExternForm::kExternForkJoin:
      return " forkjoin";
  }
  throw InternalError("hir dump: unknown ExternForm");
}

auto FormatStructuralDataObject(const StructuralDataObjectDecl& decl)
    -> std::string {
  return std::visit(
      Overloaded{
          [](const StructuralVariableDecl& var) {
            return var.initializer.has_value()
                       ? std::format(" init=Expr[{}]", var.initializer->value)
                       : std::string{};
          },
          [](const StructuralDrivenVariableDecl&) {
            return std::string{" driven"};
          },
          [](const StructuralNetDecl& net) {
            return std::format(
                " net={}{}{}", support::NetTypeKeyword(net.net_type),
                net.charge_strength.has_value()
                    ? std::format(
                          " charge={}",
                          StrengthLevelLabel(*net.charge_strength))
                    : std::string{},
                net.resolved ? "" : " one-driver");
          },
          [](const StructuralReferenceDecl&) { return std::string{" ref"}; },
          [](const StructuralGenvarDecl&) { return std::string{" genvar"}; },
          [](const StructuralConstructionValueDecl&) {
            return std::string{" given at construction"};
          },
          [](const StructuralParameterDecl& parameter) {
            return parameter.default_value.has_value()
                       ? std::format(
                             " given at construction default=Expr[{}]",
                             parameter.default_value->value)
                       : std::string{" given at construction"};
          },
          [](const StructuralLocalparamDecl& parameter) {
            return std::format(
                " settled=Expr[{}]", parameter.initializer.value);
          }},
      decl.kind);
}

auto FormatCoverpoint(const CoverpointRef& point) -> std::string {
  return std::format(
      "{}.Coverpoint[{}]", FormatCovergroupId(point.covergroup),
      point.coverpoint.value);
}

auto FormatCross(const CrossRef& cross) -> std::string {
  return std::format(
      "{}.Cross[{}]", FormatCovergroupId(cross.covergroup), cross.cross.value);
}

auto FormatCoverageItem(const CoverageItemRef& item) -> std::string {
  return std::visit(
      Overloaded{
          [&](const CoverpointRef& point) { return FormatCoverpoint(point); },
          [&](const CrossRef& cross) { return FormatCross(cross); }},
      item);
}

auto CovergroupMethodLabel(CovergroupMethod method) -> std::string_view {
  switch (method) {
    case CovergroupMethod::kSample:
      return "sample";
    case CovergroupMethod::kGetCoverage:
      return "get_coverage";
    case CovergroupMethod::kGetInstCoverage:
      return "get_inst_coverage";
    case CovergroupMethod::kSetInstName:
      return "set_inst_name";
    case CovergroupMethod::kStart:
      return "start";
    case CovergroupMethod::kStop:
      return "stop";
  }
  throw InternalError("CovergroupMethodLabel: unknown covergroup method");
}

auto FormatClassPropertyTarget(const ClassPropertyTarget& target)
    -> std::string {
  return std::format("{}.{}", FormatClassId(target.owner), target.field.value);
}

auto FormatInstanceReach(const InstanceReach& reach) -> std::string {
  return std::visit(
      Overloaded{
          [](StructuralHops hops) {
            return std::format("hops:{}", hops.value);
          },
          [](const RoutedObjectRef& routed) {
            return std::format("RoutedObjectRef[{}]", routed.id.value);
          }},
      reach);
}

auto FormatRunTimeClass(const RunTimeClassReach& reach) -> std::string {
  return std::visit(
      Overloaded{
          [](const ScopeRunTimeClass& r) {
            return std::format("RunTimeClass[{}] of scope", r.slot.value);
          },
          [](const ClassRunTimeClass& r) {
            return std::format(
                "RunTimeClassReference[{}] of class", r.reference.value);
          },
          [](const ProgramRunTimeClass& r) {
            return std::format(
                "RunTimeClass of {} in \"{}\"",
                support::DisplayOf(r.class_path), r.specialization);
          }},
      reach);
}

auto FormatRunTimeClass(const RunTimeClassPattern& pattern) -> std::string {
  return std::format(
      "RunTimeClassPattern of {} in \"{}\"",
      support::DisplayOf(pattern.class_path), pattern.specialization);
}

auto FormatRunTimeClass(const RunTimeClassReference& reference) -> std::string {
  return std::visit(
      Overloaded{
          [](const RunTimeClassOnInstances& of) {
            std::string positions;
            for (const InstancePosition position : of.positions) {
              positions += std::format(
                  "{}{}", positions.empty() ? "" : ", ", position.value);
            }
            const std::string made_from =
                of.pattern.has_value()
                    ? FormatRunTimeClass(*of.pattern)
                    : std::format(
                          R"(RunTimeClass of {} in "{}")",
                          support::DisplayOf(of.cls.class_path),
                          FormatUnitOf(of.cls));
            return std::format("{} on instances ({})", made_from, positions);
          },
          [](const ProgramRunTimeClass& of) {
            return FormatRunTimeClass(RunTimeClassReach{of});
          }},
      reference);
}

// The run-time class a specialization settles a name to be of, where it is of
// one.
auto FormatNamedRunTimeClass(const std::optional<RunTimeClassReference>& named)
    -> std::string {
  if (!named.has_value()) return {};
  return std::format(", {}", FormatRunTimeClass(*named));
}

auto FormatLead(ResolvedMethodLead lead) -> std::string_view {
  switch (lead) {
    case ResolvedMethodLead::kObject:
      return " on the object being built";
    case ResolvedMethodLead::kRunTimeClass:
      return " for its run-time class";
    case ResolvedMethodLead::kNone:
      return "";
  }
  throw InternalError("FormatLead: unknown ResolvedMethodLead");
}

// The class an expression names, where its type does not settle it, after a
// space.
auto FormatClassReach(const std::optional<ClassReach>& reach) -> std::string {
  if (!reach.has_value()) return {};
  return std::visit(
      Overloaded{
          [](const ResolvedDefinition& r) {
            return std::format(
                " class=ResolvedDefinition[{}]", r.position.value);
          },
          [](const RunTimeClassReach& r) {
            return std::format(" class={}", FormatRunTimeClass(r));
          }},
      *reach);
}

auto FormatStaticPropertyTarget(const StaticPropertyTarget& target)
    -> std::string {
  return std::visit(
      Overloaded{
          [&](const RunTimeClassStaticTarget& t) -> std::string {
            return std::format(
                "{}.{} of {}", FormatClassId(t.property.owner),
                t.property.prop.value, FormatRunTimeClass(t.run_time_class));
          },
          [&](const ClassStaticPropertyTarget& t) -> std::string {
            return std::format("{}.{}", FormatClassId(t.owner), t.prop.value);
          },
          [&](const ResolvedStaticTarget& t) -> std::string {
            return std::format("ResolvedStatic[{}]", t.position.value);
          }},
      target);
}

auto FormatNamespaceValue(const NamespaceValueRef& r) -> std::string {
  return std::format(
      "{}.Variable[{}]", FormatNamespaceId(r.owner), r.variable.value);
}

auto FormatClassMethod(const ClassMethodTarget& t) -> std::string {
  return std::format("{}.{}", FormatClassId(t.owner), t.method.value);
}

auto SubroutineKindName(SubroutineKind kind) -> std::string_view {
  switch (kind) {
    case SubroutineKind::kTask:
      return "task";
    case SubroutineKind::kFunction:
      return "function";
    case SubroutineKind::kConstraintBlock:
      return "constraint";
    case SubroutineKind::kStaticConstraintBlock:
      return "static constraint";
  }
  throw InternalError("SubroutineKindName: unknown subroutine kind");
}

// A method's part in dispatch, as its class declares it, written after its
// name.
auto FormatMethodDispatch(const MethodDispatch& dispatch) -> std::string {
  const auto pure = [](bool is_pure) {
    return is_pure ? std::string{" pure"} : std::string{};
  };
  return std::visit(
      Overloaded{
          [](const TypeAssociated&) { return std::string{" static"}; },
          [](const NotVirtual&) { return std::string{}; },
          [&](const IntroducesVirtual& introduces) {
            return " virtual" + pure(introduces.is_pure);
          },
          [&](const OverridesVirtual& overrides) {
            return std::format(
                " virtual{} overrides={}", pure(overrides.is_pure),
                FormatClassMethod(overrides.overridden));
          }},
      dispatch);
}

auto FormatRandomizationHook(RandomizationHook hook) -> std::string_view {
  switch (hook) {
    case RandomizationHook::kPreRandomize:
      return "pre_randomize";
    case RandomizationHook::kPostRandomize:
      return "post_randomize";
  }
  throw InternalError("FormatRandomizationHook: unknown hook");
}

auto FormatInvocationMode(InvocationMode mode) -> std::string_view {
  switch (mode) {
    case InvocationMode::kVirtual:
      return "virtual";
    case InvocationMode::kSuper:
      return "super";
  }
  throw InternalError("FormatInvocationMode: unknown InvocationMode");
}

auto FormatInstanceMethodCallee(const InstanceMethodCallee& callee)
    -> std::string {
  return std::visit(
      Overloaded{
          [&](const ClassMethodTarget& declared) {
            return FormatClassMethod(declared);
          },
          [&](const BuiltinHookCallee& hook) {
            return std::format(
                "BuiltinHook \"{}\" class={}",
                FormatRandomizationHook(hook.hook), FormatClassId(hook.cls));
          }},
      callee);
}

auto FormatUnitObjectReceiver(const UnitObjectReceiver& receiver)
    -> std::string {
  return std::visit(
      Overloaded{
          [](const RoutedObjectRef& r) -> std::string {
            return std::format("RoutedObjectRef[{}]", r.id.value);
          },
          [](const InterfaceInstanceAccessExpr& r) -> std::string {
            return std::format(
                "held=Expr[{}] steps={}", r.handle.value, r.steps.size());
          }},
      receiver);
}

auto FormatReadOfAnotherUnit(const ReadOfAnotherUnit& read) -> std::string {
  return std::visit(
      Overloaded{
          [](const UnitSignatureRead& signature) {
            return std::format(R"(signature "{}")", signature.unit_name);
          },
          [](const ValuesRead& values) {
            return std::format(R"(values "{}")", values.lowering);
          },
          [](const UnitListRead&) { return std::string{"unit list"}; }},
      read);
}

class HirDumper {
 public:
  auto Dump(const Lowering& lowered) -> std::string {
    Line(
        std::format(
            R"(Lowering "{}" of body "{}")", lowered.name,
            lowered.body.body_name));
    Indent();
    DumpUnit(lowered.body);
    Line("Construction:");
    Indent();
    DumpConstruction(lowered.construction);
    Dedent();
    for (const auto& [name, stated] : lowered.run_time_classes) {
      Line(
          std::format(
              "{}:", std::visit(
                         Overloaded{
                             [](const ProgramRunTimeClass& of) {
                               return FormatRunTimeClass(RunTimeClassReach{of});
                             },
                             [](const RunTimeClassPattern& of) {
                               return FormatRunTimeClass(of);
                             }},
                         name)));
      Indent();
      Line(std::format("Name: {}", stated.name));
      if (stated.base.has_value()) {
        Line(std::format("Base: {}", FormatRunTimeClass(*stated.base)));
      }
      for (const RunTimeClassReference& iface : stated.local_interfaces) {
        Line(std::format("Interface: {}", FormatRunTimeClass(iface)));
      }
      for (const RunTimeClassReference& nested : stated.declared) {
        Line(std::format("Declares: {}", FormatRunTimeClass(nested)));
      }
      for (std::size_t i = 0; i < stated.references.size(); ++i) {
        Line(
            std::format(
                "RunTimeClassReference[{}]: {}", i,
                FormatRunTimeClass(stated.references[i])));
      }
      for (std::size_t i = 0; i < stated.definitions.size(); ++i) {
        const StatedClass& named = stated.definitions[i];
        Line(
            std::format(
                R"(ResolvedDefinition[{}]: {} in "{}"{})", i,
                support::DisplayOf(named.cls.class_path),
                FormatUnitOf(named.cls),
                FormatNamedRunTimeClass(named.run_time_class)));
      }
      for (std::size_t i = 0; i < stated.methods.size(); ++i) {
        const StatedMethod& method = stated.methods[i];
        Line(
            std::format(
                R"(ResolvedMethod[{}]: {} of {} in "{}"{})", i,
                method.name.value_or("new"),
                support::DisplayOf(method.cls.class_path),
                FormatUnitOf(method.cls),
                FormatNamedRunTimeClass(method.run_time_class)));
      }
      for (std::size_t i = 0; i < stated.statics.size(); ++i) {
        Line(
            std::format(
                "ResolvedStatic[{}]: {}", i,
                std::visit(
                    Overloaded{
                        [](const StatedStaticOfClass& property) {
                          return std::format(
                              R"({} of {} in "{}")",
                              support::DisplayOf(property.name),
                              support::DisplayOf(property.cls.class_path),
                              FormatUnitOf(property.cls));
                        },
                        [](const StatedStaticOfRunTimeClass& property) {
                          return std::format(
                              "StaticProperty[{}] of {}",
                              property.property.value,
                              FormatRunTimeClass(property.run_time_class));
                        }},
                    stated.statics[i])));
      }
      for (std::size_t i = 0; i < stated.values.size(); ++i) {
        Line(
            std::format(
                "ResolvedValue[{}]: {}", i,
                FormatConstantValue(
                    std::visit(
                        Overloaded{
                            [](const StatedIntegral& integral) {
                              return ConstantValue{.data = integral.value};
                            },
                            [](const StatedReal& real) {
                              return ConstantValue{.data = real.value};
                            },
                            [](const std::string& text) {
                              return ConstantValue{.data = text};
                            }},
                        stated.values[i]))));
      }
      Dedent();
    }
    Line("Reads:");
    Indent();
    for (const ReadOfAnotherUnit& read : lowered.reads) {
      Line(FormatReadOfAnotherUnit(read));
    }
    Dedent();
    Dedent();
    return std::move(out_);
  }

 private:
  void Line(std::string_view text) {
    out_.append(static_cast<std::size_t>(indent_) * 2, ' ');
    out_.append(text);
    out_.push_back('\n');
  }
  void Indent() {
    ++indent_;
  }
  void Dedent() {
    if (indent_ <= 0) {
      throw InternalError("HirDumper: indent underflow");
    }
    --indent_;
  }

  static auto FormatQualifiedCheck(std::optional<QualifiedCheck> check)
      -> std::string {
    if (!check.has_value()) return "";
    const auto keyword = [&] -> std::string_view {
      switch (check->keyword) {
        case UniquePriorityCheck::kUnique:
          return "unique";
        case UniquePriorityCheck::kUnique0:
          return "unique0";
        case UniquePriorityCheck::kPriority:
          return "priority";
      }
      throw InternalError("HirDumper::FormatQualifiedCheck: unknown check");
    };
    return std::format("[{} control={}]", keyword(), check->control.value);
  }

  static auto FormatCaseKeyword(CaseKeyword keyword) -> std::string_view {
    switch (keyword) {
      case CaseKeyword::kCase:
        return "case";
      case CaseKeyword::kCasez:
        return "casez";
      case CaseKeyword::kCasex:
        return "casex";
    }
    throw InternalError("HirDumper::FormatCaseKeyword: unknown case keyword");
  }

  static auto FormatTypeDefinition(const TypeDefinition& definition)
      -> std::string {
    return std::visit(
        Overloaded{
            [&](const EnumDefinition& e) -> std::string {
              std::string members;
              for (std::size_t i = 0; i < e.members.size(); ++i) {
                if (i > 0) members += ", ";
                members += std::format(
                    "{}={}", e.members[i].name,
                    FormatIntegralConstant(e.members[i].value));
              }
              return std::format(
                  "Enum(base={}, members=[{}])", FormatTypeId(e.base_type),
                  members);
            },
            [&](const UnpackedStructDefinition& s) -> std::string {
              return std::format(
                  "UnpackedStruct(fields=[{}])",
                  FormatAggregateFields(s.fields));
            },
            [&](const UnpackedUnionDefinition& u) -> std::string {
              return std::format(
                  "UnpackedUnion(tagged={}, fields=[{}])", u.tagged,
                  FormatAggregateFields(u.fields));
            }},
        definition);
  }

  static auto FormatUnaryOp(UnaryOp op) -> std::string_view {
    switch (op) {
      case UnaryOp::kPlus:
        return "Plus";
      case UnaryOp::kMinus:
        return "Minus";
      case UnaryOp::kBitwiseNot:
        return "BitwiseNot";
      case UnaryOp::kLogicalNot:
        return "LogicalNot";
      case UnaryOp::kReductionAnd:
        return "ReductionAnd";
      case UnaryOp::kReductionOr:
        return "ReductionOr";
      case UnaryOp::kReductionXor:
        return "ReductionXor";
      case UnaryOp::kReductionNand:
        return "ReductionNand";
      case UnaryOp::kReductionNor:
        return "ReductionNor";
      case UnaryOp::kReductionXnor:
        return "ReductionXnor";
    }
    throw InternalError("HirDumper: unknown UnaryOp");
  }

  static auto FormatBinaryOp(BinaryOp op) -> std::string_view {
    switch (op) {
      case BinaryOp::kAdd:
        return "Add";
      case BinaryOp::kSub:
        return "Sub";
      case BinaryOp::kMul:
        return "Mul";
      case BinaryOp::kDiv:
        return "Div";
      case BinaryOp::kMod:
        return "Mod";
      case BinaryOp::kPower:
        return "Power";
      case BinaryOp::kBitwiseAnd:
        return "BitwiseAnd";
      case BinaryOp::kBitwiseOr:
        return "BitwiseOr";
      case BinaryOp::kBitwiseXor:
        return "BitwiseXor";
      case BinaryOp::kBitwiseXnor:
        return "BitwiseXnor";
      case BinaryOp::kEquality:
        return "Equality";
      case BinaryOp::kInequality:
        return "Inequality";
      case BinaryOp::kCaseEquality:
        return "CaseEquality";
      case BinaryOp::kCaseInequality:
        return "CaseInequality";
      case BinaryOp::kWildcardEquality:
        return "WildcardEquality";
      case BinaryOp::kWildcardInequality:
        return "WildcardInequality";
      case BinaryOp::kGreaterEqual:
        return "GreaterEqual";
      case BinaryOp::kGreaterThan:
        return "GreaterThan";
      case BinaryOp::kLessEqual:
        return "LessEqual";
      case BinaryOp::kLessThan:
        return "LessThan";
      case BinaryOp::kLogicalAnd:
        return "LogicalAnd";
      case BinaryOp::kLogicalOr:
        return "LogicalOr";
      case BinaryOp::kLogicalImplication:
        return "LogicalImplication";
      case BinaryOp::kLogicalEquivalence:
        return "LogicalEquivalence";
      case BinaryOp::kLogicalShiftLeft:
        return "LogicalShiftLeft";
      case BinaryOp::kLogicalShiftRight:
        return "LogicalShiftRight";
      case BinaryOp::kArithmeticShiftLeft:
        return "ArithmeticShiftLeft";
      case BinaryOp::kArithmeticShiftRight:
        return "ArithmeticShiftRight";
    }
    throw InternalError("HirDumper: unknown BinaryOp");
  }

  static auto FormatIntegralConstant(const IntegralConstant& c) -> std::string {
    std::string out = std::format(
        "{}'{}", c.width, c.signedness == Signedness::kSigned ? 's' : 'u');
    if (c.state_kind == IntegralStateKind::kFourState) {
      out += "(four-state)";
    }
    out += "{value=";
    for (std::size_t i = 0; i < c.value_words.size(); ++i) {
      if (i != 0) out += ',';
      out += std::format("0x{:x}", c.value_words[i]);
    }
    if (c.state_kind == IntegralStateKind::kFourState) {
      out += ", state=";
      for (std::size_t i = 0; i < c.state_words.size(); ++i) {
        if (i != 0) out += ',';
        out += std::format("0x{:x}", c.state_words[i]);
      }
    }
    out += "}";
    return out;
  }

  static auto FormatConstantValue(const ConstantValue& v) -> std::string {
    return std::visit(
        Overloaded{
            [](const IntegralConstant& c) { return FormatIntegralConstant(c); },
            [](RealBits real) { return std::format("{}", real.Value()); },
            [](const std::string& text) { return std::format("\"{}\"", text); },
            [](const std::vector<ConstantValue>& parts) {
              std::string out = "'{";
              for (std::size_t i = 0; i < parts.size(); ++i) {
                if (i != 0) out += ", ";
                out += FormatConstantValue(parts[i]);
              }
              out += "}";
              return out;
            }},
        v.data);
  }

  static auto FormatPrimary(const Primary& p) -> std::string {
    return std::visit(
        Overloaded{
            [](const IntegerLiteral& lit) -> std::string {
              return std::format(
                  "IntegerLiteral({})", FormatIntegralConstant(lit.value));
            },
            [](const StringLiteral& lit) -> std::string {
              return std::format("StringLiteral(\"{}\")", lit.value);
            },
            [](const RealLiteral& lit) -> std::string {
              return std::format("RealLiteral({})", lit.value.Value());
            },
            [](const NullLiteral&) -> std::string { return "NullLiteral"; },
            [](const ThisHandle&) -> std::string { return "ThisHandle"; },
            [](const RandomizedObject&) -> std::string {
              return "RandomizedObject";
            },
            [](const QueueLastIndex&) -> std::string {
              return "QueueLastIndex";
            },
            [](const ProceduralVarRef& r) -> std::string {
              return std::format("ProceduralVar[{}]", r.var.value);
            },
            [&](const ClassPropertyRef& r) -> std::string {
              return std::format(
                  "ClassProperty[{}]", FormatClassPropertyTarget(r.target));
            },
            [&](const StaticPropertyRef& r) -> std::string {
              return std::format(
                  "StaticProperty[{}]", FormatStaticPropertyTarget(r.target));
            },
            [](const RoutedValueRef& r) -> std::string {
              return std::format("RoutedValueRef[{}]", r.id.value);
            },
            [](const RoutedViewPlaceRef& r) -> std::string {
              return std::format("RoutedViewPlaceRef[{}]", r.id.value);
            },
            [](const RoutedObjectRef& r) -> std::string {
              return std::format("RoutedObjectRef[{}]", r.id.value);
            },
            [&](const ScopeArgumentRef& r) -> std::string {
              return std::visit(
                  Overloaded{
                      [](const RoutedObjectRef& o) -> std::string {
                        return std::format("Scope[object {}]", o.id.value);
                      },
                      [](const RoutedObjectsRef& o) -> std::string {
                        std::string out = "Scope[objects";
                        for (const RoutedObjectRef& each : o.objects) {
                          out += std::format(" {}", each.id.value);
                        }
                        return out + "]";
                      },
                      [&](const LoopBlocksRef& l) -> std::string {
                        return std::format(
                            "Scope[loop {} of class {} on object {}]",
                            l.loop.value, FormatScopeClassId(l.scope_class),
                            l.holder.id.value);
                      },
                      [](const DisableTarget& t) -> std::string {
                        return std::visit(
                            Overloaded{
                                [](const DirectDisableTarget& d)
                                    -> std::string {
                                  return std::format(
                                      "Scope[block {}]", d.scope.value);
                                },
                                [](const RoutedDisableTarget& d)
                                    -> std::string {
                                  return std::format(
                                      "Scope[block route {}]",
                                      d.target.id.value);
                                }},
                            t);
                      }},
                  r.scope);
            },
            [](const IterationBindingRef& r) -> std::string {
              const char* role = r.role == IterationBindingRole::kElement
                                     ? "Element"
                                     : "Index";
              return std::format("Iteration[{}].{}", r.clause.value, role);
            },
            [](const PatternVarRef& r) -> std::string {
              return std::format("PatternVar[{}]", r.pattern.value);
            },
            [&](const NamespaceValueRef& r) -> std::string {
              return std::format("NamespaceValue({})", FormatNamespaceValue(r));
            },
            [](const OpaqueValueRef& r) -> std::string {
              return std::format("OpaqueValue(source={})", r.source.value);
            },
        },
        p);
  }

  static auto FormatSealedCell(const ValueTarget& cell) -> std::string {
    return std::visit(
        Overloaded{
            [](const RoutedValueRef& r) -> std::string {
              return std::format("routed_ref={}", r.id.value);
            },
            [&](const NamespaceValueRef& r) -> std::string {
              return std::format("var={}", FormatNamespaceValue(r));
            },
            [&](const StaticPropertyRef& r) -> std::string {
              return std::format(
                  "var=StaticProperty[{}]",
                  FormatStaticPropertyTarget(r.target));
            },
        },
        cell);
  }

  [[nodiscard]] static auto FormatPrefixCell(const PrefixCell& storage)
      -> std::string {
    return std::visit(
        Overloaded{
            [&](const ValueTarget& cell) -> std::string {
              return FormatSealedCell(cell);
            },
            [](const ProceduralVarRef& r) -> std::string {
              return std::format("var=ProceduralVar[{}]", r.var.value);
            }},
        storage);
  }

  static auto FormatSettledPosition(const SettledPosition& position)
      -> std::string {
    return std::visit(
        Overloaded{
            [](std::int64_t number) { return std::format("{}", number); },
            [](DerivedPositionId derived) {
              return std::format("DerivedPosition[{}]", derived.value);
            }},
        position);
  }

  static auto FormatSelectIndex(const SelectIndex& index) -> std::string {
    return std::visit(
        Overloaded{
            [](const std::optional<std::int64_t>& number) -> std::string {
              return number.has_value() ? std::format("{}", *number) : "none";
            },
            [](const PerObjectIndexId& id) -> std::string {
              return std::format("PerObjectIndex[{}]", id.value);
            }},
        index);
  }

  static auto FormatDerivedPart(const DerivedPart& part) -> std::string {
    std::string selects;
    for (const PartSelect& select : part.selects) {
      selects += std::format(
          "{}{}:Type[{}]", selects.empty() ? "" : ", ",
          std::visit(
              Overloaded{
                  [](const ElementPartSelect& element) -> std::string {
                    return std::format(
                        "element {}", FormatSelectIndex(element.index));
                  },
                  [](const RangePartSelect& range) -> std::string {
                    return std::format(
                        "range {}{:+}", FormatSelectIndex(range.index),
                        range.shift);
                  },
                  [](const MemberPartSelect& member) -> std::string {
                    return std::format("member {}", member.index.value);
                  },
                  [](const JoinedPartSelect& joined) -> std::string {
                    return std::format(
                        "joined Type[{}] {}{:+}-{}", joined.join_type.value,
                        FormatSelectIndex(joined.index), joined.shift,
                        joined.bits_below);
                  },
                  [](const UnnumberedPartSelect&) -> std::string {
                    return "unnumbered";
                  }},
              select.select),
          select.part_type.value);
    }
    return std::format("Type[{}] [{}]", part.root.value, selects);
  }

  static auto FormatPartNumber(const PartNumber& number) -> std::string {
    return std::visit(
        Overloaded{
            [](const StepNumber& step) -> std::string {
              return std::format("step[{}]", step.step);
            },
            [](const FirstNumber&) -> std::string { return "first"; },
            [](const CountNumber&) -> std::string { return "count"; },
            [](const EdgeCountNumber&) -> std::string { return "edge_count"; }},
        number);
  }

  static auto FormatPartPositions(const PartPositions& positions)
      -> std::string {
    std::string steps;
    for (const SettledPosition& step : positions.steps) {
      steps += std::format(
          "{}{}", steps.empty() ? "" : ",", FormatSettledPosition(step));
    }
    return std::format(
        "steps=[{}] first={} count={}{}{}", steps,
        FormatSettledPosition(positions.first),
        FormatSettledPosition(positions.count),
        positions.inexact ? " inexact" : "",
        positions.change_told ? " change_told" : "");
  }

  static auto FormatPrefixPart(const PrefixPart& part) -> std::string {
    return std::visit(
        Overloaded{
            [](const WholeCell&) -> std::string { return "whole"; },
            [](const PrefixSelect& s) -> std::string {
              return std::format(
                  "Expr[{}].{} {}", s.prefix.value, s.place.value,
                  FormatPartPositions(s.positions));
            }},
        part);
  }

  [[nodiscard]] static auto FormatStaticPrefix(
      const StaticPrefix& static_prefix) -> std::string {
    return std::format(
        "{} part={}", FormatPrefixCell(static_prefix.cell),
        FormatPrefixPart(static_prefix.part));
  }

  [[nodiscard]] static auto FormatSensitivityList(
      std::span<const StaticPrefix> static_prefixes) -> std::string {
    std::string out = "[";
    for (std::size_t i = 0; i < static_prefixes.size(); ++i) {
      if (i != 0) out += ", ";
      out += std::format("{{{}}}", FormatStaticPrefix(static_prefixes[i]));
    }
    out += "]";
    return out;
  }

  [[nodiscard]] static auto FormatCells(std::span<const StaticPrefix> cells)
      -> std::string {
    return std::format("cells={}", FormatSensitivityList(cells));
  }

  static auto FormatWriteLands(support::WriteLands lands) -> std::string_view {
    switch (lands) {
      case support::WriteLands::kAsTheBodyRuns:
        return "as-run";
      case support::WriteLands::kInTheNbaRegion:
        return "nba";
    }
    throw InternalError("HirDumper::FormatWriteLands: unknown WriteLands");
  }

  static auto FormatWriteReach(support::WriteReach reach) -> std::string_view {
    switch (reach) {
      case support::WriteReach::kWhole:
        return "whole";
      case support::WriteReach::kSomewhereInside:
        return "inside";
    }
    throw InternalError("HirDumper::FormatWriteReach: unknown WriteReach");
  }

  [[nodiscard]] static auto FormatWritten(std::span<const WrittenPart> written)
      -> std::string {
    std::string out = "[";
    for (std::size_t i = 0; i < written.size(); ++i) {
      if (i != 0) out += ", ";
      out += std::format(
          "{{{} lands={} reach={}}}", FormatStaticPrefix(written[i].prefix),
          FormatWriteLands(written[i].lands),
          FormatWriteReach(written[i].reach));
    }
    out += "]";
    return out;
  }

  [[nodiscard]] static auto FormatSummary(const AccessSummary& summary)
      -> std::string {
    std::string out = std::format(
        "reads={} writes={} declared={} calls=[",
        FormatSensitivityList(summary.reads), FormatWritten(summary.writes),
        FormatSensitivityList(summary.declared_statics));
    for (std::size_t i = 0; i < summary.calls.size(); ++i) {
      if (i != 0) out += ", ";
      out += std::format("Expr[{}]", summary.calls[i].call.value);
      if (summary.calls[i].in_action) out += " in_action";
    }
    out += "]";
    if (summary.leaves_out_a_call) {
      out += " leaves_out_a_call";
    }
    if (summary.unreportable.has_value()) {
      out += std::format(" unreportable=\"{}\"", summary.unreportable->why);
    }
    return out;
  }

  static auto FormatEventEdge(support::EventEdge edge) -> std::string_view {
    switch (edge) {
      case support::EventEdge::kAnyChange:
        return "any";
      case support::EventEdge::kPosedge:
        return "posedge";
      case support::EventEdge::kNegedge:
        return "negedge";
      case support::EventEdge::kBothEdges:
        return "edge";
    }
    throw InternalError("HirDumper::FormatEventEdge: unknown EventEdge");
  }

  static auto FormatCondition(const std::optional<ExprId>& condition)
      -> std::string {
    return condition.has_value()
               ? std::format(" iff=Expr[{}]", condition->value)
               : std::string{};
  }

  static auto FormatDelayControl(const DelayControl& d) -> std::string {
    return std::format("DelayControl duration=Expr[{}]", d.duration.value);
  }

  [[nodiscard]] static auto FormatEventEntry(const EventEntry& entry)
      -> std::string {
    const std::string occurrence = std::visit(
        Overloaded{
            [&](const ValueChange& c) {
              return std::format(
                  "signal=Expr[{}] edge={} {}", c.signal.value,
                  FormatEventEdge(c.edge), FormatCells(c.cells));
            },
            [](const NamedEventTrigger& t) {
              return std::format("event=Expr[{}]", t.event.value);
            }},
        entry.occurrence);
    return std::format(
        "{{{}{}}}", occurrence, FormatCondition(entry.condition));
  }

  [[nodiscard]] static auto FormatEventControl(const EventControl& e)
      -> std::string {
    std::string out = "EventControl entries=[";
    for (std::size_t i = 0; i < e.entries.size(); ++i) {
      if (i != 0) out += ", ";
      out += FormatEventEntry(e.entries[i]);
    }
    out += "]";
    return out;
  }

  [[nodiscard]] static auto FormatClockingEvent(const ClockingEvent& event)
      -> std::string {
    return std::format(
        "ClockingEvent[{}] {}", event.id.value,
        FormatEventControl(event.control));
  }

  [[nodiscard]] static auto FormatTimingControlHeader(const TimingControl& tc)
      -> std::string {
    return std::visit(
        Overloaded{
            [](const DelayControl& d) { return FormatDelayControl(d); },
            [&](const EventControl& e) { return FormatEventControl(e); },
            [&](const ImplicitEventControl& ie) -> std::string {
              return std::format(
                  "ImplicitEventControl sensitivity={}",
                  FormatSensitivityList(ie.sensitivity_list));
            },
            [](const CycleDelay& c) -> std::string {
              return std::format(
                  "CycleDelay count=Expr[{}] event=Expr[{}]", c.count.value,
                  c.event.value);
            },
        },
        tc);
  }

  [[nodiscard]] static auto FormatDelayOrEventControl(
      const DelayOrEventControl& control) -> std::string {
    return std::visit(
        Overloaded{
            [](const DelayControl& d) { return FormatDelayControl(d); },
            [&](const EventControl& e) { return FormatEventControl(e); },
            [&](const RepeatedEventControl& r) -> std::string {
              return std::format(
                  "RepeatedEventControl count=Expr[{}] event={}", r.count.value,
                  FormatEventControl(r.event));
            },
        },
        control);
  }

  [[nodiscard]] static auto FormatNonBlockingControl(
      const NonBlockingControl& control) -> std::string {
    return std::visit(
        Overloaded{
            [](const DelayOrEventControl& c) {
              return FormatDelayOrEventControl(c);
            },
            [&](const ClockingDriveControl& c) -> std::string {
              return std::format(
                  "ClockingDriveControl cycles={} landing={}",
                  c.cycles.has_value()
                      ? std::format("Expr[{}]", c.cycles->value)
                      : std::string{"none"},
                  std::visit(
                      Overloaded{
                          [](const ClockingOutputLanding& own) {
                            return std::format(
                                "ClockingBlock[{}].clockvar[{}]",
                                own.block.value, own.clockvar.value);
                          },
                          [&](const PublishedLanding& published) {
                            return std::format(
                                "{}.callable[{}] on {}",
                                FormatScopeClassId(published.scope_class),
                                published.callable.value,
                                std::visit(
                                    Overloaded{
                                        [](const RoutedObjectRef& routed) {
                                          return std::format(
                                              "RoutedObjectRef[{}]",
                                              routed.id.value);
                                        },
                                        [](const InstanceOfTarget& target) {
                                          return std::format(
                                              "the instance Expr[{}] reaches",
                                              target.access.value);
                                        }},
                                    published.receiver));
                          }},
                      c.landing));
            },
        },
        control);
  }

  static auto FormatTakeoverLevel(support::TakeoverLevel level)
      -> std::string_view {
    switch (level) {
      case support::TakeoverLevel::kAssign:
        return "assign";
      case support::TakeoverLevel::kForce:
        return "force";
    }
    throw InternalError("FormatTakeoverLevel: unknown takeover level");
  }

  [[nodiscard]] static auto FormatEffectTiming(const EffectTiming& timing)
      -> std::string {
    return std::visit(
        Overloaded{
            [](const ImmediateEffect&) -> std::string { return "immediate"; },
            [&](const NonBlockingEffect& nb) -> std::string {
              return nb.control.has_value()
                         ? std::format(
                               "nonblocking control={}",
                               FormatNonBlockingControl(*nb.control))
                         : std::string{"nonblocking"};
            }},
        timing);
  }

  static auto FormatConversionKind(ConversionKind k) -> std::string_view {
    switch (k) {
      case ConversionKind::kImplicit:
        return "implicit";
      case ConversionKind::kPropagated:
        return "propagated";
      case ConversionKind::kStreamingConcat:
        return "streaming-concat";
      case ConversionKind::kExplicit:
        return "explicit";
      case ConversionKind::kBitstreamCast:
        return "bitstream-cast";
      case ConversionKind::kConstCast:
        return "const-cast";
      case ConversionKind::kCondition:
        return "condition";
    }
    throw InternalError("HirDumper::FormatConversionKind: unknown kind");
  }

  static auto FormatRunTimeCheck(RunTimeCheck check) -> std::string_view {
    switch (check) {
      case RunTimeCheck::kNone:
        return "none";
      case RunTimeCheck::kValueIsAMemberOfTheEnumeration:
        return "value-is-a-member";
      case RunTimeCheck::kObjectIsOfTheDestinationClass:
        return "object-is-of-the-destination-class";
      case RunTimeCheck::kValueIsOfAnEquivalentType:
        return "value-is-of-an-equivalent-type";
    }
    throw InternalError("HirDumper::FormatRunTimeCheck: unknown check");
  }

  static auto FormatAssignmentValidity(const AssignmentValidity& validity)
      -> std::string {
    return std::visit(
        Overloaded{
            [](const NoAssignmentAllowed&) -> std::string {
              return "no-assignment-allowed";
            },
            [](const AssignmentAllowed& allowed) -> std::string {
              return std::format(
                  "allowed check={}", FormatRunTimeCheck(allowed.check));
            }},
        validity);
  }

  static auto FormatEnumMethod(EnumMethod m) -> std::string_view {
    switch (m) {
      case EnumMethod::kFirst:
        return "first";
      case EnumMethod::kLast:
        return "last";
      case EnumMethod::kNum:
        return "num";
      case EnumMethod::kName:
        return "name";
      case EnumMethod::kNext:
        return "next";
      case EnumMethod::kPrev:
        return "prev";
    }
    throw InternalError("HirDumper::FormatEnumMethod: unknown method");
  }

  static auto FormatArrayIteratorMethod(ArrayIteratorMethod m)
      -> std::string_view {
    switch (m) {
      case ArrayIteratorMethod::kSort:
        return "sort";
      case ArrayIteratorMethod::kRsort:
        return "rsort";
      case ArrayIteratorMethod::kSum:
        return "sum";
      case ArrayIteratorMethod::kProduct:
        return "product";
      case ArrayIteratorMethod::kAnd:
        return "and";
      case ArrayIteratorMethod::kOr:
        return "or";
      case ArrayIteratorMethod::kXor:
        return "xor";
      case ArrayIteratorMethod::kFind:
        return "find";
      case ArrayIteratorMethod::kFindIndex:
        return "find_index";
      case ArrayIteratorMethod::kFindFirst:
        return "find_first";
      case ArrayIteratorMethod::kFindFirstIndex:
        return "find_first_index";
      case ArrayIteratorMethod::kFindLast:
        return "find_last";
      case ArrayIteratorMethod::kFindLastIndex:
        return "find_last_index";
      case ArrayIteratorMethod::kMin:
        return "min";
      case ArrayIteratorMethod::kMax:
        return "max";
      case ArrayIteratorMethod::kUnique:
        return "unique";
      case ArrayIteratorMethod::kUniqueIndex:
        return "unique_index";
      case ArrayIteratorMethod::kMap:
        return "map";
    }
    throw InternalError("HirDumper::FormatArrayIteratorMethod: unknown method");
  }

  [[nodiscard]] static auto FormatStaticMethodCall(const StaticMethodCallRef& s)
      -> std::string {
    return std::format(
        "StaticMethod target={} {}", FormatClassMethod(s.callee),
        FormatRunTimeClassOf(s.run_time_class));
  }

  [[nodiscard]] static auto FormatResolvedMethodCall(
      const ResolvedMethodCallRef& s) -> std::string {
    return std::format("ResolvedMethod[{}]", s.method.value);
  }

  // The method evaluating each default the call omits, at the default's own
  // position (LRM 8.26.8).
  [[nodiscard]] static auto FormatInterfaceDefaults(const MethodCallRef& m)
      -> std::string {
    std::string text;
    for (std::size_t i = 0; i < m.interface_defaults.size(); ++i) {
      const std::optional<StaticMethodRef>& evaluator = m.interface_defaults[i];
      if (!evaluator.has_value()) continue;
      text += std::format(
          " default[{}]={{{}}}", i,
          std::visit(
              Overloaded{
                  [](const StaticMethodCallRef& s) {
                    return FormatStaticMethodCall(s);
                  },
                  [](const ResolvedMethodCallRef& s) {
                    return FormatResolvedMethodCall(s);
                  }},
              *evaluator));
    }
    return text;
  }

  [[nodiscard]] auto FormatSubroutineRef(const SubroutineRef& callee) const
      -> std::string {
    return std::visit(
        Overloaded{
            [this](const StructuralSubroutineRef& u) -> std::string {
              const auto& decl =
                  OwnScope().structural_subroutines.Get(u.subroutine);
              return std::format(
                  "StructuralSubroutine[{}] \"{}\"", u.subroutine.value,
                  decl.name);
            },
            [](const MethodCallRef& m) -> std::string {
              return std::format(
                  "Method target={} recv=Expr[{}] mode={}{}",
                  FormatInstanceMethodCallee(m.callee), m.receiver.value,
                  FormatInvocationMode(m.mode), FormatInterfaceDefaults(m));
            },
            [](const StaticMethodCallRef& s) -> std::string {
              return FormatStaticMethodCall(s);
            },
            [](const ResolvedMethodCallRef& s) -> std::string {
              return FormatResolvedMethodCall(s);
            },
            [](const SystemSubroutineRef& s) -> std::string {
              const auto& desc = support::LookupSystemSubroutine(s.id);
              return std::format(
                  "SystemSubroutine[{}] \"{}\"", s.id.value, desc.name);
            },
            [](const BuiltinMethodRef& b) -> std::string {
              return std::format(
                  "BuiltinFn \"{}\"{}", support::RuntimeEntryOf(b.method).name,
                  b.receiver.has_value()
                      ? std::format(" recv=Expr[{}]", b.receiver->value)
                      : std::string{});
            },
            [](const EnumMethodRef& e) -> std::string {
              return std::format(
                  "EnumMethod \"{}\"", FormatEnumMethod(e.method));
            },
            [](const ArrayIteratorMethodRef& a) -> std::string {
              return std::format(
                  "ArrayIteratorMethod \"{}\"{}{}",
                  FormatArrayIteratorMethod(a.method),
                  a.with_clause.has_value()
                      ? std::format(
                            " with={{element=\"{}\", expr=Expr[{}]}}",
                            a.with_clause->element_name,
                            a.with_clause->expr.value)
                      : std::string{},
                  a.lowest_index.has_value()
                      ? std::format(
                            " lowest_index=Expr[{}]", a.lowest_index->value)
                      : std::string{});
            },
            [](const PastValueRef& p) -> std::string {
              return std::format(
                  "PastValue clock={}", FormatClockingEvent(p.clock));
            },
            [](const ValueChangeRef& v) -> std::string {
              return std::format(
                  "ValueChange reading={} clock={}",
                  support::ValueChangeReadingName(v.reading),
                  FormatClockingEvent(v.clock));
            },
            [this](const ForeignImportRef& f) -> std::string {
              const auto& decl = unit_->foreign_imports.Get(f.id);
              const auto omitted = [](const auto& defaults) {
                std::size_t count = 0;
                for (const auto& evaluator : defaults) {
                  count += evaluator.has_value() ? 1 : 0;
                }
                return count;
              };
              return std::format(
                  "ForeignImport[{}]({}) \"{}\"", f.id.value,
                  f.declaring_scope.has_value()
                      ? std::visit(
                            Overloaded{
                                [&](const OwnDeclaringScope& own) {
                                  return std::format(
                                      "declaring_scope=hops:{} defaults={}",
                                      own.hops.value, omitted(own.defaults));
                                },
                                [&](const PublishedDeclaringScope& published) {
                                  return std::format(
                                      "declaring_scope={} defaults={}",
                                      FormatUnitObjectReceiver(
                                          published.receiver),
                                      omitted(published.defaults));
                                },
                                [&](const NamespaceDeclaringScope& space) {
                                  return std::format(
                                      "declaring_scope={} defaults={}",
                                      FormatNamespaceId(space.owner),
                                      omitted(space.defaults));
                                }},
                            *f.declaring_scope)
                      : "declaring_scope=none",
                  decl.name);
            },
            [](const NamespaceSubroutineRef& e) -> std::string {
              return std::format(
                  "NamespaceSubroutine {}.Subroutine[{}]",
                  FormatNamespaceId(e.owner), e.subroutine.value);
            },
            [this](const PublishedScopeMethodRef& e) -> std::string {
              const ScopeClassSignature& published =
                  unit_->scope_classes.Signature(e.scope_class);
              const SubroutinePrototype& callable =
                  published.callables.Get(e.callable).prototype;
              const std::string view_name =
                  e.view_name
                      .transform([&](PublishedViewNameId name) {
                        const PublishedModport& view =
                            published.modports.Get(name.modport);
                        return std::format(
                            " view={}.{}", view.name,
                            view.ports.Get(name.port).name);
                      })
                      .value_or("");
              return std::format(
                  "PublishedScopeMethod {} \"{}::{}\" recv={}{}",
                  SubroutineKindName(callable.interface.kind),
                  support::DisplayOf(published.class_path), callable.name,
                  FormatUnitObjectReceiver(e.receiver), view_name);
            },
        },
        callee);
  }

  // The scope whose own subroutines a call names: the one being printed, or
  // the one declaring the class or covergroup being printed.
  [[nodiscard]] auto OwnScope() const -> const StructuralScope& {
    if (own_scope_ == nullptr) {
      throw InternalError(
          "HirDumper::OwnScope: a scope's own subroutine is called from "
          "outside any scope");
    }
    return *own_scope_;
  }

  // Records, for every class and covergroup the unit declares, each scope
  // that holds code of it (LRM 23.9), whose own subroutines that code calls.
  // Classes are printed before the scopes, so the walk that would have
  // supplied it has not run when one is dumped.
  void RecordDeclaringScopes(const CompilationUnit& unit) {
    const auto record = [&](const StructuralScope& scope) {
      for (const ReplicatedClass& cls : scope.replicated_classes) {
        class_declaring_scopes_[cls.id].push_back(&scope);
      }
      for (const ReplicatedCovergroup& covergroup :
           scope.replicated_covergroups) {
        covergroup_declaring_scopes_[covergroup.id].push_back(&scope);
      }
    };
    record(unit.root_scope);
    for (const BlockBodyId id : unit.block_bodies.Ids()) {
      record(unit.block_bodies.Get(id).scope);
    }
  }

  // How each object of a scope is built beyond its code: the value of each
  // elaboration constant, the specialization each object of each instance
  // member is, then the blocks, construct by construct.
  void DumpConstruction(const ScopeConstruction& built) {
    for (std::size_t constant = 0;
         constant < built.elaboration_constants.size(); ++constant) {
      Line(
          std::format(
              "ElaborationConstant[{}] = {}", constant,
              built.elaboration_constants[constant]));
    }
    for (std::size_t member = 0; member < built.instances.size(); ++member) {
      std::string made;
      for (const LoweringRef& child : built.instances[member]) {
        made += std::format(" {}", child.lowering);
      }
      Line(std::format("InstanceMember[{}] makes{}", member, made));
    }
    for (std::size_t generate = 0; generate < built.generates.size();
         ++generate) {
      std::string places;
      for (const BlockConstruction& place : built.generates[generate]) {
        places += place.body.has_value()
                      ? std::format(" body{}", place.body->value)
                      : std::string{" -"};
      }
      Line(std::format("Generate[{}] builds{}", generate, places));
      Indent();
      for (const BlockConstruction& place : built.generates[generate]) {
        DumpConstruction(place.built);
      }
      Dedent();
    }
  }

  static auto FormatValueRangeForm(const ValueRangeForm& form) -> std::string {
    return std::visit(
        Overloaded{
            [](const SimpleValueRange& r) -> std::string {
              const auto bound = [](const std::optional<ExprId>& b) {
                return b.has_value() ? std::format("Expr[{}]", b->value)
                                     : std::string{"$"};
              };
              const std::string lo = bound(r.lo);
              const std::string hi = bound(r.hi);
              return std::format("[{}:{}]", lo, hi);
            },
            [](const AbsoluteToleranceRange& r) -> std::string {
              return std::format(
                  "[Expr[{}] +/- Expr[{}]]", r.center.value, r.tolerance.value);
            },
            [&](const RelativeToleranceRange& r) -> std::string {
              return std::format(
                  "[Expr[{}] +%- Expr[{}]] product={}", r.center.value,
                  r.tolerance.value, FormatTypeId(r.product_type));
            }},
        form);
  }

  static auto FormatInsideExprNode(const InsideExpr& in) -> std::string {
    std::string items;
    for (std::size_t i = 0; i < in.items.size(); ++i) {
      if (i != 0) items += ", ";
      items += std::format("Expr[{}]", in.items[i].value);
    }
    return std::format(
        "InsideExpr lhs=Expr[{}] items=[{}]", in.lhs.value, items);
  }

  [[nodiscard]] static auto FormatPattern(const Pattern& p) -> std::string {
    std::string formatted = std::visit(
        Overloaded{
            [](const WildcardPattern&) -> std::string {
              return "WildcardPattern";
            },
            [](const ConstantPattern& c) -> std::string {
              return std::format(
                  "ConstantPattern value=Expr[{}]", c.value.value);
            },
            [&](const VariablePattern& v) -> std::string {
              return std::format("VariablePattern{}", FormatName(v.name));
            },
            [](const TaggedPattern& t) -> std::string {
              if (!t.value_pattern.has_value()) {
                return std::format(
                    "TaggedPattern member={}", t.member_index.value);
              }
              return std::format(
                  "TaggedPattern member={} value=Pattern[{}]",
                  t.member_index.value, t.value_pattern->value);
            },
            [](const StructurePattern& s) -> std::string {
              std::string fields;
              for (std::size_t i = 0; i < s.field_patterns.size(); ++i) {
                if (i != 0) fields += ", ";
                fields += std::format(
                    "{}=Pattern[{}]", s.field_patterns[i].first,
                    s.field_patterns[i].second.value);
              }
              return std::format("StructurePattern fields=[{}]", fields);
            },
        },
        p.data);
    return std::format("{} : {}", formatted, FormatTypeId(p.subject_type));
  }

  static auto FormatExprIds(std::span<const ExprId> ids) -> std::string {
    std::string out;
    for (const ExprId id : ids) {
      if (!out.empty()) out += ", ";
      out += std::format("Expr[{}]", id.value);
    }
    return out;
  }

  [[nodiscard]] auto FormatModeTarget(const auto& target) const -> std::string {
    return std::visit(
        Overloaded{
            [](const RandomVariableMode& m) -> std::string {
              return std::format("variable=Expr[{}]", m.variable.value);
            },
            [](const ObjectModes& m) -> std::string {
              return std::format("object=Expr[{}]", m.object.value);
            },
            [](const ConstraintBlockMode& m) -> std::string {
              return std::format(
                  "object=Expr[{}] block={}", m.object.value, m.name);
            },
            [&](const StaticConstraintBlockMode& m) -> std::string {
              return std::format(
                  "static_block={}::{}", FormatClassId(m.introducer), m.block);
            }},
        target);
  }

  [[nodiscard]] auto FormatExpr(const Expr& e) const -> std::string {
    std::string formatted = std::visit(
        Overloaded{
            [&](const PrimaryExpr& p) -> std::string {
              return FormatPrimary(p.data);
            },
            [](const UnaryExpr& u) -> std::string {
              return std::format(
                  "UnaryExpr op={} operand=Expr[{}]", FormatUnaryOp(u.op),
                  u.operand.value);
            },
            [](const BinaryExpr& b) -> std::string {
              return std::format(
                  "BinaryExpr op={} lhs=Expr[{}] rhs=Expr[{}]",
                  FormatBinaryOp(b.op), b.lhs.value, b.rhs.value);
            },
            [](const ConditionalExpr& c) -> std::string {
              return std::format(
                  "ConditionalExpr clauses={} then=Expr[{}] else=Expr[{}]",
                  c.conditions.size(), c.then_value.value, c.else_value.value);
            },
            [&](const AssignExpr& a) -> std::string {
              const std::string op_str =
                  a.compound.has_value()
                      ? std::format(
                            " op={} at={}", FormatBinaryOp(a.compound->op),
                            FormatTypeId(a.compound->applied_at))
                      : std::string{};
              return std::format(
                  "AssignExpr timing={}{} lhs=Expr[{}] rhs=Expr[{}]",
                  FormatEffectTiming(a.timing), op_str, a.lhs.value,
                  a.rhs.value);
            },
            [](const IncDecExpr& inc) -> std::string {
              const auto* op_str = [&] {
                switch (inc.op) {
                  case IncDecOp::kPreInc:
                    return "PreInc";
                  case IncDecOp::kPostInc:
                    return "PostInc";
                  case IncDecOp::kPreDec:
                    return "PreDec";
                  case IncDecOp::kPostDec:
                    return "PostDec";
                }
                return "?";
              }();
              return std::format(
                  "IncDecExpr op={} target=Expr[{}]", op_str, inc.target.value);
            },
            [this](const CallExpr& c) -> std::string {
              std::string args;
              for (std::size_t i = 0; i < c.arguments.size(); ++i) {
                if (i != 0) {
                  args += ", ";
                }
                if (c.arguments[i].has_value()) {
                  args += std::format("Expr[{}]", c.arguments[i]->value);
                } else {
                  args += "<elided>";
                }
              }
              return std::format(
                  "CallExpr callee={} args=[{}]", FormatSubroutineRef(c.callee),
                  args);
            },
            [](const CalleeDefaultExpr&) -> std::string {
              return "CalleeDefaultExpr";
            },
            [](const ConversionExpr& cv) -> std::string {
              return std::format(
                  "ConversionExpr kind={} operand=Expr[{}]",
                  FormatConversionKind(cv.kind), cv.operand.value);
            },
            [](const ConstantExpr& c) -> std::string {
              return std::format(
                  "ConstantExpr value={}", FormatConstantValue(c.value));
            },
            [](const ElaborationConstantExpr& c) -> std::string {
              return std::format(
                  "ElaborationConstantExpr constant={}", c.constant.value);
            },
            [](const ResolvedValueExpr& v) -> std::string {
              return std::format("ResolvedValue[{}]", v.position.value);
            },
            [&](const ValueRangeExpr& r) -> std::string {
              return std::format(
                  "ValueRangeExpr {}", FormatValueRangeForm(r.form));
            },
            [](const InsideExpr& in) -> std::string {
              return FormatInsideExprNode(in);
            },
            [](const ElementSelectExpr& sel) -> std::string {
              return std::format(
                  "ElementSelectExpr base=Expr[{}] index=Expr[{}]",
                  sel.base_value.value, sel.index.value);
            },
            [](const RangeSelectExpr& sel) -> std::string {
              return std::format(
                  "RangeSelectExpr base=Expr[{}] {}", sel.base_value.value,
                  RangeBoundsText(sel.bounds));
            },
            [](const MemberAccessExpr& sel) -> std::string {
              return std::format(
                  "MemberAccessExpr base=Expr[{}] field={}",
                  sel.base_value.value, sel.field_index.value);
            },
            [&](const ClassPropertyAccessExpr& sel) -> std::string {
              return std::format(
                  "ClassPropertyAccessExpr base=Expr[{}] target={}",
                  sel.base_value.value, FormatClassPropertyTarget(sel.target));
            },
            [](const StaticMemberAccessExpr& sel) -> std::string {
              return std::format(
                  "StaticMemberAccessExpr base=Expr[{}] member=Expr[{}]",
                  sel.base_value.value, sel.member.value);
            },
            [this](const InterfaceInstanceAccessExpr& sel) -> std::string {
              return std::format(
                  "InterfaceInstanceAccessExpr handle=Expr[{}] interface={} "
                  "steps={}",
                  sel.handle.value,
                  unit_->scope_classes.KeyOf(sel.scope_class).unit_name,
                  sel.steps.size());
            },
            [this](const InterfaceMemberAccessExpr& sel) -> std::string {
              const std::string component = std::visit(
                  Overloaded{
                      [](PublishedMemberId id) {
                        return std::format("member[{}]", id.value);
                      },
                      [](PublishedViewNameId id) {
                        return std::format(
                            "view[{}].name[{}]", id.modport.value,
                            id.port.value);
                      }},
                  sel.component);
              return std::format(
                  "InterfaceMemberAccessExpr handle=Expr[{}] interface={} "
                  "steps={} {}.{}",
                  sel.instance.handle.value,
                  unit_->scope_classes.KeyOf(sel.instance.scope_class)
                      .unit_name,
                  sel.instance.steps.size(),
                  FormatScopeClassId(sel.scope_class), component);
            },
            [](const ConcatExpr& c) -> std::string {
              std::string operands;
              for (std::size_t i = 0; i < c.operands.size(); ++i) {
                if (i != 0) {
                  operands += ", ";
                }
                operands += std::format("Expr[{}]", c.operands[i].value);
              }
              return std::format("ConcatExpr operands=[{}]", operands);
            },
            [](const StreamingConcatExpr& s) -> std::string {
              std::string operands;
              for (std::size_t i = 0; i < s.operands.size(); ++i) {
                if (i != 0) {
                  operands += ", ";
                }
                const StreamOperand& operand = s.operands[i];
                operands += std::format("Expr[{}]", operand.value.value);
                if (operand.with.has_value()) {
                  operands += std::visit(
                      Overloaded{
                          [](ExprId element) {
                            return std::format(
                                " with [Expr[{}]]", element.value);
                          },
                          [](const RangeBounds& bounds) {
                            return std::format(
                                " with [{}]", RangeBoundsText(bounds));
                          }},
                      *operand.with);
                }
              }
              return std::format(
                  "StreamingConcatExpr block_bits={} operands=[{}]",
                  s.block_bits, operands);
            },
            [](const ReplicationExpr& r) -> std::string {
              return std::format(
                  "ReplicationExpr count=Expr[{}] concat=Expr[{}]",
                  r.count.value, r.concat.value);
            },
            [](const AssignmentPatternExpr& a) -> std::string {
              std::string elements;
              for (std::size_t i = 0; i < a.elements.size(); ++i) {
                if (i != 0) {
                  elements += ", ";
                }
                elements += std::format("Expr[{}]", a.elements[i].value);
              }
              return std::format(
                  "AssignmentPatternExpr elements=[{}]", elements);
            },
            [](const AssignmentPatternReplicationExpr& a) -> std::string {
              std::string items;
              for (std::size_t i = 0; i < a.items.size(); ++i) {
                if (i != 0) {
                  items += ", ";
                }
                items += std::format("Expr[{}]", a.items[i].value);
              }
              return std::format(
                  "AssignmentPatternReplicationExpr count=Expr[{}] items=[{}]",
                  a.count.value, items);
            },
            [](const AssignmentPatternKeyedExpr& k) -> std::string {
              std::string entries;
              for (std::size_t i = 0; i < k.entries.size(); ++i) {
                if (i != 0) {
                  entries += ", ";
                }
                entries += std::format(
                    "Expr[{}]: Expr[{}]", k.entries[i].index.value,
                    k.entries[i].value.value);
              }
              const std::string fill =
                  k.default_value.has_value()
                      ? std::format("Expr[{}]", k.default_value->value)
                      : "none";
              return std::format(
                  "AssignmentPatternKeyedExpr entries=[{}] default={}", entries,
                  fill);
            },
            [](const DynamicArrayNewExpr& n) -> std::string {
              if (n.initializer.has_value()) {
                return std::format(
                    "DynamicArrayNewExpr size=Expr[{}] initializer=Expr[{}]",
                    n.size.value, n.initializer->value);
              }
              return std::format(
                  "DynamicArrayNewExpr size=Expr[{}]", n.size.value);
            },
            [&](const ClassNewExpr& n) -> std::string {
              std::string args;
              for (std::size_t i = 0; i < n.arguments.size(); ++i) {
                if (i != 0) args += ", ";
                args += std::format("Expr[{}]", n.arguments[i].value);
              }
              return std::visit(
                  Overloaded{
                      [&](const NamedConstruction& of) {
                        return std::format(
                            "ClassNewExpr class={} args=[{}] {}",
                            FormatClassId(of.class_id), args,
                            FormatRunTimeClassOf(of.run_time_class));
                      },
                      [&](const ResolvedConstruction& of) {
                        return std::format(
                            "ClassNewExpr class=ResolvedDefinition[{}] "
                            "constructor=ResolvedMethod[{}] args=[{}]",
                            of.definition.position.value, of.constructor.value,
                            args);
                      }},
                  n.construction);
            },
            [](const CopyClassExpr& n) -> std::string {
              return std::format(
                  "CopyClassExpr source=Expr[{}]", n.source.value);
            },
            [](const AssociativeAssignmentPatternExpr& a) -> std::string {
              std::string entries;
              for (std::size_t i = 0; i < a.entries.size(); ++i) {
                if (i != 0) {
                  entries += ", ";
                }
                entries += std::format(
                    "Expr[{}]:Expr[{}]", a.entries[i].key.value,
                    a.entries[i].value.value);
              }
              if (a.default_value.has_value()) {
                return std::format(
                    "AssociativeAssignmentPatternExpr entries=[{}] "
                    "default=Expr[{}]",
                    entries, a.default_value->value);
              }
              return std::format(
                  "AssociativeAssignmentPatternExpr entries=[{}]", entries);
            },
            [](const TaggedUnionExpr& t) -> std::string {
              if (t.payload.has_value()) {
                return std::format(
                    "TaggedUnionExpr member={} payload=Expr[{}]",
                    t.member_index.value, t.payload->value);
              }
              return std::format(
                  "TaggedUnionExpr member={} void", t.member_index.value);
            },
            [](const DynamicCastExpr& c) -> std::string {
              return std::format(
                  "DynamicCastExpr destination=Expr[{}] source=Expr[{}] "
                  "validity={}{}",
                  c.destination.value, c.source.value,
                  FormatAssignmentValidity(c.validity),
                  FormatClassReach(c.destination_class));
            },
            [&](const CovergroupNewExpr& n) -> std::string {
              std::string args;
              for (std::size_t i = 0; i < n.arguments.size(); ++i) {
                if (i != 0) args += ", ";
                args += std::format("Expr[{}]", n.arguments[i].value);
              }
              const std::string embedding =
                  n.embedding.has_value()
                      ? std::format(" embedding=Expr[{}]", n.embedding->value)
                      : std::string{};
              return std::format(
                  "CovergroupNewExpr covergroup={} args=[{}]{} {}",
                  FormatCovergroupId(n.covergroup), args, embedding,
                  FormatDeclarer(n.declarer));
            },
            [&](const CovergroupMethodCallExpr& c) -> std::string {
              std::string args;
              for (std::size_t i = 0; i < c.arguments.size(); ++i) {
                if (i != 0) args += ", ";
                args += c.arguments[i].has_value()
                            ? std::format("Expr[{}]", c.arguments[i]->value)
                            : std::string{"default"};
              }
              return std::format(
                  "CovergroupMethodCallExpr covergroup={} {} method={} "
                  "args=[{}]",
                  FormatCovergroupId(c.covergroup),
                  FormatCovergroupReach(c.receiver, c.item),
                  CovergroupMethodLabel(c.method), args);
            },
            [&](const CovergroupOptionsExpr& o) -> std::string {
              return std::format(
                  "CovergroupOptionsExpr covergroup={} {}",
                  FormatCovergroupId(o.covergroup),
                  FormatCovergroupReach(o.receiver, o.item));
            },
            [](const RandomizeExpr& r) -> std::string {
              const std::string with =
                  r.with.has_value()
                      ? std::format(" with=Constraint[{}]", r.with->value)
                      : std::string{};
              return std::visit(
                  Overloaded{
                      [&](const RandomizedClassObject& o) -> std::string {
                        const std::string chosen = std::visit(
                            Overloaded{
                                [](const DeclaredRandomVariables&)
                                    -> std::string { return "declared"; },
                                [](const ListedRandomVariables& l)
                                    -> std::string {
                                  return std::format(
                                      "listed=[{}]",
                                      FormatExprIds(l.variables));
                                }},
                            o.variables);
                        return std::format(
                            "RandomizeExpr object=Expr[{}] {}{}",
                            o.object.value, chosen, with);
                      },
                      [&](const RandomizedScopeVariables& v) -> std::string {
                        return std::format(
                            "RandomizeExpr scope listed=[{}]{}",
                            FormatExprIds(v.variables), with);
                      }},
                  r.target);
            },
            [&](const RandModeSetExpr& m) -> std::string {
              return std::format(
                  "RandModeSetExpr {} on=Expr[{}]", FormatModeTarget(m.target),
                  m.on.value);
            },
            [](const RandModeGetExpr& m) -> std::string {
              return std::format(
                  "RandModeGetExpr variable=Expr[{}]", m.target.variable.value);
            },
            [&](const ConstraintModeSetExpr& m) -> std::string {
              return std::format(
                  "ConstraintModeSetExpr {} on=Expr[{}]",
                  FormatModeTarget(m.target), m.on.value);
            },
            [&](const ConstraintModeGetExpr& m) -> std::string {
              return std::format(
                  "ConstraintModeGetExpr {}", FormatModeTarget(m.target));
            },
        },
        e.data);
    return std::format("type={} {}", FormatTypeId(e.type), formatted);
  }

  [[nodiscard]] auto FormatProcExpr(const ExpressionArenas& p, ExprId id) const
      -> std::string {
    return FormatExpr(p.exprs.Get(id));
  }
  [[nodiscard]] auto FormatProcExpr(const ProceduralBody& p, ExprId id) const
      -> std::string {
    return FormatProcExpr(p.code, id);
  }

  void DumpUnit(const CompilationUnit& u) {
    unit_ = &u;
    Line(std::format("CompilationUnit \"{}\"", u.name));
    Indent();
    std::visit(
        Overloaded{
            [](const std::monostate&) {},
            [&](const OneSpecialization& of) {
              Line(std::format("CodeOf: \"{}\"", of.name));
            },
            [&](const AnySpecialization&) {
              Line("CodeOf: any specialization");
            }},
        u.code_of);
    if (u.declared_in != u.name) {
      Line(std::format("DeclaredIn: \"{}\"", u.declared_in));
    }

    Line("Types:");
    Indent();
    for (const TypeId id : u.types.Ids()) {
      Line(std::format("[{}] {}", id.value, FormatType(u.types.Get(id))));
    }
    Dedent();

    Line("Type definitions:");
    Indent();
    for (const auto& [declaration, definition] : u.type_definitions) {
      Line(
          std::format(
              "{} {}", FormatTypeDeclaration(declaration),
              FormatTypeDefinition(definition)));
    }
    Dedent();

    for (const ForeignImportId id : u.foreign_imports.Ids()) {
      DumpForeignImport(id.value, u.foreign_imports.Get(id));
    }

    std::string supplied = "Supplied pieces:";
    for (const source::SpanId piece : u.supplied_pieces) {
      supplied +=
          std::format(" {}.{}", piece.owner.value, piece.local_id.value);
    }
    Line(supplied);

    for (const NamespaceId id : u.namespaces.Ids()) {
      Line(
          std::format(
              "{} \"{}\"{}", FormatNamespaceId(id),
              u.namespaces.KeyOf(id).unit_name,
              u.namespaces.IsOwn(id) ? " own" : ""));
      Indent();
      const NamespaceDeclaration& declared = u.namespaces.Declaration(id);
      for (const NamespaceVariableId at : declared.variables.Ids()) {
        const NamespaceVariable& variable = declared.variables.Get(at);
        Line(
            std::format(
                "Variable[{}] \"{}\" : {}", at.value,
                support::DisplayOf(variable.name),
                FormatTypeId(variable.type)));
      }
      for (const NamespaceSubroutineId at : declared.subroutines.Ids()) {
        Line(
            std::format(
                "Subroutine[{}] \"{}\"", at.value,
                declared.subroutines.Get(at).prototype.name));
      }
      Dedent();
    }

    RecordDeclaringScopes(u);
    if (u.classes.size() > 0) {
      Line("Classes:");
      Indent();
      for (const ClassId id : u.classes.Ids()) {
        if (u.classes.IsOnlyHeld(id)) {
          Line(std::format("{} <only held>", FormatClassId(id)));
          continue;
        }
        if (!u.classes.IsOwn(id)) {
          Line(
              std::format(
                  "{} of {} \"{}\"", FormatClassId(id),
                  FormatUnitOf(u.classes.KeyOf(id)),
                  support::DisplayOf(u.classes.PathOf(id))));
          continue;
        }
        const auto declaring = class_declaring_scopes_.find(id);
        if (declaring == class_declaring_scopes_.end()) {
          Line(
              std::format(
                  "{} <declared> \"{}\"", FormatClassId(id),
                  support::DisplayOf(u.classes.PathOf(id))));
          continue;
        }
        for (const StructuralScope* scope : declaring->second) {
          DumpClass(
              id, support::DisplayOf(u.classes.PathOf(id)),
              u.classes.Declaration(id), *scope);
        }
      }
      Dedent();
    }

    if (u.covergroups.size() > 0) {
      Line("Covergroups:");
      Indent();
      for (const CovergroupId id : u.covergroups.Ids()) {
        if (!u.covergroups.IsOwn(id)) {
          Line(
              std::format(
                  "{} of {} \"{}\"", FormatCovergroupId(id),
                  FormatUnitOf(u.covergroups.KeyOf(id)),
                  support::DisplayOf(u.covergroups.PathOf(id))));
          continue;
        }
        const auto declaring = covergroup_declaring_scopes_.find(id);
        if (declaring == covergroup_declaring_scopes_.end()) {
          Line(
              std::format(
                  "{} <declared> \"{}\"", FormatCovergroupId(id),
                  support::DisplayOf(u.covergroups.PathOf(id))));
          continue;
        }
        for (const StructuralScope* scope : declaring->second) {
          DumpCovergroup(
              id, support::DisplayOf(u.covergroups.PathOf(id)), *scope);
        }
      }
      Dedent();
    }

    if (!u.scope_classes.empty()) {
      Line("ScopeClasses:");
      Indent();
      for (const ScopeClassId id : u.scope_classes.Ids()) {
        const ScopeClassKey& key = u.scope_classes.KeyOf(id);
        if (!u.scope_classes.HasSignature(id)) {
          Line(
              std::format(
                  "{} {}::{} <named>", FormatScopeClassId(id), key.unit_name,
                  support::DisplayOf(key.class_path)));
          continue;
        }
        const ScopeClassSignature& record = u.scope_classes.Signature(id);
        Line(
            std::format(
                "{} {}::{}", FormatScopeClassId(id), key.unit_name,
                support::DisplayOf(key.class_path)));
        Indent();
        for (const PublishedMemberId member_id : record.members.Ids()) {
          const PublishedMember& member = record.members.Get(member_id);
          Line(
              std::format(
                  "[{}] \"{}\" : {}{}", member_id.value, member.name,
                  FormatTypeId(member.type),
                  FormatPublishedStorage(member.storage)));
        }
        for (const PublishedExternId extern_id : record.externs.Ids()) {
          const PublishedExtern& published = record.externs.Get(extern_id);
          Line(
              std::format(
                  "extern[{}] \"{}\"{}", extern_id.value,
                  record.callables.Get(published.callable).prototype.name,
                  FormatExternForm(published.form)));
        }
        Dedent();
      }
      Dedent();
    }

    Line("Root:");
    Indent();
    if (!u.builds_objects) Line("Uninstantiated: no instance is of it");
    DumpScope(u.root_scope);
    if (u.namespace_definition.has_value()) {
      DumpNamespaceDefinition(*u.namespace_definition);
    }
    Dedent();

    for (const BlockBodyId id : u.block_bodies.Ids()) {
      Line(std::format("BlockBody[{}]:", id.value));
      Indent();
      DumpScope(u.block_bodies.Get(id).scope);
      Dedent();
    }

    Dedent();
  }

  static auto BinKindLabel(BinKind kind) -> std::string_view {
    switch (kind) {
      case BinKind::kBins:
        return "bins";
      case BinKind::kIgnoreBins:
        return "ignore_bins";
      case BinKind::kIllegalBins:
        return "illegal_bins";
    }
    throw InternalError("BinKindLabel: unknown kind of bins");
  }

  static auto FormatGuard(const std::optional<ExprId>& iff) -> std::string {
    return iff.has_value() ? std::format(" iff=Expr[{}]", iff->value) : "";
  }

  void DumpOptions(const std::vector<OptionSetting>& options) {
    for (const OptionSetting& option : options) {
      Line(
          std::format(
              "{}.Member[{}] = Expr[{}]",
              option.type_option ? "type_option" : "option",
              option.member.value, option.value.value));
    }
  }

  void DumpBinConstruct(const BinConstruct& bin) {
    const std::string form = std::visit(
        Overloaded{
            [](const ValueBins& v) -> std::string {
              const std::string array = std::visit(
                  Overloaded{
                      [](const OneBin&) -> std::string { return ""; },
                      [](const BinPerValue&) -> std::string { return "[]"; },
                      [](const FixedBins& f) -> std::string {
                        return std::format("[Expr[{}]]", f.count.value);
                      }},
                  v.array);
              std::string text = std::format(
                  "values{}{} {{{}}}", array, v.wildcard ? " wildcard" : "",
                  FormatExprIds(v.elements));
              if (v.set.has_value()) {
                text += std::format(" set=Expr[{}]", v.set->value);
              }
              if (v.filter.has_value()) {
                text += std::format(
                    " with item=ProceduralVar[{}] Expr[{}]",
                    v.filter->item.value, v.filter->keeps.value);
              }
              return text;
            },
            [](const TransitionBins& tr) -> std::string {
              std::string text = std::format(
                  "transitions{}{}", tr.per_sequence ? "[]" : "",
                  tr.wildcard ? " wildcard" : "");
              for (const auto& sequence : tr.sequences) {
                text += " (";
                for (std::size_t s = 0; s < sequence.size(); ++s) {
                  if (s != 0) text += " => ";
                  text += FormatExprIds(sequence[s].values);
                }
                text += ")";
              }
              return text;
            },
            [](const DefaultBins& d) -> std::string {
              return d.per_value ? "default[]" : "default";
            },
            [](const DefaultSequenceBins&) -> std::string {
              return "default sequence";
            }},
        bin.form);
    Line(
        std::format(
            "{} \"{}\" {}{}", BinKindLabel(bin.kind), bin.name, form,
            FormatGuard(bin.iff)));
  }

  static auto FormatSelect(const CrossSelect& select) -> std::string {
    return std::visit(
        Overloaded{
            [](const SelectAll&) -> std::string { return "all"; },
            [&](const SelectBinsOf& b) -> std::string {
              std::string text = std::format(
                  "binsof({}{})", FormatCoverpoint(b.point),
                  b.construct.has_value()
                      ? std::format(".Bins[{}]", b.construct->value)
                      : std::string{});
              if (!b.intersect.empty()) {
                text += std::format(
                    " intersect {{{}}}", FormatExprIds(b.intersect));
              }
              return text;
            },
            [](const SelectNot& n) -> std::string {
              return std::format("!Select[{}]", n.operand.value);
            },
            [](const SelectAnd& a) -> std::string {
              return std::format(
                  "Select[{}] && Select[{}]", a.left.value, a.right.value);
            },
            [](const SelectOr& o) -> std::string {
              return std::format(
                  "Select[{}] || Select[{}]", o.left.value, o.right.value);
            },
            [](const SelectWith& w) -> std::string {
              std::string values;
              for (const ProceduralVarId var : w.values) {
                if (!values.empty()) values += ", ";
                values += std::format("ProceduralVar[{}]", var.value);
              }
              return std::format(
                  "Select[{}] with values=({}) Expr[{}]", w.candidates.value,
                  values, w.filter.value);
            },
            [](const SelectSet& s) -> std::string {
              return std::format("set Expr[{}]", s.tuples.value);
            }},
        select);
  }

  void DumpCovergroup(
      CovergroupId id, std::string_view name,
      const StructuralScope& declaring) {
    const CovergroupDecl& c = CodeOf(declaring, id);
    const StructuralScope* outer = std::exchange(own_scope_, &declaring);
    Line(std::format("{} covergroup \"{}\"", FormatCovergroupId(id), name));
    Indent();
    const PublishedCovergroup& published = unit_->covergroups.Published(id);
    if (published.instance_scope.has_value()) {
      Line(
          std::format(
              "Belongs to: the instance of {}",
              support::DisplayOf(*published.instance_scope)));
    }
    const auto vars = [](const std::vector<CovergroupFormal>& listed) {
      std::string text;
      for (const CovergroupFormal& formal : listed) {
        if (!text.empty()) text += ", ";
        text += std::format(
            "{} ProceduralVar[{}]", FormatParamDirection(formal.direction),
            formal.var.value);
      }
      return text;
    };
    Line(std::format("Formals: [{}]", vars(c.formals)));
    if (!c.sample_formals.empty()) {
      Line(std::format("SampleFormals: [{}]", vars(c.sample_formals)));
    }
    if (c.embedding.has_value()) {
      Line(std::format("Embedding: ProceduralVar[{}]", c.embedding->value));
    }
    if (c.base.has_value()) {
      Line(
          std::format(
              "Extends: {} {}", FormatCovergroupId(*c.base),
              FormatDeclarer(c.base_declarer)));
    }
    std::visit(
        Overloaded{
            [&](const SampledByCall&) { Line("Sampled: by call"); },
            [&](const SampledOnEvent& e) {
              Line(
                  std::format(
                      "Sampled: on event of {} entries",
                      e.event.entries.size()));
            },
            [&](const SampledAtBlocks& b) {
              Line(std::format("Sampled: at {} block events", b.events.size()));
            },
            [&](const NeverSampled&) { Line("Sampled: never"); }},
        c.sampling);
    DumpOptions(c.options);
    for (const Coverpoint& point : c.coverpoints) {
      Line(
          std::format(
              "coverpoint \"{}\"{}{}{}", point.name,
              point.expression.has_value()
                  ? std::format(" : Expr[{}]", point.expression->value)
                  : std::string{},
              FormatGuard(point.iff),
              point.replaces.has_value()
                  ? " replaces " + FormatCoverpoint(*point.replaces)
                  : std::string{}));
      Indent();
      DumpOptions(point.options);
      for (const BinConstruct& bin : point.bins) DumpBinConstruct(bin);
      Dedent();
    }
    for (const Cross& cross : c.crosses) {
      std::string targets;
      for (const CoverpointRef& target : cross.targets) {
        if (!targets.empty()) targets += ", ";
        targets += FormatCoverpoint(target);
      }
      Line(
          std::format(
              "cross \"{}\" [{}]{}{}", cross.name, targets,
              FormatGuard(cross.iff),
              cross.replaces.has_value()
                  ? " replaces " + FormatCross(*cross.replaces)
                  : std::string{}));
      Indent();
      DumpOptions(cross.options);
      for (const CrossSelectId id : cross.selects.Ids()) {
        Line(
            std::format(
                "Select[{}] {}", id.value,
                FormatSelect(cross.selects.Get(id))));
      }
      for (const CrossBin& bin : cross.bins) {
        Line(
            std::format(
                "{} \"{}\" Select[{}]{}", BinKindLabel(bin.kind), bin.name,
                bin.select.value, FormatGuard(bin.iff)));
      }
      Dedent();
    }
    DumpProceduralBodyContents(c.body, c.procedural_scopes);
    Dedent();
    own_scope_ = outer;
  }

  void DumpClass(
      ClassId id, std::string_view name, const ClassDeclaration& declared,
      const StructuralScope& declaring) {
    const ClassDecl& c = CodeOf(declaring, id);
    // A class body calls the subroutines of the scope that declares the class
    // as that scope's own -- the same reading a process of that scope gets.
    const StructuralScope* outer = std::exchange(own_scope_, &declaring);
    const std::string kind =
        declared.is_interface_class ? "interface class" : "class";
    Line(std::format("{} {} \"{}\"", FormatClassId(id), kind, name));
    Indent();
    switch (declared.run_time_classes) {
      case RunTimeClassMaker::kNone:
        break;
      case RunTimeClassMaker::kProgram:
        Line("Run-time classes: stated by the program");
        break;
      case RunTimeClassMaker::kInstance:
        Line("Run-time class: one for each instance declaring it");
        break;
    }
    if (declared.instance_scope.has_value()) {
      Line(
          std::format(
              "Declared in: the instance of {}",
              support::DisplayOf(*declared.instance_scope)));
    }
    if (declared.base.has_value()) {
      Line(std::format("Extends: {}", FormatClassId(*declared.base)));
    }
    for (const auto& impl : declared.implements) {
      Line(std::format("Implements: {}", FormatClassId(impl)));
    }
    for (const ConformingBehavior& answered : declared.conforming) {
      Line(
          std::format(
              "Conforms: {} <- {}",
              FormatClassMethod(answered.interface_behavior),
              answered.answered_by.has_value()
                  ? FormatClassMethod(*answered.answered_by)
                  : std::string{"nothing"}));
    }
    for (const DeclaredProperty& field : declared.properties) {
      Line(
          std::format(
              "{}:{}{}", field.name, FormatTypeId(field.type),
              field.copied ? "" : " not copied"));
    }
    for (const DeclaredStatic& field : declared.static_properties) {
      Line(
          std::format(
              "static {}:{}", support::DisplayOf(field.name),
              FormatTypeId(field.type)));
    }
    for (const auto& init : c.field_inits) {
      Line(
          std::format(
              "FieldInit target=Field[{}] value=Expr[{}]", init.target.value,
              init.value.value));
    }
    for (const MethodId id : c.methods.Ids()) {
      DumpSubroutine(
          "Method", id.value, c.methods.Get(id), c.procedural_scopes,
          FormatMethodDispatch(declared.methods.Get(id).dispatch));
    }
    DumpSubroutine("Constructor", 0, c.constructor, c.procedural_scopes, "");
    if (declared.base.has_value()) {
      std::string args;
      for (std::size_t i = 0; i < c.base_call.arguments.size(); ++i) {
        if (i != 0) args += ", ";
        args += std::format("Expr[{}]", c.base_call.arguments[i].value);
      }
      Line(std::format("BaseCall: ({})", args));
    }
    const RunTimeClassLinkage& linkage = c.run_time_class_linkage;
    if (linkage.base.has_value()) {
      Line(
          std::format(
              "Base run-time class: {}", FormatRunTimeClass(*linkage.base)));
    }
    for (const RunTimeClassReach& iface : linkage.local_interfaces) {
      Line(
          std::format(
              "Interface run-time class: {}", FormatRunTimeClass(iface)));
    }
    for (const ResolvedStaticId id : c.resolved.statics.Ids()) {
      const DeclaredStatic& resolved = c.resolved.statics.Get(id);
      Line(
          std::format(
              "ResolvedStatic[{}]: \"{}\" type={}", id.value,
              support::DisplayOf(resolved.name), FormatTypeId(resolved.type)));
    }
    for (const ResolvedMethodId id : c.resolved.methods.Ids()) {
      const ResolvedMethod& resolved = c.resolved.methods.Get(id);
      const CalleeInterface& interface = resolved.prototype.interface;
      std::string formals;
      for (std::size_t i = 0; i < interface.params.size(); ++i) {
        const CalleeParam& param = interface.params[i];
        formals += std::format(
            "{}{} {}", i == 0 ? "" : ", ",
            FormatParamDirection(param.direction), FormatTypeId(param.type));
        if (resolved.defaults[i].has_value()) {
          formals += std::format(
              " default=ResolvedMethod[{}]", resolved.defaults[i]->value);
        }
      }
      Line(
          std::format(
              "ResolvedMethod[{}]: {} \"{}\"({}) -> {}{}", id.value,
              SubroutineKindName(interface.kind), resolved.prototype.name,
              formals, FormatTypeId(resolved.prototype.result_type),
              FormatLead(resolved.lead)));
    }
    Dedent();
    own_scope_ = outer;
  }

  static auto FormatDeclarer(const std::optional<DeclarerReach>& reach)
      -> std::string {
    if (!reach.has_value()) return "declarer=none";
    return std::visit(
        Overloaded{
            [](const InstanceReach& instance) {
              return std::format("declarer={}", FormatInstanceReach(instance));
            },
            [](const RunTimeClassReach& cls) {
              return std::format("declarer={}", FormatRunTimeClass(cls));
            }},
        *reach);
  }

  static auto FormatRunTimeClassOf(
      const std::optional<RunTimeClassReach>& reach) -> std::string {
    if (!reach.has_value()) return "run_time_class=none";
    return std::format("run_time_class={}", FormatRunTimeClass(*reach));
  }

  // Where a covergroup member is reached: through an instance, or through the
  // type where no instance is named, and on one of its items where one is.
  static auto FormatCovergroupReach(
      const CovergroupReceiver& receiver,
      const std::optional<CoverageItemRef>& item) -> std::string {
    std::string reach = std::visit(
        Overloaded{
            [](const CovergroupInstanceReceiver& r) {
              return std::format("instance=Expr[{}]", r.instance.value);
            },
            [](const CovergroupTypeReceiver& r) {
              return std::format("type {}", FormatDeclarer(r.declarer));
            }},
        receiver);
    if (item.has_value()) {
      reach += std::format(" item={}", FormatCoverageItem(*item));
    }
    return reach;
  }

  static auto FormatIndices(const std::vector<std::uint32_t>& indices)
      -> std::string {
    std::string out;
    for (const auto index : indices) {
      out += std::format("[{}]", index);
    }
    return out;
  }

  static auto FormatPublication(const ScopePublication& published)
      -> std::string {
    std::string positions;
    const auto add = [&](std::string position) {
      if (!positions.empty()) positions += ", ";
      positions += position;
    };
    add(std::format(
        "as \"{}\"", support::DisplayOf(published.signature.class_path)));
    for (const PublishedDecl& decl : published.members) {
      add(std::visit(
          Overloaded{
              [](const StructuralDataObjectId& id) {
                return std::format("StructuralDataObject[{}]", id.value);
              },
              [&](const CovergroupBlockEvent& event) {
                return std::format(
                    "BlockEvent of {}", FormatCovergroupId(event.covergroup));
              },
              [](const InstanceMemberId& id) {
                return std::format("InstanceMember[{}]", id.value);
              },
              [](const InterfacePortId& id) {
                return std::format("InterfacePort[{}]", id.value);
              }},
          decl));
    }
    for (const GenerateId id : published.loops) {
      add(std::format("Generate[{}]", id.value));
    }
    for (const GenerateId id : published.choices) {
      add(std::format("Generate[{}]", id.value));
    }
    for (const ProceduralScopeId id : published.disable_targets) {
      add(std::format("DisableTarget[ProceduralScope[{}]]", id.value));
    }
    for (const PublishedCallableDecl& callable : published.callables) {
      add(std::visit(
          Overloaded{
              [](const StructuralSubroutineId id) {
                return std::format(
                    "Method[StructuralSubroutine[{}]]", id.value);
              },
              [](const ClockingOutputLanding& landing) {
                return std::format(
                    "Method[ClockingBlock[{}].clockvar[{}] landing]",
                    landing.block.value, landing.clockvar.value);
              }},
          callable));
    }
    return positions;
  }

  static auto FormatPublishedScopeRef(const PublishedScopeRef& published)
      -> std::string {
    return std::visit(
        Overloaded{
            [&](const PublishedMemberRef& member) {
              return std::format(
                  "{}.member[{}]", FormatScopeClassId(member.scope_class),
                  member.member.value);
            },
            [&](const PublishedGenerateLoopRef& loop) {
              return std::format(
                  "{}.loop[{}][Expr[{}]] as {}",
                  FormatScopeClassId(loop.scope_class), loop.loop.value,
                  loop.position.value, FormatScopeClassId(loop.result_class));
            },
            [&](const PublishedGenerateBlockRef& block) {
              return std::format(
                  "{}.choice[{}] as {}", FormatScopeClassId(block.scope_class),
                  block.choice.value, FormatScopeClassId(block.result_class));
            },
        },
        published);
  }

  static auto FormatSelectionChoice(
      const BlocksChoose& chosen, SelectionChoiceId at) -> std::string;

  static auto FormatSelectionBranch(
      const BlocksChoose& chosen, const SelectionBranch& branch)
      -> std::string {
    return std::visit(
        Overloaded{
            [](const NothingStands&) { return std::string{"-"}; },
            [](const AlternativeStands& stands) {
              return std::format("alt{}", stands.position);
            },
            [&](SelectionChoiceId nested) {
              return FormatSelectionChoice(chosen, nested);
            },
        },
        branch);
  }

  static auto FormatRouteWalk(
      const RouteBase& base, const std::vector<PathStep>& steps)
      -> std::string {
    std::string out = std::visit(
        Overloaded{
            [](const InUnitBase& b) {
              return std::format("self^{}", b.hops.value);
            },
            [&](const EnclosingScopeBase& b) {
              return std::format(
                  "enclosing {} past {}", FormatScopeClassId(b.scope_class),
                  b.passed.value);
            }},
        base);
    for (const PathStep& step : steps) {
      const std::string names = std::visit(
          Overloaded{
              [](InstanceMemberId id) {
                return std::format("InstanceMember[{}]", id.value);
              },
              [](const InterfacePortId& port) {
                return std::format("InterfacePort[{}]", port.value);
              },
              [&](const PublishedScopeRef& published) {
                return FormatPublishedScopeRef(published);
              }},
          step.names);
      out += std::format(" . {}{}", names, FormatIndices(step.selects));
    }
    return out;
  }

  static auto FormatLeaf(const DataLeaf& leaf) -> std::string {
    const std::string at = std::visit(
        Overloaded{
            [](const StructuralDataObjectLeaf& l) {
              return std::format(" . StructuralDataObject[{}]", l.object.value);
            },
            [&](const PublishedMemberLeaf& l) {
              return std::format(
                  " . {}.member[{}]", FormatScopeClassId(l.scope_class),
                  l.member.value);
            }},
        leaf);
    const DataCell cell = CellOf(leaf);
    return std::format(
        "{} : {}{}", at, FormatTypeId(cell.type),
        FormatPublishedStorage(cell.storage));
  }

  static auto FormatLeaf(const ScopeLeaf& leaf) -> std::string {
    return std::format(" : {} object", FormatTypeId(leaf.type));
  }

  static auto FormatLeaf(const DisableLeaf& leaf) -> std::string {
    return std::visit(
        Overloaded{
            [](const DisableTargetLeaf& l) {
              return std::format(
                  " . ProceduralScope[{}] : disable target", l.scope.value);
            },
            [&](const PublishedDisableTargetLeaf& l) {
              return std::format(
                  " . {}.disable_target[{}]", FormatScopeClassId(l.scope_class),
                  l.target.value);
            }},
        leaf);
  }

  template <typename Leaf>
  static auto FormatRoute(const Route<Leaf>& r) -> std::string {
    return FormatRouteWalk(r.base, r.steps) + FormatLeaf(r.leaf);
  }

  static auto FormatRoute(const ViewPlaceRoute& r) -> std::string {
    std::string routes;
    for (const RoutedValueRef& part : r.parts) {
      routes += std::format(" RoutedValueRef[{}]", part.id.value);
    }
    return std::format(
        "{}.view[{}].name[{}]{}", FormatScopeClassId(r.scope_class),
        r.name.modport.value, r.name.port.value, routes);
  }

  template <typename Walk, typename Id, typename Hash>
  void DumpTable(
      std::string_view label, const base::Interner<Walk, Id, Hash>& table) {
    for (const Id id : table.Ids()) {
      Line(
          std::format(
              "{}[{}] {}", label, id.value, FormatRoute(table.Get(id))));
    }
  }

  void DumpScope(const StructuralScope& s) {
    const StructuralScope* outer = std::exchange(own_scope_, &s);
    Line("Scope:");
    Indent();
    for (const StructuralDataObjectId id : s.structural_data_objects.Ids()) {
      const auto& v = s.structural_data_objects.Get(id);
      Line(
          std::format(
              "StructuralDataObject[{}] \"{}\" : {}{}{}{}", id.value, v.name,
              FormatTypeId(v.type), FormatStructuralDataObject(v),
              v.lexical_scope.has_value()
                  ? std::format(
                        " lexical_scope=ProceduralScope[{}]",
                        v.lexical_scope->value)
                  : std::string{},
              v.may_be_taken_over ? " may-be-taken-over" : ""));
    }
    for (const InterfacePortId id : s.interface_ports.Ids()) {
      const auto& port = s.interface_ports.Get(id);
      std::string array_suffix;
      for (const UnpackedRange& dim : port.array_dims) {
        array_suffix += std::format("[{}:{}]", dim.left, dim.right);
      }
      Line(
          std::format(
              "InterfacePort[{}] \"{}\"{}", id.value, port.name, array_suffix));
    }
    if (s.published.has_value()) {
      Line(std::format("Published: {}", FormatPublication(*s.published)));
    }
    Line(std::format("ElaborationConstants: {}", s.elaboration_constant_count));
    for (const PerObjectIndexId id : s.per_object_indices.Ids()) {
      Line(
          std::format(
              "PerObjectIndex[{}] = Expr[{}]", id.value,
              s.per_object_indices.Get(id).value));
    }
    for (const DerivedPartId id : s.derived_parts.Ids()) {
      Line(
          std::format(
              "DerivedPart[{}] {}", id.value,
              FormatDerivedPart(s.derived_parts.Get(id))));
    }
    for (const DerivedPositionId id : s.derived_positions.Ids()) {
      const DerivedPosition& position = s.derived_positions.Get(id);
      Line(
          std::format(
              "DerivedPosition[{}] = DerivedPart[{}].{}", id.value,
              position.part.value, FormatPartNumber(position.number)));
    }
    for (const StructuralSubroutineId id : s.structural_subroutines.Ids()) {
      DumpSubroutine(
          "StructuralSubroutine", id.value, s.structural_subroutines.Get(id),
          s.procedural_scopes, "");
    }
    for (const ExternDefinition& defined : s.extern_definitions) {
      Line(
          std::format(
              "ExternDefinition StructuralSubroutine[{}] defines "
              "{}.extern[{}] on RoutedObjectRef[{}]",
              defined.definition.value, FormatScopeClassId(defined.scope_class),
              defined.of.value, defined.target.id.value));
    }
    for (const ForeignExportDecl& exported : s.foreign_exports) {
      Line(
          std::format(
              R"(ForeignExport StructuralSubroutine[{}] c_name="{}" ret={})",
              exported.subroutine.value, exported.foreign_name,
              support::DpiScalarAbiName(exported.ret_abi)));
      Indent();
      for (std::size_t i = 0; i < exported.params.size(); ++i) {
        Line(
            std::format(
                "Param[{}] {} {} {} : {}", i,
                support::DpiDirectionName(exported.params[i].direction),
                support::DpiRepresentationName(
                    exported.params[i].representation),
                support::DpiPassingName(exported.params[i].passing),
                FormatTypeId(exported.params[i].sv_type)));
      }
      Dedent();
    }
    DumpProceduralVars(s.code);
    DumpExprs(s.code);
    for (const std::string& name : s.declared_classes) {
      Line(std::format("DeclaredClass '{}'", name));
    }
    for (const ForeignImportId id : s.declared_imports) {
      Line(std::format("DeclaredImport ForeignImport[{}]", id.value));
    }
    for (const ClockingBlockId id : s.clocking_blocks.Ids()) {
      const ClockingBlockDecl& c = s.clocking_blocks.Get(id);
      Line(
          std::format(
              "ClockingBlock[{}] '{}' block_event=StructuralDataObject[{}]",
              id.value, c.name, c.block_event.value));
      Indent();
      Line(std::format("event: {}", FormatEventControl(c.event)));
      const auto delay_skew = [](const DelaySkew& skew) {
        return std::format("#Expr[{}]", skew.delay.duration.value);
      };
      for (const Clockvar& clockvar : c.clockvars) {
        std::string halves;
        if (clockvar.input.has_value()) {
          halves += std::format(
              " input sample=StructuralDataObject[{}] {}",
              clockvar.input->sample.value,
              std::visit(
                  Overloaded{
                      [](const OneStepSkew&) { return std::string{"#1step"}; },
                      delay_skew},
                  clockvar.input->skew));
        }
        if (clockvar.output.has_value()) {
          halves += std::format(
              " output {} driving=StructuralDataObject[{}] {}",
              std::visit(
                  Overloaded{
                      [](const NoSkew&) { return std::string{"no skew"}; },
                      delay_skew,
                      [](const EdgeSkew& skew) {
                        return std::format(
                            "edge {}{}", FormatEventEdge(skew.edge),
                            skew.delay.has_value()
                                ? std::format(
                                      " #Expr[{}]", skew.delay->duration.value)
                                : std::string{});
                      }},
                  clockvar.output->skew),
              clockvar.output->driving.value,
              std::visit(
                  Overloaded{
                      [&](const NetSignal& nets) {
                        return std::format(
                            "onto nets from Expr[{}] writes={}",
                            nets.driving.value,
                            FormatSensitivityList(nets.writes));
                      },
                      [](const VariableSignal&) {
                        return std::string{"onto its variable at pass end"};
                      }},
                  clockvar.output->signal));
        }
        Line(
            std::format(
                "clockvar '{}' signal=Expr[{}]{}", clockvar.name,
                clockvar.signal.value, halves));
      }
      Dedent();
    }
    for (const ConcurrentAssertionId id : s.concurrent_assertions.Ids()) {
      DumpConcurrentAssertion(
          id, s.concurrent_assertions.Get(id), s.procedural_scopes);
    }
    for (const auto& p : s.processes) {
      DumpProcess(p, s.procedural_scopes);
    }
    for (const auto& ca : s.continuous_assigns) {
      DumpContinuousAssign(ca);
    }
    for (const auto& gate : s.gate_instances) {
      DumpGateInstance(gate);
    }
    for (const auto& g : s.generates) {
      DumpGenerate(g);
    }
    for (const InstanceMemberId id : s.instance_members.Ids()) {
      const auto& im = s.instance_members.Get(id);
      std::string array_suffix;
      for (const UnpackedRange& dim : im.array_dims) {
        array_suffix += std::format("[{}:{}]", dim.left, dim.right);
      }
      std::string alternatives;
      for (const InstanceAlternative& alternative : im.alternatives) {
        alternatives += std::format(
            "{}{}", alternatives.empty() ? "" : " | ",
            FormatAssignments(alternative.assignments));
      }
      std::string taken;
      if (im.alternatives.size() > 1) {
        for (const std::uint32_t alternative : im.taken) {
          taken +=
              std::format("{}{}", taken.empty() ? " taken(" : ",", alternative);
        }
        taken += ')';
      }
      Line(
          std::format(
              "InstanceMember[{}] \"{}\"{} : {}{}", id.value, im.instance_name,
              array_suffix, alternatives, taken));
    }
    DumpTable("RoutedValueRef", s.routes.values);
    DumpTable("RoutedViewPlaceRef", s.routes.view_places);
    DumpTable("RoutedObjectRef", s.routes.objects);
    DumpTable("RoutedDisableTargetRef", s.routes.disable_targets);
    for (const RunTimeClassSlotId id : s.routes.run_time_classes.Ids()) {
      const ScopeRunTimeClassSlot& slot = s.routes.run_time_classes.Get(id);
      std::string instances;
      for (const InstanceReach& reach : slot.instances) {
        instances += std::format(
            "{}{}", instances.empty() ? "" : ", ", FormatInstanceReach(reach));
      }
      Line(
          std::format(
              "RunTimeClass[{}]: {} on instances ({})", id.value,
              slot.pattern.has_value() ? FormatRunTimeClass(*slot.pattern)
                                       : FormatClassId(slot.cls),
              instances));
    }
    for (const PortConnectionId id : s.port_connections.Ids()) {
      const auto& pc = s.port_connections.Get(id);
      const std::string body = std::visit(
          Overloaded{
              [&](const DataPortConnection& d) -> std::string {
                const std::string_view direction =
                    support::PortDirectionKeyword(d.direction);
                const std::string endpoint = std::visit(
                    Overloaded{
                        [](const PortCellEndpoint& c) -> std::string {
                          return std::format("cell=Expr[{}]", c.cell.value);
                        },
                        [&](const ValueRoute& r) -> std::string {
                          return std::format("alias_to:{}", FormatRoute(r));
                        }},
                    d.endpoint);
                return std::visit(
                    Overloaded{
                        [&](ExprId peer) -> std::string {
                          return std::format(
                              "{} {} peer=Expr[{}] writes={}", direction,
                              endpoint, peer.value,
                              FormatSensitivityList(d.writes));
                        },
                        [&](const LeftUnconnected& left) -> std::string {
                          return std::format(
                              "{} {} unconnected{} writes={}", direction,
                              endpoint, PullLabel(left.pull),
                              FormatSensitivityList(d.writes));
                        }},
                    d.peer);
              },
              [&](const InterfacePortConnection& i) -> std::string {
                std::string peers;
                for (const ObjectRoute& peer : i.peers) {
                  if (!peers.empty()) peers += ", ";
                  peers += FormatRoute(peer);
                }
                return std::format(
                    "interface bind_to:{} peers:[{}]", FormatRoute(i.endpoint),
                    peers);
              }},
          pc.kind);
      Line(std::format("PortConnection[{}] {}", id.value, body));
    }
    for (const NetJoin& join : s.net_joins) {
      std::string sides;
      for (const ExprId side : join.sides) {
        if (!sides.empty()) sides += " = ";
        sides += std::format("Expr[{}]", side.value);
      }
      Line(std::format("NetJoin {}", sides));
    }
    Dedent();
    own_scope_ = outer;
  }

  void DumpSubroutine(
      std::string_view label, std::size_t index, const SubroutineDecl& d,
      const base::Registry<ProceduralScopeDecl, ProceduralScopeId>& scopes,
      std::string_view dispatch) {
    std::string flags{dispatch};
    if (!d.root_stmt.has_value()) flags += " prototype";
    if (d.track_caller) flags += " track_caller";
    if (d.result_direction != ParamDirection::kInput) {
      flags += std::format(
          " result-as={}", FormatParamDirection(d.result_direction));
    }
    Line(
        std::format(
            "{}[{}] {} \"{}\" : {}{}", label, index, SubroutineKindName(d.kind),
            d.name, FormatTypeId(d.result_type), flags));
    Indent();
    const auto format_variable = [&](const SubroutineVariable& variable) {
      return std::visit(
          Overloaded{
              [](ProceduralVarId var) {
                return std::format("ProceduralVar[{}]", var.value);
              },
              [](const RoutedValueRef& routed) {
                return std::format("RoutedValueRef[{}]", routed.id.value);
              },
              [&](const NamespaceValueRef& kept) {
                return FormatNamespaceValue(kept);
              }},
          variable);
    };
    for (std::size_t i = 0; i < d.params.size(); ++i) {
      const auto& param = d.params[i];
      Line(
          std::format(
              "Param[{}] {} var={}", i, FormatParamDirection(param.direction),
              format_variable(param.variable)));
    }
    if (d.result_var.has_value()) {
      Line(std::format("Result var={}", format_variable(*d.result_var)));
    }
    Line(FormatSummary(d.summary));
    // A pure virtual method is a prototype with no implementation (LRM 8.21):
    // its formals and the scope owning them are real declarations, but there
    // is no statement tree behind the signature to walk.
    if (d.root_stmt.has_value()) {
      DumpProceduralBody(d.body, *d.root_stmt, scopes);
    } else {
      DumpProceduralDeclarations(d.body, scopes);
    }
    Dedent();
  }

  void DumpNamespaceDefinition(const NamespaceDefinition& definition) {
    Line(std::format("Defines {}:", FormatNamespaceId(definition.entry)));
    Indent();
    for (const NamespaceVariableId id : definition.variables.Ids()) {
      if (!definition.variables.IsDefined(id)) {
        Line(std::format("Variable[{}] undefined", id.value));
        continue;
      }
      Line(
          std::format(
              "Variable[{}] = StructuralDataObject[{}]", id.value,
              definition.variables.Get(id).value));
    }
    for (const NamespaceSubroutineId id : definition.subroutines.Ids()) {
      Line(
          std::format(
              "Subroutine[{}] = StructuralSubroutine[{}]", id.value,
              definition.subroutines.Get(id).value));
    }
    Dedent();
  }

  void DumpForeignImport(std::size_t index, const ForeignImportDecl& fi) {
    Line(
        std::format(
            R"(ForeignImport[{}] function "{}" c_name="{}"{} ret={})", index,
            fi.name, fi.foreign_name, fi.is_pure ? " pure" : "",
            support::DpiScalarAbiName(fi.ret_abi)));
    Indent();
    for (std::size_t i = 0; i < fi.params.size(); ++i) {
      Line(
          std::format(
              "Param[{}] {} {} {} : {}", i,
              support::DpiDirectionName(fi.params[i].direction),
              support::DpiRepresentationName(fi.params[i].representation),
              support::DpiPassingName(fi.params[i].passing),
              FormatTypeId(fi.params[i].sv_type)));
    }
    Dedent();
  }

  [[nodiscard]] static auto FormatParamDirection(ParamDirection dir)
      -> std::string_view {
    switch (dir) {
      case ParamDirection::kInput:
        return "input";
      case ParamDirection::kOutput:
        return "output";
      case ParamDirection::kInOut:
        return "inout";
      case ParamDirection::kRef:
        return "ref";
      case ParamDirection::kConstRef:
        return "const ref";
    }
    throw InternalError("FormatParamDirection: unknown hir::ParamDirection");
  }

  void DumpProcess(
      const Process& p,
      const base::Registry<ProceduralScopeDecl, ProceduralScopeId>& scopes) {
    std::visit(
        Overloaded{
            [&](const InitialProcess& initial) {
              Line(
                  std::format(
                      "Process (Initial) {}", FormatSummary(initial.summary)));
            },
            [&](const FinalProcess&) { Line("Process (Final)"); },
            [&](const AlwaysProcess& always) {
              Line(
                  std::format(
                      "Process (Always) {}", FormatSummary(always.summary)));
            },
            [&](const AlwaysFfProcess& always_ff) {
              Line(
                  std::format(
                      "Process (AlwaysFf) {}",
                      FormatSummary(always_ff.summary)));
            },
            [&](const AlwaysCombProcess& comb) {
              Line(
                  std::format(
                      "Process (AlwaysComb{}) implicit {}",
                      comb.assertion.has_value() ? " of an assertion" : "",
                      FormatSummary(comb.summary)));
            },
            [&](const AlwaysLatchProcess& latch) {
              Line(
                  std::format(
                      "Process (AlwaysLatch) implicit {}",
                      FormatSummary(latch.summary)));
            }},
        p.kind);
    Indent();
    DumpProceduralBody(p.body, p.root_stmt, scopes);
    Dedent();
  }

  void DumpProceduralVars(const ExpressionArenas& code) {
    if (code.procedural_vars.empty()) return;
    Line("ProceduralVars:");
    Indent();
    for (const ProceduralVarId id : code.procedural_vars.Ids()) {
      const auto& lv = code.procedural_vars.Get(id);
      Line(
          std::format(
              "ProceduralVar[{}]{} : {}{}{}{}", id.value, FormatName(lv.name),
              FormatTypeId(lv.type),
              lv.lifetime_extended ? " lifetime-extended" : "",
              lv.observed ? " observed" : "",
              lv.init.has_value()
                  ? std::format(" init=Expr[{}]", lv.init->value)
                  : ""));
    }
    Dedent();
  }

  // The expressions of `code`, each followed by the constraints it states where
  // it is a call of `randomize()` that states some, and its patterns. A pattern
  // tree is reached by id from the clause or case item that names its root, so
  // that arena is dumped whole rather than inline at the reference.
  void DumpExprs(const ExpressionArenas& code) {
    if (!code.exprs.empty()) {
      Line("Exprs:");
      Indent();
      for (const ExprId id : code.exprs.Ids()) {
        const Expr& expr = code.exprs.Get(id);
        Line(std::format("Expr[{}] {}", id.value, FormatExpr(expr)));
        if (const auto* call = std::get_if<RandomizeExpr>(&expr.data);
            call != nullptr && call->with.has_value()) {
          Indent();
          DumpConstraint(code, *call->with);
          Dedent();
        }
      }
      Dedent();
    }
    if (!code.patterns.empty()) {
      Line("Patterns:");
      Indent();
      for (const PatternId id : code.patterns.Ids()) {
        Line(
            std::format(
                "Pattern[{}] {}", id.value,
                FormatPattern(code.patterns.Get(id))));
      }
      Dedent();
    }
  }

  // One arena holds the scopes of every body in a structural scope or class,
  // while the scopes of a single body form a tree under that body's root.
  // Descending from the root is what separates one body's scopes from its
  // peers', so the tree is walked instead of the arena being listed flat.
  void DumpProceduralScope(
      const base::Registry<ProceduralScopeDecl, ProceduralScopeId>& scopes,
      ProceduralScopeId id) {
    const auto& s = scopes.Get(id);
    std::string declares;
    for (std::size_t i = 0; i < s.declarations.size(); ++i) {
      declares += i == 0 ? " declares=(" : ", ";
      declares += std::format("ProceduralVar[{}]", s.declarations[i].value);
    }
    if (!s.declarations.empty()) declares += ")";
    for (std::size_t i = 0; i < s.controlled_assertions.size(); ++i) {
      declares += i == 0 ? " controls=(" : ", ";
      declares += std::format(
          "ControlledAssertion[{}]", s.controlled_assertions[i].value);
    }
    if (!s.controlled_assertions.empty()) declares += ")";
    Line(
        std::format(
            "ProceduralScope[{}] {}{}{}", id.value,
            ProceduralScopeKindLabel(s.kind), FormatName(s.source_name),
            declares));
    Indent();
    for (const ProceduralScopeId child : s.child_scopes) {
      DumpProceduralScope(scopes, child);
    }
    Dedent();
  }

  // What an assertion control task selects a statement by (LRM 20.11, Tables
  // 20-6 and 20-7).
  static auto AssertionTypeLabel(support::AssertionType type)
      -> std::string_view {
    switch (type) {
      case support::AssertionType::kConcurrent:
        return "concurrent";
      case support::AssertionType::kSimpleImmediate:
        return "simple-immediate";
      case support::AssertionType::kObservedDeferredImmediate:
        return "observed-deferred";
      case support::AssertionType::kFinalDeferredImmediate:
        return "final-deferred";
      case support::AssertionType::kExpect:
        return "expect";
      case support::AssertionType::kUnique:
        return "unique";
      case support::AssertionType::kUnique0:
        return "unique0";
      case support::AssertionType::kPriority:
        return "priority";
    }
    throw InternalError("HirDumper::AssertionTypeLabel: unknown type");
  }

  static auto DirectiveLabel(
      std::optional<support::AssertionDirectiveType> directive)
      -> std::string_view {
    if (!directive.has_value()) return "";
    switch (*directive) {
      case support::AssertionDirectiveType::kAssert:
        return " assert";
      case support::AssertionDirectiveType::kCover:
        return " cover";
      case support::AssertionDirectiveType::kAssume:
        return " assume";
    }
    throw InternalError("HirDumper::DirectiveLabel: unknown directive");
  }

  void DumpControlledAssertions(const ProceduralBody& body) {
    for (const ControlledAssertionId id : body.controlled_assertions.Ids()) {
      const ControlledAssertionDecl& decl = body.controlled_assertions.Get(id);
      Line(
          std::format(
              "ControlledAssertion[{}] {}{} '{}'", id.value,
              AssertionTypeLabel(decl.type), DirectiveLabel(decl.directive),
              decl.name));
    }
  }

  void DumpProceduralDeclarations(
      const ProceduralBody& body,
      const base::Registry<ProceduralScopeDecl, ProceduralScopeId>& scopes) {
    DumpProceduralVars(body.code);
    if (!body.controlled_assertions.empty()) {
      Line("ControlledAssertions:");
      Indent();
      DumpControlledAssertions(body);
      Dedent();
    }
    if (!body.sequence_instantiations.empty()) {
      Line("SequenceInstantiations:");
      Indent();
      DumpSequenceInstantiations(body);
      Dedent();
    }
    if (!body.property_instantiations.empty()) {
      Line("PropertyInstantiations:");
      Indent();
      DumpPropertyInstantiations(body);
      Dedent();
    }
    Line("ProceduralScopes:");
    Indent();
    DumpProceduralScope(scopes, body.root_scope);
    Dedent();
  }

  // Everything a body holds except where execution enters it, which the two
  // callers answer differently: a procedure runs its root statement, and a
  // concurrent assertion's action body is entered at whichever arm an outcome
  // selects.
  void DumpProceduralBodyContents(
      const ProceduralBody& body,
      const base::Registry<ProceduralScopeDecl, ProceduralScopeId>& scopes) {
    DumpProceduralDeclarations(body, scopes);
    DumpExprs(body.code);
  }

  void DumpProceduralBody(
      const ProceduralBody& body, StmtId root_stmt,
      const base::Registry<ProceduralScopeDecl, ProceduralScopeId>& scopes) {
    DumpProceduralBodyContents(body, scopes);
    DumpStmt(body, root_stmt);
  }

  void DumpConcurrentAssertion(
      ConcurrentAssertionId id, const ConcurrentAssertionDecl& decl,
      const base::Registry<ProceduralScopeDecl, ProceduralScopeId>& scopes) {
    Line(
        std::format(
            "ConcurrentAssertion[{}] standing=ProceduralScope[{}]", id.value,
            decl.standing_scope.value));
    Indent();
    DumpProceduralBodyContents(decl.action, scopes);
    std::visit(
        Overloaded{
            [&](const ConcurrentAssertStmt& a) {
              Line(std::format("{} property", DirectiveName(a.directive)));
              Indent();
              DumpPropertySpec(decl.action, a.spec);
              DumpActionBlock(decl.action, "pass", a.pass_stmt);
              DumpActionBlock(decl.action, "fail", a.fail_stmt);
              Dedent();
            },
            [&](const ConcurrentCoverStmt& c) {
              Line("cover property");
              Indent();
              DumpPropertySpec(decl.action, c.spec);
              DumpActionBlock(decl.action, "pass", c.pass_stmt);
              Dedent();
            }},
        decl.assertion);
    Dedent();
  }

  static auto FormatDelay3(const std::optional<Delay3>& delay) -> std::string {
    if (!delay.has_value()) return {};
    return std::visit(
        Overloaded{
            [](const SingleDelay& d) {
              return std::format(" delay=Expr[{}]", d.amount.value);
            },
            [](const RiseFallDelay& d) {
              return std::format(
                  " delay=(rise Expr[{}], fall Expr[{}])", d.rise.value,
                  d.fall.value);
            },
            [](const RiseFallTurnOffDelay& d) {
              return std::format(
                  " delay=(rise Expr[{}], fall Expr[{}], turn-off Expr[{}])",
                  d.rise.value, d.fall.value, d.turn_off.value);
            }},
        *delay);
  }

  static auto FormatDriveStrength(support::DriveStrength strength)
      -> std::string {
    return std::format(
        "strength=({}0, {}1)", StrengthLevelLabel(strength.strength0),
        StrengthLevelLabel(strength.strength1));
  }

  void DumpStaticPrefixes(
      std::string_view label, std::span<const StaticPrefix> list) {
    if (list.empty()) return;
    Indent();
    Line(std::format("{}:", label));
    Indent();
    for (const auto& r : list) {
      Line(FormatStaticPrefix(r));
    }
    Dedent();
    Dedent();
  }

  void DumpContinuousAssign(const ContinuousAssign& ca) {
    Line(
        std::format(
            "ContinuousAssign lhs=Expr[{}] rhs=Expr[{}] {}{}", ca.lhs.value,
            ca.rhs.value, FormatDriveStrength(ca.strength),
            FormatDelay3(ca.delay)));
    DumpStaticPrefixes("SensitivityList", ca.sensitivity_list);
    DumpStaticPrefixes("Writes", ca.writes);
  }

  void DumpGateInstance(const GateInstance& gate) {
    std::vector<const GateOutput*> outputs;
    const std::string terminals = std::visit(
        Overloaded{
            [&](const NInputGate& g) {
              outputs.push_back(&g.output);
              return std::format(
                  "output=Expr[{}] inputs=({})", g.output.target.value,
                  FormatExprIds(g.inputs));
            },
            [&](const NOutputGate& g) {
              std::vector<ExprId> targets;
              for (const GateOutput& output : g.outputs) {
                outputs.push_back(&output);
                targets.push_back(output.target);
              }
              return std::format(
                  "outputs=({}) input=Expr[{}]", FormatExprIds(targets),
                  g.input.value);
            },
            [&](const EnableGate& g) {
              outputs.push_back(&g.output);
              return std::format(
                  "output=Expr[{}] data=Expr[{}] control=Expr[{}]",
                  g.output.target.value, g.data.value, g.control.value);
            },
            [&](const PullGate& g) {
              outputs.push_back(&g.output);
              return std::format("output=Expr[{}]", g.output.target.value);
            }},
        gate.kind);
    Line(
        std::format(
            "GateInstance {} '{}' {} {}{}", KeywordOf(gate.kind), gate.name,
            terminals, FormatDriveStrength(gate.strength),
            FormatDelay3(gate.delay)));
    DumpStaticPrefixes("SensitivityList", gate.sensitivity_list);
    for (const GateOutput* output : outputs) {
      DumpStaticPrefixes(
          std::format("Writes of Expr[{}]", output->target.value),
          output->writes);
    }
  }

  void DumpVarDeclStmtNode(StmtId id, const VarDeclStmt& v) {
    Line(
        std::format(
            "Stmt[{}] VarDeclStmt var=ProceduralVar[{}]", id.value,
            v.var.value));
  }

  void DumpExprStmtNode(const ProceduralBody& p, StmtId id, const ExprStmt& e) {
    Line(
        std::format("Stmt[{}] ExprStmt expr=Expr[{}]", id.value, e.expr.value));
    Indent();
    Line(std::format("Expr[{}] {}", e.expr.value, FormatProcExpr(p, e.expr)));
    Dedent();
  }

  void DumpBlockStmtNode(
      const ProceduralBody& p, StmtId id, const BlockStmt& b) {
    Line(
        std::format(
            "Stmt[{}] BlockStmt (count={}) scope=ProceduralScope[{}]", id.value,
            b.statements.size(), b.scope.value));
    Indent();
    for (const auto child : b.statements) {
      DumpStmt(p, child);
    }
    Dedent();
  }

  void DumpForkStmtNode(const ProceduralBody& p, StmtId id, const ForkStmt& f) {
    Line(
        std::format(
            "Stmt[{}] ForkStmt {} (declarations={}, branches={}) "
            "scope=ProceduralScope[{}]",
            id.value, ForkJoinModeLabel(f.mode), f.declarations.size(),
            f.branches.size(), f.scope.value));
    Indent();
    for (const auto declaration : f.declarations) {
      DumpStmt(p, declaration);
    }
    for (const auto branch : f.branches) {
      DumpStmt(p, branch);
    }
    Dedent();
  }

  void DumpConditionClauses(
      const ProceduralBody& p, const std::vector<ConditionClause>& clauses) {
    for (const auto& clause : clauses) {
      Line(
          std::format(
              "Expr[{}] {}", clause.expr.value,
              FormatProcExpr(p, clause.expr)));
      if (clause.pattern.has_value()) {
        Line(std::format("matches Pattern[{}]", clause.pattern->value));
      }
    }
  }

  void DumpIfStmtNode(const ProceduralBody& p, StmtId id, const IfStmt& i) {
    Line(
        std::format(
            "Stmt[{}] IfStmt{} clauses={}", id.value,
            FormatQualifiedCheck(i.check), i.conditions.size()));
    Indent();
    DumpConditionClauses(p, i.conditions);
    Line("then:");
    Indent();
    DumpStmt(p, i.then_stmt);
    Dedent();
    if (i.else_stmt.has_value()) {
      Line("else:");
      Indent();
      DumpStmt(p, *i.else_stmt);
      Dedent();
    }
    Dedent();
  }

  void DumpActionBlock(
      const ProceduralBody& p, std::string_view arm,
      std::optional<ActionStatement> action) {
    if (!action.has_value()) {
      return;
    }
    Line(std::format("{}:{}", arm, action->can_stop ? " can stop" : ""));
    Indent();
    DumpStmt(p, action->stmt);
    Dedent();
  }

  static auto DirectiveName(AssertionDirective directive) -> std::string_view {
    switch (directive) {
      case AssertionDirective::kAssert:
        return "assert";
      case AssertionDirective::kAssume:
        return "assume";
    }
    throw InternalError("DirectiveName: unknown hir::AssertionDirective");
  }

  static auto ConnectiveName(PropertyConnective connective)
      -> std::string_view {
    switch (connective) {
      case PropertyConnective::kAnd:
        return "And";
      case PropertyConnective::kOr:
        return "Or";
      case PropertyConnective::kImplies:
        return "Implies";
      case PropertyConnective::kIff:
        return "Iff";
    }
    throw InternalError("ConnectiveName: unknown hir::PropertyConnective");
  }

  static auto TimingName(AssertionTiming timing) -> std::string_view {
    switch (timing) {
      case AssertionTiming::kSimple:
        return "simple";
      case AssertionTiming::kObserved:
        return "deferred #0";
      case AssertionTiming::kFinal:
        return "deferred final";
    }
    throw InternalError("TimingName: unknown hir::AssertionTiming");
  }

  void DumpAssertStmtNode(
      const ProceduralBody& p, StmtId id, const AssertStmt& a) {
    const std::string_view directive = DirectiveName(a.directive);
    Line(
        std::format(
            "Stmt[{}] AssertStmt {} [{}] cond=Expr[{}]", id.value, directive,
            TimingName(a.timing), a.condition.value));
    Indent();
    Line(
        std::format(
            "Expr[{}] {}", a.condition.value, FormatProcExpr(p, a.condition)));
    DumpActionBlock(p, "pass", a.pass_stmt);
    DumpActionBlock(p, "fail", a.fail_stmt);
    Dedent();
  }

  void DumpCoverStmtNode(
      const ProceduralBody& p, StmtId id, const CoverStmt& c) {
    Line(
        std::format(
            "Stmt[{}] CoverStmt [{}] cond=Expr[{}]", id.value,
            TimingName(c.timing), c.condition.value));
    Indent();
    Line(
        std::format(
            "Expr[{}] {}", c.condition.value, FormatProcExpr(p, c.condition)));
    DumpActionBlock(p, "pass", c.pass_stmt);
    Dedent();
  }

  static auto FormatTickRange(const TickRange& range) -> std::string {
    if (!range.max.has_value()) {
      return std::format("[{}:$]", range.min);
    }
    if (*range.max == range.min) {
      return std::format("[{}]", range.min);
    }
    return std::format("[{}:{}]", range.min, *range.max);
  }

  static auto StrengthName(Strength strength) -> std::string_view {
    switch (strength) {
      case Strength::kWeak:
        return "weak";
      case Strength::kStrong:
        return "strong";
    }
    throw InternalError("StrengthName: unknown hir::Strength");
  }

  static auto BooleanRepetitionName(BooleanRepetition kind)
      -> std::string_view {
    switch (kind) {
      case BooleanRepetition::kGoto:
        return "Goto";
      case BooleanRepetition::kNonconsecutive:
        return "Nonconsecutive";
    }
    throw InternalError(
        "BooleanRepetitionName: unknown hir::BooleanRepetition");
  }

  static auto SequenceOperatorName(SequenceOperator op) -> std::string_view {
    switch (op) {
      case SequenceOperator::kAnd:
        return "And";
      case SequenceOperator::kIntersect:
        return "Intersect";
      case SequenceOperator::kOr:
        return "Or";
      case SequenceOperator::kWithin:
        return "Within";
    }
    throw InternalError("SequenceOperatorName: unknown hir::SequenceOperator");
  }

  static auto PropertyRangeOperatorName(PropertyRangeOperator op)
      -> std::string_view {
    switch (op) {
      case PropertyRangeOperator::kAlways:
        return "Always";
      case PropertyRangeOperator::kEventually:
        return "Eventually";
    }
    throw InternalError(
        "PropertyRangeOperatorName: unknown hir::PropertyRangeOperator");
  }

  static auto AbortName(const PropertyAbort& abort) -> std::string {
    std::string_view outcome;
    switch (abort.outcome) {
      case AbortOutcome::kAccept:
        outcome = "accept_on";
        break;
      case AbortOutcome::kReject:
        outcome = "reject_on";
        break;
    }
    return std::format("{}{}", abort.synchronous ? "sync_" : "", outcome);
  }

  void DumpSequenceExpr(const ProceduralBody& p, SequenceExprId id) {
    std::visit(
        Overloaded{
            [&](const SequenceBoolean& b) {
              Line(
                  std::format(
                      "Sequence[{}] Boolean Expr[{}] {}", id.value,
                      b.condition.value, FormatProcExpr(p, b.condition)));
            },
            [&](const SequenceDelay& d) {
              Line(
                  std::format(
                      "Sequence[{}] Delay {}", id.value,
                      FormatTickRange(d.delay)));
              Indent();
              if (d.head.has_value()) DumpSequenceExpr(p, *d.head);
              DumpSequenceExpr(p, d.tail);
              Dedent();
            },
            [&](const SequenceRepetition& r) {
              Line(
                  std::format(
                      "Sequence[{}] Repetition {}", id.value,
                      FormatTickRange(r.count)));
              Indent();
              DumpSequenceExpr(p, r.body);
              Dedent();
            },
            [&](const SequenceBooleanRepetition& r) {
              Line(
                  std::format(
                      "Sequence[{}] {}Repetition {} Expr[{}] {}", id.value,
                      BooleanRepetitionName(r.kind), FormatTickRange(r.count),
                      r.condition.value, FormatProcExpr(p, r.condition)));
            },
            [&](const SequenceBinary& b) {
              Line(
                  std::format(
                      "Sequence[{}] {}", id.value, SequenceOperatorName(b.op)));
              Indent();
              DumpSequenceExpr(p, b.lhs);
              DumpSequenceExpr(p, b.rhs);
              Dedent();
            },
            [&](const SequenceThroughout& t) {
              Line(
                  std::format(
                      "Sequence[{}] Throughout Expr[{}] {}", id.value,
                      t.condition.value, FormatProcExpr(p, t.condition)));
              Indent();
              DumpSequenceExpr(p, t.sequence);
              Dedent();
            },
            [&](const SequenceFirstMatch& f) {
              Line(std::format("Sequence[{}] FirstMatch", id.value));
              Indent();
              DumpSequenceExpr(p, f.sequence);
              Dedent();
            },
            [&](const SequenceMatchItems& m) {
              Line(std::format("Sequence[{}] MatchItems", id.value));
              Indent();
              DumpSequenceExpr(p, m.sequence);
              for (const MatchItem& item : m.items) {
                Line(
                    std::format(
                        "item{} Expr[{}] {}", item.can_stop ? " can stop" : "",
                        item.expr.value, FormatProcExpr(p, item.expr)));
              }
              Dedent();
            },
            [&](const SequenceInstance& s) {
              Line(
                  std::format(
                      "Sequence[{}] Instance of SequenceInstantiation[{}]",
                      id.value, s.instantiation.value));
              Indent();
              DumpLocalArguments(p, s.arguments);
              DumpAssertionExprs(p, "output", s.outputs);
              Dedent();
            },
            [&](const SequenceClocking& c) {
              Line(
                  std::format(
                      "Sequence[{}] Clocking Clock[{}]", id.value,
                      c.clock.value));
              Indent();
              DumpSequenceExpr(p, c.operand);
              Dedent();
            }},
        p.sequence_exprs.Get(id).data);
  }

  static auto FormatLocals(
      const ProceduralBody& p, std::span<const ProceduralVarId> locals)
      -> std::string {
    std::string text;
    for (const ProceduralVarId local : locals) {
      if (!text.empty()) text += ", ";
      text += std::format(
          "{}#{}", p.code.procedural_vars.Get(local).name.value_or(""),
          local.value);
    }
    return text;
  }

  void DumpLocalArguments(
      const ProceduralBody& p, std::span<const LocalArgument> arguments) {
    for (const LocalArgument& argument : arguments) {
      Line(
          std::format(
              "argument {}#{} = Expr[{}] {}",
              p.code.procedural_vars.Get(argument.formal).name.value_or(""),
              argument.formal.value, argument.actual.value,
              FormatProcExpr(p, argument.actual)));
    }
  }

  void DumpAssertionExprs(
      const ProceduralBody& p, std::string_view role,
      std::span<const ExprId> exprs) {
    for (const ExprId expr : exprs) {
      Line(
          std::format(
              "{} Expr[{}] {}", role, expr.value, FormatProcExpr(p, expr)));
    }
  }

  void DumpPropertyExpr(const ProceduralBody& p, PropertyExprId id) {
    std::visit(
        Overloaded{
            [&](const PropertySequence& s) {
              Line(
                  std::format(
                      "Property[{}] Sequence ({})", id.value,
                      StrengthName(s.strength)));
              Indent();
              DumpSequenceExpr(p, s.sequence);
              Dedent();
            },
            [&](const PropertyImplication& i) {
              Line(
                  std::format(
                      "Property[{}] Implication ({})", id.value,
                      i.start == ConsequentStart::kSameTick ? "|->" : "|=>"));
              Indent();
              DumpSequenceExpr(p, i.antecedent);
              DumpPropertyExpr(p, i.consequent);
              Dedent();
            },
            [&](const PropertyFollowedBy& f) {
              Line(
                  std::format(
                      "Property[{}] FollowedBy ({})", id.value,
                      f.start == ConsequentStart::kSameTick ? "#-#" : "#=#"));
              Indent();
              DumpSequenceExpr(p, f.antecedent);
              DumpPropertyExpr(p, f.consequent);
              Dedent();
            },
            [&](const PropertyNot& n) {
              Line(std::format("Property[{}] Not", id.value));
              Indent();
              DumpPropertyExpr(p, n.operand);
              Dedent();
            },
            [&](const PropertyBinary& b) {
              Line(
                  std::format(
                      "Property[{}] {}", id.value,
                      ConnectiveName(b.connective)));
              Indent();
              DumpPropertyExpr(p, b.lhs);
              DumpPropertyExpr(p, b.rhs);
              Dedent();
            },
            [&](const PropertyConditional& c) {
              Line(
                  std::format(
                      "Property[{}] If Expr[{}] {}", id.value,
                      c.condition.value, FormatProcExpr(p, c.condition)));
              Indent();
              Line("then");
              Indent();
              DumpPropertyExpr(p, c.then_property);
              Dedent();
              if (c.else_property.has_value()) {
                Line("else");
                Indent();
                DumpPropertyExpr(p, *c.else_property);
                Dedent();
              }
              Dedent();
            },
            [&](const PropertyCase& c) {
              Line(
                  std::format(
                      "Property[{}] Case Expr[{}] {}", id.value,
                      c.subject.value, FormatProcExpr(p, c.subject)));
              Indent();
              for (const PropertyCaseItem& item : c.items) {
                std::string labels;
                for (const ExprId label : item.labels) {
                  if (!labels.empty()) {
                    labels += ", ";
                  }
                  labels += FormatProcExpr(p, label);
                }
                Line(std::format("item {}", labels));
                Indent();
                DumpPropertyExpr(p, item.property);
                Dedent();
              }
              if (c.default_property.has_value()) {
                Line("default");
                Indent();
                DumpPropertyExpr(p, *c.default_property);
                Dedent();
              }
              Dedent();
            },
            [&](const PropertyNextTime& n) {
              Line(
                  std::format(
                      "Property[{}] NextTime[{}] ({})", id.value, n.count,
                      StrengthName(n.strength)));
              Indent();
              DumpPropertyExpr(p, n.operand);
              Dedent();
            },
            [&](const PropertyRange& r) {
              Line(
                  std::format(
                      "Property[{}] {}{} ({})", id.value,
                      PropertyRangeOperatorName(r.op), FormatTickRange(r.range),
                      StrengthName(r.strength)));
              Indent();
              DumpPropertyExpr(p, r.operand);
              Dedent();
            },
            [&](const PropertyUntil& u) {
              Line(
                  std::format(
                      "Property[{}] {} ({})", id.value,
                      u.overlapping ? "UntilWith" : "Until",
                      StrengthName(u.strength)));
              Indent();
              DumpPropertyExpr(p, u.lhs);
              DumpPropertyExpr(p, u.rhs);
              Dedent();
            },
            [&](const PropertyAbort& a) {
              Line(
                  std::format(
                      "Property[{}] {} Expr[{}] {} watching={}", id.value,
                      AbortName(a), a.condition.value,
                      FormatProcExpr(p, a.condition), a.sensitivity.size()));
              Indent();
              DumpPropertyExpr(p, a.operand);
              Dedent();
            },
            [&](const PropertyInstance& i) {
              Line(
                  std::format(
                      "Property[{}] Instance of PropertyInstantiation[{}]",
                      id.value, i.instantiation.value));
              Indent();
              DumpLocalArguments(p, i.arguments);
              Dedent();
            },
            [&](const PropertyClocking& c) {
              Line(
                  std::format(
                      "Property[{}] Clocking Clock[{}]", id.value,
                      c.clock.value));
              Indent();
              DumpPropertyExpr(p, c.operand);
              Dedent();
            }},
        p.property_exprs.Get(id).data);
  }

  void DumpSequenceInstantiations(const ProceduralBody& p) {
    for (const SequenceInstantiationId id : p.sequence_instantiations.Ids()) {
      const SequenceInstantiation& entered = p.sequence_instantiations.Get(id);
      Line(
          std::format(
              "SequenceInstantiation[{}] declares=({})", id.value,
              FormatLocals(p, entered.locals)));
      Indent();
      DumpAssertionExprs(p, "initializer", entered.initializers);
      DumpSequenceExpr(p, entered.body);
      Dedent();
    }
  }

  void DumpPropertyInstantiations(const ProceduralBody& p) {
    for (const PropertyInstantiationId id : p.property_instantiations.Ids()) {
      const PropertyInstantiation& entered = p.property_instantiations.Get(id);
      Line(
          std::format(
              "PropertyInstantiation[{}] declares=({})", id.value,
              FormatLocals(p, entered.locals)));
      Indent();
      DumpAssertionExprs(p, "initializer", entered.initializers);
      DumpPropertyExpr(p, entered.body);
      Dedent();
    }
  }

  void DumpPropertySpec(const ProceduralBody& p, const PropertySpec& spec) {
    for (const AssertionClockId id : spec.clocks.Ids()) {
      Line(
          std::format(
              "Clock[{}]={}", id.value,
              FormatClockingEvent(spec.clocks.Get(id))));
    }
    if (spec.disable.has_value()) {
      Line(
          std::format(
              "disable iff=Expr[{}] {} watching={}",
              spec.disable->condition.value,
              FormatProcExpr(p, spec.disable->condition),
              spec.disable->sensitivity.size()));
    }
    DumpPropertyExpr(p, spec.body);
  }

  void DumpConcurrentAssertStmtNode(
      const ProceduralBody& p, StmtId id, const ConcurrentAssertStmt& a) {
    const std::string_view directive = DirectiveName(a.directive);
    Line(
        std::format(
            "Stmt[{}] ConcurrentAssertStmt {} property", id.value, directive));
    Indent();
    DumpPropertySpec(p, a.spec);
    DumpActionBlock(p, "pass", a.pass_stmt);
    DumpActionBlock(p, "fail", a.fail_stmt);
    Dedent();
  }

  void DumpConcurrentCoverStmtNode(
      const ProceduralBody& p, StmtId id, const ConcurrentCoverStmt& c) {
    Line(std::format("Stmt[{}] ConcurrentCoverStmt property", id.value));
    Indent();
    DumpPropertySpec(p, c.spec);
    DumpActionBlock(p, "pass", c.pass_stmt);
    Dedent();
  }

  void DumpExpectStmtNode(
      const ProceduralBody& p, StmtId id, const ExpectStmt& e) {
    Line(std::format("Stmt[{}] ExpectStmt property", id.value));
    Indent();
    DumpPropertySpec(p, e.spec);
    DumpActionBlock(p, "pass", e.pass_stmt);
    DumpActionBlock(p, "fail", e.fail_stmt);
    Dedent();
  }

  void DumpWaitOrderStmtNode(
      const ProceduralBody& p, StmtId id, const WaitOrderStmt& w) {
    std::string events;
    for (const ExprId event : w.events) {
      events += std::format(" Expr[{}]", event.value);
    }
    Line(std::format("Stmt[{}] WaitOrderStmt events:{}", id.value, events));
    Indent();
    const auto arm = [&](std::string_view name, std::optional<StmtId> stmt) {
      if (!stmt.has_value()) {
        return;
      }
      Line(std::format("{}:", name));
      Indent();
      DumpStmt(p, *stmt);
      Dedent();
    };
    arm("pass", w.pass_stmt);
    arm("fail", w.fail_stmt);
    Dedent();
  }

  void DumpCaseStmtNode(const ProceduralBody& p, StmtId id, const CaseStmt& c) {
    const std::string_view label_test = std::visit(
        Overloaded{
            [](CaseKeyword keyword) { return FormatCaseKeyword(keyword); },
            [](CaseInside) -> std::string_view { return "case inside"; }},
        c.label_test);
    Line(
        std::format(
            "Stmt[{}] CaseStmt {}{} cond=Expr[{}] (items={})", id.value,
            label_test, FormatQualifiedCheck(c.check), c.condition.value,
            c.items.size()));
    Indent();
    Line(
        std::format(
            "Expr[{}] {}", c.condition.value, FormatProcExpr(p, c.condition)));
    for (std::size_t k = 0; k < c.items.size(); ++k) {
      const auto& item = c.items[k];
      std::string labels_str;
      for (std::size_t m = 0; m < item.labels.size(); ++m) {
        if (m != 0) labels_str += ", ";
        labels_str += std::format("Expr[{}]", item.labels[m].value);
      }
      Line(std::format("item[{}] labels=[{}]", k, labels_str));
      Indent();
      for (const hir::ExprId label_id : item.labels) {
        Line(
            std::format(
                "Expr[{}] {}", label_id.value, FormatProcExpr(p, label_id)));
      }
      Line("stmt:");
      Indent();
      DumpStmt(p, item.stmt);
      Dedent();
      Dedent();
    }
    if (c.default_stmt.has_value()) {
      Line("default:");
      Indent();
      DumpStmt(p, *c.default_stmt);
      Dedent();
    }
    Dedent();
  }

  void DumpRandCaseStmtNode(
      const ProceduralBody& p, StmtId id, const RandCaseStmt& r) {
    Line(
        std::format(
            "Stmt[{}] RandCaseStmt (items={})", id.value, r.items.size()));
    Indent();
    for (std::size_t k = 0; k < r.items.size(); ++k) {
      const RandCaseItem& item = r.items[k];
      Line(std::format("item[{}] weight=Expr[{}]", k, item.weight.value));
      Indent();
      Line(
          std::format(
              "Expr[{}] {}", item.weight.value,
              FormatProcExpr(p, item.weight)));
      Line("stmt:");
      Indent();
      DumpStmt(p, item.stmt);
      Dedent();
      Dedent();
    }
    Dedent();
  }

  void DumpForStmtNode(const ProceduralBody& p, StmtId id, const ForStmt& f) {
    Line(
        std::format(
            "Stmt[{}] ForStmt (init={}, step={})", id.value, f.init.size(),
            f.step.size()));
    Indent();
    for (std::size_t k = 0; k < f.init.size(); ++k) {
      Line(
          std::format(
              "init[{}]: Expr[{}] {}", k, f.init[k].value,
              FormatProcExpr(p, f.init[k])));
    }
    if (f.condition.has_value()) {
      Line(
          std::format(
              "cond: Expr[{}] {}", f.condition->value,
              FormatProcExpr(p, *f.condition)));
    }
    for (std::size_t k = 0; k < f.step.size(); ++k) {
      Line(
          std::format(
              "step[{}]: Expr[{}] {}", k, f.step[k].value,
              FormatProcExpr(p, f.step[k])));
    }
    Line("body:");
    Indent();
    DumpStmt(p, f.body);
    Dedent();
    Dedent();
  }

  void DumpForeachStmtNode(
      const ProceduralBody& p, StmtId id, const ForeachStmt& f) {
    std::string loop_vars;
    for (const std::optional<ProceduralVarId>& var : f.loop_vars) {
      if (!loop_vars.empty()) loop_vars += ", ";
      loop_vars += var.has_value()
                       ? std::format("ProceduralVar[{}]", var->value)
                       : std::string{"-"};
    }
    Line(
        std::format(
            "Stmt[{}] ForeachStmt array=Expr[{}] loop_vars=[{}]", id.value,
            f.array.value, loop_vars));
    Indent();
    Line(std::format("Expr[{}] {}", f.array.value, FormatProcExpr(p, f.array)));
    Line("body:");
    Indent();
    DumpStmt(p, f.body);
    Dedent();
    Dedent();
  }

  void DumpWhileStmtNode(
      const ProceduralBody& p, StmtId id, const WhileStmt& w) {
    Line(
        std::format(
            "Stmt[{}] WhileStmt cond=Expr[{}]", id.value, w.condition.value));
    Indent();
    Line(
        std::format(
            "Expr[{}] {}", w.condition.value, FormatProcExpr(p, w.condition)));
    Line("body:");
    Indent();
    DumpStmt(p, w.body);
    Dedent();
    Dedent();
  }

  void DumpRepeatStmtNode(
      const ProceduralBody& p, StmtId id, const RepeatStmt& r) {
    Line(
        std::format(
            "Stmt[{}] RepeatStmt count=Expr[{}]", id.value, r.count.value));
    Indent();
    Line(std::format("Expr[{}] {}", r.count.value, FormatProcExpr(p, r.count)));
    Line("body:");
    Indent();
    DumpStmt(p, r.body);
    Dedent();
    Dedent();
  }

  void DumpDoWhileStmtNode(
      const ProceduralBody& p, StmtId id, const DoWhileStmt& d) {
    Line(
        std::format(
            "Stmt[{}] DoWhileStmt cond=Expr[{}]", id.value, d.condition.value));
    Indent();
    Line(
        std::format(
            "Expr[{}] {}", d.condition.value, FormatProcExpr(p, d.condition)));
    Line("body:");
    Indent();
    DumpStmt(p, d.body);
    Dedent();
    Dedent();
  }

  void DumpForeverStmtNode(
      const ProceduralBody& p, StmtId id, const ForeverStmt& f) {
    Line(std::format("Stmt[{}] ForeverStmt", id.value));
    Indent();
    Line("body:");
    Indent();
    DumpStmt(p, f.body);
    Dedent();
    Dedent();
  }

  void DumpTimedStmtNode(
      const ProceduralBody& p, StmtId id, const TimedStmt& t) {
    Line(std::format("Stmt[{}] TimedStmt", id.value));
    Indent();
    Line(std::format("timing: {}", FormatTimingControlHeader(t.timing)));
    Indent();
    std::visit(
        Overloaded{
            [&](const DelayControl& d) {
              Line(
                  std::format(
                      "Expr[{}] {}", d.duration.value,
                      FormatProcExpr(p, d.duration)));
            },
            [](const EventControl&) {},
            [](const ImplicitEventControl&) {},
            [&](const CycleDelay& c) {
              Line(
                  std::format(
                      "Expr[{}] {}", c.count.value,
                      FormatProcExpr(p, c.count)));
            },
        },
        t.timing);
    Dedent();
    Line("stmt:");
    Indent();
    DumpStmt(p, t.stmt);
    Dedent();
    Dedent();
  }

  void DumpStmt(const ProceduralBody& p, StmtId id) {
    const auto& s = p.stmts.Get(id);
    std::visit(
        Overloaded{
            [&](const EmptyStmt&) {
              Line(std::format("Stmt[{}] EmptyStmt", id.value));
            },
            [&](const VarDeclStmt& v) { DumpVarDeclStmtNode(id, v); },
            [&](const ExprStmt& e) { DumpExprStmtNode(p, id, e); },
            [&](const BlockStmt& b) { DumpBlockStmtNode(p, id, b); },
            [&](const ForkStmt& f) { DumpForkStmtNode(p, id, f); },
            [&](const IfStmt& i) { DumpIfStmtNode(p, id, i); },
            [&](const CaseStmt& c) { DumpCaseStmtNode(p, id, c); },
            [&](const PatternCaseStmt& pc) {
              Line(
                  std::format(
                      "Stmt[{}] PatternCaseStmt {}", id.value,
                      FormatCaseKeyword(pc.keyword)));
            },
            [&](const RandCaseStmt& r) { DumpRandCaseStmtNode(p, id, r); },
            [&](const AssertStmt& a) { DumpAssertStmtNode(p, id, a); },
            [&](const CoverStmt& c) { DumpCoverStmtNode(p, id, c); },
            [&](const ConcurrentAssertStmt& a) {
              DumpConcurrentAssertStmtNode(p, id, a);
            },
            [&](const ConcurrentCoverStmt& c) {
              DumpConcurrentCoverStmtNode(p, id, c);
            },
            [&](const ExpectStmt& e) { DumpExpectStmtNode(p, id, e); },
            [&](const ForStmt& f) { DumpForStmtNode(p, id, f); },
            [&](const ForeachStmt& f) { DumpForeachStmtNode(p, id, f); },
            [&](const WhileStmt& w) { DumpWhileStmtNode(p, id, w); },
            [&](const RepeatStmt& r) { DumpRepeatStmtNode(p, id, r); },
            [&](const DoWhileStmt& d) { DumpDoWhileStmtNode(p, id, d); },
            [&](const ForeverStmt& f) { DumpForeverStmtNode(p, id, f); },
            [&](const BreakStmt&) {
              Line(std::format("Stmt[{}] BreakStmt", id.value));
            },
            [&](const ContinueStmt&) {
              Line(std::format("Stmt[{}] ContinueStmt", id.value));
            },
            [&](const ReturnStmt& r) {
              if (r.value.has_value()) {
                Line(
                    std::format(
                        "Stmt[{}] ReturnStmt value=Expr[{}]", id.value,
                        r.value->value));
                Indent();
                Line(
                    std::format(
                        "Expr[{}] {}", r.value->value,
                        FormatProcExpr(p, *r.value)));
                Dedent();
              } else {
                Line(std::format("Stmt[{}] ReturnStmt", id.value));
              }
            },
            [&](const TimedStmt& t) { DumpTimedStmtNode(p, id, t); },
            [&](const DelayedAssignStmt& a) {
              Line(
                  std::format(
                      "Stmt[{}] DelayedAssignStmt lhs=Expr[{}] rhs=Expr[{}] "
                      "control={}",
                      id.value, a.lhs.value, a.rhs.value,
                      FormatDelayOrEventControl(a.control)));
              Indent();
              Line(
                  std::format(
                      "Expr[{}] {}", a.lhs.value, FormatProcExpr(p, a.lhs)));
              Line(
                  std::format(
                      "Expr[{}] {}", a.rhs.value, FormatProcExpr(p, a.rhs)));
              Dedent();
            },
            [&](const EventTriggerStmt& et) {
              Line(
                  std::format(
                      "Stmt[{}] EventTriggerStmt event=Expr[{}] timing={}",
                      id.value, et.event.value, FormatEffectTiming(et.timing)));
            },
            [&](const WaitStmt& w) {
              Line(
                  std::format(
                      "Stmt[{}] WaitStmt cond=Expr[{}] {}", id.value,
                      w.cond.value, FormatCells(w.cells)));
              Indent();
              Line("body:");
              Indent();
              DumpStmt(p, w.body);
              Dedent();
              Dedent();
            },
            [&](const WaitOrderStmt& w) { DumpWaitOrderStmtNode(p, id, w); },
            [&](const WaitForkStmt&) {
              Line(std::format("Stmt[{}] WaitForkStmt", id.value));
            },
            [&](const DisableForkStmt&) {
              Line(std::format("Stmt[{}] DisableForkStmt", id.value));
            },
            [&](const DisableStmt& d) {
              const std::string target = std::visit(
                  Overloaded{
                      [](const DirectDisableTarget& t) {
                        return std::format(
                            "ProceduralScope[{}]", t.scope.value);
                      },
                      [](const RoutedDisableTarget& t) {
                        return std::format(
                            "RoutedDisableTargetRef[{}]", t.target.id.value);
                      }},
                  d.target);
              Line(
                  std::format(
                      "Stmt[{}] DisableStmt target={}", id.value, target));
            },
            [&](const ProceduralContinuousAssignStmt& pca) {
              Line(
                  std::format(
                      "Stmt[{}] ProceduralContinuousAssignStmt level={} "
                      "target=Expr[{}] source=Expr[{}] sensitivity={}",
                      id.value, FormatTakeoverLevel(pca.level),
                      pca.target.value, pca.source.value,
                      FormatSensitivityList(pca.sensitivity_list)));
            },
            [&](const ProceduralContinuousEndStmt& pce) {
              Line(
                  std::format(
                      "Stmt[{}] ProceduralContinuousEndStmt level={} "
                      "target=Expr[{}]",
                      id.value, FormatTakeoverLevel(pce.level),
                      pce.target.value));
            },
            [&](const ConstraintStmt& c) {
              Line(std::format("Stmt[{}] ConstraintStmt", id.value));
              Indent();
              DumpConstraint(p.code, c.constraints);
              Dedent();
            },
        },
        s.data);
  }

  void DumpConstraint(const ExpressionArenas& p, ConstraintId id) {
    const Constraint& c = p.constraints.Get(id);
    const auto expr = [&](ExprId e) {
      Line(std::format("Expr[{}] {}", e.value, FormatProcExpr(p, e)));
    };
    std::visit(
        Overloaded{
            [&](const ConstraintList& l) {
              Line(std::format("Constraint[{}] List", id.value));
              Indent();
              for (const ConstraintId item : l.items) {
                DumpConstraint(p, item);
              }
              Dedent();
            },
            [&](const ExpressionConstraint& e) {
              Line(
                  std::format(
                      "Constraint[{}] Expression{}", id.value,
                      e.is_soft ? " soft" : ""));
              Indent();
              expr(e.condition);
              Dedent();
            },
            [&](const DistConstraint& d) {
              Line(
                  std::format(
                      "Constraint[{}] Dist{}", id.value,
                      d.is_soft ? " soft" : ""));
              Indent();
              expr(d.subject);
              for (const DistItem& item : d.items) {
                Line(
                    std::format(
                        "item value=Expr[{}]{}", item.value.value,
                        item.weight.has_value()
                            ? std::format(
                                  " weight{}=Expr[{}]",
                                  item.weight_per_range ? "/" : "=",
                                  item.weight->value)
                            : std::string{}));
              }
              if (d.default_weight.has_value()) {
                Line(
                    std::format(
                        "default weight/=Expr[{}]", d.default_weight->value));
              }
              Dedent();
            },
            [&](const ImplicationConstraint& i) {
              Line(std::format("Constraint[{}] Implication", id.value));
              Indent();
              expr(i.predicate);
              DumpConstraint(p, i.body);
              Dedent();
            },
            [&](const ConditionalConstraint& c) {
              Line(std::format("Constraint[{}] Conditional", id.value));
              Indent();
              expr(c.predicate);
              DumpConstraint(p, c.then_body);
              if (c.else_body.has_value()) {
                Line("else:");
                DumpConstraint(p, *c.else_body);
              }
              Dedent();
            },
            [&](const UniquenessConstraint& u) {
              Line(std::format("Constraint[{}] Unique", id.value));
              Indent();
              for (const ExprId item : u.items) {
                expr(item);
              }
              Dedent();
            },
            [&](const ForeachConstraint& f) {
              std::string loop_vars;
              for (const std::optional<ProceduralVarId>& var : f.loop_vars) {
                if (!loop_vars.empty()) loop_vars += ", ";
                loop_vars += var.has_value()
                                 ? std::format("ProceduralVar[{}]", var->value)
                                 : std::string{"-"};
              }
              Line(
                  std::format(
                      "Constraint[{}] Foreach loop_vars=[{}]", id.value,
                      loop_vars));
              Indent();
              expr(f.array);
              DumpConstraint(p, f.body);
              Dedent();
            },
            [&](const SolveBeforeConstraint& sb) {
              Line(
                  std::format(
                      "Constraint[{}] SolveBefore solve=[{}] after=[{}]",
                      id.value, FormatExprIds(sb.solve),
                      FormatExprIds(sb.after)));
            },
            [&](const DisableSoftConstraint& d) {
              Line(
                  std::format(
                      "Constraint[{}] DisableSoft target=Expr[{}]", id.value,
                      d.target.value));
            }},
        c.data);
  }

  // A name LRM 27.6 gave rather than the source is marked (LRM 37.85
  // `vpiImplicitDecl`).
  static auto BlockNameText(const GenerateBlockName& declared) -> std::string {
    return std::format(
        "\"{}\"{}", declared.name,
        declared.implicitly_named ? " implicitly named" : "");
  }

  void DumpGenerate(const Generate& g) {
    const std::string form = std::visit(
        Overloaded{
            [](const SingleBlock& b) {
              return std::format("single {}", BlockNameText(b.declared));
            },
            [](const BlocksRepeat& r) {
              return std::format(
                  "repeated {} var=StructuralDataObject[{}] initial=Expr[{}] "
                  "condition=Expr[{}] step=Expr[{}] index=Expr[{}]",
                  BlockNameText(r.declared), r.variable.value, r.initial.value,
                  r.condition.value, r.step.value, r.index.value);
            },
            [](const BlocksChoose& c) {
              std::string names;
              for (const GenerateBlockName& name : c.alternatives) {
                if (!names.empty()) names += ", ";
                names += BlockNameText(name);
              }
              return std::format(
                  "chosen {} alternatives=[{}]",
                  FormatSelectionChoice(c, c.root), names);
            },
        },
        g.counting);
    Line(std::format("Generate {}", form));
  }

  std::string out_;
  int indent_ = 0;
  const StructuralScope* own_scope_ = nullptr;
  std::map<ClassId, std::vector<const StructuralScope*>>
      class_declaring_scopes_;
  std::map<CovergroupId, std::vector<const StructuralScope*>>
      covergroup_declaring_scopes_;
  const CompilationUnit* unit_ = nullptr;
};

auto HirDumper::FormatSelectionChoice(
    const BlocksChoose& chosen, SelectionChoiceId at) -> std::string {
  const auto labels = [](const std::vector<ExprId>& of) {
    std::string out;
    for (const ExprId label : of) {
      if (!out.empty()) out += ",";
      out += std::format("Expr[{}]", label.value);
    }
    return out;
  };
  return std::visit(
      Overloaded{
          [&](const ChoiceOnCondition& on) {
            return std::format(
                "(if Expr[{}] {} else {})", on.condition.value,
                FormatSelectionBranch(chosen, on.holds),
                FormatSelectionBranch(chosen, on.fails));
          },
          [&](const ChoiceOnLabel& on) {
            std::string out = std::format("(case Expr[{}]", on.selector.value);
            for (const LabeledItem& item : on.items) {
              out += std::format(
                  " {}=>{}", labels(item.labels),
                  FormatSelectionBranch(chosen, item.stands));
            }
            out += std::format(
                " default=>{})", FormatSelectionBranch(chosen, on.otherwise));
            return out;
          },
      },
      chosen.choices.Get(at));
}

}  // namespace

auto DumpHir(const Lowering& lowered) -> std::string {
  HirDumper dumper;
  return dumper.Dump(lowered);
}

}  // namespace lyra::hir
