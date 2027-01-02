#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <functional>
#include <iterator>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/clocking_block.hpp"
#include "lyra/hir/clocking_block_id.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/construction_table.hpp"
#include "lyra/hir/continuous_assign.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/derived_part.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/hir/described_data_object.hpp"
#include "lyra/hir/elaboration_constant_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/fixed_name.hpp"
#include "lyra/hir/foreign_export.hpp"
#include "lyra/hir/gate_instance.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_scope_ref.hpp"
#include "lyra/hir/real_bits.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/typespec.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/access_summary.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/class_code.hpp"
#include "lyra/lowering/hir_to_mir/class_decl_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/class_definition.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/clocking_block.hpp"
#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/concurrent_assertion.hpp"
#include "lyra/lowering/hir_to_mir/container_construction.hpp"
#include "lyra/lowering/hir_to_mir/continuous_assign.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/data_object_operations.hpp"
#include "lyra/lowering/hir_to_mir/declared_callable.hpp"
#include "lyra/lowering/hir_to_mir/declared_initial_value.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/derived_positions.hpp"
#include "lyra/lowering/hir_to_mir/design_root_inputs.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/dpi_call.hpp"
#include "lyra/lowering/hir_to_mir/extern_binding.hpp"
#include "lyra/lowering/hir_to_mir/gate_instance.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/net_declaration.hpp"
#include "lyra/lowering/hir_to_mir/object_change.hpp"
#include "lyra/lowering/hir_to_mir/path_select.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_code.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/sampled_history.hpp"
#include "lyra/lowering/hir_to_mir/sampled_places.hpp"
#include "lyra/lowering/hir_to_mir/scope_table.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/stated_run_time_class.hpp"
#include "lyra/lowering/hir_to_mir/statement/loops.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_bring_up.hpp"
#include "lyra/lowering/hir_to_mir/switch_stmt.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/bring_up_entry.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/param.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/port_direction.hpp"
#include "lyra/support/scope_execution.hpp"
#include "lyra/support/scope_kind.hpp"
#include "lyra/support/start_kind.hpp"
#include "lyra/support/strength_level.hpp"
#include "lyra/support/waits_on_every_input.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Adds what places every scope -- its parent and its hierarchy segment -- as
// ordinary ctor params, in the order its constructor's base call hands them
// on: to its base's constructor, or, for a class extending the root of the
// design hierarchy, to the scope's own part. The parent is taken as the base
// every scope extends: a block reaches the scope that built it only through
// what that scope published, whichever body either is.
void AttachRuntimeScopeCtorPrefix(
    const mir::CompilationUnit& unit, ClassShape& shape) {
  shape.ctor_prefix_params.Add(mir::ParamDecl{.type = unit.builtins.scope_ptr});
  shape.ctor_prefix_params.Add(
      mir::ParamDecl{.type = unit.builtins.hierarchy_segment});
}

// Where the parent stands among the prefix a scope's constructor takes.
constexpr mir::ParamId kParentPrefix{0};

// The borrowed pointer a body of a class this unit declares names its object
// by.
auto BorrowedPointerTo(mir::CompilationUnit& unit, mir::ClassId cls)
    -> mir::TypeId {
  const mir::TypeId object =
      unit.types.Intern(mir::Type{mir::ObjectType{.of = cls}});
  return unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = object, .ownership = mir::PointerOwnership::kBorrowed}});
}

// A parameter an instantiation may leave to its default is handed as whether a
// value was assigned (LRM 23.10.2.2) beside the value, which is its type's
// default where none was: what C++'s `std::optional` holds, a flag and a slot
// for the value. A union of MIR's is a declaration the source states, which
// this is not, so the two cross as a product, the same type in every unit.
constexpr base::ComponentIndex kHasValue{0};
constexpr base::ComponentIndex kValue{1};

auto OptionalOf(mir::CompilationUnit& unit, mir::TypeId value) -> mir::TypeId {
  return unit.types.Intern(
      mir::Type{mir::TupleType{.elements = {unit.builtins.bit1, value}}});
}

// The values whoever constructs the scope supplies, in the order they are
// supplied, each with the type the constructor takes it as: the index a loop
// generate builds a block at (LRM 27.4), or each parameter a unit's instance
// is assigned or left to its default (LRM 23.10.2).
auto ConstructionValuesOf(
    UnitLowerer& unit_lowerer, const hir::StructuralScope& scope)
    -> std::vector<ConstructionValue> {
  std::vector<ConstructionValue> supplied;
  for (const hir::StructuralDataObjectId id :
       scope.structural_data_objects.Ids()) {
    const hir::StructuralDataObjectDecl& decl =
        scope.structural_data_objects.Get(id);
    std::visit(
        Overloaded{
            [&](const hir::StructuralConstructionValueDecl&) {
              supplied.push_back(
                  ConstructionValue{
                      .declared = id,
                      .type = unit_lowerer.TranslateType(decl.type)});
            },
            [&](const hir::StructuralParameterDecl&) {
              supplied.push_back(
                  ConstructionValue{
                      .declared = id,
                      .type = OptionalOf(
                          unit_lowerer.Unit(),
                          unit_lowerer.TranslateType(decl.type))});
            },
            [](const hir::StructuralVariableDecl&) {},
            [](const hir::StructuralDrivenVariableDecl&) {},
            [](const hir::StructuralNetDecl&) {},
            [](const hir::StructuralReferenceDecl&) {},
            [](const hir::StructuralGenvarDecl&) {},
            [](const hir::StructuralLocalparamDecl&) {}},
        decl.kind);
  }
  return supplied;
}

// What a unit published of its object, before its construction protocol is
// settled: the class under construction, and its constructor.
struct BuiltPublishedClass {
  mir::Class cls;
  mir::CallableCode ctor;
  std::vector<mir::LocalId> ctor_prefix;
};

// Builds what a unit published of its object from the shape settled for it --
// the published members, its first fields -- over the base that roots an
// object in the runtime's tree, with a virtual method per published subroutine
// that it leaves to the classes realizing the scope. A referrer calls one
// through the object, whose class says which body runs.
//
// It is this class rather than a realization that stands directly in the
// tree, so what the tree's class is entered with is entered here.
auto BuildPublishedClass(
    UnitLowerer& unit_lowerer, mir::ClassId published_id,
    const ClassShape& shape, const PublishedScope& published,
    std::span<const ExternBinding> externs) -> BuiltPublishedClass {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::CallableCode ctor = mir::CallableCode::Defined(source::SpanId{});
  const mir::LocalId ctor_self = ctor.AddLocal(shape.self_pointer_type);
  std::vector<mir::LocalId> prefix;
  for (const mir::TypeId type :
       {unit.builtins.scope_ptr, unit.builtins.hierarchy_segment}) {
    prefix.push_back(ctor.AddLocal(type));
  }
  ctor.params = {ctor_self};
  ctor.params.insert(ctor.params.end(), prefix.begin(), prefix.end());
  ctor.receiver = ctor_self;
  ctor.result_type = unit.builtins.void_type;

  mir::Class cls = shape.OpenClass();
  const auto introduce_pure = [&](mir::CallableId method, std::string name,
                                  mir::CallableCode prototype) {
    unit.StateCallable(method, std::move(prototype));
    cls.named_callables.push_back(
        mir::NamedCallable{.name = std::move(name), .body = method});
  };
  for (const hir::PublishedCallableId at : published.subroutines.Ids()) {
    const PublishedSubroutine& subroutine = published.subroutines.Get(at);
    introduce_pure(
        unit_lowerer.PublishedMethodOf(published_id, at), subroutine.name,
        subroutine.prototype);
  }
  for (const ExternBinding& binding : externs) {
    introduce_pure(binding.bind, binding.bind_name, binding.bind_prototype);
  }
  for (const ClassCodeSlot& code :
       unit_lowerer.ClassCodeIntroducedBy(published_id)) {
    introduce_pure(
        code.slot, code.name,
        SlotPrototype(code.operation, shape.self_pointer_type));
  }

  return BuiltPublishedClass{
      .cls = std::move(cls),
      .ctor = std::move(ctor),
      .ctor_prefix = std::move(prefix)};
}

// The position a select names, as the machine integer a sequence is indexed by.
auto BuildSequenceIndex(
    UnitLowerer& unit_lowerer, mir::Builder block, std::uint32_t position)
    -> mir::ExprId {
  return block.Add(
      mir::Expr{
          .data =
              mir::MachineIntLiteral{
                  .value = static_cast<std::int64_t>(position)},
          .type = unit_lowerer.Unit().builtins.machine_int64});
}

// Appends `element` to the sequence the local `sequence` holds, in place, as a
// statement of `block`.
void AppendToSequence(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId sequence,
    mir::TypeId sequence_type, mir::ExprId element) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kSequencePush,
                      .receiver = block.LocalPlace(sequence, sequence_type)},
                  {element}, unit.builtins.void_type))});
}

// The machine integer each of `indices`, values the design computes, names,
// which is how an index crosses to the library.
auto MachineIndices(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::span<const mir::ExprId> indices) -> std::vector<mir::ExprId> {
  std::vector<mir::ExprId> numbers;
  numbers.reserve(indices.size());
  for (const mir::ExprId index : indices) {
    numbers.push_back(BuildToInt64Call(unit, block, index));
  }
  return numbers;
}

// What a scope adds to the hierarchical name of everything inside it (LRM
// 23.6): the record of the declaration it fills, which names it, and one
// index per dimension it is an element of, each a machine integer. A scope
// standing alone has no index.
auto BuildHierarchySegment(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId declaration, std::vector<mir::ExprId> numbers) -> mir::ExprId {
  const mir::ExprId indices_id =
      mir::BuildMachineIntArray(unit, block, std::move(numbers));
  return block.Add(
      mir::MakeCallExpr(
          mir::Construct{}, {declaration, indices_id},
          unit.builtins.hierarchy_segment));
}

// The construction table the object under construction in `frame` was
// handed.
auto ReadConstructionTable(
    const mir::CompilationUnit& unit, const WalkFrame& frame) -> mir::Expr {
  const BodyBindingRef table =
      frame.bindings->EnsureCarrier(ConstructionTableOrigin{});
  mir::Builder block = frame.Builder();
  const mir::TypeId type = mir::ConstructionTablePointer(unit.types);
  mir::Expr place = frame.bindings->MakeBindingPlace(table, block);
  place.type = type;
  return mir::MakeCopyExpr(block.Add(std::move(place)), type);
}

// What the table the object under construction in `frame` was handed says at
// `at`, a machine integer, by the library entry `read` that answers it.
auto ReadConstructionTableAt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    support::BuiltinFn read, mir::ExprId at, mir::TypeId type) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const mir::ExprId table = block.Add(ReadConstructionTable(unit, frame));
  return block.Add(
      mir::MakeCallExpr(mir::Direct{.target = read}, {table, at}, type));
}

// Where the object of the instance member `member` that `coords` name stands
// among the member's objects, counted in row-major order, as an `int`.
auto RowMajorPosition(
    const mir::CompilationUnit& unit, mir::Builder block,
    const hir::InstanceMemberDecl& member, std::span<const mir::LocalId> coords)
    -> mir::ExprId {
  mir::ExprId at = mir::BuildIntLiteral(unit, block, 0);
  for (std::size_t d = 0; d < coords.size(); ++d) {
    const mir::ExprId scaled = block.Add(
        mir::MakeBinary(
            unit, block.Body(), mir::BinaryOp::kMul, at,
            mir::BuildIntLiteral(
                unit, block,
                static_cast<std::int64_t>(member.array_dims[d].ElementCount())),
            unit.builtins.int_type));
    at = block.Add(
        mir::MakeBinary(
            unit, block.Body(), mir::BinaryOp::kAdd, scaled,
            block.ReadLocal(coords[d], unit.builtins.int_type),
            unit.builtins.int_type));
  }
  return at;
}

// The type of a unit's object entry: where the object hangs, its segment and
// the construction table it is built with, then each parameter it is handed,
// assigned or left to its default, at the type `handed` gives it, answering an
// owning pointer to the scope every object of the design is. The holder
// building one and the design root listing it both state it from here, so the
// two cannot disagree.
auto ObjectEntryType(
    UnitLowerer& unit_lowerer, std::span<const hir::TypeId> handed)
    -> mir::TypeId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  std::vector<mir::TypeId> params{
      unit.builtins.scope_ptr, unit.builtins.hierarchy_segment,
      mir::ConstructionTablePointer(unit.types)};
  for (const hir::TypeId value : handed) {
    params.push_back(OptionalOf(unit, unit_lowerer.TranslateType(value)));
  }
  return unit.types.Intern(
      mir::Type{mir::MachineFunctionType{
          .params = std::move(params), .result = mir::ScopeBox(unit.types)}});
}

// The type of the object entry of each unit the design root's tables make,
// as that unit published it: every value it is handed, assigned or not.
auto ObjectEntryTypes(
    UnitLowerer& unit_lowerer,
    const std::map<std::string, PublishedObjectEntry, std::less<>>& entries)
    -> std::map<std::string, mir::TypeId, std::less<>> {
  std::map<std::string, mir::TypeId, std::less<>> types;
  for (const auto& [made, entry] : entries) {
    types.emplace(made, ObjectEntryType(unit_lowerer, entry.handed));
  }
  return types;
}

// Builds one object an external-unit instance member declares and hands back
// the borrowed pointer the runtime tree returns. The object is built and given
// to the tree to own, as the declaration `declaration` records and at the
// index `indices` give it in each dimension of that declaration (LRM
// 23.3.3.5). An index is a value the construction counts out rather than a
// constant, so a declaration covering many objects builds them in a loop; a
// scalar instance is the index-free case, built by the same expression.
// `arguments` are what the object's constructor is passed, one per parameter it
// takes at construction, which `handed` types.
auto BuildOwnedInstance(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ExprId parent_self,
    mir::ConstantId declaration, mir::ExprId instantiation,
    std::span<const mir::ExprId> indices, std::span<const hir::TypeId> handed,
    std::vector<mir::Expr> arguments) -> mir::ExprId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const auto& builtins = unit.builtins;
  const mir::ExprId segment_id = BuildHierarchySegment(
      unit, block, mir::BuildConstantAddress(unit, declaration, block),
      MachineIndices(unit, block, indices));

  // This unit read what the instantiated one published, which states what may
  // be reached and never how much storage an object takes, so the object is
  // asked for rather than made here. Which body is made at the instantiation
  // is decided where the program is assembled, so the entry is read off the
  // table and converted back to the prototype its unit declares it with.
  // The entry takes its parent as the base every scope extends, being
  // compiled by a unit that knows no class of this one.
  const mir::TypeId entry_type = ObjectEntryType(unit_lowerer, handed);
  const mir::TypeId table_type = mir::ConstructionTablePointer(unit.types);
  const mir::ExprId at = EvaluatedOnce(frame, instantiation);
  std::vector<mir::ExprId> entry_arguments{
      ObjectAs(block, parent_self, builtins.scope_ptr), segment_id,
      ReadConstructionTableAt(
          unit, frame, support::BuiltinFn::kInstantiationTable, at,
          table_type)};
  for (mir::Expr& argument : arguments) {
    entry_arguments.push_back(block.Add(std::move(argument)));
  }
  const mir::ExprId erased = ReadConstructionTableAt(
      unit, frame, support::BuiltinFn::kInstantiationEntry, at,
      mir::ErasedFunction(unit.types));
  const mir::ExprId entry = block.Add(
      mir::Expr{.data = mir::CastExpr{.operand = erased}, .type = entry_type});
  const mir::ExprId ctor_call_id = block.Add(
      mir::MakeCallExpr(
          mir::Indirect{.code = entry}, std::move(entry_arguments),
          mir::ScopeBox(unit.types)));

  // The runtime tree owns the instance, under the parent it was built with,
  // and hands back a borrowed handle, which is what the parent keeps and what
  // a layout-visible route step projects through.
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = support::BuiltinFn::kAttachScope},
          {ctor_call_id}, builtins.scope_ptr));
}

// The arguments an instance's construction passes: for each parameter, the
// value assigned, or none, where the instantiation left it to its default,
// which the instance evaluates itself. Each is evaluated where the instance is
// built, once per object, in the block that builds it.
auto LowerConstructorArguments(
    StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    std::span<const hir::ParameterValueAssignment> assignments)
    -> diag::Result<std::vector<mir::Expr>> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::Builder block = frame.Builder();
  std::vector<mir::Expr> lowered;
  lowered.reserve(assignments.size());
  for (const hir::ParameterValueAssignment& assigned : assignments) {
    const mir::TypeId value_type = unit_lowerer.TranslateType(assigned.type);
    const mir::TypeId passed = OptionalOf(unit_lowerer.Unit(), value_type);
    const auto handed = [&](bool was_assigned, mir::ExprId value) {
      return mir::Expr{
          .data =
              mir::CompositeExpr{
                  .parts =
                      {mir::BuildBit1Literal(
                           unit_lowerer.Unit(), block, was_assigned),
                       value}},
          .type = passed};
    };
    if (!assigned.value.has_value()) {
      lowered.push_back(handed(
          false, block.Add(BuildDefaultValueExpr(
                     unit_lowerer.Unit(), block, value_type))));
      continue;
    }
    // The value an instantiation gives a parameter is a constant expression
    // (LRM 23.10.2), evaluated as the design is elaborated.
    auto value = lowerer.Expressions().LowerExpr(
        lowerer.HirScope().code.exprs.Get(*assigned.value),
        frame.WithEvaluationContext(ConstantEvaluated{}));
    if (!value) return std::unexpected(std::move(value.error()));
    lowered.push_back(handed(true, block.Add(*std::move(value))));
  }
  return lowered;
}

// Builds one object of the instance member `id` as its alternative `which`
// says, at the positions `coords` count out, and hands back the handle the
// member holds it by. Which specialization the object is, is this object's
// construction, so its entry is the member's first in the table plus where it
// stands among the member's objects.
auto BuildAlternative(
    StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    hir::InstanceMemberId id, std::uint32_t which,
    std::span<const mir::LocalId> coords, mir::TypeId held)
    -> diag::Result<mir::ExprId> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::Builder block = frame.Builder();
  const hir::InstanceMemberDecl& member =
      lowerer.HirScope().instance_members.Get(id);
  const hir::InstanceAlternative& alternative = member.alternatives[which];
  const mir::ExprId parent_self = block.Add(MakeSelfRefExpr(frame));
  auto arguments =
      LowerConstructorArguments(lowerer, frame, alternative.assignments);
  if (!arguments) return std::unexpected(std::move(arguments.error()));

  // An element is selected by an index of the range its dimension declares
  // (LRM 23.6), and the one at a position is that many above the lowest.
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  std::vector<mir::ExprId> indices;
  indices.reserve(coords.size());
  for (std::size_t d = 0; d < coords.size(); ++d) {
    indices.push_back(block.Add(
        mir::Expr{
            .data =
                mir::BinaryExpr{
                    .op = mir::BinaryOp::kAdd,
                    .lhs = mir::BuildIntLiteral(
                        unit, block, member.array_dims[d].LowestIndex()),
                    .rhs = block.ReadLocal(coords[d], unit.builtins.int_type)},
            .type = unit.builtins.int_type}));
  }
  std::vector<hir::TypeId> handed;
  handed.reserve(alternative.assignments.size());
  for (const hir::ParameterValueAssignment& assigned :
       alternative.assignments) {
    handed.push_back(assigned.type);
  }
  const mir::ExprId lhs = mir::BuildIntLiteral(
      unit, block, hir::InstantiationIndexOf(lowerer.HirScope(), id).value);
  const mir::ExprId rhs = RowMajorPosition(unit, block, member, coords);
  const mir::ExprId entry_at = BuildToInt64Call(
      unit, block,
      block.Add(
          mir::MakeBinary(
              unit, block.Body(), mir::BinaryOp::kAdd, lhs, rhs,
              unit.builtins.int_type)));
  const mir::ExprId built = BuildOwnedInstance(
      unit_lowerer, frame, parent_self,
      lowerer.DeclaredScopeRecords().instances.at(id), entry_at, indices,
      handed, *std::move(arguments));
  return ObjectAs(block, built, held);
}

// Appends to `frame`'s block the construction of the object of the instance
// array `id` that the positions `coords` name, and its append to the sequence
// the local `sequence` holds: the alternative its position takes, its position
// counted in row-major order. An array whose objects are all built alike builds
// that one with no test at all. Otherwise the choice is a switch over the
// position, each alternative taken at the positions that take it and the one
// the last position takes at every other, so it stands as flat however many
// times the alternatives change along the array:
//
//   switch (position) {
//     case p0, p1, ...: append(alternative a); ...
//     default: append(the last position's alternative)
//   }
auto AppendElement(
    StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    hir::InstanceMemberId id, std::span<const mir::LocalId> coords,
    mir::TypeId held, mir::LocalId sequence, mir::TypeId sequence_type)
    -> diag::Result<void> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const hir::InstanceMemberDecl& member =
      lowerer.HirScope().instance_members.Get(id);
  mir::Builder block = frame.Builder();
  const std::uint32_t otherwise = member.taken.back();
  // The positions each other alternative is taken at, in the order the
  // alternatives first appear along the array.
  std::vector<std::pair<std::uint32_t, std::vector<std::int64_t>>> taken_at;
  for (std::size_t at = 0; at < member.taken.size(); ++at) {
    const std::uint32_t which = member.taken[at];
    if (which == otherwise) {
      continue;
    }
    auto listed = std::ranges::find(
        taken_at, which,
        &std::pair<std::uint32_t, std::vector<std::int64_t>>::first);
    if (listed == taken_at.end()) {
      listed =
          taken_at.insert(taken_at.end(), {which, std::vector<std::int64_t>{}});
    }
    listed->second.push_back(static_cast<std::int64_t>(at));
  }
  // `in` with the object alternative `which` builds appended to the sequence.
  const auto kept_in = [&](mir::Builder in,
                           std::uint32_t which) -> diag::Result<void> {
    auto built = BuildAlternative(
        lowerer, frame.WithBlock(&in.Body()), id, which, coords, held);
    if (!built) return std::unexpected(std::move(built.error()));
    AppendToSequence(unit, in, sequence, sequence_type, *built);
    return {};
  };
  if (taken_at.empty()) {
    return kept_in(block, otherwise);
  }

  std::vector<ValueArm> arms;
  arms.reserve(taken_at.size());
  for (const auto& [which, positions] : taken_at) {
    arms.push_back(
        ValueArm{
            .values = positions,
            .body = [&kept_in,
                     which](const WalkFrame& at) -> diag::Result<mir::Block> {
              mir::Block arm;
              if (auto kept = kept_in(at.Builder().Into(arm), which); !kept) {
                return std::unexpected(std::move(kept.error()));
              }
              return arm;
            }});
  }
  mir::Block last;
  if (auto kept = kept_in(block.Into(last), otherwise); !kept) {
    return std::unexpected(std::move(kept.error()));
  }
  const mir::ExprId position = BuildToInt64Call(
      unit, block, RowMajorPosition(unit, block, member, coords));
  auto choice = BuildValueSwitch(frame, position, arms, std::move(last));
  if (!choice) return std::unexpected(std::move(choice.error()));
  block.AppendStmt(*std::move(choice));
  return {};
}

// Builds what an instance declaration's member holds once `coords` are fixed as
// far as they go: the handle to its one object where it declares no dimension,
// and otherwise the sequence the next dimension counts out.
// Counting a dimension out is what the object graph does at construction, so
// the work reaches the target as a loop over one body rather than as one
// expression per element, and how many objects a declaration covers is not
// something the artifact grows with. The sequence a member holds is complete
// when the member receives it, which is why the one that grows is a local the
// steps below own and nothing else can name.
auto BuildInstanceMemberValue(
    StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    hir::InstanceMemberId id, mir::TypeId held,
    std::vector<mir::LocalId>& coords) -> diag::Result<mir::ExprId> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const hir::InstanceMemberDecl& member =
      lowerer.HirScope().instance_members.Get(id);
  mir::Builder block = frame.Builder();
  // A declaration of no dimension builds one object, which is the one
  // alternative it takes.
  if (member.array_dims.empty()) {
    return BuildAlternative(
        lowerer, frame, id, member.taken.front(), coords, held);
  }

  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const std::uint64_t count = member.array_dims[coords.size()].ElementCount();
  const mir::TypeId sequence_type = mir::SequenceOf(
      unit.types, held, member.array_dims.size() - coords.size());

  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const mir::LocalId sequence = DeclareLocal(
      steps.Frame(),
      body.Add(BuildDefaultValueExpr(unit, body, sequence_type)));

  const mir::LocalId position =
      steps.Bindings().DeclareAnonymous(unit.builtins.int_type);
  mir::Block element_block;
  const WalkFrame element_frame = steps.Frame().WithBlock(&element_block);
  coords.push_back(position);
  // The last dimension counts out objects, and any other the sequences of the
  // one inside it.
  const diag::Result<void> kept =
      coords.size() == member.array_dims.size()
          ? AppendElement(
                lowerer, element_frame, id, coords, held, sequence,
                sequence_type)
          : BuildInstanceMemberValue(lowerer, element_frame, id, held, coords)
                .transform([&](mir::ExprId inner) {
                  AppendToSequence(
                      unit, element_frame.Builder(), sequence, sequence_type,
                      inner);
                });
  coords.pop_back();
  if (!kept) return std::unexpected(kept.error());

  const mir::BlockId element_scope = body.AddScope(std::move(element_block));
  body.AppendStmt(BuildCountingLoopStmt(
      unit, steps.Frame(), body,
      mir::BuildIntLiteral(unit, body, static_cast<std::int64_t>(count)),
      position, element_scope));

  return block.Add(steps.Build(body.LocalPlace(sequence, sequence_type)));
}

// Emits the constructor-body construction for every object the scope's instance
// members declare: one value per declaration, holding every object that
// declaration builds, stored into the one field it was given. The runtime tree
// owns every built instance; the field keeps the borrowed handles a
// layout-visible route projects through. A declaration holding what is not yet
// supported is reported, and the others are still built.
void EmitInstanceMemberConstruction(
    StructuralScopeLowerer& lowerer, WalkFrame frame) {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::Builder block = frame.Builder();
  const hir::StructuralScope& hir_scope = lowerer.HirScope();
  for (const hir::InstanceMemberId id : hir_scope.instance_members.Ids()) {
    const hir::InstanceMemberDecl& im = hir_scope.instance_members.Get(id);
    // The field is laid out from what the unit published, which states how
    // each object is held: the pointer under one sequence per dimension.
    const mir::ClassFieldTarget field = lowerer.InstanceMemberField(id);
    const mir::TypeId member_type = FieldTypeOf(unit_lowerer, field);
    mir::TypeId held = member_type;
    for (std::size_t d = 0; d < im.array_dims.size(); ++d) {
      held = mir::SequenceElementType(unit_lowerer.Unit().types, held);
    }
    std::vector<mir::LocalId> coords;
    auto value_or = BuildInstanceMemberValue(lowerer, frame, id, held, coords);
    if (!value_or) {
      lowerer.Refuse(std::move(value_or.error()));
      continue;
    }
    const mir::ExprId value = *value_or;
    const mir::ExprId member = block.Add(
        mir::MakeFieldAccessExpr(
            BuildObjectDeref(
                unit_lowerer.Unit(), block, block.Add(MakeSelfRefExpr(frame))),
            field, member_type));
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeAssignExpr(
                    unit_lowerer.Unit().builtins, member, value))});
  }
}

// What a route of each use is reached by: a pointer to the cell or the object
// it ends at, which depends on where it ends, or a pointer to a disable target,
// the same for every route of that use.
auto PointerTypeOf(UnitLowerer& unit_lowerer, const hir::DataLeaf& leaf)
    -> mir::TypeId {
  const hir::DataCell cell = hir::CellOf(leaf);
  return unit_lowerer.Unit().types.Intern(
      mir::Type{mir::PointerType{
          .pointee = unit_lowerer.MemberCellType(
              unit_lowerer.TranslateType(cell.type), cell.storage),
          .ownership = mir::PointerOwnership::kBorrowed}});
}

auto PointerTypeOf(UnitLowerer& unit_lowerer, const hir::ScopeLeaf& leaf)
    -> mir::TypeId {
  return unit_lowerer.Unit().types.Intern(
      mir::Type{mir::PointerType{
          .pointee = unit_lowerer.TranslateType(leaf.type),
          .ownership = mir::PointerOwnership::kBorrowed}});
}

auto DisableTargetPointerType(mir::TypePool& types) -> mir::TypeId {
  return types.Intern(
      mir::Type{mir::PointerType{
          .pointee = mir::LibraryTypeOf(
              types, support::LibraryDecl::kCancellationTarget),
          .ownership = mir::PointerOwnership::kBorrowed}});
}

// Settles how each route of one use is reached. A route made only of parent
// edges within this unit is walked where it is used and takes no member. Any
// other -- downward, sideways, or starting at an enclosing scope -- takes
// one slot, typed by `slot_type` from what the route ends at, so a body
// reaching through it meets the target's own access protocol and no other. The
// type is interned per slot rather than once per use, so a unit that keeps no
// route of a use carries none of the types it would be kept in -- which is
// what lets a backend read off its own types whether it meets the form at all.
template <typename Leaf, typename Id, typename SlotType>
auto DeclareReaches(
    ClassShape& shape, const hir::RouteTable<Leaf, Id>& routes,
    SlotType slot_type) -> base::Translation<Id, RouteReach> {
  std::vector<RouteReach> reaches;
  reaches.reserve(routes.size());
  for (const hir::Route<Leaf>& route : routes) {
    const auto* in_unit = std::get_if<hir::InUnitBase>(&route.base);
    if (in_unit != nullptr && route.steps.empty()) {
      reaches.emplace_back(ClimbedRoute{.hops = in_unit->hops});
    } else {
      reaches.emplace_back(
          StoredRoute{.slot = shape.AddField(slot_type(route.leaf))});
    }
  }
  return {routes.size(), std::move(reaches)};
}

// A route runs from its origin (the referrer's `self`) to the referenced leaf,
// and each step reaches through whatever the step before it landed on. What
// that is decides how the next one may reach: a scope this artifact lowers
// admits a typed member access onto anything it declares, and an object another
// unit defines is a typed pointer whose names resolve against what that unit
// published -- each step and leaf there naming the published class it reads.
struct InOwnScope {
  const StructuralScopeLowerer* scope;
};
struct InPublishedScope {};

using RoutePlace = std::variant<InOwnScope, InPublishedScope>;

struct ReachedPlace {
  mir::ExprId expr{};
  RoutePlace place;
};

// The scope a step or leaf naming one of this artifact's own declarations is
// standing on. Reaching one is only possible while the route is still inside
// the artifact, so a place that has left it is a route built against a
// different design than the one it reached.
auto OwnScopeOf(const ReachedPlace& from, std::string_view site)
    -> const StructuralScopeLowerer& {
  const auto* own = std::get_if<InOwnScope>(&from.place);
  if (own == nullptr) {
    throw InternalError(
        std::format(
            "{}: the route names a declaration of a scope this artifact "
            "lowers, so it cannot have left the artifact before reaching it",
            site));
  }
  return *own->scope;
}

// Establishes the place the route starts from its base. An in-unit base climbs
// `hops` typed parent edges to an ancestor scope of this unit, which keeps the
// place typed. A base outside this unit is an enclosing scope of a class,
// which the runtime finds above this unit's own object, past the scopes of
// that class the search passed: starting there rather than at the reader is
// what keeps an instance of this same unit from answering for one enclosing
// it, and the count what keeps a scope of that class nearer the reader from
// answering for the one the name landed in.
auto BuildRouteAnchor(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::RouteBase& base) -> ReachedPlace {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  auto& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();

  return std::visit(
      Overloaded{
          // Above the reader's own scope a route stands on what each scope
          // published, so only the reader's own scope is read in its layout.
          [&](const hir::InUnitBase& ib) {
            const mir::ExprId expr = BuildEnclosingScopeReceiver(
                frame, unit, mir::EnclosingHops{.value = ib.hops.value});
            if (ib.hops.value > 0) {
              return ReachedPlace{.expr = expr, .place = InPublishedScope{}};
            }
            return ReachedPlace{.expr = expr, .place = InOwnScope{&lowerer}};
          },
          [&](const hir::EnclosingScopeBase& eb) {
            const mir::ExprId found = block.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target = support::BuiltinFn::kEnclosingScope,
                        .receiver = BuildObjectDeref(
                            unit, block,
                            BuildEnclosingScopeReceiver(
                                frame, unit, frame.HopsToUnitRoot()))},
                    {BuildDefinitionRead(
                         unit, block,
                         unit_lowerer.ScopeClassIdentity(eb.scope_class)),
                     mir::BuildMachineCount(unit, block, eb.passed.value)},
                    unit.builtins.scope_ptr));
            // The query answered with a scope of that unit's class, so it is
            // read as one.
            const mir::TypeId object_pointer = unit.types.Intern(
                mir::Type{mir::PointerType{
                    .pointee = unit_lowerer.UnitObjectType(eb.scope_class),
                    .ownership = mir::PointerOwnership::kBorrowed}});
            return ReachedPlace{
                .expr = ObjectAs(block, found, object_pointer),
                .place = InPublishedScope{}};
          }},
      base);
}

// The member of the class `from` stands in at `field`, with the path element's
// instance selects applied.
auto SelectedMember(
    UnitLowerer& unit_lowerer, mir::Builder block, const ReachedPlace& from,
    const mir::ClassFieldTarget& field, std::span<const std::uint32_t> selects)
    -> mir::ExprId {
  const mir::TypeId held = FieldTypeOf(unit_lowerer, field);
  return ApplyInstanceSelects(
             unit_lowerer, block,
             ReachedObject{
                 .expr = block.Add(
                     mir::MakeFieldAccessExpr(
                         BuildObjectDeref(
                             unit_lowerer.Unit(), block, from.expr),
                         field, held)),
                 .type = held},
             selects)
      .expr;
}

// Descends one element onto an instance the scope `from` stands in declares:
// the parent's handle on it, selected. Its body is another compilation unit,
// still reached by a typed pointer, but what it declares is that unit's to
// state, so the route stops resolving names against a scope of this one.
auto StepToOwnedChild(
    UnitLowerer& unit_lowerer, mir::Builder block, const ReachedPlace& from,
    hir::InstanceMemberId names, std::span<const std::uint32_t> selects)
    -> ReachedPlace {
  const StructuralScopeLowerer& scope = OwnScopeOf(from, "StepToOwnedChild");
  return ReachedPlace{
      .expr = SelectedMember(
          unit_lowerer, block, from, scope.InstanceMemberField(names), selects),
      .place = InPublishedScope{}};
}

// Descends one element through an interface port of the scope `from` stands
// in: the borrowed reference the parent bound there (LRM 25.3), selected, since
// a port carrying a range is one member standing for every instance bound to
// it. A connection this scope makes may pass one of its own ports on before
// the parent has connected it, so the port is asked for as another scope's is.
// Everything past it belongs to the unit the port names, which this artifact
// does not lower -- the same place an owned child whose body is another unit
// leaves it.
auto StepThroughInterfacePort(
    UnitLowerer& unit_lowerer, mir::Builder block, const ReachedPlace& from,
    hir::InterfacePortId port, std::span<const std::uint32_t> selects)
    -> ReachedPlace {
  const InterfacePortMember& member =
      OwnScopeOf(from, "StepThroughInterfacePort").TranslateInterfacePort(port);
  const ReachedPlace holding_port{
      .expr = ObjectAs(
          block,
          WithPortBound(unit_lowerer, block, from.expr, member.published),
          block.Get(from.expr).type),
      .place = from.place};
  return ReachedPlace{
      .expr = SelectedMember(
          unit_lowerer, block, holding_port, member.field, selects),
      .place = InPublishedScope{}};
}

// Projects the borrowed-pointer value the slot takes out of a typed place: the
// field access, addressed. Everything a scope's bodies declare with a lifetime
// longer than an activation is a field of the scope's object, so the place is
// already standing where the field is.
auto AddressTypedLeaf(
    UnitLowerer& unit_lowerer, mir::Builder block, const ReachedPlace& from,
    const mir::ClassFieldTarget& field, mir::TypeId slot_type) -> mir::ExprId {
  const mir::ExprId object =
      BuildObjectDeref(unit_lowerer.Unit(), block, from.expr);
  const mir::TypeId field_type = FieldTypeOf(unit_lowerer, field);
  const mir::ExprId access =
      block.Add(mir::MakeFieldAccessExpr(object, field, field_type));
  return block.Add(
      mir::Expr{
          .data = mir::AddressOfExpr{.operand = access}, .type = slot_type});
}

// Materializes where a route landed as the value its use reaches it by, one
// form per use. Data is the addressed member access, of a field this artifact
// declares or of one the target scope published.
auto MaterializeLeaf(
    UnitLowerer& unit_lowerer, mir::Builder block, const ReachedPlace& reached,
    const hir::DataLeaf& leaf) -> mir::ExprId {
  const mir::TypeId pointer_type = PointerTypeOf(unit_lowerer, leaf);
  return std::visit(
      Overloaded{
          [&](const hir::StructuralDataObjectLeaf& l) {
            const StructuralScopeLowerer& scope =
                OwnScopeOf(reached, "MaterializeLeaf");
            return AddressTypedLeaf(
                unit_lowerer, block, reached,
                scope.TranslateStructuralDataObject(l.object), pointer_type);
          },
          // A published member is reached through the target unit's own
          // object, whose pointer the step before it produced.
          [&](const hir::PublishedMemberLeaf& l) {
            return ReadPublishedMember(
                unit_lowerer, block, reached.expr, l.scope_class, l.member);
          }},
      leaf);
}

// An object is the one the steps landed on, which the last step already
// produced as a borrowed pointer. What the use holds that object as is a
// separate fact -- a receiver a call passes takes the scope every body is
// entered through, where a member read takes the object's own type -- so the
// value states the pointer's type rather than staying whatever the step
// happened to reach.
auto MaterializeLeaf(
    UnitLowerer& unit_lowerer, mir::Builder block, const ReachedPlace& reached,
    const hir::ScopeLeaf& leaf) -> mir::ExprId {
  return ObjectAs(block, reached.expr, PointerTypeOf(unit_lowerer, leaf));
}

// What a `disable` terminates: the target's own cell where this artifact lays
// out the scope declaring it, and otherwise the one the scope the steps reached
// published (LRM 9.6.2, 23.9).
auto MaterializeLeaf(
    UnitLowerer& unit_lowerer, mir::Builder block, const ReachedPlace& reached,
    const hir::DisableLeaf& leaf) -> mir::ExprId {
  const mir::TypeId pointer_type =
      DisableTargetPointerType(unit_lowerer.Unit().types);
  return std::visit(
      Overloaded{
          [&](const hir::DisableTargetLeaf& l) {
            const StructuralScopeLowerer& scope =
                OwnScopeOf(reached, "MaterializeLeaf");
            return AddressTypedLeaf(
                unit_lowerer, block, reached, scope.DisableTargetField(l.scope),
                pointer_type);
          },
          [&](const hir::PublishedDisableTargetLeaf& l) {
            return ReachPublishedDisableTarget(
                unit_lowerer, block, reached.expr, l);
          }},
      leaf);
}

// Walks from the base to whatever the last step lands on, which is a scope of
// the elaborated tree. What the walk is for -- reaching something the scope
// holds, or asking the scope a name -- is the caller's, so the walk ends here.
//
// The selects a route's steps were written with belong to the scope holding
// the route, which evaluates them where the walk is written.
auto BuildRouteWalk(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::RouteBase& base, std::span<const hir::PathStep> steps)
    -> diag::Result<ReachedPlace> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::Builder block = frame.Builder();
  ExprLowerer expr_lowerer = lowerer.Expressions();
  const SelectEvaluator evaluate_select =
      EvaluateSelectsIn(expr_lowerer, frame);
  ReachedPlace reached = BuildRouteAnchor(lowerer, frame, base);
  for (const hir::PathStep& step : steps) {
    auto next = std::visit(
        Overloaded{
            [&](hir::InstanceMemberId owned) -> diag::Result<ReachedPlace> {
              return StepToOwnedChild(
                  unit_lowerer, block, reached, owned, step.selects);
            },
            [&](const hir::InterfacePortId& port)
                -> diag::Result<ReachedPlace> {
              return StepThroughInterfacePort(
                  unit_lowerer, block, reached, port, step.selects);
            },
            // What another unit published belongs to that unit, so the route
            // has left this artifact.
            [&](const hir::PublishedScopeRef& published)
                -> diag::Result<ReachedPlace> {
              auto stepped = StepThroughPublished(
                  unit_lowerer, block, reached.expr, published, step.selects,
                  evaluate_select);
              if (!stepped) return std::unexpected(std::move(stepped.error()));
              return ReachedPlace{
                  .expr = *stepped, .place = InPublishedScope{}};
            }},
        step.names);
    if (!next) return std::unexpected(std::move(next.error()));
    reached = *std::move(next);
  }
  return reached;
}

// Composes what a route ends at: the walk above, then the leaf materialized
// where it landed. Appends to the frame's block and returns the value, for
// whoever uses it there -- a slot being filled, or an access.
template <typename Leaf>
auto BuildRouteValue(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::Route<Leaf>& route) -> diag::Result<mir::ExprId> {
  auto reached = BuildRouteWalk(lowerer, frame, route.base, route.steps);
  if (!reached) return std::unexpected(std::move(reached.error()));
  return MaterializeLeaf(
      lowerer.Owner(), frame.Builder(), *reached, route.leaf);
}

// Stores `value` into the scope's own `slot`. Every slot a scope settles is
// filled this way, once, and read directly at every use afterwards.
void FillScopeSlot(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::FieldId slot,
    mir::ExprId value) {
  mir::Class& mir_class = *frame.current_class.cls;
  mir::Builder block = frame.Builder();
  const mir::TypeId slot_type = mir_class.fields.Get(slot).type;
  const mir::ExprId self = block.Add(MakeSelfRefExpr(frame));
  const mir::ExprId target = block.Add(
      mir::MakeFieldAccessExpr(
          BuildObjectDeref(unit, block, self),
          mir::ClassFieldTarget{.owner = frame.current_class.id, .slot = slot},
          slot_type));
  const mir::ExprId assign =
      block.Add(mir::MakeAssignExpr(unit.builtins, target, value));
  block.AppendStmt(mir::ExprStmt{.expr = assign});
}

// Walks every stored route of one use where the object tree is whole, so what
// its slot holds is what the route ends at rather than anything it had to walk
// to reach it. A climbed route has no slot to fill. A route holding what is not
// yet supported is reported, and the others are still filled.
template <typename Leaf, typename Id>
void InstallStoredRoutes(
    StructuralScopeLowerer& lowerer, const WalkFrame& resolve_frame,
    const hir::RouteTable<Leaf, Id>& routes) {
  for (const Id hir_id : routes.Ids()) {
    const RouteReach& reach = lowerer.ReachOf(hir_id);
    std::visit(
        Overloaded{
            [](const ClimbedRoute&) {},
            [&](const StoredRoute& stored) {
              auto value =
                  BuildRouteValue(lowerer, resolve_frame, routes.Get(hir_id));
              if (!value) {
                lowerer.Refuse(std::move(value.error()));
                return;
              }
              FillScopeSlot(
                  lowerer.Owner().Unit(), resolve_frame, stored.slot, *value);
            }},
        reach);
  }
}

// Fills every slot the scope's walks keep, once the object tree is whole.
void InstallScopeRoutes(
    StructuralScopeLowerer& lowerer, const WalkFrame& resolve_frame) {
  const hir::ScopeRoutes& routes = lowerer.HirScope().routes;
  InstallStoredRoutes(lowerer, resolve_frame, routes.values);
  InstallStoredRoutes(lowerer, resolve_frame, routes.objects);
  InstallStoredRoutes(lowerer, resolve_frame, routes.disable_targets);
}

// The scope the execution's reports name.
auto OwningScope(const WalkFrame& frame) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  return block.Read(block.Add(MakeSelfRefExpr(frame)));
}

// The instance whose text creates an execution, which holds the seeds LRM
// 18.14.1 splits a static process's generator from. It is the scope the
// artifact's own class tree is rooted at, a fixed number of steps out from
// wherever the execution is declared, so the call reaches it by typed
// navigation over a distance the walk already knows.
auto CreatingInstance(UnitLowerer& unit_lowerer, const WalkFrame& frame)
    -> mir::ExprId {
  return BuildEnclosingScopeReceiver(
      frame, unit_lowerer.Unit(), frame.HopsToUnitRoot());
}

// The call of a process body, whose result is the execution it runs as.
auto StartedBody(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::CallableId body)
    -> mir::ExprId {
  return BuildOwnCallExpr(
      unit_lowerer.Unit(), frame, body, {},
      unit_lowerer.Unit().builtins.coroutine_void);
}

// The method saying which of what a process waits for its result rests on, or
// why it has none.
using DemandedMethod =
    std::expected<mir::CallableId, support::WaitsOnEveryInput>;

// A static process on the scope's class: the body it runs, a method of the
// class, the summary of what it accesses, from which the run reads what it
// writes, where the run is told that ahead, the method saying which of what it
// waits for its result rests on, or why it has none, and the member of the
// scope a `disable` finds it by, where it enters what one can name (LRM 9.6.2).
struct ProcessCallables {
  mir::CallableId body;
  std::optional<mir::ConstantId> summary;
  DemandedMethod demanded;
  std::optional<mir::ClassFieldTarget> activation;
};

// Adds the code of a static process to `owner` as a method of it.
auto AddProcessCallables(
    mir::CompilationUnit& unit, mir::ClassId owner, ProcessCode code)
    -> ProcessCallables {
  const auto add = [&](mir::CallableCode method) {
    return unit.AddClassCallable(owner, std::nullopt, std::move(method));
  };
  return ProcessCallables{
      .body = add(std::move(code.body)),
      .summary = code.summary,
      .demanded = std::move(code.demanded).transform(add),
      .activation = code.activation};
}

// The unit's record of what the source writes a procedure as. It is a value,
// which every object running the procedure shares, and holds no position, so
// moving the text changes it nowhere.
auto InternProcedureDescription(
    const mir::CompilationUnit& unit, const ProcedureDescription& described)
    -> mir::ConstantId {
  using Record = abi::ProcedureDescription;
  mir::LibraryRecordBuilder<Record> record(unit);
  record.Set(
      &Record::construct,
      mir::ConstantValue{mir::CStringValue{.text = described.construct}});
  record.Set(
      &Record::name,
      mir::ConstantValue{mir::CStringValue{.text = described.name}});
  record.Set(
      &Record::for_assertions,
      mir::NumberConstant(described.for_assertions ? 1 : 0));
  return std::move(record).Intern();
}

// A construct the source gives no name.
auto Unnamed(std::string_view construct) -> ProcedureDescription {
  return {
      .construct = std::string{construct}, .name = {}, .for_assertions = false};
}

// What the source writes `process` as: the procedure of its kind (LRM 9.2),
// which it names none of, or the assertion the procedure stands for.
auto DescriptionOf(const hir::Process& process) -> ProcedureDescription {
  return std::visit(
      Overloaded{
          [](const hir::InitialProcess&) {
            return Unnamed("initial procedure");
          },
          [](const hir::FinalProcess&) { return Unnamed("final procedure"); },
          [](const hir::AlwaysProcess&) { return Unnamed("always procedure"); },
          [](const hir::AlwaysFfProcess&) {
            return Unnamed("always_ff procedure");
          },
          [&](const hir::AlwaysCombProcess& comb) {
            return comb.assertion.has_value()
                       ? hir_to_mir::DescriptionOf(
                             process.body.controlled_assertions.Get(
                                 *comb.assertion))
                       : Unnamed("always_comb procedure");
          },
          [](const hir::AlwaysLatchProcess&) {
            return Unnamed("always_latch procedure");
          }},
      process.kind);
}

// What the source writes each of the drives a gate instance makes as: the
// gate, by its keyword, named as the instance is (LRM 28.3).
auto DescriptionOf(const hir::GateInstance& gate) -> ProcedureDescription {
  return {
      .construct = std::format("{} gate", hir::KeywordOf(gate.kind)),
      .name = gate.name,
      .for_assertions = false};
}

// What the source writes the processes a clocking block makes as: the block,
// named as it is (LRM 14.3).
auto DescriptionOf(const hir::ClockingBlockDecl& clocking)
    -> ProcedureDescription {
  return {
      .construct = "clocking block",
      .name = clocking.name,
      .for_assertions = false};
}

// What the process running what a clocking event has evaluated is described as:
// the event, the one construct common to everything it runs (LRM 16.5, 16.9.3).
auto DescriptionOfClockingEvent() -> ProcedureDescription {
  return {.construct = "clocking event", .name = {}, .for_assertions = true};
}

// The unit's record of a static process it starts: what kind of process it
// is, the summary of what it accesses, the method saying which of what it waits
// for its result rests on or why there is none, the member of its object that a
// `disable` finds it by, where the source writes it, `written_at`, unless a
// bind directive wrote it apart for each object (LRM 23.11), and what it writes
// it as. It is a value, which every instance starting the process shares, so
// nothing tells one object's process from another's by it.
auto InternProcessDefinition(
    UnitLowerer& unit_lowerer, support::StartKind kind,
    std::optional<mir::ConstantId> summary, const DemandedMethod& demanded,
    std::optional<mir::ClassFieldTarget> activation, source::SpanId written_at,
    const ProcedureDescription& described) -> mir::ConstantId {
  using Record = abi::ProcessDefinition;
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::ConstantId description =
      InternProcedureDescription(unit, described);
  mir::LibraryRecordBuilder<Record> record(unit);
  record.Set(
      &Record::kind, mir::NumberConstant(static_cast<std::int64_t>(kind)));
  record.Set(
      &Record::summary, summary.has_value()
                            ? mir::AddressConstant(
                                  mir::ConstantRef{.constant = *summary},
                                  unit.constants.Get(*summary).type)
                            : mir::NullConstant());
  record.Set(
      &Record::demanded,
      demanded.has_value()
          ? mir::AddressConstant(
                mir::FunctionRef{.callable = *demanded},
                mir::FunctionTypeOf(
                    unit.types, unit.callables.Get(*demanded).code))
          : mir::NullConstant());
  record.Set(
      &Record::waits_on_every_input,
      mir::NumberConstant(
          demanded.has_value() ? 0 : std::to_underlying(demanded.error())));
  record.Set(
      &Record::written_at,
      mir::SuppliedPositionIndex(unit, written_at).has_value()
          ? mir::NullConstant()
          : mir::ConstantValue{mir::SourceLocationAddress(unit, written_at)});
  record.Set(
      &Record::description, mir::AddressConstant(
                                mir::ConstantRef{.constant = description},
                                unit.constants.Get(description).type));
  record.Set(
      &Record::has_activation,
      mir::NumberConstant(activation.has_value() ? 1 : 0));
  record.Set(
      &Record::activation_offset,
      activation.has_value()
          ? mir::ConstantValue{mir::OffsetOfValue{.member = *activation}}
          : mir::NumberConstant(0));
  return std::move(record).Intern();
}

// Hands `process` to the run, in the scope's `activate` body, as a static
// process of `kind` that evaluates the code of `runs_as` (LRM 9.2, 24.3.1),
// with where the source writes it, which a bind directive may write apart for
// each object (LRM 23.11), and what it writes it as. Its body runs on the
// scope, which its summary of accesses is read on. Every process is handed
// over as the coroutine it is; the rewrite of a body that stops only at its
// head hands it over as a reaction instead.
void AppendRegistration(
    UnitLowerer& unit_lowerer, const WalkFrame& activate_frame,
    mir::ExprId runs_as, ProcessCallables process, support::StartKind kind,
    source::SpanId written_at, const ProcedureDescription& described) {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = activate_frame.Builder();
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = support::BuiltinFn::kRegisterCoroutine},
                  {OwningScope(activate_frame),
                   CreatingInstance(unit_lowerer, activate_frame), runs_as,
                   mir::BuildConstantAddress(
                       unit,
                       InternProcessDefinition(
                           unit_lowerer, kind, process.summary,
                           process.demanded, process.activation, written_at,
                           described),
                       block),
                   BuildSourceLocationIn(unit, activate_frame, written_at),
                   StartedBody(unit_lowerer, activate_frame, process.body)},
                  unit.builtins.void_type))});
}

// Registers a continuous driver at the scope's activation: the code of one
// that runs a process, as methods of `owner` -- the unit's callables are added
// here, at their owner, so a drive's lowering answers its code rather than
// adding it -- and for a drive the run carries, only the seed it draws. A
// continuous driver, alone among static processes, may be created by one
// instance's text and evaluate another's code: the drive across a child's
// output port is created by the instantiation and reads the child's port (LRM
// 4.9.6). It is seeded from the instance whose text creates it, whether or not
// it runs a process, and runs in the region set of `runs_as` (LRM 18.14.1,
// 24.3.2).
void AppendDriverRegistration(
    UnitLowerer& unit_lowerer, const WalkFrame& activate_frame,
    mir::ClassId owner, mir::ExprId runs_as, LoweredDrive drive,
    source::SpanId written_at, const ProcedureDescription& described) {
  std::visit(
      Overloaded{
          [&](ProcessCode& code) {
            AppendRegistration(
                unit_lowerer, activate_frame, runs_as,
                AddProcessCallables(
                    unit_lowerer.Unit(), owner, std::move(code)),
                support::StartKind::kContinuousDriver, written_at, described);
          },
          [&](const CarriedDrive&) {
            mir::Builder block = activate_frame.Builder();
            block.AppendStmt(
                mir::ExprStmt{
                    .expr = block.Add(
                        mir::MakeCallExpr(
                            mir::Direct{
                                .target = support::BuiltinFn::
                                    kSeedUnregisteredProcess},
                            {CreatingInstance(unit_lowerer, activate_frame)},
                            unit_lowerer.Unit().builtins.void_type))});
          }},
      drive);
}

// Registers `process` in the scope's `activate` body as a process of `kind`,
// which says which turn it starts in with the scope (LRM 9.2), evaluating the
// code of the instance whose text holds it.
void AppendProcessRegistration(
    UnitLowerer& unit_lowerer, const WalkFrame& activate_frame,
    ProcessCallables process, support::StartKind kind,
    source::SpanId written_at, const ProcedureDescription& described) {
  AppendRegistration(
      unit_lowerer, activate_frame,
      CreatingInstance(unit_lowerer, activate_frame), process, kind, written_at,
      described);
}

// The same for a process the tool synthesizes, of whose accesses the run is
// told nothing ahead.
void AppendProcessRegistration(
    UnitLowerer& unit_lowerer, const WalkFrame& activate_frame,
    mir::CallableId body, support::StartKind kind, source::SpanId written_at,
    const ProcedureDescription& described) {
  AppendProcessRegistration(
      unit_lowerer, activate_frame,
      ProcessCallables{
          .body = body,
          .summary = std::nullopt,
          .demanded =
              std::unexpected(support::WaitsOnEveryInput::kWaitsForOccurrences),
          .activation = std::nullopt},
      kind, written_at, described);
}

// Registers what watches the conditions one concurrent assertion tests between
// the ticks of its clock, where it has such conditions, which waits as an
// `always` procedure does. It is the assertion, as the source writes it.
void AppendWatcherRegistration(
    UnitLowerer& unit_lowerer, const WalkFrame& activate_frame,
    std::optional<mir::CallableCode> watcher, source::SpanId written_at,
    const ProcedureDescription& described) {
  if (!watcher.has_value()) return;
  AppendProcessRegistration(
      unit_lowerer, activate_frame,
      unit_lowerer.Unit().AddClassCallable(
          activate_frame.current_class.id, std::nullopt, *std::move(watcher)),
      support::StartKind::kAlwaysWaitingFirst, written_at, described);
}

// Registers `body`, a final procedure of the scope, to be called at the end of
// simulation (LRM 9.2.3). It is a function rather than a process, so the run is
// handed a call of it on this scope, which it keeps until then, as a C library
// keeps what `atexit` is handed, with where and as what the source writes it.
void AppendFinalRegistration(
    UnitLowerer& unit_lowerer, const WalkFrame& activate_frame,
    mir::CallableId body, source::SpanId written_at,
    const ProcedureDescription& described) {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = activate_frame.Builder();
  ClosureBuilder call(unit, activate_frame, support::ClosureKind::kFn);
  call.Body().AppendStmt(
      mir::ExprStmt{
          .expr = BuildOwnCallExpr(
              unit, call.Frame(), body, {}, unit.builtins.void_type)});
  const mir::ExprId kept = BuildKeptClosure(unit, block, call.BuildVoid());
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = support::BuiltinFn::kRegisterFinal},
                  {OwningScope(activate_frame),
                   CreatingInstance(unit_lowerer, activate_frame), kept,
                   BuildSourceLocationIn(unit, activate_frame, written_at),
                   mir::BuildConstantAddress(
                       unit, InternProcedureDescription(unit, described),
                       block)},
                  unit.builtins.void_type))});
}

// Whether the first thing `stmt` does is wait for a change, by an event control
// (LRM 9.4.2) that is the statement, the first statement of the block it is,
// or the body of the loop it is that repeats without a test. A delay first
// reads its length, and a cycle delay its count: the clocking block's event a
// cycle delay waits on is triggered in the Observed region (LRM 14.10), after
// every procedure has started, so it waits as early as it needs to either way.
auto OpensWaitingForAChange(const hir::ProceduralBody& body, hir::StmtId stmt)
    -> bool {
  return std::visit(
      Overloaded{
          [&](const hir::BlockStmt& block) {
            return !block.statements.empty() &&
                   OpensWaitingForAChange(body, block.statements.front());
          },
          [&](const hir::ForeverStmt& loop) {
            return OpensWaitingForAChange(body, loop.body);
          },
          [](const hir::TimedStmt& timed) {
            return std::visit(
                Overloaded{
                    [](const hir::DelayControl&) { return false; },
                    [](const hir::EventControl&) { return true; },
                    [](const hir::ImplicitEventControl&) { return true; },
                    [](const hir::CycleDelay&) { return false; }},
                timed.timing);
          },
          [](const hir::EmptyStmt&) { return false; },
          [](const hir::VarDeclStmt&) { return false; },
          [](const hir::ExprStmt&) { return false; },
          [](const hir::ForkStmt&) { return false; },
          [](const hir::IfStmt&) { return false; },
          [](const hir::CaseStmt&) { return false; },
          [](const hir::PatternCaseStmt&) { return false; },
          [](const hir::RandCaseStmt&) { return false; },
          [](const hir::AssertStmt&) { return false; },
          [](const hir::CoverStmt&) { return false; },
          [](const hir::ConcurrentAssertStmt&) { return false; },
          [](const hir::ConcurrentCoverStmt&) { return false; },
          [](const hir::ExpectStmt&) { return false; },
          [](const hir::ForStmt&) { return false; },
          [](const hir::ForeachStmt&) { return false; },
          [](const hir::WhileStmt&) { return false; },
          [](const hir::RepeatStmt&) { return false; },
          [](const hir::DoWhileStmt&) { return false; },
          [](const hir::BreakStmt&) { return false; },
          [](const hir::ContinueStmt&) { return false; },
          [](const hir::ReturnStmt&) { return false; },
          [](const hir::DelayedAssignStmt&) { return false; },
          [](const hir::EventTriggerStmt&) { return false; },
          [](const hir::WaitStmt&) { return false; },
          [](const hir::WaitOrderStmt&) { return false; },
          [](const hir::WaitForkStmt&) { return false; },
          [](const hir::DisableForkStmt&) { return false; },
          [](const hir::DisableStmt&) { return false; },
          [](const hir::ProceduralContinuousAssignStmt&) { return false; },
          [](const hir::ProceduralContinuousEndStmt&) { return false; },
          [](const hir::ConstraintStmt&) { return false; }},
      body.stmts.Get(stmt).data);
}

// Composes the value a port member takes from the handles its connection
// supplies: the handle itself where the member stands for one object, held the
// way the member holds it, and the sequence of what the dimension below holds
// where it stands for several. The ranges are the child's own published ones,
// so how many the parent supplies per dimension is what the child declares
// rather than a second count. `held` is what the member holds at this depth,
// and `next` walks the handles in the order the port's dimensions count them.
auto ComposeBoundObjects(
    UnitLowerer& unit_lowerer, mir::Builder block,
    std::span<const hir::UnpackedRange> ranges, mir::TypeId held,
    std::span<const mir::ExprId> handles, std::size_t& next) -> mir::ExprId {
  if (ranges.empty()) {
    if (next >= handles.size()) {
      throw InternalError(
          "ComposeBoundObjects: the connection supplies one instance per "
          "object the port stands for, which is checked where it is recorded");
    }
    return ObjectAs(block, handles[next++], held);
  }
  const mir::TypeId element =
      mir::SequenceElementType(unit_lowerer.Unit().types, held);
  const std::uint64_t count = ranges.front().ElementCount();
  std::vector<mir::ExprId> elements;
  elements.reserve(count);
  for (std::uint64_t i = 0; i < count; ++i) {
    elements.push_back(ComposeBoundObjects(
        unit_lowerer, block, ranges.subspan(1), element, handles, next));
  }
  return block.Add(BuildSequenceConstructionCall(
      unit_lowerer.Unit(), block, held, std::move(elements)));
}

// Binds a child's interface port to the interface instances the connection
// names (LRM 25.3), where the object tree is complete: the route to the
// child's member yields a pointer to the slot the child holds, the routes to
// the interfaces yield the objects, and one store fills the one with the
// other. The child owns no storage on either side, so nothing else happens
// here -- the same shape a `ref` port's alias bind takes, over objects rather
// than a cell.
auto InstallInterfacePortConnection(
    StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::InterfacePortConnection& conn) -> diag::Result<void> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::Builder block = frame.Builder();
  // What the member holds is a handle on each object it stands for, which is
  // the same function of its declared type the declaring unit built it from.
  const hir::DataCell port = hir::CellOf(conn.endpoint.leaf);
  const mir::TypeId member_type = unit_lowerer.MemberCellType(
      unit_lowerer.TranslateType(port.type), port.storage);
  auto nav = BuildRouteValue(lowerer, frame, conn.endpoint);
  if (!nav) return std::unexpected(std::move(nav.error()));
  const mir::ExprId target =
      block.Deref(unit_lowerer.Unit().types, *nav, member_type);

  std::vector<mir::ExprId> handles;
  handles.reserve(conn.peers.size());
  for (const hir::ObjectRoute& peer : conn.peers) {
    auto handle = BuildRouteValue(lowerer, frame, peer);
    if (!handle) return std::unexpected(std::move(handle.error()));
    handles.push_back(*handle);
  }
  const auto* objects =
      unit_lowerer.Hir().types.Get(port.type).As<hir::UnitObjectsType>();
  if (objects == nullptr) {
    throw InternalError(
        "InstallInterfacePortConnection: an interface port's type is the set "
        "of instances it stands for");
  }
  std::size_t next = 0;
  const mir::ExprId value = ComposeBoundObjects(
      unit_lowerer, block, objects->ranges, member_type, handles, next);
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeAssignExpr(
                  unit_lowerer.Unit().builtins, target, value))});
  return {};
}

// Makes each interface port connection of the scope, in the body that does so
// for the library, which says of each whether it is to be made now: a
// connection may name its interface through a port another one connects (LRM
// 23.6), and asks for that one as it is made. A connection holding what is not
// yet supported is reported, and the others are still made.
void InstallInterfacePortConnections(
    StructuralScopeLowerer& lowerer, const WalkFrame& body_frame) {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const hir::StructuralScope& scope = lowerer.HirScope();
  for (const hir::PortConnectionId id : scope.port_connections.Ids()) {
    const hir::PortConnection& made = scope.port_connections.Get(id);
    const auto* conn = std::get_if<hir::InterfacePortConnection>(&made.kind);
    if (conn == nullptr) continue;
    const diag::FailureContext at(made.span);
    const WalkFrame frame = body_frame.WithSpan(made.span);
    mir::Builder block = frame.Builder();
    const auto child = BuildRouteWalk(
        lowerer, frame, conn->endpoint.base, conn->endpoint.steps);
    if (!child) {
      lowerer.Refuse(child.error());
      continue;
    }
    const mir::ExprId to_be_made = ClaimPortConnection(
        unit_lowerer, block, child->expr,
        std::get<hir::PublishedMemberLeaf>(conn->endpoint.leaf).member);
    mir::Block connecting;
    if (auto installed = InstallInterfacePortConnection(
            lowerer, frame.WithBlock(&connecting), *conn);
        !installed) {
      lowerer.Refuse(std::move(installed.error()));
      continue;
    }
    block.AppendIfThen(to_be_made, std::move(connecting));
  }
}

// A run of `width` positions of a join's side, as the parts of nets that have
// them, each a path that evaluates nothing. It is one part, or, for a select of
// a name a modport joins nets under (LRM 25.5.4), the select counted in each of
// those nets, of which each position lies in one and outside every other.
// Positions that meet several of the side beside them, or that stand between
// two sides, are named at each place they meet one, which a path that evaluates
// nothing may be.
struct JoinedRun {
  std::vector<AccessPath> parts;
  std::uint32_t width = 0;
};

// The runs of positions `lvalue` names, most significant first, with what
// reaching each computes evaluated in the frame's block, once.
auto LowerJoinedRuns(
    const mir::CompilationUnit& unit, const WalkFrame& resolve_frame,
    const Lvalue& lvalue) -> diag::Result<std::vector<JoinedRun>> {
  using Runs = diag::Result<std::vector<JoinedRun>>;
  mir::Builder block = resolve_frame.Builder();
  const auto one_run = [&](std::vector<AccessPath> parts) -> Runs {
    for (AccessPath& part : parts) {
      part = Settled(unit, resolve_frame, std::move(part));
      // A net no net type resolves holds its value whole rather than as
      // positions a resolution folds, so a connection or an alias reaching one
      // is not yet carried out (LRM 6.6.7).
      if (!unit.types.Get(block.Get(OwnerPlace(part)).type)
               .Defines(support::BuiltinFn::kNetJoin)) {
        return diag::Fail(
            block.CurrentSpan(), diag::DiagCode::kUnsupportedPortConnectionForm,
            "a connection or an alias reaching a net whose data type no net "
            "type resolves is not yet supported");
      }
    }
    // Every position takes part, as many as the type numbers (LRM 6.7.1).
    const auto width = static_cast<std::uint32_t>(mir::PositionCountOf(
        unit, PathValueType(unit, block.Body(), parts.front())));
    return std::vector{JoinedRun{.parts = std::move(parts), .width = width}};
  };
  return std::visit(
      Overloaded{
          [&](const AccessPath& place) { return one_run({place}); },
          [&](const LvalueJoin& join) -> Runs {
            const auto each = [&](const auto& operands) -> Runs {
              std::vector<JoinedRun> runs;
              for (const Lvalue& operand : operands) {
                auto named = LowerJoinedRuns(unit, resolve_frame, operand);
                if (!named) return named;
                std::ranges::move(*named, std::back_inserter(runs));
              }
              return runs;
            };
            // The first operand of a concatenation is the most significant
            // (LRM 11.4.12), and the first element or member of an unpacked
            // value is numbered from its first position.
            return std::visit(
                Overloaded{
                    [&](const PackedJoin&) { return each(join.operands); },
                    [&](const UnpackedJoin&) {
                      return each(std::views::reverse(join.operands));
                    }},
                join.kind);
          },
          [&](const LvalueSlice& slice) {
            return one_run(SelectedParts(unit, block, slice, lvalue.type));
          },
          [](const StreamTarget&) -> Runs {
            throw InternalError(
                "a streaming concatenation is no net lvalue, so the front end "
                "refuses one where nets are joined -- please report this as a "
                "bug");
          }},
      lvalue.form);
}

// One side of a coupling: the position within its net that lies `offset`
// positions into `part`, and the run of the part the net has.
auto JoinSideAt(
    mir::CompilationUnit& unit, const WalkFrame& frame, const AccessPath& part,
    std::uint32_t offset) -> mir::NetJoinSide {
  mir::Builder block = frame.Builder();
  const PositionsOfPart within = PositionsWithinNet(unit, frame, part);
  return mir::NetJoinSide{
      .position = mir::BuildMachineIntBinary(
          unit, block, mir::BinaryOp::kAdd, within.first,
          mir::BuildMachineIntLiteral(unit, block, std::int64_t{offset})),
      .reached_first = within.reached_first,
      .reached_count = within.reached_count};
}

// Equally many positions of two runs that one construct places in the same
// resolution: where the shared positions start in each run, and how many there
// are.
struct Coupling {
  const JoinedRun* here = nullptr;
  std::uint32_t here_offset = 0;
  const JoinedRun* there = nullptr;
  std::uint32_t there_offset = 0;
  std::uint32_t width = 0;
};

// What two sides of one construct say about each other. LRM 10.11 gives an
// overlay the bit overlay rules of a packed union with the same member types,
// so correspondence goes position-wise from the most significant end. The two
// sides' runs need not fall at the same boundaries, so each coupling is as wide
// as the shorter of the two runs it stands between, and whichever side it
// exhausts advances. The two sides cover equally many positions.
auto CoupleSides(
    std::span<const JoinedRun> left, std::span<const JoinedRun> right)
    -> std::vector<Coupling> {
  std::vector<Coupling> couplings;
  std::size_t at_left = 0;
  std::size_t at_right = 0;
  std::uint32_t taken_left = 0;
  std::uint32_t taken_right = 0;
  while (at_left < left.size() && at_right < right.size()) {
    const JoinedRun& here = left[at_left];
    const JoinedRun& there = right[at_right];
    const std::uint32_t width =
        std::min(here.width - taken_left, there.width - taken_right);
    couplings.push_back(
        Coupling{
            .here = &here,
            .here_offset = here.width - taken_left - width,
            .there = &there,
            .there_offset = there.width - taken_right - width,
            .width = width});
    taken_left += width;
    taken_right += width;
    if (taken_left == here.width) {
      ++at_left;
      taken_left = 0;
    }
    if (taken_right == there.width) {
      ++at_right;
      taken_right = 0;
    }
  }
  return couplings;
}

// Whether `coupling` joins `here` and `there`, two whole nets of one type: each
// part names its whole net, and the coupling covers every position of the two.
auto JoinsWholeNetsOfOneType(
    const mir::CompilationUnit& unit, const mir::Builder& block,
    const Coupling& coupling, const AccessPath& here, const AccessPath& there)
    -> bool {
  return NamesTheWhole(unit, block.Body(), here) &&
         NamesTheWhole(unit, block.Body(), there) &&
         block.Get(OwnerPlace(here)).type ==
             block.Get(OwnerPlace(there)).type &&
         coupling.width == coupling.here->width;
}

// The statement of what one coupling joins of `here_part` and `there_part`, one
// part of each of its runs. Both nets are named whole and the positions say
// which of them the coupling reached, so what a backend meets is one call with
// every operand stated. A coupling of two whole nets of one type states that
// alone, which is all a join of the two needs.
auto BuildNetJoinStmt(
    mir::CompilationUnit& unit, const WalkFrame& frame,
    const Coupling& coupling, const AccessPath& here_part,
    const AccessPath& there_part) -> mir::Stmt {
  mir::Builder block = frame.Builder();
  const mir::ExprId other = OwnerPlace(there_part);
  const mir::TypeId net_ptr_type = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = block.Get(other).type,
          .ownership = mir::PointerOwnership::kBorrowed}});
  const mir::ExprId here = OwnerPlace(here_part);
  const mir::ExprId there =
      block.Add(mir::MakeAddressOfExpr(other, net_ptr_type));
  if (JoinsWholeNetsOfOneType(unit, block, coupling, here_part, there_part)) {
    return mir::Stmt{
        .data = mir::ExprStmt{
            .expr = block.Add(
                mir::MakeNetJoinWholeCallExpr(
                    here, there, unit.builtins.void_type))}};
  }
  const mir::NetJoinSide here_side =
      JoinSideAt(unit, frame, here_part, coupling.here_offset);
  const mir::NetJoinSide there_side =
      JoinSideAt(unit, frame, there_part, coupling.there_offset);
  const mir::ExprId width =
      mir::BuildMachineIntLiteral(unit, block, coupling.width);
  return mir::Stmt{
      .data = mir::ExprStmt{
          .expr = block.Add(
              mir::MakeNetJoinCallExpr(
                  here, there, here_side, there_side, width,
                  unit.builtins.void_type))}};
}

// The subroutine of the scope `published` publishes at `callable`, which one
// the scope leaves to a connected module is (LRM 25.7).
auto PublishedSubroutineOf(
    const hir::ScopePublication& published, hir::PublishedCallableId callable)
    -> hir::StructuralSubroutineId {
  return std::visit(
      Overloaded{
          [](hir::StructuralSubroutineId subroutine) { return subroutine; },
          [](const hir::ClockingOutputLanding&) -> hir::StructuralSubroutineId {
            throw InternalError(
                "hir_to_mir: a subroutine left to a connected module is one "
                "the source declared -- please report this as a bug");
          }},
      published.callables.Get(callable));
}

// Which of the subroutines `published` leaves to a connected module the
// subroutine `subroutine` of the scope is.
auto ExternOf(
    const hir::ScopePublication& published,
    hir::StructuralSubroutineId subroutine) -> hir::PublishedExternId {
  for (const hir::PublishedExternId id : published.signature.externs.Ids()) {
    if (PublishedSubroutineOf(
            published, published.signature.externs.Get(id).callable) ==
        subroutine) {
      return id;
    }
  }
  throw InternalError(
      "hir_to_mir: a subroutine with no body is one its scope leaves to a "
      "connected module -- please report this as a bug");
}

// Makes the callback for `definition`, the method of the scope's class lowering
// `defined`, declared at `declared_at`, on the object being resolved, and hands
// it to the interface's object, which keeps it.
void InstallExternDefinition(
    const StructuralScopeLowerer& lowerer, const WalkFrame& resolve_frame,
    const hir::ExternDefinition& defined, mir::CallableId definition,
    source::SpanId declared_at) {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::ClassId published =
      unit_lowerer.ScopeClassIdentity(defined.scope_class);
  const ExternBinding& binding =
      unit_lowerer.ExternBindingsOf(published)[defined.of.value];
  const mir::ClassId callback =
      DefineExternCallback(unit_lowerer, definition, declared_at, binding);
  const mir::ExprId interface =
      lowerer.RouteEnd(resolve_frame, defined.target.id);

  mir::Builder block = resolve_frame.Builder();
  const mir::TypeId callback_handle = unit.types.Intern(
      mir::Type{mir::ManagedRefType{
          .pointee =
              unit.types.Intern(mir::Type{mir::ObjectType{.of = callback}})}});
  const mir::ExprId made = block.Add(
      mir::MakeNewExpr(
          block.Add(
              mir::MakeObjectConstructionExpr(
                  *mir::AllocatedType(unit.types, callback_handle),
                  {block.Read(block.Add(MakeSelfRefExpr(resolve_frame)))})),
          callback_handle));
  const mir::ExprId handed = block.Add(
      mir::Expr{
          .data = mir::CastExpr{.operand = made}, .type = binding.handle});
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Virtual{
                      .receiver = BuildObjectDeref(unit, block, interface),
                      .slot = mir::VirtualSlot{.introduced_by = binding.bind}},
                  {handed}, unit.builtins.void_type))});
}

// Realizes the positions of nets one of this scope's constructs places in one
// resolution (LRM 23.3.3.7, 10.11), as statements in the resolve body, beside
// the `ref` port's bind: no driver is attached and no process is registered,
// because what a join states is which contributions resolve together and not an
// edge anything travels along. Being the same physical net is transitive, so
// stating it between each side and the next states it among all of them.
auto InstallNetJoin(
    StructuralScopeLowerer& lowerer, WalkFrame resolve_frame,
    const hir::NetJoin& join) -> diag::Result<void> {
  const diag::FailureContext at(join.span);
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const WalkFrame joined = resolve_frame.WithSpan(join.span);
  mir::Builder block = joined.Builder();
  std::vector<std::vector<JoinedRun>> sides;
  sides.reserve(join.sides.size());
  for (const hir::ExprId side : join.sides) {
    ExprLowerer expressions = lowerer.Expressions();
    auto named = LowerLvalue(
        expressions, lowerer.HirScope().code.exprs.Get(side), joined);
    if (!named) return std::unexpected(std::move(named.error()));
    auto runs = LowerJoinedRuns(unit, joined, *named);
    if (!runs) return std::unexpected(std::move(runs.error()));
    sides.push_back(*std::move(runs));
  }
  // Every member of an alias is the same size (LRM 10.11), which the front
  // end checks; an inout port may be connected to a net of another width
  // (LRM 23.3.3.3), and the positions past the shorter side are not yet
  // carried out.
  const auto position_count = [](std::span<const JoinedRun> side) {
    std::uint64_t count = 0;
    for (const JoinedRun& run : side) count += run.width;
    return count;
  };
  for (const std::vector<JoinedRun>& side : sides) {
    if (position_count(side) != position_count(sides.front())) {
      return diag::Fail(
          block.CurrentSpan(), diag::DiagCode::kUnsupportedPortConnectionForm,
          "an inout port connected to a net of a different width is not "
          "yet supported");
    }
  }
  for (std::size_t next = 1; next < sides.size(); ++next) {
    for (const Coupling& coupling : CoupleSides(sides[next - 1], sides[next])) {
      for (const AccessPath& here : coupling.here->parts) {
        for (const AccessPath& there : coupling.there->parts) {
          block.AppendStmt(
              BuildNetJoinStmt(unit, joined, coupling, here, there));
        }
      }
    }
  }
  return {};
}

// Realizes every join of nets this scope's constructs state. A join holding
// what is not yet supported is reported, and the others are still realized.
void InstallNetJoins(StructuralScopeLowerer& lowerer, WalkFrame resolve_frame) {
  for (const hir::NetJoin& join : lowerer.HirScope().net_joins) {
    if (auto joined = InstallNetJoin(lowerer, resolve_frame, join); !joined) {
      lowerer.Refuse(std::move(joined.error()));
    }
  }
}

// The logic value a pull places on each bit (LRM 28.10), and none where an
// unconnected input is pulled to nothing (LRM 22.9).
auto PulledBit(support::UnconnectedDrive pull)
    -> std::optional<value::FourStateBit> {
  switch (pull) {
    case support::UnconnectedDrive::kNone:
      return std::nullopt;
    case support::UnconnectedDrive::kPull0:
      return value::FourStateBit::kZero;
    case support::UnconnectedDrive::kPull1:
      return value::FourStateBit::kOne;
  }
  throw InternalError("PulledBit: an unconnected drive of no kind");
}

// Drives an input part left unconnected. Under a pull, a pull source gives the
// part its logic value on each bit, at pull strength, so that a stronger driver
// of the part outweighs it (LRM 22.9, 28.10, 28.12.1); the value never changes,
// so the drive gives it once. With no pull nothing writes the part, which holds
// what an unconnected input of its kind holds: a variable its initial value, a
// net high impedance (LRM 23.3.3.3).
auto InstallUnconnectedInputPart(
    StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const WalkFrame& resolve_frame, const WalkFrame& init_frame,
    const WalkFrame& activate_frame, const hir::PortCellEndpoint& cell,
    support::UnconnectedDrive pull, std::span<const hir::StaticPrefix> writes)
    -> diag::Result<void> {
  const std::optional<value::FourStateBit> bit = PulledBit(pull);
  if (!bit.has_value()) return {};
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::Expr& part = lowerer.HirScope().code.exprs.Get(cell.cell);
  const mir::TypeId part_type = unit_lowerer.TranslateType(part.type);
  auto drive = LowerContinuousDrive(
      lowerer, frame, resolve_frame, init_frame,
      ContinuousDrive{
          .destination =
              [&](const WalkFrame& in) {
                ExprLowerer expr_lowerer = lowerer.Expressions();
                return LowerLvalue(expr_lowerer, part, in);
              },
          .source =
              BuiltDrive{
                  .value =
                      [&](const WalkFrame& in) {
                        return BuildFilledValue(
                            unit, in.Builder(), part_type, *bit);
                      },
                  .enable = std::nullopt},
          .strength = support::DriveBothAt(support::StrengthLevel::kPull),
          .transition = TransitionOf::kGivenValue,
          .delay = std::nullopt,
          .sensitivity = {},
          .writes = writes,
          .evaluated_in = hir::ExecutionOf(unit_lowerer.Hir().definition)});
  if (!drive) return std::unexpected(std::move(drive.error()));
  AppendDriverRegistration(
      unit_lowerer, activate_frame, frame.current_class.id,
      CreatingInstance(unit_lowerer, activate_frame), *std::move(drive),
      activate_frame.span, Unnamed("unconnected_drive"));
  return {};
}

// Brings up every clocking block the scope declares (LRM 14), one copy per
// instance like an always procedure (LRM 14.7): its own storage -- what notes
// each occurrence of its clocking event, the copy each input skewed by a delay
// reads, and what an output onto a variable commits by -- installed as
// declared variables are; the execution sampling it inside each occurrence of
// its clocking event (LRM 14.10, 14.13) and each skewed input's follower,
// executions of no lineage that start with the always procedures; each net
// output's driver, a continuous drive from the block's variable (LRM 14.16);
// and the method landing each output's drives, which overrides the one its
// published class introduced (LRM 14.16). A block holding what is not yet
// supported is reported, and the others are still brought up.
void InstallClockingBlocks(
    StructuralScopeLowerer& lowerer, const ScopeBodyFrames& frames) {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::StructuralScope& hir_scope = lowerer.HirScope();
  mir::Builder construct = frames.ctor.Builder();
  const auto own_place = [&](mir::ClassFieldTarget field) {
    return BuildOwnFieldExpr(
        unit, construct, frames.ctor, field, FieldTypeOf(unit_lowerer, field));
  };
  const auto install_cell = [&](mir::ClassFieldTarget field, hir::TypeId type) {
    construct.AppendStmt(
        mir::ExprStmt{
            .expr = construct.Add(
                mir::MakeCapabilityInstallCallExpr(
                    own_place(field),
                    BuildDeclaredInitialValue(unit_lowerer, frames.ctor, type),
                    support::BuiltinFn::kInitialize,
                    unit.builtins.void_type))});
  };
  // What every output onto one variable shares is brought up once.
  std::set<hir::StructuralDataObjectId> installed_commits;
  const auto install = [&](hir::ClockingBlockId id) -> diag::Result<void> {
    const hir::ClockingBlockDecl& clocking = hir_scope.clocking_blocks.Get(id);
    const diag::FailureContext at_block(clocking.span);
    const ClockingFields& fields = lowerer.ClockingFieldsOf(id);
    const hir::TypeId event_type =
        hir_scope.structural_data_objects.Get(clocking.block_event).type;
    install_cell(fields.occurrence, event_type);
    const auto started =
        [&](diag::Result<mir::CallableCode> execution) -> diag::Result<void> {
      if (!execution) return std::unexpected(std::move(execution.error()));
      const mir::CallableId body = unit.AddClassCallable(
          frames.ctor.current_class.id, std::nullopt, std::move(*execution));
      AppendProcessRegistration(
          unit_lowerer, frames.activate, body, support::StartKind::kObserver,
          clocking.span, DescriptionOf(clocking));
      return {};
    };
    if (auto r = started(LowerClockingSampler(lowerer, frames.ctor, id)); !r) {
      return r;
    }
    for (const hir::ClockvarId at : clocking.clockvars.Ids()) {
      const hir::Clockvar& clockvar = clocking.clockvars.Get(at);
      const diag::FailureContext at_clockvar(clockvar.span);
      const ClockvarFields& own = fields.clockvars.Get(at);
      if (own.copy.has_value()) {
        install_cell(
            *own.copy,
            hir_scope.structural_data_objects.Get(clockvar.input->sample).type);
        if (auto r =
                started(LowerClockingFollower(lowerer, frames.ctor, id, at));
            !r) {
          return r;
        }
      }
      if (own.commit.has_value() &&
          installed_commits.insert(clockvar.output->driving).second) {
        install_cell(own.commit->applying, event_type);
        construct.AppendStmt(
            mir::ExprStmt{
                .expr = construct.Add(
                    mir::MakeAssignExpr(
                        unit.builtins, own_place(own.commit->kept),
                        ConvertToType(
                            unit, construct,
                            mir::BuildIntLiteral(unit, construct, 0),
                            unit.builtins.bit1)))});
      }
      if (!clockvar.output.has_value()) continue;
      // LRM 14.16: a net output's driver, updated as if by a continuous
      // assignment from the variable inside the block, at (strong1, strong0).
      auto driven = std::visit(
          Overloaded{
              [&](const hir::NetSignal& nets) -> diag::Result<void> {
                auto driver = LowerContinuousDrive(
                    lowerer, frames.ctor.WithSpan(clockvar.span),
                    frames.resolve.WithSpan(clockvar.span),
                    frames.init.WithSpan(clockvar.span),
                    ContinuousDrive{
                        .destination =
                            [&](const WalkFrame& frame) {
                              ExprLowerer expr_lowerer = lowerer.Expressions();
                              return LowerLvalue(
                                  expr_lowerer,
                                  hir_scope.code.exprs.Get(clockvar.signal),
                                  frame);
                            },
                        .source = nets.driving,
                        .strength = support::kStrongDrive,
                        .transition = TransitionOf::kGivenValue,
                        .delay = std::nullopt,
                        .sensitivity = nets.reads,
                        .writes =
                            std::span<const hir::StaticPrefix>(nets.writes),
                        .evaluated_in =
                            hir::ExecutionOf(unit_lowerer.Hir().definition)});
                if (!driver) return std::unexpected(std::move(driver.error()));
                AppendDriverRegistration(
                    unit_lowerer, frames.activate, frames.ctor.current_class.id,
                    CreatingInstance(unit_lowerer, frames.activate),
                    *std::move(driver), clockvar.span, DescriptionOf(clocking));
                return {};
              },
              [](const hir::VariableSignal&) -> diag::Result<void> {
                return {};
              }},
          clockvar.output->signal);
      if (!driven) return driven;
      const hir::ClockingOutputLanding landing{.block = id, .clockvar = at};
      const mir::CallableId method = lowerer.ClockingLandingCallable(landing);
      auto lands = LowerClockingLanding(lowerer, frames.ctor, landing);
      if (!lands) return std::unexpected(std::move(lands.error()));
      unit.StateCallable(method, *std::move(lands));
    }
    return {};
  };
  for (const hir::ClockingBlockId id : hir_scope.clocking_blocks.Ids()) {
    if (auto installed = install(id); !installed) {
      lowerer.Refuse(std::move(installed.error()));
    }
  }
}

// Realizes `data`, the connection `pc` is, which carries data across the
// boundary (LRM 23.3.3). An input or an output port is the implied continuous
// assignment between the child's member and the parent's expression, lowered as
// a scope-level `assign` is: the run carries one giving the whole of an object
// unchanged to the whole of another, and any other is a synthesized process. A
// `ref` port carries no edge and is emitted into the resolve block instead,
// binding the child's reference member -- reached by the route to it -- as
// another name of what the connection names: one statement, with no second cell
// and no continuous assignment. An input left unconnected is driven by its pull
// alone, and by nothing where it has none.
//
// A port merging the nets on its two sides -- a bidirectional one, or an input
// or an output between nets alike (LRM 23.3.3.7) -- carries no data in either
// direction and states no direction at all, so it is not one of these; what it
// states is which positions resolve together, which is a join.
auto InstallDataPortConnection(
    StructuralScopeLowerer& lowerer, WalkFrame frame, WalkFrame resolve_frame,
    WalkFrame init_frame, WalkFrame activate_frame,
    const hir::PortConnection& pc, const hir::DataPortConnection& data)
    -> diag::Result<void> {
  const diag::FailureContext at(pc.span);
  mir::Builder resolve_block = resolve_frame.Builder();
  const hir::StructuralScope& hir_scope = lowerer.HirScope();
  UnitLowerer& unit_lowerer = lowerer.Owner();
  // A `ref` port binds once and is done, and a bidirectional one is always a
  // join; an input and an output that merge no nets share the reactive edge
  // built below and differ only in which end of it drives (LRM 23.3.3).
  switch (data.direction) {
    case support::PortDirection::kInput:
      if (const auto* left = std::get_if<hir::LeftUnconnected>(&data.peer)) {
        return InstallUnconnectedInputPart(
            lowerer, frame.WithSpan(pc.span), resolve_frame.WithSpan(pc.span),
            init_frame.WithSpan(pc.span), activate_frame.WithSpan(pc.span),
            std::get<hir::PortCellEndpoint>(data.endpoint), left->pull,
            data.writes);
      }
      break;
    case support::PortDirection::kOutput:
      break;
    case support::PortDirection::kInOut:
      throw InternalError(
          "InstallDataPortConnection: a bidirectional connection carries no "
          "data across the boundary and is recorded as the join it is, so "
          "it never reaches the connection switch");
    case support::PortDirection::kRef: {
      // A `ref` port reaches the child's reference member by the same route
      // navigation any value reference uses, then binds it as another name of
      // what the peer names (LRM 23.3.3.2): where the peer is a variable a
      // continuous assignment drives, the `ref` port goes on naming whatever
      // that variable's member names. It holds no
      // persistent slot -- a `ref` needs no simulation-time reach, so the
      // member is reached once here in the resolve phase.
      const auto& route = std::get<hir::ValueRoute>(data.endpoint);
      const hir::DataCell member = hir::CellOf(route.leaf);
      const mir::TypeId ref_type = unit_lowerer.MemberCellType(
          unit_lowerer.TranslateType(member.type), member.storage);
      auto nav = BuildRouteValue(lowerer, resolve_frame, route);
      if (!nav) return std::unexpected(std::move(nav.error()));
      const mir::ExprId target =
          resolve_block.Deref(unit_lowerer.Unit().types, *nav, ref_type);

      // The peer is lent as a `ref` actual is. A part of a variable is not
      // yet: the member is bound before the variable takes its declared
      // initial value, and storing a whole value may move the parts of the
      // one it replaces, which the reference would go on naming.
      const auto* peer = std::get_if<hir::ExprId>(&data.peer);
      if (peer == nullptr) {
        throw InternalError(
            "InstallDataPortConnection: a 'ref' port cannot be left "
            "unconnected, so its connection always names a peer");
      }
      auto peer_or = lowerer.Expressions().LowerLhsExpr(
          hir_scope.code.exprs.Get(*peer), resolve_frame);
      if (!peer_or) return std::unexpected(std::move(peer_or.error()));
      if (!peer_or->descent.empty()) {
        return diag::Fail(
            pc.span, diag::DiagCode::kUnsupportedExpressionForm,
            "a 'ref' port connected to an element or a member of a variable "
            "is not yet supported");
      }
      resolve_block.AppendStmt(
          mir::ExprStmt{
              .expr = resolve_block.Add(
                  mir::MakeCallExpr(
                      mir::Direct{.target = support::BuiltinFn::kBindAlias},
                      {resolve_block.AsValue(unit_lowerer.Unit().types, target),
                       PathReference(
                           unit_lowerer.Unit(), resolve_block, *peer_or)},
                      unit_lowerer.Unit().builtins.void_type))});
      return {};
    }
  }
  const auto& cell = std::get<hir::PortCellEndpoint>(data.endpoint);
  const hir::ExprId peer = std::get<hir::ExprId>(data.peer);
  const bool is_input = data.direction == support::PortDirection::kInput;
  // A port connection is a reactive edge: the source is read, the sink is
  // driven. An input port's source is the parent expression and its sink is
  // the child cell; an output port's source is the child cell and its sink is
  // the parent target. The edge is the same continuous assignment either way,
  // written with no strength of its own and so driving at strong like any
  // other (LRM 23.3.3, 10.3.4); the sink's own MIR type -- resolved-net cell
  // or observable cell -- picks the write protocol.
  const hir::ContinuousAssign assign{
      .span = pc.span,
      .lhs = is_input ? cell.cell : peer,
      .rhs = is_input ? peer : cell.cell,
      .strength = support::kStrongDrive,
      .delay = std::nullopt,
      .sensitivity_list = data.sensitivity,
      .writes = data.writes};
  // The connection is created by this instantiation and evaluates the
  // code of the instance its source belongs to: this one for an input, the
  // child for an output, which reads the child's port (LRM 4.9.6, 24.3.2).
  const support::ScopeExecution evaluated_in =
      is_input
          ? hir::ExecutionOf(unit_lowerer.Hir().definition)
          : hir::ExecutionOf(
                hir_scope.instance_members.Get(pc.instance.names).instantiated);
  auto method_or = LowerContinuousAssign(
      lowerer, frame.WithSpan(assign.span), resolve_frame.WithSpan(assign.span),
      init_frame.WithSpan(assign.span), assign, evaluated_in);
  if (!method_or) return std::unexpected(std::move(method_or.error()));
  mir::ExprId runs_as = CreatingInstance(unit_lowerer, activate_frame);
  if (!is_input) {
    auto child = BuildRouteWalk(
        lowerer, activate_frame, hir::InUnitBase{.hops = {}},
        std::array{hir::AsPathStep(pc.instance)});
    if (!child) return std::unexpected(std::move(child.error()));
    runs_as = ObjectAs(
        activate_frame.Builder(), child->expr,
        unit_lowerer.Unit().builtins.scope_ptr);
  }
  AppendDriverRegistration(
      unit_lowerer, activate_frame, frame.current_class.id, runs_as,
      *std::move(method_or), pc.span, Unnamed("port connection"));
  return {};
}

// Realizes every connection of the scope that carries data across the
// boundary. A connection holding what is not yet supported is reported, and
// the others are still realized.
void InstallDataPortConnections(
    StructuralScopeLowerer& lowerer, WalkFrame frame, WalkFrame resolve_frame,
    WalkFrame init_frame, WalkFrame activate_frame) {
  const hir::StructuralScope& hir_scope = lowerer.HirScope();
  for (const hir::PortConnectionId id : hir_scope.port_connections.Ids()) {
    const hir::PortConnection& made = hir_scope.port_connections.Get(id);
    const auto* data = std::get_if<hir::DataPortConnection>(&made.kind);
    if (data == nullptr) continue;
    if (auto installed = InstallDataPortConnection(
            lowerer, frame, resolve_frame, init_frame, activate_frame, made,
            *data);
        !installed) {
      lowerer.Refuse(std::move(installed.error()));
    }
  }
}

// Builds the block at place `place` of the generate `generate`, the machine
// integer naming where it stands among the generate's places, handing it what
// it adds to a hierarchical name -- the declaration `declaration` it fills and
// `index`, the index a loop's block stands at -- and that index, and hands back
// the borrowed pointer the runtime tree returns. Which body is built there is
// the object's, so the entry making it and the table it is built with are read
// off the table this object was handed, and the entry is converted back to the
// prototype every block entry of the generate has. The block is handed this
// object as the base every scope extends, since its code reaches this scope
// only through what the scope published.
auto BuildBlockAt(
    StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    hir::GenerateId generate, mir::ConstantId declaration, mir::ExprId place,
    std::optional<mir::Expr> index) -> mir::ExprId {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId at = EvaluatedOnce(frame, place);
  const auto read = [&](support::BuiltinFn which, mir::TypeId type) {
    return block.Add(
        mir::MakeCallExpr(
            mir::Direct{.target = which},
            {block.Add(ReadConstructionTable(unit, frame)),
             mir::BuildMachineIntLiteral(unit, block, generate.value), at},
            type));
  };

  const std::optional<mir::ExprId> handed =
      index.has_value()
          ? std::optional(EvaluatedOnce(frame, block.Add(*std::move(index))))
          : std::nullopt;
  std::vector<mir::ExprId> numbers;
  if (handed.has_value()) {
    numbers.push_back(BuildToInt64Call(unit, block, *handed));
  }
  std::vector<mir::ExprId> arguments{
      ObjectAs(
          block, block.Add(MakeSelfRefExpr(frame)), unit.builtins.scope_ptr),
      BuildHierarchySegment(
          unit, block, mir::BuildConstantAddress(unit, declaration, block),
          std::move(numbers)),
      read(
          support::BuiltinFn::kBlockTable,
          mir::ConstructionTablePointer(unit.types))};
  const mir::TypeId entry_type = BlockEntryType(unit, handed.has_value());
  if (handed.has_value()) arguments.push_back(*handed);
  const mir::ExprId entry = block.Add(
      mir::Expr{
          .data =
              mir::CastExpr{
                  .operand = read(
                      support::BuiltinFn::kBlockEntry,
                      mir::ErasedFunction(unit.types))},
          .type = entry_type});
  const mir::ExprId built = block.Add(
      mir::MakeCallExpr(
          mir::Indirect{.code = entry}, std::move(arguments),
          unit.types.Get(entry_type).Get<mir::MachineFunctionType>().result));

  // The runtime tree owns the block, under this object, and hands back a
  // borrowed handle, which is what the generate's member holds.
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = support::BuiltinFn::kAttachScope}, {built},
          unit.builtins.scope_ptr));
}

// Stores the block `built` into the member the generate `generate` holds what
// it built in, for a generate that builds at most one block per object.
void HoldBuiltBlock(
    StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    hir::GenerateId generate, mir::ExprId built) {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ClassFieldTarget& handle = lowerer.GenerateHandle(generate);
  const mir::ExprId object =
      BuildObjectDeref(unit, block, block.Add(MakeSelfRefExpr(frame)));
  const mir::TypeId field_type = FieldTypeOf(lowerer.Owner(), handle);
  const mir::ExprId member =
      block.Add(mir::MakeFieldAccessExpr(object, handle, field_type));
  block.AppendStmt(
      mir::ExprStmt{
          .expr =
              block.Add(mir::MakeAssignExpr(unit.builtins, member, built))});
}

// A loop generate builds a block at every index it counts out (LRM 27.4), the
// block at the k-th index counted at the loop's k-th place. The index is a
// declaration of this scope, so the loop's own expressions read and write it
// the way any name reaches a declaration, and each block is handed the index
// it stands at and filed in the loop's member under the machine integer that
// index names, which is both the coordinate the block's name carries and what
// a hierarchical name reaching it asks the member for (LRM 23.6).
auto LowerRepeatedGenerate(
    StructuralScopeLowerer& lowerer, WalkFrame frame, hir::GenerateId generate,
    const hir::BlocksRepeat& repeat) -> diag::Result<mir::Stmt> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::StructuralScope& hir_scope = lowerer.HirScope();

  const mir::TypeId index_type = unit_lowerer.TranslateType(
      hir_scope.structural_data_objects.Get(repeat.variable).type);
  const mir::ClassFieldTarget index_field =
      lowerer.TranslateStructuralDataObject(repeat.variable);
  const mir::ClassFieldTarget& blocks = lowerer.GenerateHandle(generate);

  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const WalkFrame body_frame = steps.Frame();

  const auto index_place = [&](mir::Builder in) -> mir::ExprId {
    const mir::ExprId object = BuildObjectDeref(
        unit, in, in.Add(MakeSelfRefExpr(frame.WithBlock(&in.Body()))));
    const mir::TypeId field_type = FieldTypeOf(unit_lowerer, index_field);
    return in.Add(mir::MakeFieldAccessExpr(object, index_field, field_type));
  };
  const auto index_read = [&](mir::Builder in) -> mir::ExprId {
    return in.Read(
        in.Add(in.WrapperContents(unit.types, index_place(in), index_type)));
  };

  // Where the loop starts is a value it is given: LRM 27.4 spells the
  // initialization as an assignment of one and admits no other form there, so
  // the write belongs to the loop rather than to anything the source wrote.
  // It, the condition and the step are each a constant expression evaluated
  // as the design is elaborated (LRM 27.4).
  auto initial_or = lowerer.Expressions().LowerExpr(
      hir_scope.code.exprs.Get(repeat.initial),
      body_frame.WithEvaluationContext(ConstantEvaluated{}));
  if (!initial_or) return std::unexpected(std::move(initial_or.error()));
  const mir::ExprId index_owner = index_place(body);
  const mir::ExprId initial = body.Add(*std::move(initial_or));
  body.AppendStmt(
      mir::ExprStmt{
          .expr = body.Add(BuildStoreExpr(
              unit_lowerer.Unit(), body,
              AccessPath{.owner = index_owner, .descent = {}}, initial))});
  const mir::TypeId place_type = unit.builtins.int_type;
  const mir::LocalId place =
      DeclareLocal(steps.Frame(), mir::BuildIntLiteral(unit, body, 0));

  mir::Block loop_body;
  mir::Builder loop_body_builder = body.Into(loop_body);
  const WalkFrame loop_frame = body_frame.WithBlock(&loop_body);
  auto index = lowerer.Expressions().LowerExpr(
      hir_scope.code.exprs.Get(repeat.index), loop_frame);
  if (!index) return std::unexpected(std::move(index.error()));
  const mir::ExprId number = EvaluatedOnce(
      loop_frame,
      BuildToInt64Call(unit, loop_body_builder, index_read(loop_body_builder)));
  const mir::ExprId built = BuildBlockAt(
      lowerer, loop_frame, generate,
      lowerer.DeclaredScopeRecords().generates.at(generate).front(),
      BuildToInt64Call(
          unit, loop_body_builder,
          loop_body_builder.ReadLocal(place, place_type)),
      *std::move(index));
  const mir::ExprId object = BuildObjectDeref(
      unit, loop_body_builder,
      loop_body_builder.Add(MakeSelfRefExpr(loop_frame)));
  const mir::TypeId field_type = FieldTypeOf(unit_lowerer, blocks);
  const mir::ExprId member = loop_body_builder.Add(
      mir::MakeFieldAccessExpr(object, blocks, field_type));
  loop_body_builder.AppendStmt(
      mir::ExprStmt{
          .expr = loop_body_builder.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kLoopBlocksAdd,
                      .receiver = member},
                  {number, built}, unit.builtins.void_type))});
  const mir::ExprId place_target =
      loop_body_builder.LocalPlace(place, place_type);
  const mir::ExprId next_place = loop_body_builder.Add(
      mir::Expr{
          .data =
              mir::BinaryExpr{
                  .op = mir::BinaryOp::kAdd,
                  .lhs = loop_body_builder.ReadLocal(place, place_type),
                  .rhs = mir::BuildIntLiteral(unit, loop_body_builder, 1)},
          .type = place_type});
  loop_body_builder.AppendStmt(
      mir::ExprStmt{
          .expr = loop_body_builder.Add(
              mir::MakeAssignExpr(unit.builtins, place_target, next_place))});
  // The step is the expression the source wrote, and it reaches the next
  // index by writing the loop's own, so it is placed for its effect and its
  // value is dropped -- every form LRM 27.4 admits for it says where the index
  // goes in exactly that way.
  auto step_or = lowerer.Expressions().LowerIgnoredExpr(
      hir_scope.code.exprs.Get(repeat.step),
      loop_frame.WithEvaluationContext(ConstantEvaluated{}));
  if (!step_or) return std::unexpected(std::move(step_or.error()));
  loop_body_builder.AppendStmt(
      mir::ExprStmt{.expr = loop_body_builder.Add(*std::move(step_or))});

  auto condition = lowerer.Expressions().LowerExpr(
      hir_scope.code.exprs.Get(repeat.condition),
      body_frame.WithEvaluationContext(ConstantEvaluated{}));
  if (!condition) return std::unexpected(std::move(condition.error()));
  const mir::ExprId condition_id = ReduceToCondition(
      unit_lowerer.Unit(), body, body.Add(*std::move(condition)));
  const mir::BlockId loop_scope = body.AddScope(std::move(loop_body));
  body.AppendStmt(
      mir::WhileStmt{.condition = condition_id, .scope = loop_scope});
  return steps.BuildStatement();
}

auto LowerSelectionChoiceInto(
    StructuralScopeLowerer& lowerer, WalkFrame frame, hir::GenerateId generate,
    const hir::BlocksChoose& chosen, hir::SelectionChoiceId at)
    -> diag::Result<void>;

// What stands on one side of a choice, built into the block the side owns:
// nothing at all, the block at the place of the alternative the source wrote
// there, or a further choice the source wrote inside this side (LRM 27.5).
auto LowerSelectionBranchInto(
    StructuralScopeLowerer& lowerer, WalkFrame frame, hir::GenerateId generate,
    const hir::BlocksChoose& chosen, const hir::SelectionBranch& branch)
    -> diag::Result<void> {
  return std::visit(
      Overloaded{
          [](const hir::NothingStands&) -> diag::Result<void> { return {}; },
          [&](const hir::AlternativeStands& stands) -> diag::Result<void> {
            HoldBuiltBlock(
                lowerer, frame, generate,
                BuildBlockAt(
                    lowerer, frame, generate,
                    lowerer.DeclaredScopeRecords().generates.at(generate).at(
                        stands.position),
                    mir::BuildMachineIntLiteral(
                        lowerer.Owner().Unit(), frame.Builder(),
                        stands.position),
                    std::nullopt));
            return {};
          },
          [&](hir::SelectionChoiceId nested) -> diag::Result<void> {
            return LowerSelectionChoiceInto(
                lowerer, frame, generate, chosen, nested);
          }},
      branch);
}

// A `case` searches its items in the order the source wrote them and stops at
// the first match, taking the `default` only once every one of them has failed
// (LRM 12.5). An item is reached where the selector matches one of its own
// labels, and LRM 12.5 fixes that comparison: it succeeds only where every bit
// matches exactly, `x` and `z` included. Where every label is a value of the
// selector's type known before the run, that is a switch over the selector's
// value; otherwise the selector is read against each label in turn.
auto LowerLabelledChoiceInto(
    StructuralScopeLowerer& lowerer, WalkFrame frame, hir::GenerateId generate,
    const hir::BlocksChoose& chosen, const hir::ChoiceOnLabel& on)
    -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const hir::StructuralScope& hir_scope = lowerer.HirScope();

  // The source wrote the selector once and every item is read against it, so
  // it is evaluated once, ahead of the search, and each item names the result.
  // It and every label are constant expressions evaluated as the design is
  // elaborated (LRM 27.5).
  auto selector = lowerer.Expressions().LowerExpr(
      hir_scope.code.exprs.Get(on.selector),
      frame.WithEvaluationContext(ConstantEvaluated{}));
  if (!selector) return std::unexpected(std::move(selector.error()));
  const mir::TypeId selector_type = selector->type;
  const mir::LocalId held =
      DeclareLocal(frame, block.Add(*std::move(selector)));

  const auto branch_into =
      [&](const hir::SelectionBranch& branch) -> diag::Result<mir::Block> {
    mir::Block stands;
    auto built = LowerSelectionBranchInto(
        lowerer, frame.WithBlock(&stands), generate, chosen, branch);
    if (!built) return std::unexpected(std::move(built.error()));
    return stands;
  };

  const auto label_of = [&](hir::ExprId label) -> Evaluation {
    return [&, label](const WalkFrame& at) -> diag::Result<mir::ExprId> {
      auto written = lowerer.Expressions().LowerAsPlace(
          hir_scope.code.exprs.Get(label),
          at.WithEvaluationContext(ConstantEvaluated{}));
      if (!written) return std::unexpected(std::move(written.error()));
      return at.Builder().Add(*std::move(written));
    };
  };

  std::vector<std::vector<Evaluation>> labels;
  labels.reserve(on.items.size());
  for (const hir::LabeledItem& item : on.items) {
    std::vector<Evaluation>& of_item = labels.emplace_back();
    of_item.reserve(item.labels.size());
    for (const hir::ExprId label : item.labels) {
      of_item.push_back(label_of(label));
    }
  }
  auto values = ValuesOfItems(unit, frame, labels, selector_type);
  if (!values) return std::unexpected(std::move(values.error()));

  auto otherwise = branch_into(on.otherwise);
  if (!otherwise) return std::unexpected(std::move(otherwise.error()));
  if (values->has_value()) {
    std::vector<ValueArm> items;
    items.reserve(on.items.size());
    for (std::size_t i = 0; i < on.items.size(); ++i) {
      items.push_back(
          ValueArm{.values = (**values)[i], .body = [&, i](const WalkFrame&) {
                     return branch_into(on.items[i].stands);
                   }});
    }
    auto choice = BuildCaseOverValues(
        unit, frame, held, selector_type, items, *std::move(otherwise));
    if (!choice) return std::unexpected(std::move(choice.error()));
    block.AppendStmt(*std::move(choice));
    return {};
  }

  std::vector<SearchedArm> items;
  items.reserve(on.items.size());
  for (std::size_t i = 0; i < on.items.size(); ++i) {
    SearchedArm lowering{.conditions = {}, .body = [&, i](const WalkFrame&) {
                           return branch_into(on.items[i].stands);
                         }};
    for (const Evaluation& written : labels[i]) {
      lowering.conditions.emplace_back(
          [&, written](const WalkFrame& at) -> diag::Result<mir::ExprId> {
            mir::Builder in = at.Builder();
            auto lowered = written(at);
            if (!lowered) return lowered;
            return BuildCaseEquality(
                unit, in, in.LocalPlace(held, selector_type), *lowered);
          });
    }
    items.push_back(std::move(lowering));
  }
  auto choice = BuildArmSearch(unit, frame, items, *std::move(otherwise));
  if (!choice) return std::unexpected(std::move(choice.error()));
  block.AppendStmt(*std::move(choice));
  return {};
}

// One conditional generate construct, built as the source nested it: the
// condition is asked once and each side holds whatever the source wrote there.
auto LowerSelectionChoiceInto(
    StructuralScopeLowerer& lowerer, WalkFrame frame, hir::GenerateId generate,
    const hir::BlocksChoose& chosen, hir::SelectionChoiceId at)
    -> diag::Result<void> {
  const hir::SelectionChoice& choice = chosen.choices.Get(at);
  if (const auto* on = std::get_if<hir::ChoiceOnLabel>(&choice)) {
    return LowerLabelledChoiceInto(lowerer, frame, generate, chosen, *on);
  }

  const auto& on = std::get<hir::ChoiceOnCondition>(choice);
  mir::Builder block = frame.Builder();
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const hir::StructuralScope& hir_scope = lowerer.HirScope();

  // A constant expression evaluated as the design is elaborated (LRM 27.5).
  auto condition = lowerer.Expressions().LowerExpr(
      hir_scope.code.exprs.Get(on.condition),
      frame.WithEvaluationContext(ConstantEvaluated{}));
  if (!condition) return std::unexpected(std::move(condition.error()));
  const mir::ExprId test =
      ReduceToCondition(unit, block, block.Add(*std::move(condition)));

  mir::Block holds;
  auto taken = LowerSelectionBranchInto(
      lowerer, frame.WithBlock(&holds), generate, chosen, on.holds);
  if (!taken) return std::unexpected(std::move(taken.error()));

  std::optional<mir::BlockId> otherwise;
  if (!std::holds_alternative<hir::NothingStands>(on.fails)) {
    mir::Block fails;
    auto untaken = LowerSelectionBranchInto(
        lowerer, frame.WithBlock(&fails), generate, chosen, on.fails);
    if (!untaken) return std::unexpected(std::move(untaken.error()));
    otherwise = block.AddScope(std::move(fails));
  }

  block.AppendStmt(
      mir::IfStmt{
          .condition = test,
          .then_scope = block.AddScope(std::move(holds)),
          .else_scope = otherwise});
  return {};
}

auto LowerChosenGenerate(
    StructuralScopeLowerer& lowerer, WalkFrame frame, hir::GenerateId generate,
    const hir::BlocksChoose& chosen) -> diag::Result<mir::Stmt> {
  mir::Builder block = frame.Builder();
  mir::Block body;

  auto built = LowerSelectionChoiceInto(
      lowerer, frame.WithBlock(&body), generate, chosen, chosen.root);
  if (!built) return std::unexpected(std::move(built.error()));

  return mir::Stmt{
      .data = mir::BlockStmt{.scope = block.AddScope(std::move(body))}};
}

// A block no loop and no conditional produced is built once, at its one
// place.
auto LowerSingleBlockGenerate(
    StructuralScopeLowerer& lowerer, WalkFrame frame, hir::GenerateId generate)
    -> diag::Result<mir::Stmt> {
  mir::Builder block = frame.Builder();
  mir::Block body;
  const WalkFrame body_frame = frame.WithBlock(&body);
  mir::Builder body_builder = body_frame.Builder();
  HoldBuiltBlock(
      lowerer, body_frame, generate,
      BuildBlockAt(
          lowerer, body_frame, generate,
          lowerer.DeclaredScopeRecords().generates.at(generate).front(),
          mir::BuildMachineIntLiteral(lowerer.Owner().Unit(), body_builder, 0),
          std::nullopt));
  return mir::Stmt{
      .data = mir::BlockStmt{.scope = block.AddScope(std::move(body))}};
}

// A generate construct becomes the construction its compiled form calls for.
auto LowerGenerateAsStmt(
    StructuralScopeLowerer& lowerer, WalkFrame frame, hir::GenerateId generate)
    -> diag::Result<mir::Stmt> {
  const hir::Generate& declared = lowerer.HirScope().generates.Get(generate);
  return std::visit(
      Overloaded{
          [&](const hir::SingleBlock&) {
            return LowerSingleBlockGenerate(lowerer, frame, generate);
          },
          [&](const hir::BlocksRepeat& repeat) {
            return LowerRepeatedGenerate(lowerer, frame, generate, repeat);
          },
          [&](const hir::BlocksChoose& chosen) {
            return LowerChosenGenerate(lowerer, frame, generate, chosen);
          }},
      declared.counting);
}

// What a data object's declaration states of it: what a reader finds it as, the
// net type it is declared with, none for a variable, whether it is the name a
// `ref` port gives the variable connected to it (LRM 23.3.3.2, 37.15), and the
// block, task or function it is written in, none for one written in the scope
// itself.
struct DeclaredDataObject {
  hir::TypedName typed_name;
  std::optional<support::NetType> net_type;
  bool reference;
  std::optional<hir::ProceduralScopeId> lexical_scope;
};

// Refuses a described data object whose declaration is of nothing a reader by
// name describes, which no front end hands on.
[[noreturn]] void RefuseUndescribed() {
  throw InternalError(
      "hir_to_mir: a described data object is declared as nothing a reader by "
      "name describes -- please report this as a bug");
}

// What the declaration `decl`, of `net_type`, a `ref` port's internal name
// where `reference` says so, states, refused where it states no type a reader
// by name describes.
auto DeclaredDescribed(
    const hir::StructuralDataObjectDecl& decl,
    std::optional<support::NetType> net_type, bool reference)
    -> DeclaredDataObject {
  if (!decl.typed_name.has_value()) {
    RefuseUndescribed();
  }
  return DeclaredDataObject{
      .typed_name = *decl.typed_name,
      .net_type = net_type,
      .reference = reference,
      .lexical_scope = decl.lexical_scope};
}

// What a data object a scope declares states of itself, a static one of its
// bodies writes among them.
auto DeclaredStructuralDataObject(const hir::StructuralDataObjectDecl& decl)
    -> DeclaredDataObject {
  return std::visit(
      Overloaded{
          [&](const hir::StructuralVariableDecl&) {
            return DeclaredDescribed(decl, std::nullopt, false);
          },
          [&](const hir::StructuralDrivenVariableDecl&) {
            return DeclaredDescribed(decl, std::nullopt, false);
          },
          [&](const hir::StructuralReferenceDecl&) {
            return DeclaredDescribed(decl, std::nullopt, true);
          },
          [&](const hir::StructuralNetDecl& net) {
            return DeclaredDescribed(decl, net.net_type, false);
          },
          [](const hir::StructuralGenvarDecl&) -> DeclaredDataObject {
            RefuseUndescribed();
          },
          [&](const hir::StructuralConstructionValueDecl&) {
            return DeclaredDescribed(decl, std::nullopt, false);
          },
          [&](const hir::StructuralParameterDecl&) {
            return DeclaredDescribed(decl, std::nullopt, false);
          },
          [&](const hir::StructuralLocalparamDecl&) {
            return DeclaredDescribed(decl, std::nullopt, false);
          }},
      decl.kind);
}

// The bits of `bits` as binary digits from the most significant, an x or a z
// for an unknown bit (LRM 21.2.1.2), without the 0 digits leading them, which a
// reader puts back up to the value's width; a value of 0 is the one digit 0. So
// the record of a value follows its bits up to the highest that is not 0,
// never its width.
auto BinaryDigitsOf(const hir::IntegralConstant& bits) -> std::string {
  const auto bit = [](const std::vector<std::uint64_t>& words,
                      std::uint32_t at) {
    return at / 64 < words.size() && ((words[at / 64] >> (at % 64)) & 1U) != 0;
  };
  std::string digits;
  for (std::uint32_t at = bits.width; at-- > 0;) {
    const bool value = bit(bits.value_words, at);
    if (bit(bits.state_words, at)) {
      digits.push_back(value ? 'x' : 'z');
    } else if (value || !digits.empty()) {
      digits.push_back(value ? '1' : '0');
    }
  }
  if (digits.empty()) digits.push_back('0');
  return digits;
}

// A constant in the terms a reader formats it in (LRM 38.15), which no format
// carries for an unpacked aggregate.
auto FixedConstantOf(const hir::ConstantValue& constant)
    -> mir::DescribedValue {
  return std::visit(
      Overloaded{
          [](const hir::IntegralConstant& bits) -> mir::DescribedValue {
            return mir::FixedBits{.binary_digits = BinaryDigitsOf(bits)};
          },
          [](const hir::RealBits& real) -> mir::DescribedValue {
            return mir::FixedReal{
                .value = mir::FloatingValue{.value = real.Value()}};
          },
          [](const std::string& text) -> mir::DescribedValue {
            return mir::FixedText{.text = text};
          },
          [](const std::vector<hir::ConstantValue>&) -> mir::DescribedValue {
            return mir::NoValue{};
          }},
      constant.data);
}

// What a parameter every object of a body holds alike is to a reader.
auto FixedValueOf(const hir::SettledValue& settled) -> mir::DescribedValue {
  return std::visit(
      Overloaded{
          [](const hir::ConstantValue& constant) {
            return FixedConstantOf(constant);
          },
          [](const hir::UnboundedValue&) -> mir::DescribedValue {
            return mir::UnboundedValue{};
          }},
      settled);
}

// What the declaration of a variable a namespace keeps states of it, a data
// object of the namespace's own scope.
auto DeclaredNamespaceVariableOf(
    const hir::CompilationUnit& hir, const hir::StructuralScope& scope,
    const hir::NamespaceValueRef& named) -> DeclaredDataObject {
  return DeclaredStructuralDataObject(scope.structural_data_objects.Get(
      hir.namespace_definition->variables.Get(named.variable)));
}

// What the declaration of the cell a description names states of it, where
// its storage lies and that storage's type: a field of the scope's class for
// one an instance holds, reached by a route, or the variable of the program a
// namespace keeps it as.
struct DescribedCell {
  DeclaredDataObject declared;
  mir::StorageLocation location;
  mir::TypeId storage;
};

auto DescribedCellOf(
    const StructuralScopeLowerer& lowerer, const hir::ValueTarget& cell)
    -> DescribedCell {
  const hir::StructuralScope& scope = lowerer.HirScope();
  UnitLowerer& owner = lowerer.Owner();
  return std::visit(
      Overloaded{
          [&](const hir::RoutedValueRef& routed) {
            return std::visit(
                Overloaded{
                    [&](const hir::StructuralDataObjectLeaf& leaf) {
                      const mir::ClassFieldTarget field =
                          lowerer.TranslateStructuralDataObject(leaf.object);
                      return DescribedCell{
                          .declared = DeclaredStructuralDataObject(
                              scope.structural_data_objects.Get(leaf.object)),
                          .location = field,
                          .storage = FieldTypeOf(owner, field)};
                    },
                    [](const hir::PublishedMemberLeaf&) -> DescribedCell {
                      RefuseUndescribed();
                    }},
                scope.routes.values.Get(routed.id).leaf);
          },
          [&](const hir::NamespaceValueRef& kept) {
            return DescribedCell{
                .declared =
                    DeclaredNamespaceVariableOf(owner.Hir(), scope, kept),
                .location = owner.NamespaceVariable(kept),
                .storage = owner.NamespaceCellType(kept)};
          },
          // A scope declares no class's static property.
          [](const hir::StaticPropertyRef&) -> DescribedCell {
            RefuseUndescribed();
          }},
      cell);
}

// The static prefix naming the whole of each variable and net the scope
// declares that some statement of the design may take over (LRM 10.6), whether
// or not a reader by name finds it.
auto StorageThatMayBeTakenOver(const StructuralScopeLowerer& lowerer)
    -> std::vector<mir::ConstantId> {
  const hir::StructuralScope& scope = lowerer.HirScope();
  UnitLowerer& owner = lowerer.Owner();
  std::vector<mir::ConstantId> prefixes;
  if (const std::optional<hir::NamespaceDefinition>& defined =
          owner.Hir().namespace_definition) {
    for (const hir::NamespaceVariableId id : defined->variables.Ids()) {
      const hir::StructuralDataObjectId object = defined->variables.Get(id);
      if (!scope.structural_data_objects.Get(object).may_be_taken_over) {
        continue;
      }
      const hir::NamespaceValueRef kept{
          .owner = defined->entry, .variable = id};
      prefixes.push_back(InternWholeStoragePrefix(
          owner, owner.NamespaceVariable(kept), owner.NamespaceCellType(kept)));
    }
    return prefixes;
  }
  for (const hir::StructuralDataObjectId id :
       scope.structural_data_objects.Ids()) {
    if (!scope.structural_data_objects.Get(id).may_be_taken_over) continue;
    const mir::ClassFieldTarget field =
        lowerer.TranslateStructuralDataObject(id);
    prefixes.push_back(
        InternWholeStoragePrefix(owner, field, FieldTypeOf(owner, field)));
  }
  return prefixes;
}

}  // namespace

void AppendDesignRootProcessRegistration(
    UnitLowerer& unit_lowerer, const WalkFrame& activate_frame,
    mir::CallableId body, std::vector<mir::ExprId> handed,
    source::SpanId written_at) {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = activate_frame.Builder();
  const mir::LocalId root = DeclareLocal(
      activate_frame,
      block.Add(
          mir::MakeRuntimeCall(
              unit, block,
              mir::Direct{.target = support::BuiltinFn::kDesignRoot}, {},
              unit.builtins.scope_ptr)));
  const auto read_root = [&] {
    return block.ReadLocal(root, unit.builtins.scope_ptr);
  };
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = support::BuiltinFn::kRegisterCoroutine},
                  {read_root(), read_root(), read_root(),
                   mir::BuildConstantAddress(
                       unit,
                       InternProcessDefinition(
                           unit_lowerer,
                           support::StartKind::kClockingEventEvaluator,
                           std::nullopt,
                           std::unexpected(
                               support::WaitsOnEveryInput::
                                   kWaitsForOccurrences),
                           std::nullopt, written_at,
                           DescriptionOfClockingEvent()),
                       block),
                   BuildSourceLocationIn(unit, activate_frame, written_at),
                   block.Add(
                       mir::MakeCallExpr(
                           mir::Direct{
                               .target = mir::CallableTarget{.callable = body}},
                           std::move(handed), unit.builtins.coroutine_void))},
                  unit.builtins.void_type))});
}

void LocateDisableTargets(
    const ScopeTable& scopes, mir::ScopeDeclarations& declarations,
    const DeclaredScopes& declared) {
  for (const hir::ProceduralScopeId scope : declared.Ids()) {
    const std::optional<StaticStorageHome>& home =
        declared.Get(scope).disable_target;
    if (!home.has_value()) continue;
    declarations.lexical.at(scopes.procedural_scopes.at(scope).value)
        .disable_target = std::visit(
        Overloaded{
            [](const InstanceFieldHome& field) -> mir::StorageLocation {
              return field.field;
            },
            [](const UnitCellHome& cell) -> mir::StorageLocation {
              return cell.variable;
            },
            // A class keeps in a cell of its own only the target of a block
            // of one of its methods, which is no scope of the hierarchy or of
            // a namespace.
            [](const ClassCellHome&) -> mir::StorageLocation {
              throw InternalError(
                  "hir_to_mir: a block a scope of the hierarchy or a namespace "
                  "declares keeps its disable target in a class's cell -- "
                  "please report this as a bug");
            },
            [](const RunTimeClassStaticsHome&) -> mir::StorageLocation {
              throw InternalError(
                  "hir_to_mir: a block a scope of the hierarchy or a namespace "
                  "declares keeps its disable target among a run-time class's "
                  "static properties -- please report this as a bug");
            }},
        *home);
  }
}

void DescribeScope(
    const StructuralScopeLowerer& lowerer, const ScopeTable& scopes,
    mir::ScopeDeclarations& declarations) {
  UnitLowerer& owner = lowerer.Owner();
  mir::CompilationUnit& unit = owner.Unit();
  const hir::StructuralScope& scope = lowerer.HirScope();
  const auto typespec_address = [&](hir::TypespecId typespec) {
    return TypespecAddress(unit, owner.Hir(), typespec, [&](hir::TypeId type) {
      return owner.TranslateType(type);
    });
  };
  const auto enclosing = [&](std::optional<hir::ProceduralScopeId> lexical) {
    return lexical.transform([&](hir::ProceduralScopeId lexical_scope) {
      return scopes.procedural_scopes.at(lexical_scope);
    });
  };
  for (const hir::DescribedDataObject& object : scope.described) {
    declarations.data_objects.push_back(
        std::visit(
            Overloaded{
                [&](const hir::DescribedStorage& stored) {
                  const DescribedCell cell =
                      DescribedCellOf(lowerer, stored.cell);
                  const DeclaredDataObject& declared = cell.declared;
                  // A parameter each object holds is a constant, which a
                  // reader only reads.
                  const mir::DescribedValue value =
                      object.parameter.has_value()
                          ? mir::DescribedValue{mir::StoredConstant{
                                .location = cell.location,
                                .read = DataObjectReadOf(
                                    owner, stored.type, cell.storage)}}
                          : mir::DescribedValue{mir::StoredValue{
                                .location = cell.location,
                                .operations = DataObjectOperationsOf(
                                    owner, stored.type, cell.storage)}};
                  return mir::DescribedDataObject{
                      .name = declared.typed_name.name,
                      .net_type = declared.net_type,
                      .parameter = object.parameter,
                      .constant = stored.constant,
                      .reference = declared.reference,
                      .typespec =
                          typespec_address(declared.typed_name.typespec),
                      .ports = stored.ports,
                      .enclosing = enclosing(declared.lexical_scope),
                      .value = value};
                },
                [&](const hir::DescribedConstant& fixed) {
                  return mir::DescribedDataObject{
                      .name = fixed.typed_name.name,
                      .net_type = std::nullopt,
                      .parameter = object.parameter,
                      .constant = false,
                      .reference = false,
                      .typespec = typespec_address(fixed.typed_name.typespec),
                      .ports = {},
                      .enclosing = enclosing(fixed.lexical_scope),
                      .value = fixed.value.has_value()
                                   ? FixedValueOf(*fixed.value)
                                   : mir::NoValue{}};
                }},
            object.object));
  }
  declarations.may_be_taken_over = StorageThatMayBeTakenOver(lowerer);
  for (const hir::DescribedTypeParameter& type :
       scope.described_type_parameters) {
    declarations.type_parameters.push_back(
        mir::DescribedTypeParameter{
            .name = type.name,
            .enclosing = enclosing(type.lexical_scope),
            .typespec = type.typespec.transform(typespec_address),
            .default_typespec =
                type.default_typespec.transform(typespec_address),
            .local = type.local});
  }
  for (const hir::DescribedDefParam& def_param : scope.described_def_params) {
    declarations.def_params.push_back(
        mir::DescribedDefParam{
            .target = def_param.target,
            .from_declaring = def_param.from_declaring});
  }
  for (const hir::DescribedParamAssign& assign :
       scope.described_param_assigns) {
    using Assigned = std::variant<mir::AssignedExpression, mir::AssignedType>;
    declarations.param_assigns.push_back(
        mir::DescribedParamAssign{
            .instance = scopes.instances.at(assign.instance),
            .parameter = assign.parameter,
            .by_name = assign.by_name,
            .assigned = std::visit(
                Overloaded{
                    [](const hir::AssignedExpression&) -> Assigned {
                      return mir::AssignedExpression{};
                    },
                    [&](const hir::AssignedType& type) -> Assigned {
                      return mir::AssignedType{
                          .typespec =
                              type.typespec.transform(typespec_address)};
                    }},
                assign.assigned)});
  }
}

auto DescriptionOf(const hir::ControlledAssertionDecl& assertion)
    -> ProcedureDescription {
  const auto directive = [&] -> std::string_view {
    switch (assertion.directive.value()) {
      case support::AssertionDirectiveType::kAssert:
        return "assert";
      case support::AssertionDirectiveType::kCover:
        return "cover";
      case support::AssertionDirectiveType::kAssume:
        return "assume";
    }
    throw InternalError("DescriptionOf: unknown AssertionDirectiveType");
  };
  const auto construct = [&] -> std::string {
    switch (assertion.type) {
      case support::AssertionType::kConcurrent:
        return std::format("{} property", directive());
      case support::AssertionType::kExpect:
        return "expect statement";
      case support::AssertionType::kObservedDeferredImmediate:
        return std::format("{} #0", directive());
      case support::AssertionType::kFinalDeferredImmediate:
        return std::format("{} final", directive());
      case support::AssertionType::kSimpleImmediate:
      case support::AssertionType::kUnique:
      case support::AssertionType::kUnique0:
      case support::AssertionType::kPriority:
        break;
    }
    throw InternalError(
        "DescriptionOf: the procedure holding such a statement evaluates it, "
        "so nothing runs for it alone");
  };
  return {
      .construct = construct(), .name = assertion.name, .for_assertions = true};
}

auto BuildAssertionActionStart(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ExprId started,
    source::SpanId written_at, const ProcedureDescription& described)
    -> mir::ExprId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = support::BuiltinFn::kStartAssertionAction},
          {OwningScope(frame), CreatingInstance(unit_lowerer, frame), started,
           BuildSourceLocationIn(unit, frame, written_at),
           mir::BuildConstantAddress(
               unit, InternProcedureDescription(unit, described), block)},
          unit.builtins.void_type));
}

auto BuildAssertionActionCall(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ExprId lent,
    source::SpanId written_at, const ProcedureDescription& described)
    -> mir::ExprId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = support::BuiltinFn::kCallAssertionAction},
          {OwningScope(frame), CreatingInstance(unit_lowerer, frame), lent,
           BuildSourceLocationIn(unit, frame, written_at),
           mir::BuildConstantAddress(
               unit, InternProcedureDescription(unit, described), block)},
          unit.builtins.void_type));
}

auto ApplyInstanceSelects(
    UnitLowerer& unit_lowerer, mir::Builder block, ReachedObject reached,
    std::span<const std::uint32_t> selects) -> ReachedObject {
  const mir::TypePool& types = unit_lowerer.Unit().types;
  for (const std::uint32_t select : selects) {
    reached.type = mir::SequenceElementType(types, reached.type);
    reached.expr = block.Add(
        mir::MakeCallExpr(
            mir::Direct{
                .target = support::BuiltinFn::kSequenceAt,
                .receiver = reached.expr},
            {BuildSequenceIndex(unit_lowerer, block, select)}, reached.type));
  }
  return reached;
}

namespace {

// What a route ends at, walked where it is used or read out of the slot it was
// kept in.
template <typename Leaf>
auto EndAlong(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::Route<Leaf>& route, const RouteReach& reach) -> mir::ExprId {
  return std::visit(
      Overloaded{// A climbed route has no step to walk, so it ends where it is
                 // anchored.
                 [&](const ClimbedRoute&) {
                   return MaterializeLeaf(
                       lowerer.Owner(), frame.Builder(),
                       BuildRouteAnchor(lowerer, frame, route.base),
                       route.leaf);
                 },
                 [&](const StoredRoute& stored) {
                   return frame.Builder().Add(BuildStructuralFieldAccessExpr(
                       frame, lowerer.Owner().Unit(), mir::EnclosingHops{0},
                       stored.slot));
                 }},
      reach);
}

}  // namespace

auto StructuralScopeLowerer::Expressions() const -> ExprLowerer {
  return {*owner_, this, hir_scope_->code, kept_histories_};
}

auto StructuralScopeLowerer::RouteEnd(
    const WalkFrame& frame, hir::RoutedObjectRefId id) const -> mir::ExprId {
  const hir::ObjectRoute& route = HirScope().routes.objects.Get(id);
  const RouteReach& reach = ReachOf(id);
  return EndAlong(*this, frame, route, reach);
}

auto StructuralScopeLowerer::RouteEnd(
    const WalkFrame& frame, hir::RoutedDisableTargetRefId id) const
    -> mir::ExprId {
  const hir::DisableTargetRoute& route =
      HirScope().routes.disable_targets.Get(id);
  const RouteReach& reach = ReachOf(id);
  return EndAlong(*this, frame, route, reach);
}

auto StructuralScopeLowerer::ScopeRunTimeClass(
    const WalkFrame& frame, hir::RunTimeClassSlotId slot) const -> mir::ExprId {
  mir::Builder block = frame.Builder();
  return block.Read(block.Add(BuildStructuralFieldAccessExpr(
      frame, owner_->Unit(), mir::EnclosingHops{0},
      run_time_classes_.Get(slot))));
}

auto StructuralScopeLowerer::ElaborationConstant(
    const WalkFrame& frame, hir::ElaborationConstantId constant) const
    -> mir::Expr {
  const mir::CompilationUnit& unit = owner_->Unit();
  return mir::MakeCopyExpr(
      frame.Builder().Add(BuildStructuralFieldAccessExpr(
          frame, unit, mir::EnclosingHops{0},
          elaboration_constants_.Get(constant))),
      unit.builtins.int_type);
}

auto StructuralScopeLowerer::DerivedPositionPlace(
    const WalkFrame& frame, hir::DerivedPositionId derived) const
    -> mir::ExprId {
  return frame.Builder().Add(BuildStructuralFieldAccessExpr(
      frame, owner_->Unit(), mir::EnclosingHops{0},
      derived_positions_.Get(derived)));
}

auto StructuralScopeLowerer::DerivedPosition(
    const WalkFrame& frame, hir::DerivedPositionId derived) const
    -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const mir::ExprId place = DerivedPositionPlace(frame, derived);
  return block.Add(mir::MakeCopyExpr(place, block.Get(place).type));
}

auto StructuralScopeLowerer::LoweringOf(
    UnitLowerer& unit_lowerer, const hir::StructuralScope& hir_scope,
    std::optional<DesignRootInputs> design_root)
    -> std::unique_ptr<StructuralScopeLowerer> {
  auto lowerer = std::make_unique<StructuralScopeLowerer>(
      unit_lowerer, hir_scope, std::move(design_root));
  lowerer->published_class_id_ =
      unit_lowerer.ScopeClassIdentity(hir_scope.Publication().scope_class);
  return lowerer;
}

auto StructuralScopeLowerer::ForRoot(
    UnitLowerer& unit_lowerer, const hir::StructuralScope& root_scope,
    std::optional<DesignRootInputs> design_root) -> Tree {
  Tree tree{
      .root = LoweringOf(unit_lowerer, root_scope, std::move(design_root)),
      .blocks = {}};
  const hir::CompilationUnit& unit = unit_lowerer.Hir();
  // Every scope publishing one class publishes the same class, so the class a
  // path names is read off any scope standing there; the unit's own scope is
  // the one a path leads out of last.
  std::map<support::DefPath, mir::ClassId> published_at;
  published_at.emplace(support::DefPath{}, tree.root->published_class_id_);
  tree.blocks.reserve(unit.block_bodies.size());
  for (const hir::BlockBodyId id : unit.block_bodies.Ids()) {
    std::unique_ptr<StructuralScopeLowerer>& lowering =
        tree.blocks.emplace_back(LoweringOf(
            unit_lowerer, unit.block_bodies.Get(id).scope, std::nullopt));
    published_at.emplace(
        lowering->hir_scope_->Publication().signature.class_path,
        lowering->published_class_id_);
  }
  // A block body stands inside the scope its class's path leads out of, and
  // that one inside the next, up to the unit's own scope.
  for (std::unique_ptr<StructuralScopeLowerer>& block : tree.blocks) {
    const support::DefPath& path =
        block->hir_scope_->Publication().signature.class_path;
    for (std::size_t length = 0; length < path.data.size(); ++length) {
      const support::DefPath around{
          .data = {
              path.data.begin(),
              path.data.begin() + static_cast<std::ptrdiff_t>(length)}};
      const auto found = published_at.find(around);
      if (found == published_at.end()) {
        throw InternalError(
            "StructuralScopeLowerer::ForRoot: a block body is published inside "
            "a class no scope of its unit publishes -- please report this as "
            "a bug");
      }
      block->published_around_.push_back(found->second);
    }
  }
  return tree;
}

auto StructuralScopeLowerer::DeclareShape() -> diag::Result<mir::ClassId> {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  const diag::FailureContext at_scope(hir_scope.span);

  // The identity is minted before the shape is populated so the class's own
  // `self_pointer_type` can name it. What the unit published of the scope took
  // one when this lowering was built: the name a referrer has is the published
  // class's, and this class, which extends it with what the lowering adds,
  // answers to none.
  class_id_ = unit_lowerer.Unit().DeclareClass();
  const mir::TypeId self_pointer_type =
      BorrowedPointerTo(unit_lowerer.Unit(), class_id_);

  ClassShape shape;
  shape.identity = unit_lowerer.NameUnnamedClass();
  // The scope stands in the tree through what its unit published of it.
  shape.base = mir::ClassRef{published_class_id_};
  shape.is_final = true;
  shape.self_pointer_type = self_pointer_type;
  declared_scope_records_ =
      StateScopeTable(unit_lowerer.Unit(), unit_lowerer.Hir(), hir_scope);
  shape.scope_declarations = mir::ScopeDeclarations{
      .definition = unit_lowerer.DefinitionConstant(),
      .elaborated = declared_scope_records_.elaborated,
      .lexical = declared_scope_records_.lexical,
      .data_objects = {},
      .may_be_taken_over = {},
      .type_parameters = {},
      .def_params = {},
      .param_assigns = {},
      .exports = {}};

  AttachRuntimeScopeCtorPrefix(unit_lowerer.Unit(), shape);
  // What construction supplies is what distinguishes one built scope from
  // another built from the same declarations.
  construction_values_ = ConstructionValuesOf(unit_lowerer, hir_scope);

  // What the unit published of this object is laid out from the signature it
  // published, through the one layout every referrer's record of the object
  // uses too, and each published declaration of this scope takes the field its
  // publication was given. Everything else is placed in this scope's own
  // class, after them.
  const mir::ClassId owner = published_class_id_;
  const PublishedScopeLayout& layout = unit_lowerer.SettlePublishedScope(
      owner, hir_scope.Publication().signature);
  const auto on_published = [&](mir::FieldId slot) {
    return mir::ClassFieldTarget{.owner = owner, .slot = slot};
  };
  if (layout.enclosing.has_value())
    enclosing_ = on_published(*layout.enclosing);

  std::vector<std::optional<mir::ClassFieldTarget>> data_object_fields(
      hir_scope.structural_data_objects.size());
  std::vector<std::optional<mir::ClassFieldTarget>> instance_fields(
      hir_scope.instance_members.size());
  std::vector<std::optional<InterfacePortMember>> interface_port_members(
      hir_scope.interface_ports.size());
  std::map<hir::CovergroupId, mir::ClassFieldTarget> covergroup_events;
  // What each published generate construct built, and what each published
  // disable target ends.
  std::vector<std::optional<mir::ClassFieldTarget>> generate_handles(
      hir_scope.generates.size());
  std::vector<std::optional<mir::ClassFieldTarget>> disable_cells(
      hir_scope.procedural_scopes.size());

  const auto& published_members = hir_scope.Publication().members;
  for (const hir::PublishedMemberId member : published_members.Ids()) {
    const mir::ClassFieldTarget field =
        on_published(layout.members.Get(member));
    std::visit(
        Overloaded{
            [&](hir::StructuralDataObjectId id) {
              data_object_fields[id.value] = field;
            },
            // The event the blocks of the instance trigger for a covergroup's
            // type is kept here (LRM 19.3, 6.22).
            [&](const hir::CovergroupBlockEvent& event) {
              covergroup_events.emplace(event.covergroup, field);
            },
            [&](hir::InstanceMemberId id) {
              instance_fields[id.value] = field;
            },
            [&](hir::InterfacePortId id) {
              interface_port_members[id.value] =
                  InterfacePortMember{.published = member, .field = field};
            }},
        published_members.Get(member));
  }
  std::uint32_t published_loop = 0;
  for (const hir::GenerateId id : hir_scope.Publication().loops) {
    generate_handles[id.value] =
        on_published(layout.loops.Get(hir::PublishedLoopId{published_loop++}));
  }
  std::uint32_t published_choice = 0;
  for (const hir::GenerateId id : hir_scope.Publication().choices) {
    generate_handles[id.value] = on_published(
        layout.choices.Get(hir::PublishedChoiceId{published_choice++}));
  }
  std::uint32_t published_disable_target = 0;
  for (const hir::ProceduralScopeId id :
       hir_scope.Publication().disable_targets) {
    disable_cells[id.value] = on_published(layout.disable_targets.Get(
        hir::PublishedDisableTargetId{published_disable_target++}));
  }
  // A data object nothing outside the scope may name is the one member the
  // scope publishes nothing of, so it alone is placed in this scope's own
  // class, in the order it was declared.
  for (const hir::StructuralDataObjectId id :
       hir_scope.structural_data_objects.Ids()) {
    if (data_object_fields[id.value].has_value()) continue;
    const auto& d = hir_scope.structural_data_objects.Get(id);
    const mir::TypeId cell = unit_lowerer.MemberCellType(
        unit_lowerer.TranslateType(d.type), hir::PublishedStorageOf(d));
    data_object_fields[id.value] = mir::ClassFieldTarget{
        .owner = class_id_,
        .slot = hir::AnsweredByName(d) ? shape.AddNamedField(d.name, cell)
                                       : shape.AddField(cell)};
  }
  // Every instance, interface port and generate construct the scope declares
  // is published, and every data object was placed by the loop above.
  const auto settled =
      []<typename Placed>(const std::vector<std::optional<Placed>>& members) {
        std::vector<Placed> out;
        out.reserve(members.size());
        for (const std::optional<Placed>& member : members) {
          if (!member.has_value()) {
            throw InternalError(
                "hir_to_mir: a scope publishes every instance, interface port "
                "and generate construct it declares, and places every data "
                "object it holds");
          }
          out.push_back(*member);
        }
        return out;
      };

  data_object_fields_ = {
      hir_scope.structural_data_objects.size(), settled(data_object_fields)};

  // What the scope's own sampled value functions keep is storage nothing
  // outside this scope names, so the unit publishes nothing about it: what
  // reaches it is the scope's own activation, its clock's process, and the
  // reads that asked for it (LRM 16.9.3).
  kept_histories_ = DeclareScopeHistories(
      unit_lowerer, InstanceStorage{.owner = class_id_, .shape = &shape},
      hir_scope.code);

  // What a clocking block counts its clocking event in, the copy each input
  // skewed by a delay reads, and what an output onto a variable puts its value
  // onto it by, are storage nothing outside this scope names either: a drive
  // from another unit reaches them only through the method landing it (LRM
  // 14.13, 14.16, 14.16.2). Those methods are taken with the scope's others
  // below.
  const auto own_field = [&](mir::TypeId type) {
    return mir::ClassFieldTarget{
        .owner = class_id_, .slot = shape.AddField(type)};
  };
  const mir::TypeId event_cell = mir::ObservableCellOf(
      unit_lowerer.Unit().types, unit_lowerer.Unit().builtins.event);
  std::vector<mir::ClassFieldTarget> clocking_occurrences;
  std::vector<std::vector<ClockvarFields>> clockvar_fields;
  std::map<hir::StructuralDataObjectId, PassCommitFields> pass_commits;
  clocking_occurrences.reserve(hir_scope.clocking_blocks.size());
  clockvar_fields.reserve(hir_scope.clocking_blocks.size());
  for (const hir::ClockingBlockId id : hir_scope.clocking_blocks.Ids()) {
    const hir::ClockingBlockDecl& block = hir_scope.clocking_blocks.Get(id);
    const diag::FailureContext at_block(block.span);
    clocking_occurrences.push_back(own_field(event_cell));
    std::vector<ClockvarFields>& fields = clockvar_fields.emplace_back();
    fields.reserve(block.clockvars.size());
    for (const hir::Clockvar& clockvar : block.clockvars) {
      const diag::FailureContext at_clockvar(clockvar.span);
      ClockvarFields own{.copy = {}, .landing = {}, .commit = {}};
      if (clockvar.input.has_value() &&
          std::holds_alternative<hir::DelaySkew>(clockvar.input->skew)) {
        own.copy = own_field(unit_lowerer.MemberCellType(
            unit_lowerer.TranslateType(
                hir_scope.structural_data_objects.Get(clockvar.input->sample)
                    .type),
            hir::VariableStorage{}));
      }
      // Every output onto one variable shares its driving variable, and so
      // what commits it once a pass.
      if (clockvar.output.has_value() &&
          std::holds_alternative<hir::VariableSignal>(
              clockvar.output->signal)) {
        const auto [shared, first] =
            pass_commits.try_emplace(clockvar.output->driving);
        if (first) {
          shared->second = PassCommitFields{
              .kept = own_field(unit_lowerer.Unit().builtins.bit1),
              .applying = own_field(event_cell)};
        }
        own.commit = shared->second;
      }
      fields.push_back(own);
    }
  }

  // A variable a continuous assignment drives -- an input port declared as a
  // variable among them, whose connection is that assignment (LRM 23.3.3,
  // 10.3.2) -- holds a value of its own; what the scope publishes of it is the
  // member every reader and writer goes through, so the value itself is
  // storage nothing outside the scope names.
  for (const hir::StructuralDataObjectId id :
       hir_scope.structural_data_objects.Ids()) {
    const auto& d = hir_scope.structural_data_objects.Get(id);
    if (!std::holds_alternative<hir::StructuralDrivenVariableDecl>(d.kind)) {
      continue;
    }
    own_values_.emplace(
        id, shape.AddField(
                mir::ObservableCellOf(
                    unit_lowerer.Unit().types,
                    unit_lowerer.TranslateType(d.type))));
  }

  instance_member_fields_ = {
      hir_scope.instance_members.size(), settled(instance_fields)};
  interface_port_members_ = {
      hir_scope.interface_ports.size(), settled(interface_port_members)};

  mir::TypePool& types = unit_lowerer.Unit().types;
  const hir::ScopeRoutes& routes = hir_scope.routes;
  value_reaches_ =
      DeclareReaches(shape, routes.values, [&](const hir::DataLeaf& leaf) {
        return PointerTypeOf(unit_lowerer, leaf);
      });
  object_reaches_ =
      DeclareReaches(shape, routes.objects, [&](const hir::ScopeLeaf& leaf) {
        return PointerTypeOf(unit_lowerer, leaf);
      });
  disable_target_reaches_ = DeclareReaches(
      shape, routes.disable_targets,
      [&](const hir::DisableLeaf&) { return DisableTargetPointerType(types); });
  // Each run-time class the instance loads is kept in a member of its own, as
  // a route's end is, since it is loaded once the design is whole.
  std::vector<mir::FieldId> run_time_classes;
  run_time_classes.reserve(routes.run_time_classes.size());
  for (std::size_t i = 0; i < routes.run_time_classes.size(); ++i) {
    run_time_classes.push_back(shape.AddField(mir::RunTimeClassPointer(types)));
  }
  run_time_classes_ = {
      routes.run_time_classes.size(), std::move(run_time_classes)};
  // Each value elaboration settles for the object rather than for its code is
  // kept in a member of its own as well, since every body of the object reads
  // it and the constructor alone is handed it.
  elaboration_constants_ =
      base::Translation<hir::ElaborationConstantId, mir::FieldId>(
          hir_scope.elaboration_constant_count);
  for (std::uint32_t i = 0; i < hir_scope.elaboration_constant_count; ++i) {
    elaboration_constants_.Append(
        shape.AddField(unit_lowerer.Unit().builtins.int_type));
  }
  // Each number of a part the scope derives for each object is kept in a
  // member too, computed once as the object is built and read by the record of
  // what its bodies access and by every wait naming the part.
  derived_positions_ = base::Translation<hir::DerivedPositionId, mir::FieldId>(
      hir_scope.derived_positions.size());
  for (std::size_t i = 0; i < hir_scope.derived_positions.size(); ++i) {
    derived_positions_.Append(
        shape.AddField(unit_lowerer.Unit().builtins.machine_int64));
  }
  // Where the text supplied to the definition from outside it lies is the
  // object's too, since a bind directive may write it apart for each object
  // (LRM 23.11). Only the unit's own scope has members supplied so.
  const std::vector<source::SpanId>& supplied_pieces =
      unit_lowerer.Hir().supplied_pieces;
  if (&hir_scope == &unit_lowerer.Hir().root_scope &&
      !supplied_pieces.empty()) {
    mir::CompilationUnit& unit = unit_lowerer.Unit();
    unit.supplied_positions = mir::SuppliedPositions{
        .pieces = supplied_pieces,
        .member = mir::ClassFieldTarget{
            .owner = class_id_,
            .slot = shape.AddField(
                mir::SuppliedPositionsPointerType(
                    unit.types, supplied_pieces.size()))}};
  }

  // Every generate construct is published, so what it built is held in the
  // field its publication was given.
  generate_handles_ = {hir_scope.generates.size(), settled(generate_handles)};

  // The covergroups this scope declares settle their shapes against this one
  // for the reason its classes do, and one a class embeds is lowered with that
  // class. One sampled where a block of the instance begins or ends waits on
  // the event the instance keeps for its type, which those blocks trigger.
  BlockEventTriggers block_events;
  for (const hir::ReplicatedCovergroup& covergroup :
       hir_scope.replicated_covergroups) {
    if (IsEmbeddedInAClass(unit_lowerer, covergroup.id)) continue;
    CovergroupLowerer& lowerer = covergroup_lowerers_.emplace_back(
        unit_lowerer, covergroup.id, covergroup.code, this);
    const auto event = covergroup_events.find(covergroup.id);
    lowerer.DeclareShape(
        InstanceStorage{.owner = class_id_, .shape = &shape},
        event == covergroup_events.end()
            ? std::nullopt
            : std::optional<StaticStorageHome>{
                  InstanceFieldHome{.field = event->second}});
    lowerer.AddTypeBlockEvents(block_events);
  }

  // A procedural scope is a scope of the text and of nothing at run time:
  // procedures are no branch of the hierarchy (LRM 23.6), `%m` names a block by
  // text fixed where the call is written (LRM 21.2.1.5), and everything a block
  // keeps past an activation -- its statics, what a `disable` of it ends, the
  // events a covergroup samples at it -- is one cell per instance, so a field
  // of this class.
  const base::Translation<hir::ProceduralScopeId, hir::FixedName> names =
      ReportedNames(hir_scope.procedural_scopes, unit_lowerer.Hir().fixed_name);
  std::vector<DeclaredScope> scopes;
  scopes.reserve(hir_scope.procedural_scopes.size());
  for (const hir::ProceduralScopeId scope_id :
       hir_scope.procedural_scopes.Ids()) {
    const auto& scope = hir_scope.procedural_scopes.Get(scope_id);
    DeclaredScope declared{
        .name = names.Get(scope_id),
        .disable_target = std::nullopt,
        .block_events = BlockEventsOf(block_events, scope_id)};

    // What a `disable` of this scope invalidates (LRM 9.6.2). Its targets are
    // the blocks and tasks a name reaches, so a scope the source named owns one
    // for that reason alone and one it did not owns none -- no pass has to
    // first find out which scopes some `disable` names. A scope of this
    // hierarchy is replicated with its instance, so the cell is one per
    // instance, shared by every activation of the scope -- the one placed
    // where the scope published it, where it did.
    if (disable_cells[scope_id.value].has_value()) {
      declared.disable_target =
          InstanceFieldHome{.field = *disable_cells[scope_id.value]};
    } else if (scope.source_name.has_value()) {
      declared.disable_target = DeclareStaticCell(
          InstanceStorage{.owner = class_id_, .shape = &shape},
          mir::LibraryTypeOf(
              unit_lowerer.Unit().types,
              support::LibraryDecl::kCancellationTarget));
    }
    scopes.push_back(std::move(declared));
  }
  scopes_ = {hir_scope.procedural_scopes.size(), std::move(scopes)};

  // Everything a peer may need about a subroutine before its body exists is
  // settled here, in one pass over the subroutines. Its callable is taken in
  // the unit's table as the shape settles, so a call in one body resolves a
  // forward or mutual reference to a peer (LRM 13.7) whatever order the two
  // lower in; the body pass fills the identity it was handed rather than
  // working out where the other side will put things.
  // A structural scope has no inheritance, so no declaration names another
  // scope's callable and the scope takes its own.
  // A subroutine the scope published overrides the virtual method its
  // published class introduced at the position the signature gave it.
  std::vector<std::optional<mir::VirtualDispatchRole>> dispatch(
      hir_scope.structural_subroutines.size());
  for (const hir::PublishedCallableId published :
       hir_scope.Publication().callables.Ids()) {
    if (const auto* subroutine = std::get_if<hir::StructuralSubroutineId>(
            &hir_scope.Publication().callables.Get(published))) {
      dispatch[subroutine->value] = mir::OverridesVirtualSlot{
          .overridden = mir::VirtualSlot{
              .introduced_by = unit_lowerer.PublishedMethodOf(
                  published_class_id_, published)}};
    }
  }
  const auto take = [&](std::optional<mir::VirtualDispatchRole> role) {
    mir::CompilationUnit& unit = unit_lowerer.Unit();
    const mir::CallableId taken = unit.TakeClassCallable(class_id_);
    if (role.has_value()) {
      unit.StateDispatchRole(taken, *std::move(role));
    }
    return taken;
  };
  const auto overriding = [&](mir::CallableId method) {
    return mir::VirtualDispatchRole{mir::OverridesVirtualSlot{
        .overridden = mir::VirtualSlot{.introduced_by = method}}};
  };
  std::vector<DeclaredCallable> declared_subroutines;
  declared_subroutines.reserve(hir_scope.structural_subroutines.size());
  for (const hir::StructuralSubroutineId sub_id :
       hir_scope.structural_subroutines.Ids()) {
    const hir::SubroutineDecl& s = hir_scope.structural_subroutines.Get(sub_id);
    const diag::FailureContext at(s.span);
    const mir::CallableId body = take(dispatch[sub_id.value]);
    declared_subroutines.push_back(
        DeclaredCallable{
            .callable = body,
            .statics = BindBodyCells(
                unit_lowerer, hir_scope.procedural_scopes,
                InstanceStorage{.owner = class_id_, .shape = &shape}, s.body)});
  }
  // What a definer hands the object is kept here, and the method taking it
  // overrides the one the published class introduced for it.
  for (const ExternBinding& binding :
       unit_lowerer.ExternBindingsOf(published_class_id_)) {
    extern_realizations_.push_back(
        ExternRealization{
            .field =
                shape.AddField(ExternStorageType(unit_lowerer.Unit(), binding)),
            .bind = take(overriding(binding.bind))});
  }
  // What lands a clocking output's drives is a method the scope publishes
  // without the source having written it, which overrides the one the
  // published class introduced for it (LRM 14.16).
  for (const hir::PublishedCallableId published :
       hir_scope.Publication().callables.Ids()) {
    const auto* landing = std::get_if<hir::ClockingOutputLanding>(
        &hir_scope.Publication().callables.Get(published));
    if (landing == nullptr) continue;
    clockvar_fields.at(landing->block.value)
        .at(landing->clockvar.value)
        .landing = take(overriding(
        unit_lowerer.PublishedMethodOf(published_class_id_, published)));
  }
  std::vector<ClockingFields> clocking_fields;
  clocking_fields.reserve(clockvar_fields.size());
  for (std::size_t i = 0; i < clockvar_fields.size(); ++i) {
    const std::size_t count = clockvar_fields[i].size();
    clocking_fields.push_back(
        ClockingFields{
            .occurrence = clocking_occurrences[i],
            .clockvars = {count, std::move(clockvar_fields[i])}});
  }
  clocking_fields_ = {
      hir_scope.clocking_blocks.size(), std::move(clocking_fields)};
  declared_subroutines_ = {
      hir_scope.structural_subroutines.size(), std::move(declared_subroutines)};

  std::vector<StaticCellBindings> process_statics;
  process_statics.reserve(hir_scope.processes.size());
  for (const hir::ProcessId id : hir_scope.processes.Ids()) {
    const hir::Process& process = hir_scope.processes.Get(id);
    const diag::FailureContext at(process.span);
    process_statics.push_back(BindProcessCells(
        unit_lowerer, hir_scope.procedural_scopes,
        InstanceStorage{.owner = class_id_, .shape = &shape}, process));
  }
  process_static_bindings_ = {
      hir_scope.processes.size(), std::move(process_statics)};

  std::vector<StaticCellBindings> assertion_statics;
  assertion_statics.reserve(hir_scope.concurrent_assertions.size());
  for (const hir::ConcurrentAssertionId id :
       hir_scope.concurrent_assertions.Ids()) {
    const hir::ConcurrentAssertionDecl& assertion =
        hir_scope.concurrent_assertions.Get(id);
    const diag::FailureContext at(assertion.span);
    assertion_statics.push_back(BindAssertionCells(
        unit_lowerer, hir_scope.procedural_scopes,
        InstanceStorage{.owner = class_id_, .shape = &shape}, assertion));
  }
  assertion_static_bindings_ = {
      hir_scope.concurrent_assertions.size(), std::move(assertion_statics)};

  // The classes this scope replicates settle their shapes against this one, and
  // before it is published: such a class keeps its cells here, as fields of the
  // instance, so what it places has to land while the shape is still open.
  class_lowerers_.reserve(hir_scope.replicated_classes.size());
  for (const hir::ReplicatedClass& replicated : hir_scope.replicated_classes) {
    const mir::ClassId identity = unit_lowerer.ClassIdentity(replicated.id);
    const mir::TypeId pointee = unit_lowerer.ClassPointee(replicated.id);
    class_lowerers_.emplace_back(
        unit_lowerer, replicated, identity, pointee, hir_scope, this);
  }
  for (ClassDeclLowerer& class_lowerer : class_lowerers_) {
    if (auto r = class_lowerer.DeclareShape(&shape); !r) {
      return std::unexpected(std::move(r.error()));
    }
  }

  unit_lowerer.DefineClassShape(class_id_, std::move(shape));
  return class_id_;
}

namespace {

// Appends the construction of a scope class's base on the object -- or, where
// the class extends the root of the design hierarchy, giving the part every
// scope shares its place -- which nothing of the scope's own runs before. The
// parent is handed on as the base every scope extends, whatever class this
// scope takes it as, each other prefix is forwarded -- read where a copy holds
// the whole of it, moved otherwise -- then the trailing ones.
void ConstructBaseFirst(
    UnitLowerer& unit_lowerer, const mir::ClassRef& base,
    mir::CallableCode& ctor_code, mir::LocalId self,
    std::span<const mir::LocalId> prefix_local_ids) {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder body(ctor_code.Body(), source::SpanId{});
  std::vector<mir::ExprId> base_args;
  base_args.reserve(prefix_local_ids.size());
  const mir::LocalId parent = prefix_local_ids[kParentPrefix.value];
  base_args.push_back(ObjectAs(
      body, body.ReadLocal(parent, ctor_code.locals.Get(parent).type),
      unit.builtins.scope_ptr));
  for (const mir::LocalId id :
       prefix_local_ids.subspan(kParentPrefix.value + 1)) {
    const mir::TypeId ty = ctor_code.locals.Get(id).type;
    base_args.push_back(body.Add(
        mir::ConsumeByCopyOrMove(unit.types, body.LocalPlace(id, ty), ty)));
  }
  const mir::ExprId object = BuildObjectDeref(
      unit, body, body.ReadLocal(self, ctor_code.locals.Get(self).type));
  const mir::DirectTarget target = std::visit(
      Overloaded{
          [&](const mir::ClassId& extended) -> mir::DirectTarget {
            return mir::CallableTarget{
                .callable = unit_lowerer.ClassConstructor(extended)};
          },
          [](const mir::ObjectTreeRootRef&) -> mir::DirectTarget {
            return support::BuiltinFn::kSetScopePlace;
          },
          [](const mir::ClassObjectRootRef&) -> mir::DirectTarget {
            throw InternalError(
                "hir_to_mir: a scope extends the root of objects the program "
                "builds -- please report this as a bug");
          },
          [](const mir::ObjectRootRef&) -> mir::DirectTarget {
            throw InternalError(
                "hir_to_mir: a scope extends the root of objects the lowering "
                "builds -- please report this as a bug");
          }},
      base);
  body.AppendStmt(
      mir::ExprStmt{
          .expr = body.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = target, .receiver = object},
                  std::move(base_args), unit.builtins.void_type))});
}

// Whether a declared object of this type is an owned child (a pointer, a
// sequence of them, an object) or a cross-instance reference slot. Its
// declaration shape alone fixes such a field, so it takes no value and is no
// signal a name answers for.
auto IsOwnedChildOrReferenceSlot(const mir::Type& type) -> bool {
  return type.Is<mir::PointerType>() ||
         type.IsDeclaredBy(support::LibraryDecl::kSequence) ||
         type.Is<mir::ObjectType>();
}

// One of the bodies the run drives a scope through, a callable like any other:
// `self` is its receiver, its first binding, and every nested block's read of
// it resolves through that one binding. What the body does is written through
// `frame`, which refers to the rest, so a body stays where it is made.
struct ScopeBody {
  ScopeBody(
      const mir::CompilationUnit& unit, const WalkFrame& scope_frame,
      mir::TypeId self_type, source::SpanId declared_at)
      : code(mir::CallableCode::Defined(declared_at)),
        bindings(unit, code),
        self(bindings.Declare(ReceiverOrigin{}, self_type)),
        frame(scope_frame.WithBlock(&code.Body()).WithBindings(&bindings)) {
  }

  ScopeBody(const ScopeBody&) = delete;
  auto operator=(const ScopeBody&) -> ScopeBody& = delete;
  ScopeBody(ScopeBody&&) = delete;
  auto operator=(ScopeBody&&) -> ScopeBody& = delete;
  ~ScopeBody() = default;

  mir::CallableCode code;
  CallableBindings bindings;
  mir::LocalId self;
  WalkFrame frame;
};

// The scopes around one whose classes the unit published as `published`,
// outermost first, each climbed to through the one after it. A scope is known
// here by its published class and the link that class keeps to the scope around
// it, whichever body built it.
auto ScopesAround(
    UnitLowerer& unit_lowerer, std::span<const mir::ClassId> published)
    -> std::vector<ScopeChainNode> {
  std::vector<ScopeChainNode> around(published.size());
  const ScopeChainNode* outer = nullptr;
  for (std::size_t at = 0; at < published.size(); ++at) {
    const mir::ClassId id = published[at];
    const auto settled = unit_lowerer.PublishedScopes().find(id);
    if (settled == unit_lowerer.PublishedScopes().end()) {
      throw InternalError(
          "ScopesAround: every class the unit published of a scope is laid out "
          "before any body lowers -- please report this as a bug");
    }
    const std::optional<mir::FieldId>& link =
        settled->second.layout.published.enclosing;
    around[at] = ScopeChainNode{
        .outer =
            {.cls = nullptr,
             .id = id,
             .enclosing = link.transform([&](mir::FieldId slot) {
               return mir::ClassFieldTarget{.owner = id, .slot = slot};
             }),
             .published = BorrowedPointerTo(unit_lowerer.Unit(), id)},
        .parent = outer};
    outer = &around[at];
  }
  return around;
}

// Runs the step `entry` of the bring-up of the namespace unit `unit_name`,
// where `frame` writes.
void CallNamespaceUnit(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const std::string& unit_name, mir::BringUpEntry entry) {
  mir::Builder block = frame.Builder();
  const mir::ExprId call = block.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target =
                  mir::ExternalBringUpTarget{
                      .unit_name = unit_name, .entry = entry}},
          {}, unit.builtins.void_type));
  block.AppendStmt(mir::ExprStmt{.expr = call});
}

}  // namespace

void StructuralScopeLowerer::Refuse(diag::Diagnostic refused) {
  refused_ = true;
  owner_->Report(std::move(refused));
}

void StructuralScopeLowerer::InstallDataObject(
    const WalkFrame& ctor_frame, hir::StructuralDataObjectId id) const {
  UnitLowerer& unit_lowerer = *owner_;
  mir::Builder ctor_block = ctor_frame.Builder();
  const mir::ClassFieldTarget field = TranslateStructuralDataObject(id);
  const mir::ExprId object = BuildObjectDeref(
      unit_lowerer.Unit(), ctor_block,
      ctor_block.Add(MakeSelfRefExpr(ctor_frame)));
  const mir::ExprId target = ctor_block.Add(
      mir::MakeFieldAccessExpr(
          object, field, FieldTypeOf(unit_lowerer, field)));
  ctor_block.AppendStmt(
      mir::ExprStmt{
          .expr = ctor_block.Add(
              mir::MakeCapabilityInstallCallExpr(
                  target,
                  BuildDeclaredInitialValue(
                      unit_lowerer, ctor_frame,
                      hir_scope_->structural_data_objects.Get(id).type),
                  support::BuiltinFn::kInitialize,
                  unit_lowerer.Unit().builtins.void_type))});
}

void StructuralScopeLowerer::StoreInto(
    const WalkFrame& frame, hir::StructuralDataObjectId id,
    mir::Expr value) const {
  UnitLowerer& unit_lowerer = *owner_;
  mir::Builder block = frame.Builder();
  const mir::ClassFieldTarget field = TranslateStructuralDataObject(id);
  const mir::ExprId object = BuildObjectDeref(
      unit_lowerer.Unit(), block, block.Add(MakeSelfRefExpr(frame)));
  const mir::ExprId target = block.Add(
      mir::MakeFieldAccessExpr(
          object, field, FieldTypeOf(unit_lowerer, field)));
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(BuildStoreExpr(
              unit_lowerer.Unit(), block,
              AccessPath{.owner = target, .descent = {}},
              block.Add(std::move(value))))});
}

void StructuralScopeLowerer::FillElaboratedSlots(
    const WalkFrame& ctor_frame) const {
  UnitLowerer& unit_lowerer = *owner_;
  mir::Builder ctor_block = ctor_frame.Builder();
  if (const std::optional<mir::SuppliedPositions>& supplied =
          unit_lowerer.Unit().supplied_positions;
      supplied.has_value() && supplied->member.owner == class_id_) {
    const mir::CompilationUnit& unit = unit_lowerer.Unit();
    const mir::ExprId table =
        ctor_block.Add(ReadConstructionTable(unit, ctor_frame));
    const mir::ExprId handed = ctor_block.Add(
        mir::MakeCallExpr(
            mir::Direct{.target = support::BuiltinFn::kSuppliedPositions},
            {table},
            mir::BorrowedPointerTo(
                unit.types, unit.builtins.void_type,
                support::Mutability::kReadOnly)));
    FillScopeSlot(
        unit, ctor_frame, supplied->member.slot,
        ctor_block.Add(
            mir::Expr{
                .data = mir::CastExpr{.operand = handed},
                .type = mir::SuppliedPositionsPointerType(
                    unit.types, supplied->pieces.size())}));
  }
  for (const hir::ElaborationConstantId constant :
       elaboration_constants_.Ids()) {
    FillScopeSlot(
        unit_lowerer.Unit(), ctor_frame, elaboration_constants_.Get(constant),
        ReadConstructionTableAt(
            unit_lowerer.Unit(), ctor_frame,
            support::BuiltinFn::kElaborationConstant,
            mir::BuildMachineIntLiteral(
                unit_lowerer.Unit(), ctor_block, constant.value),
            unit_lowerer.Unit().builtins.int_type));
  }
}

void StructuralScopeLowerer::InstallOwnValues(
    const WalkFrame& ctor_frame) const {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  mir::Builder ctor_block = ctor_frame.Builder();
  const auto self_object = [&] -> mir::ExprId {
    return BuildObjectDeref(
        unit_lowerer.Unit(), ctor_block,
        ctor_block.Add(MakeSelfRefExpr(ctor_frame)));
  };
  for (const hir::StructuralDataObjectId id :
       hir_scope.structural_data_objects.Ids()) {
    if (std::holds_alternative<hir::StructuralGenvarDecl>(
            hir_scope.structural_data_objects.Get(id).kind)) {
      InstallDataObject(ctor_frame, id);
    }
  }
  // A variable a continuous assignment drives holds its type's value from the
  // start (LRM Table 6-7), as any variable does, and its member names that
  // value, so whatever reads it before the drivers' turn reads its own value,
  // and an assignment computing its value writes it.
  for (const auto& [id, own] : own_values_) {
    mir::CompilationUnit& unit = unit_lowerer.Unit();
    const mir::ClassFieldTarget own_field{.owner = class_id_, .slot = own};
    const mir::TypeId own_type = FieldTypeOf(unit_lowerer, own_field);
    const auto own_cell = [&] {
      return ctor_block.Add(
          mir::MakeFieldAccessExpr(self_object(), own_field, own_type));
    };
    ctor_block.AppendStmt(
        mir::ExprStmt{
            .expr = ctor_block.Add(
                mir::MakeCapabilityInstallCallExpr(
                    own_cell(),
                    BuildDeclaredInitialValue(
                        unit_lowerer, ctor_frame,
                        hir_scope.structural_data_objects.Get(id).type),
                    support::BuiltinFn::kInitialize,
                    unit.builtins.void_type))});
    const mir::ClassFieldTarget member = TranslateStructuralDataObject(id);
    const mir::ExprId member_place = ctor_block.Add(
        mir::MakeFieldAccessExpr(
            self_object(), member, FieldTypeOf(unit_lowerer, member)));
    ctor_block.AppendStmt(
        mir::ExprStmt{
            .expr = ctor_block.Add(
                mir::MakeCallExpr(
                    mir::Direct{.target = support::BuiltinFn::kBindOwnValue},
                    {ctor_block.AsValue(unit.types, member_place),
                     PathReference(
                         unit, ctor_block,
                         AccessPath{.owner = own_cell(), .descent = {}})},
                    unit.builtins.void_type))});
  }
}

void StructuralScopeLowerer::SettleConstants(
    const WalkFrame& ctor_frame, std::span<const SuppliedLocal> supplied) {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  mir::Builder ctor_block = ctor_frame.Builder();
  // What the construction handed for each declaration it fills.
  std::map<hir::StructuralDataObjectId, SuppliedLocal> handed_for;
  for (const SuppliedLocal& handed : supplied) {
    handed_for.emplace(handed.value.declared, handed);
  }

  // A loop's index is always handed, so its block holds it from the start.
  for (const SuppliedLocal& handed : supplied) {
    if (!std::holds_alternative<hir::StructuralConstructionValueDecl>(
            hir_scope.structural_data_objects.Get(handed.value.declared)
                .kind)) {
      continue;
    }
    InstallDataObject(ctor_frame, handed.value.declared);
    StoreInto(
        ctor_frame, handed.value.declared,
        mir::MakeCopyExpr(
            ctor_block.Add(
                mir::MakeLocalRefExpr(handed.local, handed.value.type)),
            handed.value.type));
  }

  // A constant the scope settles for itself is settled after whatever
  // construction supplied is in its cell, because such a constant may be
  // written from it, and in declaration order, because one may be written from
  // an earlier one (LRM 6.20). So is a parameter the construction hands a
  // flag and a value for: the value assigned where there is one, and otherwise
  // the default its declaration states, evaluated only then (LRM 6.20.1,
  // 23.10.2.2) -- `D = has_value ? value : W * 2`. Each is a constant
  // expression evaluated as the design is elaborated (LRM 6.20).
  for (const hir::StructuralDataObjectId id :
       hir_scope.structural_data_objects.Ids()) {
    const auto& settled_decl = hir_scope.structural_data_objects.Get(id);
    if (const auto* settled =
            std::get_if<hir::StructuralLocalparamDecl>(&settled_decl.kind)) {
      InstallDataObject(ctor_frame, id);
      auto value = Expressions().LowerExpr(
          hir_scope.code.exprs.Get(settled->initializer),
          LexicalScopeFrame(ctor_frame, scopes_, settled_decl)
              .WithEvaluationContext(ConstantEvaluated{}));
      if (!value) {
        Refuse(std::move(value.error()));
        continue;
      }
      StoreInto(ctor_frame, id, *std::move(value));
      continue;
    }
    const auto* parameter =
        std::get_if<hir::StructuralParameterDecl>(&settled_decl.kind);
    if (parameter == nullptr) continue;
    InstallDataObject(ctor_frame, id);
    const SuppliedLocal& handed = handed_for.at(id);
    // The component `which` of what the parameter was handed, read where the
    // constructor holds it.
    const auto read_handed = [&](base::ComponentIndex which, mir::TypeId type) {
      return mir::MakeCopyExpr(
          ctor_block.Add(
              mir::MakeFieldAccessExpr(
                  ctor_block.Add(
                      mir::MakeLocalRefExpr(handed.local, handed.value.type)),
                  mir::ComponentFieldTarget{.position = which}, type)),
          type);
    };
    const mir::TypeId value_type =
        unit_lowerer.TranslateType(settled_decl.type);
    mir::Expr assigned = read_handed(kValue, value_type);
    if (!parameter->default_value.has_value()) {
      StoreInto(ctor_frame, id, std::move(assigned));
      continue;
    }
    auto defaulted = ConditionallyEvaluated(
        ctor_frame, [&](const WalkFrame& at) -> diag::Result<mir::ExprId> {
          auto value = Expressions().LowerExpr(
              hir_scope.code.exprs.Get(*parameter->default_value),
              at.WithEvaluationContext(ConstantEvaluated{}));
          if (!value) return std::unexpected(std::move(value.error()));
          return at.Builder().Add(*std::move(value));
        });
    if (!defaulted) {
      Refuse(std::move(defaulted.error()));
      continue;
    }
    StoreInto(
        ctor_frame, id,
        mir::Expr{
            .data =
                mir::ConditionalExpr{
                    .condition = ReduceToCondition(
                        unit_lowerer.Unit(), ctor_block,
                        ctor_block.Add(read_handed(
                            kHasValue, unit_lowerer.Unit().builtins.bit1))),
                    .then_value = ctor_block.Add(std::move(assigned)),
                    .else_value = *defaulted},
            .type = value_type});
  }
}

// Each number is derived from what construction supplied and the constants the
// scope settles from it, the indices of a static prefix being constants (LRM
// 11.5.3), so it is computed once those are in their cells.
void StructuralScopeLowerer::DerivePositions(const WalkFrame& ctor_frame) {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  mir::Builder ctor_block = ctor_frame.Builder();
  std::vector<mir::ExprId> indices;
  indices.reserve(hir_scope.per_object_indices.size());
  for (const hir::ExprId read : hir_scope.per_object_indices) {
    auto value = Expressions().LowerExpr(
        hir_scope.code.exprs.Get(read),
        ctor_frame.WithEvaluationContext(ConstantEvaluated{}));
    if (!value) {
      Refuse(std::move(value.error()));
      continue;
    }
    indices.push_back(ctor_block.Add(*std::move(value)));
  }
  if (indices.size() == hir_scope.per_object_indices.size()) {
    const base::Translation<hir::DerivedPositionId, mir::ExprId> positions =
        BuildDerivedPositions(
            unit_lowerer.Unit(), ctor_frame, unit_lowerer.Hir(), hir_scope,
            base::Translation<hir::PerObjectIndexId, mir::ExprId>(
                hir_scope.per_object_indices.size(), std::move(indices)));
    for (const hir::DerivedPositionId derived : positions.Ids()) {
      FillScopeSlot(
          unit_lowerer.Unit(), ctor_frame, derived_positions_.Get(derived),
          positions.Get(derived));
    }
  }
}

void StructuralScopeLowerer::BringUpDataObjects(const ScopeBodyFrames& frames) {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  mir::Builder ctor_block = frames.ctor.Builder();
  for (const hir::StructuralDataObjectId hir_id :
       hir_scope.structural_data_objects.Ids()) {
    const auto& d = hir_scope.structural_data_objects.Get(hir_id);
    const mir::ClassFieldTarget cell = TranslateStructuralDataObject(hir_id);
    const mir::TypeId mir_field_type = FieldTypeOf(unit_lowerer, cell);
    const mir::TypeId mir_value_type = unit_lowerer.TranslateType(d.type);
    const auto* net = std::get_if<hir::StructuralNetDecl>(&d.kind);
    const auto* var = std::get_if<hir::StructuralVariableDecl>(&d.kind);
    const mir::Type& value_ty = unit_lowerer.Unit().types.Get(mir_value_type);
    // Owned children and cross-instance reference slots (borrowed pointers
    // filled in the resolve phase) have no "value assignment" -- their
    // declaration shape itself fixes the field at construction. A net takes
    // none either: its value is produced by its drivers, seeded when each
    // driver first evaluates, in its turn at activation. Variables receive an
    // LRM 10.5 initialization statement, run in the initialize phase after the
    // tree's references resolve, not in the constructor.
    const bool is_assignable_value =
        var != nullptr && !IsOwnedChildOrReferenceSlot(value_ty);
    if (is_assignable_value) {
      // A variable's cell takes its declared representation and its type's
      // value with the object (LRM Table 6-7), so a reference bound to it while
      // the design is resolved names storage that exists, and a store from any
      // initializer of the design -- this one, or another instance's that
      // reaches it first (LRM 10.5) -- is held to that representation. The
      // initializer is then stored, and may read the variable it initializes.
      InstallDataObject(frames.ctor, hir_id);
      if (var->initializer.has_value()) {
        auto value_or = Expressions().LowerExpr(
            hir_scope.code.exprs.Get(*var->initializer),
            LexicalScopeFrame(frames.init, scopes_, d));
        if (!value_or) {
          Refuse(std::move(value_or.error()));
          continue;
        }
        StoreInto(frames.init, hir_id, *std::move(value_or));
      }
    }

    // A net cell fixes what its declaration gives it -- the declared type, and
    // what its net type states about how contributions resolve and what the net
    // shows where nothing drives them -- at construction (LRM 6.6.1, 6.7.1), in
    // the constructor rather than the initialize phase: a net is a readable,
    // well-typed observable before any driver attaches, and before a cross-unit
    // reader seeds from it during the parent-first initialize phase, so a read
    // that early sees what the net type contributes, never an uninitialized
    // cell. Drivers, attached at Resolve, update it from there.
    if (net != nullptr) {
      const mir::ExprId object = BuildObjectDeref(
          unit_lowerer.Unit(), ctor_block,
          ctor_block.Add(MakeSelfRefExpr(frames.ctor)));
      const mir::ExprId net_target = ctor_block.Add(
          mir::MakeFieldAccessExpr(object, cell, mir_field_type));
      // A net resolving positions is installed with what its net type states,
      // and one its one driver gives whole with the value it shows where
      // nothing drives it, its type's default (LRM 6.6.7).
      const NetData data = std::visit(
          Overloaded{
              [](const support::ResolvedNetDriving&) -> NetData {
                return ResolvedNetData{};
              },
              [&](const support::UnresolvedNetDriving&) -> NetData {
                return UnresolvedNetData{
                    .prototype = ctor_block.Add(BuildDefaultValueFromHir(
                        unit_lowerer, ctor_block, d.type))};
              }},
          unit_lowerer.Unit().types.Get(mir_field_type).Driving().value());
      ctor_block.AppendStmt(
          mir::Stmt{
              .data = mir::ExprStmt{
                  .expr = ctor_block.Add(BuildNetInstall(
                      unit_lowerer.Unit(), ctor_block, *net, net_target, data,
                      unit_lowerer.Unit().builtins.void_type))}});
    }
  }
}

// The design root brings up what every namespace unit owns (LRM 26.2 / 8.9 /
// 10.5). Such a unit owns no runtime tree node, so the root calls its
// receiver-less callables, in three passes design-wide. Its constructor
// installs every unit's cells (their declared type and default), as an
// instance's constructor installs its declared variables, which is also
// where a package or the compilation unit's scope hands the run what it
// states of itself -- so the run knows every timescale the design states
// before it fixes the global time precision (LRM 3.14.3). Its Initialize
// phase, which runs parent-first, before the top modules initialize, runs
// every unit's value initializers, so a value initializer that reads another
// unit's cell always reaches installed storage. Which order the initializers
// run in is not decided here: each entry claims its own bring-up and calls
// the namespaces it reads, so calling all of them in any order runs each once
// and runs a read namespace ahead of the one reading it. The run-time classes
// of the design are brought up in the same passes and claim their own in the
// same way.
void StructuralScopeLowerer::BringUpNamespaces(
    const ScopeBodyFrames& frames) const {
  if (!design_root_.has_value()) return;
  UnitLowerer& unit_lowerer = *owner_;
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const std::vector<std::string>& namespaces = design_root_->namespaces.units;
  for (const std::string& name : namespaces) {
    CallNamespaceUnit(
        unit, frames.ctor, name, mir::BringUpEntry::kInstallStorage);
  }
  mir::Builder construct = frames.ctor.Builder();
  // One made from a pattern is registered as the run loads it.
  for (const auto& [name, _] : design_root_->run_time_classes) {
    const auto* whole = std::get_if<hir::ProgramRunTimeClass>(&name);
    if (whole == nullptr) continue;
    AppendRuntimeEffectStmt(
        unit_lowerer, construct, support::BuiltinFn::kRegisterRunTimeClass,
        {BuildProgramRunTimeClassRead(unit, construct, *whole)});
  }
  for (const std::string& name : namespaces) {
    CallNamespaceUnit(
        unit, frames.init, name, mir::BringUpEntry::kInitializeStorage);
  }
  // The static properties of every run-time class, those the program states and
  // those each scope loaded as it resolved, are given their values before any
  // instance's initializer may read them. One a namespace's initializer uses
  // has its values already, since that initializer asked for it.
  AppendRuntimeEffectStmt(
      unit_lowerer, frames.init.Builder(),
      support::BuiltinFn::kInitializeRunTimeClasses, {});
  // Activation, which runs once every initializer of the design has, arms
  // what the code of each namespace and of each run-time class samples and
  // starts what keeps each history it reads (LRM 16.5.1, 16.9.3).
  for (const std::string& name : namespaces) {
    CallNamespaceUnit(
        unit, frames.activate, name, mir::BringUpEntry::kActivate);
  }
  AppendRuntimeEffectStmt(
      unit_lowerer, frames.activate.Builder(),
      support::BuiltinFn::kActivateRunTimeClasses, {});
}

void StructuralScopeLowerer::LowerSubroutines(
    const ScopeBodyFrames& frames, mir::Class& mir_class) {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  const SubroutineStatics kept_for_every_call(hir_scope);
  for (const hir::StructuralSubroutineId sub_id :
       hir_scope.structural_subroutines.Ids()) {
    const auto& src = hir_scope.structural_subroutines.Get(sub_id);
    const diag::FailureContext at(src.span);
    const DeclaredCallable& declared = declared_subroutines_.Get(sub_id);
    // A subroutine's body keeps the name the source declared it under, which is
    // what its symbol is spelled from; one the scope published overrides the
    // published class's method of that name.
    mir_class.named_callables.push_back(
        mir::NamedCallable{.name = src.name, .body = declared.callable});
    // A subroutine with no body is one the scope leaves to a connected module
    // (LRM 25.7). A function is only the call of what was bound to it; a task
    // is a body of its own, which a `disable` of it ends.
    ProcessLowerer::BodyWriter write_body;
    if (!src.root_stmt.has_value()) {
      const hir::PublishedExternId of =
          ExternOf(hir_scope.Publication(), sub_id);
      const ExternBinding& binding =
          unit_lowerer.ExternBindingsOf(published_class_id_)[of.value];
      const mir::FieldId field = extern_realizations_[of.value].field;
      if (!unit_lowerer.Unit()
               .types.Get(binding.invoke.result_type)
               .Is<mir::CoroutineType>()) {
        StateExternFunction(
            unit_lowerer, declared.callable, class_id_, field, binding,
            src.span);
        continue;
      }
      write_body = [&, field, binding = &binding](
                       ProcessLowerer& process, WalkFrame frame) {
        return WriteExternTaskBody(
            process, frame, src, class_id_, field, *binding);
      };
    }
    ProcessLowerer subroutine_lowerer(
        unit_lowerer, this, src.body, src.root_stmt, frames.ctor, scopes_,
        declared.statics, std::move(write_body));
    // A function a constant function call may call (LRM 13.4.3) has the form
    // such a call runs, on a variable of its own for each the subroutine keeps
    // for every call.
    const std::vector<SubroutineStatic> made_anew =
        kept_for_every_call.Of(src, [](hir::StructuralDataObjectId declaring) {
          return SubroutineStaticOrigin{.variable = declaring};
        });
    auto code_or = subroutine_lowerer.Run(
        src, declared.callable, CallableForm::kInstanceMember, std::nullopt,
        AdmitsConstantCall(src)
            ? std::optional<ConstantForm>{ConstantForm{
                  .made_anew = made_anew, .at = std::nullopt}}
            : std::nullopt);
    if (!code_or) {
      Refuse(std::move(code_or.error()));
      continue;
    }
    auto accesses_or = subroutine_lowerer.SubroutineAccessesOf(
        src, CallableForm::kInstanceMember);
    if (!accesses_or) {
      Refuse(std::move(accesses_or.error()));
      continue;
    }
    StateSubroutine(
        unit_lowerer.Unit(), declared.callable, *std::move(code_or),
        *std::move(accesses_or));
    for (const StaticCellBinding& binding : declared.statics) {
      BringUpStaticCell(
          subroutine_lowerer, src.body, frames.Storage(), binding);
    }
  }
}

void StructuralScopeLowerer::BringUpExterns(const WalkFrame& ctor_frame) const {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  const std::vector<ExternBinding>& extern_bindings =
      unit_lowerer.ExternBindingsOf(published_class_id_);
  for (std::size_t i = 0; i < extern_bindings.size(); ++i) {
    InitializeExternStorage(
        unit_lowerer.Unit(), ctor_frame, class_id_,
        extern_realizations_[i].field, extern_bindings[i]);
    unit_lowerer.Unit().StateCallable(
        extern_realizations_[i].bind,
        ExternBindCode(
            unit_lowerer, class_id_, extern_realizations_[i].field,
            extern_bindings[i],
            hir_scope.structural_subroutines
                .Get(PublishedSubroutineOf(
                    hir_scope.Publication(),
                    hir_scope.Publication()
                        .signature.externs
                        .Get(
                            hir::PublishedExternId{
                                .value = static_cast<std::uint32_t>(i)})
                        .callable))
                .span));
  }
}

void StructuralScopeLowerer::LowerProcesses(
    const ScopeBodyFrames& frames, ClockingEventProcesses& clocked) {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  // A concurrent assertion a procedure holds keeps its attempts on the scope,
  // as a declared one does; the statement only says where an attempt falls
  // due (LRM 16.14.6).
  for (const hir::ProcessId id : hir_scope.processes.Ids()) {
    const auto& p = hir_scope.processes.Get(id);
    const diag::FailureContext at_process(p.span);
    const StaticCellBindings& statics = process_static_bindings_.Get(id);
    // What the procedure's body is built of, beyond its statements, is lowered
    // from the procedure.
    ProcessLowerer process_lowerer(
        unit_lowerer, this, p.body, p.root_stmt, frames.ctor.WithSpan(p.span),
        scopes_, statics);
    for (const hir::StmtId stmt_id : p.body.stmts.Ids()) {
      const hir::Stmt& stmt = p.body.stmts.Get(stmt_id);
      const diag::FailureContext at(stmt.span);
      const std::optional<hir::ConcurrentAssertion> held =
          hir::ConcurrentAssertionOf(stmt.data);
      if (!held.has_value()) continue;
      auto checked = LowerProceduralConcurrentAssertion(
          *this, frames.ctor.WithSpan(stmt.span),
          frames.activate.WithSpan(stmt.span), clocked, scopes_, statics,
          p.body, *held, stmt.span);
      if (!checked) {
        Refuse(std::move(checked.error()));
        continue;
      }
      const hir::ControlledAssertionId control = hir::ControlOf(*held);
      if (checked->matures.has_value()) {
        process_lowerer.SetMatures(control, *checked->matures);
      }
      AppendWatcherRegistration(
          unit_lowerer, frames.activate, std::move(checked->watcher), stmt.span,
          DescriptionOf(p.body.controlled_assertions.Get(control)));
    }

    auto code_or = process_lowerer.Run(p);
    if (!code_or) {
      Refuse(std::move(code_or.error()));
      continue;
    }
    const ProcessCallables process = AddProcessCallables(
        unit_lowerer.Unit(), class_id_, *std::move(code_or));
    // A final procedure is called when the simulation ends, and every other
    // kind starts with the scope (LRM 9.2), registered as the kind it is. What
    // an `always_comb` is at time zero holds of an `always_latch` too (LRM
    // 9.2.2.3).
    using support::StartKind;
    const ProcedureDescription described = DescriptionOf(p);
    const auto starts_as = [&](StartKind kind) {
      AppendProcessRegistration(
          unit_lowerer, frames.activate, process, kind, p.span, described);
    };
    const auto starts_as_always = [&] {
      starts_as(
          OpensWaitingForAChange(p.body, p.root_stmt)
              ? StartKind::kAlwaysWaitingFirst
              : StartKind::kAlwaysExecutingFirst);
    };
    std::visit(
        Overloaded{
            [&](const hir::InitialProcess&) {
              starts_as(StartKind::kInitialProcedure);
            },
            [&](const hir::FinalProcess&) {
              AppendFinalRegistration(
                  unit_lowerer, frames.activate, process.body, p.span,
                  described);
            },
            [&](const hir::AlwaysProcess&) { starts_as_always(); },
            [&](const hir::AlwaysFfProcess&) { starts_as_always(); },
            [&](const hir::AlwaysCombProcess&) {
              starts_as(StartKind::kTriggeredProcedure);
            },
            [&](const hir::AlwaysLatchProcess&) {
              starts_as(StartKind::kTriggeredProcedure);
            }},
        p.kind);
    for (const StaticCellBinding& binding : statics) {
      BringUpStaticCell(process_lowerer, p.body, frames.Storage(), binding);
    }
  }
}

// Each class is loaded once the routes reach every instance it is applied to
// (LRM 6.22, 8.25); the run links it once the whole design has resolved.
void StructuralScopeLowerer::LoadRunTimeClasses(
    const WalkFrame& resolve_frame) const {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  for (const hir::RunTimeClassSlotId slot :
       hir_scope.routes.run_time_classes.Ids()) {
    const hir::ScopeRunTimeClassSlot& named =
        hir_scope.routes.run_time_classes.Get(slot);
    mir::Builder block = resolve_frame.Builder();
    std::vector<mir::ExprId> instances;
    instances.reserve(named.instances.size());
    for (const hir::InstanceReach& reach : named.instances) {
      instances.push_back(
          BuildImplicitInstanceArgument(Expressions(), resolve_frame, reach));
    }
    const mir::ExprId loaded = BuildLoadRunTimeClass(
        unit_lowerer.Unit(), block, unit_lowerer.ClassIdentity(named.cls),
        named.pattern, std::move(instances));
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeAssignExpr(
                    unit_lowerer.Unit().builtins,
                    block.Add(BuildStructuralFieldAccessExpr(
                        resolve_frame, unit_lowerer.Unit(),
                        mir::EnclosingHops{0}, run_time_classes_.Get(slot))),
                    loaded))});
  }
}

void StructuralScopeLowerer::LowerDrivers(const ScopeBodyFrames& frames) {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  for (const hir::ContinuousAssignId id : hir_scope.continuous_assigns.Ids()) {
    const hir::ContinuousAssign& assign = hir_scope.continuous_assigns.Get(id);
    const ScopeBodyFrames at = frames.WithSpan(assign.span);
    auto method_or = LowerContinuousAssign(
        *this, at.ctor, at.resolve, at.init, assign,
        hir::ExecutionOf(unit_lowerer.Hir().definition));
    if (!method_or) {
      Refuse(std::move(method_or.error()));
      continue;
    }
    AppendDriverRegistration(
        unit_lowerer, frames.activate, class_id_,
        CreatingInstance(unit_lowerer, frames.activate), *std::move(method_or),
        assign.span, Unnamed("continuous assignment"));
  }

  // A gate instance drives each of its outputs as a continuous assignment
  // drives its target (LRM 28.3).
  for (const hir::GateInstanceId id : hir_scope.gate_instances.Ids()) {
    const hir::GateInstance& gate = hir_scope.gate_instances.Get(id);
    auto drives = LowerGateInstance(
        *this, frames.ctor, frames.resolve, frames.init, gate);
    if (!drives) {
      Refuse(std::move(drives.error()));
      continue;
    }
    const ProcedureDescription described = DescriptionOf(gate);
    for (LoweredDrive& drive : *drives) {
      AppendDriverRegistration(
          unit_lowerer, frames.activate, class_id_,
          CreatingInstance(unit_lowerer, frames.activate), std::move(drive),
          gate.span, described);
    }
  }
}

void StructuralScopeLowerer::LowerConcurrentAssertions(
    const ScopeBodyFrames& frames, ClockingEventProcesses& clocked) {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  for (const hir::ConcurrentAssertionId id :
       hir_scope.concurrent_assertions.Ids()) {
    const hir::ConcurrentAssertionDecl& assertion =
        hir_scope.concurrent_assertions.Get(id);
    const ScopeBodyFrames at = frames.WithSpan(assertion.span);
    auto watcher = LowerConcurrentAssertion(
        *this, at.ctor, at.activate, clocked, at.Storage(), scopes_,
        assertion_static_bindings_.Get(id), assertion);
    if (!watcher) {
      Refuse(std::move(watcher.error()));
      continue;
    }
    AppendWatcherRegistration(
        unit_lowerer, frames.activate, *std::move(watcher), assertion.span,
        DescriptionOf(assertion.action.controlled_assertions.Get(
            hir::ControlOf(assertion.assertion))));
  }
}

// What every sampled value function keeps is kept from here (LRM 16.9.3).
// Filling a history reads sampled values at activation, so it runs after the
// arming; which places that arms is known only once every read of the scope's
// code is lowered, the histories' own included, so the fills are built apart
// and placed after it.
void StructuralScopeLowerer::KeepSampledValues(
    const ScopeBodyFrames& frames, ClockingEventProcesses& clocked,
    const SampledPlaces& sampled_places) {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  std::vector<mir::Stmt> fills;
  const auto take_fills = [&](std::vector<diag::Result<mir::Stmt>> kept) {
    for (diag::Result<mir::Stmt>& fill : kept) {
      if (!fill) {
        Refuse(std::move(fill.error()));
        continue;
      }
      fills.push_back(*std::move(fill));
    }
  };
  const auto keep_histories = [&](ExprLowerer& reader) {
    take_fills(KeepSampledHistories(reader, clocked, frames.activate));
  };
  ExprLowerer own_exprs = Expressions();
  keep_histories(own_exprs);
  for (const hir::ProcessId id : hir_scope.processes.Ids()) {
    const hir::Process& p = hir_scope.processes.Get(id);
    ProcessLowerer reader(
        unit_lowerer, this, p.body, p.root_stmt, frames.ctor.WithSpan(p.span),
        scopes_, process_static_bindings_.Get(id));
    keep_histories(reader);
  }
  for (const hir::StructuralSubroutineId id :
       hir_scope.structural_subroutines.Ids()) {
    const hir::SubroutineDecl& src = hir_scope.structural_subroutines.Get(id);
    ProcessLowerer reader(
        unit_lowerer, this, src.body, src.root_stmt, frames.ctor, scopes_,
        declared_subroutines_.Get(id).statics);
    keep_histories(reader);
  }
  for (const hir::ConcurrentAssertionId id :
       hir_scope.concurrent_assertions.Ids()) {
    const hir::ConcurrentAssertionDecl& assertion =
        hir_scope.concurrent_assertions.Get(id);
    ProcessLowerer reader(
        unit_lowerer, this, assertion.action, std::nullopt,
        frames.ctor.WithSpan(assertion.span), scopes_,
        assertion_static_bindings_.Get(id));
    keep_histories(reader);
  }
  for (const ClassDeclLowerer& class_lowerer : class_lowerers_) {
    take_fills(class_lowerer.KeepSampledHistories(
        frames.ctor, clocked, frames.activate));
  }
  for (const CovergroupLowerer& covergroup_lowerer : covergroup_lowerers_) {
    take_fills(covergroup_lowerer.KeepSampledHistories(
        frames.ctor, clocked, frames.activate));
  }
  for (ClockingEventProcess& process : clocked.Build()) {
    AppendProcessRegistration(
        unit_lowerer, frames.activate,
        unit_lowerer.Unit().AddClassCallable(
            class_id_, std::nullopt, std::move(process.code)),
        support::StartKind::kClockingEventEvaluator, process.written_at,
        DescriptionOfClockingEvent());
  }
  ArmSampledPlaces(own_exprs, frames.activate, sampled_places);
  for (mir::Stmt& fill : fills) {
    frames.activate.Builder().AppendStmt(std::move(fill));
  }
}

// An exported subroutine's C entry point calls that method on the receiver
// recovered from the current DPI scope (LRM 35.5.3) -- the instance the
// foreign call chain targets, which svSetScope may have redirected -- and the
// unit owns the C symbol, since a DPI-C name is program-global and never a
// class member (LRM 35.4, 35.7). The scope answers the name with that entry.
auto StructuralScopeLowerer::ExportSubroutines(
    const WalkFrame& ctor_frame) const -> std::vector<mir::NamedCallable> {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::StructuralScope& hir_scope = *hir_scope_;
  std::vector<mir::NamedCallable> exports;
  exports.reserve(hir_scope.foreign_exports.size());
  for (const hir::ForeignExportDecl& export_decl : hir_scope.foreign_exports) {
    const mir::CallableId method_id =
        declared_subroutines_.Get(export_decl.subroutine).callable;
    const mir::TypeId method_result_type =
        unit_lowerer.Unit().callables.Get(method_id).code.result_type;
    // The entry is the scope's own: it takes the scope as its first argument
    // and is reached only as a code address, while the symbol dispatching to it
    // stays the unit's.
    ForeignExportEntry entry = SynthesizeForeignExportEntry(
        unit_lowerer, ctor_frame, mir::CallableTarget{.callable = method_id},
        method_result_type, export_decl);
    // Two scopes of one unit may export one name (LRM 35.4), and what the unit
    // states of that name is the same either way, so it is stated once. Each
    // scope still publishes an entry of its own, because which subroutine the
    // symbol reaches is the scope's and only the name is the unit's.
    PublishForeignScopeName(unit_lowerer, entry);
    const mir::CallableId entry_id = unit_lowerer.Unit().AddClassCallable(
        class_id_, std::nullopt, std::move(entry.code));
    // A foreign caller hands the entry the scope every instance is.
    exports.push_back(
        mir::NamedCallable{
            .name = std::move(entry.linkage.foreign_name), .body = entry_id});
  }
  return exports;
}

void StructuralScopeLowerer::PopulateBodies() {
  UnitLowerer& unit_lowerer = *owner_;
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::StructuralScope& hir_scope = *hir_scope_;
  const diag::FailureContext at_scope(hir_scope.span);

  const ClassShape& shape = unit_lowerer.GetClassShape(class_id_);
  mir::Class mir_class = shape.OpenClass();
  const std::vector<ScopeChainNode> around =
      ScopesAround(unit_lowerer, published_around_);

  // Every body of the scope is the instance its outward references count from,
  // and states to it what it reads sampled values of.
  SampledPlaces sampled_places;
  const WalkFrame scope_frame =
      WalkFrame{}
          .WithinScopes(
              {.cls = &mir_class,
               .id = class_id_,
               .enclosing = enclosing_,
               .published = BorrowedPointerTo(unit, published_class_id_)},
              around.empty() ? nullptr : &around.back())
          .WithStructuralBase(ScopeIsSelf{})
          .WithScopeName(unit_lowerer.Hir().fixed_name)
          .WithSampledPlaces(sampled_places);
  const mir::TypeId self_type = mir_class.self_pointer_type;
  ScopeBody ctor(unit, scope_frame, self_type, hir_scope.span);
  ScopeBody bind_child_ports(unit, scope_frame, self_type, hir_scope.span);
  ScopeBody resolve(unit, scope_frame, self_type, hir_scope.span);
  // Initialize runs what the source assigned and nothing else (LRM 10.5). An
  // initializer may reach a cell of any instance, so what else a cell needs is
  // the constructor's and Resolve's, which run for the whole tree first.
  ScopeBody initialize(unit, scope_frame, self_type, hir_scope.span);
  ScopeBody activate(unit, scope_frame, self_type, hir_scope.span);
  const ScopeBodyFrames frames{
      .ctor = ctor.frame,
      .resolve = resolve.frame,
      .init = initialize.frame.WithMayRunBeforeActivation(true),
      .activate = activate.frame};

  // Each prefix param the base contract demands lands as an ordinary local
  // after `self`, so a base call reads it as a plain LocalRef and the ctor
  // signature exposes it as a regular parameter.
  std::vector<mir::LocalId> prefix;
  prefix.reserve(shape.ctor_prefix_params.size());
  for (const mir::ParamId param : shape.ctor_prefix_params.Ids()) {
    prefix.push_back(ctor.bindings.DeclareAnonymous(
        shape.ctor_prefix_params.Get(param).type));
  }
  ConstructBaseFirst(
      unit_lowerer, mir_class.base.value(), ctor.code, ctor.self, prefix);
  // The construction table follows the prefix, and what construction supplies
  // follows that. Both stay out of the base call: the base contract demands
  // the prefix and nothing this scope alone is handed. The table is what the
  // constructor reads how each of its instantiations is made from.
  const mir::LocalId construction_table = ctor.bindings.Declare(
      ConstructionTableOrigin{}, mir::ConstructionTablePointer(unit.types));
  std::vector<SuppliedLocal> supplied;
  supplied.reserve(construction_values_.size());
  for (const ConstructionValue& value : construction_values_) {
    supplied.push_back(
        SuppliedLocal{
            .value = value,
            .local = ctor.bindings.DeclareAnonymous(value.type)});
  }

  // What elaboration settled for this object is in its members before anything
  // the construction does can read it, where its supplied text lies included.
  FillElaboratedSlots(frames.ctor);
  InstallOwnValues(frames.ctor);
  SettleConstants(frames.ctor, supplied);
  DerivePositions(frames.ctor);
  BringUpDataObjects(frames);
  BringUpNamespaces(frames);

  LowerSubroutines(frames, mir_class);
  BringUpExterns(frames.ctor);
  // What each clocking event of the scope and of its bodies has evaluated at a
  // tick, written into the event's one process by each construct below that
  // has something evaluated there.
  ClockingEventProcesses clocked(unit_lowerer, frames.ctor);
  LowerProcesses(frames, clocked);

  // Fill every slot first in the resolve phase, so a later resolve-phase
  // consumer that reaches a target through one -- a continuous-assign driver
  // attached to a cross-unit net, a port-cell connection -- dereferences a slot
  // that is already bound.
  InstallScopeRoutes(*this, frames.resolve);
  LoadRunTimeClasses(frames.resolve);
  // What this scope defines for an interface it reaches is handed to that
  // interface's object once the routes are bound (LRM 25.7).
  for (const hir::ExternDefinition& defined : hir_scope.extern_definitions) {
    InstallExternDefinition(
        *this, frames.resolve, defined,
        declared_subroutines_.Get(defined.definition).callable,
        hir_scope.structural_subroutines.Get(defined.definition).span);
  }
  LowerDrivers(frames);
  InstallClockingBlocks(*this, frames);

  // The classes this scope replicates, lowered against it: their bodies reach
  // this scope's declarations the way a process of it does, and the frame they
  // stand on is this scope's own.
  for (ClassDeclLowerer& class_lowerer : class_lowerers_) {
    class_lowerer.PopulateBodies(frames.ctor, frames.Storage());
  }
  for (CovergroupLowerer& covergroup_lowerer : covergroup_lowerers_) {
    covergroup_lowerer.PopulateBodies(
        frames.ctor, frames.Storage(),
        CodeHolder{.body = ClassId(), .introducer = PublishedClassId()});
  }
  LowerConcurrentAssertions(frames, clocked);

  for (const hir::GenerateId gen : hir_scope.generates.Ids()) {
    auto stmt = LowerGenerateAsStmt(*this, frames.ctor, gen);
    if (!stmt) {
      Refuse(std::move(stmt.error()));
      continue;
    }
    frames.ctor.Builder().AppendStmt(*std::move(stmt));
  }
  EmitInstanceMemberConstruction(*this, frames.ctor);
  InstallInterfacePortConnections(*this, bind_child_ports.frame);
  InstallDataPortConnections(
      *this, frames.ctor, frames.resolve, frames.init, frames.activate);
  InstallNetJoins(*this, frames.resolve);
  KeepSampledValues(frames, clocked, sampled_places);
  // What follows makes up the class from every body above, which one refused
  // leaves short.
  if (refused_) return;

  std::vector<mir::NamedCallable> exports = ExportSubroutines(frames.ctor);

  ctor.code.params = {ctor.self};
  ctor.code.params.insert(ctor.code.params.end(), prefix.begin(), prefix.end());
  ctor.code.params.push_back(construction_table);
  for (const SuppliedLocal& handed : supplied) {
    ctor.code.params.push_back(handed.local);
  }
  ctor.code.result_type = unit.builtins.void_type;

  // The three bodies the runtime drives this scope through after construction
  // (LRM 23.3.3.2 / 6.8 / 9.2), each answering the library's callback for its
  // phase. `self` is the body's own receiver, typed as this class. None of
  // them answers to a name of the source, because such a name would sit in
  // the same name space as the scope's own subroutines and a method spelled
  // the same way would then share it. A phase with no work is a body with no
  // statements, not an absent body: whether emitting one is worth avoiding is
  // a question for the layer that removes dead work, and answering it here
  // would cost every consumer a case.
  const auto add_body = [&](ScopeBody& body, support::LibraryCallback phase) {
    body.code.params = {body.self};
    body.code.result_type = unit.builtins.void_type;
    mir_class.library_callbacks.emplace(
        phase,
        unit.AddClassCallable(class_id_, std::nullopt, std::move(body.code)));
  };
  // Connecting interface ports is no phase: only a scope connecting one
  // answers for it, since most scopes of a design connect none and an answer
  // is two functions more in each.
  if (!bind_child_ports.code.Body().root_stmts.empty()) {
    add_body(bind_child_ports, support::LibraryCallback::kScopeBindChildPorts);
  }
  add_body(resolve, support::LibraryCallback::kScopeResolve);
  WrapInScopeStaticInitExtent(
      unit_lowerer, frames.init, initialize.code.Body());
  add_body(initialize, support::LibraryCallback::kScopeInitialize);
  add_body(activate, support::LibraryCallback::kScopeCreateProcesses);
  DescribeScope(*this, DeclaredScopeRecords(), *mir_class.scope_declarations);
  LocateDisableTargets(
      DeclaredScopeRecords(), *mir_class.scope_declarations, scopes_);
  mir_class.scope_declarations->exports = std::move(exports);

  unit.AddClassConstructor(class_id_, std::move(ctor.code));

  // The design root states every specialization's construction table, its
  // own among them, since nothing hands it one.
  if (design_root_.has_value()) {
    construction_table_ = mir::ConstantRef{
        .constant = StateConstructionTables(
            unit, design_root_->root, design_root_->instantiations,
            design_root_->supplied,
            ObjectEntryTypes(unit_lowerer, design_root_->object_entries))};
    DefineRunTimeClasses(
        unit, design_root_->run_time_classes, design_root_->instantiations,
        [&](const hir::ClassKey& cls) {
          const std::optional<hir::ClassId> declared =
              unit_lowerer.Hir().classes.Find(cls);
          if (!declared.has_value()) {
            throw InternalError(
                "hir_to_mir: the design root states a run-time class of a "
                "class it does not declare -- please report this as a bug");
          }
          return unit_lowerer.ClassIdentity(*declared);
        });
  }
  unit.DefineClass(class_id_, std::move(mir_class));
}

auto StructuralScopeLowerer::PublishBlockEntry() const -> mir::CallableId {
  mir::CompilationUnit& unit = owner_->Unit();
  mir::CallableCode code = mir::CallableCode::Defined(hir_scope_->span);
  const mir::TypeId table_type = mir::ConstructionTablePointer(unit.types);
  const mir::LocalId parent = code.AddLocal(unit.builtins.scope_ptr);
  const mir::LocalId segment = code.AddLocal(unit.builtins.hierarchy_segment);
  const mir::LocalId table = code.AddLocal(table_type);
  code.params = {parent, segment, table};
  // After where it hangs, what it adds to a name and its table, a block is
  // handed nothing but the index its loop stands at, if it is a loop's, which
  // is its one construction value.
  const mir::MachineFunctionType entry_type =
      unit.types.Get(BlockEntryType(unit, !construction_values_.empty()))
          .Get<mir::MachineFunctionType>();
  const std::size_t first_value = code.params.size();
  for (std::size_t i = first_value; i < entry_type.params.size(); ++i) {
    code.params.push_back(code.AddLocal(entry_type.params[i]));
  }
  code.result_type = entry_type.result;

  mir::Builder body(code.Body(), source::SpanId{});
  std::vector<mir::ExprId> arguments{
      body.ReadLocal(parent, unit.builtins.scope_ptr),
      body.ReadLocal(segment, unit.builtins.hierarchy_segment),
      body.ReadLocal(table, table_type)};
  for (std::size_t i = first_value; i < code.params.size(); ++i) {
    arguments.push_back(body.ReadLocal(code.params[i], entry_type.params[i]));
  }
  const mir::TypeId object =
      unit.types.Intern(mir::Type{mir::ObjectType{.of = class_id_}});
  const mir::ExprId built = body.Add(
      mir::MakeNewExpr(
          body.Add(
              mir::MakeObjectConstructionExpr(object, std::move(arguments))),
          mir::BoxOf(unit.types, object)));
  body.AppendStmt(
      mir::ReturnStmt{.value = ObjectAs(body, built, code.result_type)});
  return unit.AddNamespaceCallable(std::move(code));
}

// What the unit published of its object, the class every referrer names it
// by through the unit's signature. No instance is built of it alone, so it
// gives no body to any phase.
void StructuralScopeLowerer::DefinePublishedClasses(UnitLowerer& unit_lowerer) {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  for (const auto& [id, scope] : unit_lowerer.PublishedScopes()) {
    BuiltPublishedClass published = BuildPublishedClass(
        unit_lowerer, id, unit_lowerer.GetClassShape(id), scope,
        unit_lowerer.ExternBindingsOf(id));
    ConstructBaseFirst(
        unit_lowerer, published.cls.base.value(), published.ctor,
        published.ctor.params.front(), published.ctor_prefix);
    // A block keeps the scope that built it, which the class it published
    // holds, so whichever body the block is, a walk climbing out of it reads
    // the link where every body has it.
    if (const std::optional<mir::FieldId> enclosing =
            scope.layout.published.enclosing) {
      mir::Builder body(published.ctor.Body(), source::SpanId{});
      const mir::LocalId self = published.ctor.params.front();
      const mir::ExprId target = body.Add(
          mir::MakeFieldAccessExpr(
              BuildObjectDeref(
                  unit, body,
                  body.ReadLocal(self, published.ctor.locals.Get(self).type)),
              mir::ClassFieldTarget{.owner = id, .slot = *enclosing},
              unit.builtins.scope_ptr));
      const mir::ExprId parent = body.ReadLocal(
          published.ctor_prefix.front(), unit.builtins.scope_ptr);
      body.AppendStmt(
          mir::ExprStmt{
              .expr = body.Add(
                  mir::MakeAssignExpr(unit.builtins, target, parent))});
    }
    unit.StateCallable(
        unit_lowerer.ClassConstructor(id), std::move(published.ctor));
    unit.DefineClass(id, std::move(published.cls));
  }
}

auto BuildClassPropertyAccess(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ExprId receiver,
    const hir::ClassPropertyTarget& target, mir::TypeId reached) -> mir::Expr {
  if (!frame.prior_ticks.empty()) {
    throw InternalError(
        "BuildClassPropertyAccess: a property of an object is read at an "
        "earlier tick, which the front end refuses -- please report this as a "
        "bug");
  }
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId object = ReportedObject(unit, frame, receiver);
  const mir::ClassFieldTarget property =
      unit_lowerer.TranslateClassPropertyTarget(target);
  if (frame.reads_as_of == ReadsAsOf::kPreponed) {
    frame.SampledPropertiesOfClass().Require(target);
    return block.SampledWrapperContents(
        unit.types, PropertyReference(unit, block, object, property, reached),
        reached);
  }
  return PropertyStorage(unit, block, object, property, reached);
}

auto TimeScopeOf(
    const UnitLowerer& unit_lowerer, const StructuralScopeLowerer* declaring)
    -> TimeResolution {
  return declaring != nullptr ? declaring->Resolution()
                              : unit_lowerer.Hir().root_scope.time_resolution;
}

}  // namespace lyra::lowering::hir_to_mir
