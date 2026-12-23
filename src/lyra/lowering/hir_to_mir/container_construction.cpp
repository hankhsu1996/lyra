#include "lyra/lowering/hir_to_mir/container_construction.hpp"

#include <cstdint>
#include <format>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The elements a construction is handed, as one value: the array of the
// container's element type holding them in order. The container is what the
// construction makes of the list, never what the list itself is.
auto BuildElementList(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::TypeId array_type, std::vector<mir::ExprId> elements) -> mir::ExprId {
  const mir::TypeId list_type = mir::MachineArrayOf(
      unit.types, RequiredContainerElementType(unit, array_type),
      elements.size());
  return block.Add(
      mir::Expr{
          .data =
              mir::CompositeExpr{
                  .parts =
                      ItemsAt(unit, block, std::move(elements), array_type)},
          .type = list_type});
}

}  // namespace

auto RequiredContainerElementType(
    const mir::CompilationUnit& unit, mir::TypeId container) -> mir::TypeId {
  const std::optional<mir::TypeId> element =
      unit.types.Get(container).ContainerElementType();
  if (!element.has_value()) {
    throw InternalError(
        "RequiredContainerElementType: the type holds no elements, and the "
        "caller reached it only because its own construction said it would -- "
        "please report this as a bug");
  }
  return *element;
}

auto ItemsAt(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::vector<mir::ExprId> items, mir::TypeId type)
    -> std::vector<mir::ExprId> {
  const mir::TypeId element = RequiredContainerElementType(unit, type);
  for (mir::ExprId& item : items) {
    item = AtType(unit, block, item, element);
  }
  return items;
}

auto BuildFixedArrayConstructionCall(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::TypeId array_type, std::vector<mir::ExprId> repeat_unit) -> mir::Expr {
  const std::uint64_t element_count =
      unit.types.Get(array_type).Get<mir::UnpackedArrayType>().Size();
  if (repeat_unit.empty() || element_count % repeat_unit.size() != 0) {
    throw InternalError(
        std::format(
            "BuildFixedArrayConstructionCall: {} elements laid down again and "
            "again do not fill an array of {} -- please report this as a bug",
            repeat_unit.size(), element_count));
  }
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee = mir::Construct{},
              .arguments = {BuildElementList(
                  unit, block, array_type, std::move(repeat_unit))}},
      .type = array_type};
}

auto BuildSequenceConstructionCall(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::TypeId sequence_type, std::vector<mir::ExprId> elements) -> mir::Expr {
  const mir::TypePool& types = unit.types;
  const mir::TypeId list_type = mir::MachineArrayOf(
      types, mir::SequenceElementType(types, sequence_type), elements.size());
  const mir::ExprId list_id = block.Add(
      mir::Expr{
          .data = mir::CompositeExpr{.parts = std::move(elements)},
          .type = list_type});
  return mir::Expr{
      .data = mir::CallExpr{.callee = mir::Construct{}, .arguments = {list_id}},
      .type = sequence_type};
}

auto BuildArrayFromArray(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::TypeId destination, mir::ExprId source) -> mir::Expr {
  const support::BuiltinFn from_array = [&] {
    const mir::Type& made = unit.types.Get(destination);
    if (made.Is<mir::UnpackedArrayType>()) {
      return support::BuiltinFn::kUnpackedArrayFromArray;
    }
    if (made.IsDeclaredBy(support::LibraryDecl::kDynamicArray)) {
      return support::BuiltinFn::kDynamicArrayFromArray;
    }
    if (made.IsDeclaredBy(support::LibraryDecl::kQueue)) {
      return support::BuiltinFn::kQueueFromArray;
    }
    throw InternalError(
        "BuildArrayFromArray: what is made from an array's elements is no "
        "array whose elements a position names -- please report this as a bug");
  }();
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{
                      .target =
                          mir::TypeOperationTarget{
                              .type = destination,
                              .answers = from_array,
                              .arguments = {block.Get(source).type}}},
              .arguments = {mir::Borrow(unit, block, source)}},
      .type = destination};
}

auto BuildCopyWithBounds(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId source,
    mir::ExprId bounds) -> mir::Expr {
  const mir::TypeId type = block.Get(source).type;
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{
                      .target =
                          mir::TypeOperationTarget{
                              .type = type,
                              .answers = support::BuiltinFn::kCopyWithBounds}},
              .arguments = {mir::Borrow(unit, block, source), bounds}},
      .type = type};
}

auto BuildAssociativeConstruction(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::TypeId assoc_type,
    std::vector<std::pair<mir::ExprId, mir::ExprId>> entries,
    std::optional<mir::ExprId> stated_default) -> mir::ExprId {
  const mir::Type& assoc = unit.types.Get(assoc_type);
  const std::optional<mir::TypeId> index = assoc.IndexType();
  if (!index.has_value()) {
    throw InternalError(
        "BuildAssociativeConstruction: what is built is no associative "
        "array -- please report this as a bug");
  }
  const mir::TypeId key_type = *index;
  const mir::TypeId element_type =
      RequiredContainerElementType(unit, assoc_type);
  mir::Builder block = frame.Builder();
  const mir::LocalId made = DeclareLocal(
      frame, block.Add(BuildDefaultValueExpr(unit, block, assoc_type)));
  // Each index and each value is assigned to where it lands (LRM 7.9.11,
  // 10.8), and so is a `default:`, which the front end leaves unconverted
  // since LRM 10.8 leaves a default correspondence out. A later entry of an
  // equal index writes over an earlier one, as writing the array would. A write
  // evaluates its value before its target, so the index is held ahead of it.
  const mir::TypeId element_pointer = mir::BorrowedPointerTo(
      unit.types, element_type, support::Mutability::kMutable);
  for (const auto& [key_id, value_id] : entries) {
    const mir::ExprId index_at =
        EvaluatedOnce(frame, AtType(unit, block, key_id, key_type));
    const mir::ExprId element = block.Add(
        ContainerOperationCall(
            unit, block, support::BuiltinFn::kAssocElementMut,
            block.LocalPlace(made, assoc_type), {index_at}, element_pointer)
            .value());
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeAssignExpr(
                    unit.builtins,
                    block.Deref(unit.types, element, element_type),
                    AtType(unit, block, value_id, element_type)))});
  }
  if (stated_default.has_value()) {
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                ContainerOperationCall(
                    unit, block, support::BuiltinFn::kAssocSetStatedDefault,
                    block.LocalPlace(made, assoc_type),
                    {ConvertToType(unit, block, *stated_default, element_type)},
                    unit.builtins.void_type)
                    .value())});
  }
  return block.Add(
      mir::Expr{
          .data = mir::MoveExpr{.operand = block.LocalPlace(made, assoc_type)},
          .type = assoc_type});
}

}  // namespace lyra::lowering::hir_to_mir
