#include "lyra/lowering/hir_to_mir/entry_walk.hpp"

#include <cstdint>
#include <expected>
#include <optional>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/loop_preheader.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/loops.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/range_direction.hpp"

namespace lyra::lowering::hir_to_mir {

auto RenumbersPositions(const std::optional<hir::UnpackedRange>& declared)
    -> bool {
  return declared.has_value() && (declared->left != 0 || declared->right < 0);
}

auto IndexAtPosition(
    const mir::CompilationUnit& unit, mir::Builder block,
    const std::optional<hir::UnpackedRange>& declared, mir::ExprId position)
    -> mir::ExprId {
  if (!RenumbersPositions(declared)) {
    return position;
  }
  return block.Add(
      mir::MakeBinary(
          unit, block.Body(),
          support::IsDescending(declared->Direction()) ? mir::BinaryOp::kSub
                                                       : mir::BinaryOp::kAdd,
          mir::BuildIntLiteral(unit, block, declared->left), position,
          unit.builtins.int_type));
}

namespace {

// The local holding the index of the entry being visited: one the visit reads
// by `origin` where it is given, and one only the loop reads otherwise.
auto IndexLocal(
    const WalkFrame& frame, std::optional<BindingOriginId> origin,
    mir::TypeId type) -> mir::LocalId {
  return origin.has_value() ? frame.bindings->Declare(*origin, type)
                            : frame.bindings->DeclareAnonymous(type);
}

// The loop over an array that numbers its elements: a count of positions.
auto BuildPositionLoopStmt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const WalkedArray& array, mir::TypeId element_type,
    std::optional<BindingOriginId> index_origin, const EntryVisit& visit)
    -> diag::Result<mir::Stmt> {
  mir::Builder block = frame.Builder();
  const mir::TypeId int_type = unit.builtins.int_type;
  const mir::ExprId count = EntryCount(unit, block, array);
  const mir::LocalId position = frame.bindings->DeclareAnonymous(int_type);

  mir::Block body;
  mir::Builder body_builder = block.Into(body);
  BreakTarget walk(*frame.bindings);
  LoopPreheader preheader(block.Body());
  const WalkFrame at = frame.WithLoop(walk, preheader).WithBlock(&body);
  const mir::LocalId index = IndexLocal(at, index_origin, int_type);
  body_builder.AppendStmt(
      mir::LocalDeclStmt{
          .target = index,
          .init = IndexAtPosition(
              unit, body_builder, array.declared,
              body_builder.ReadLocal(position, int_type))});
  const EntryPlace place{
      .index = index, .index_type = int_type, .position = position};
  AccessPath named = NamedIn(unit, array.path, body_builder);
  DescentStep visited = StepToVisited(unit, body_builder, place, element_type);
  auto ran = visit(
      at, VisitedEntry{
              .element = PathValue(
                  unit, body_builder,
                  DescendInto(std::move(named), std::move(visited))),
              .place = place});
  if (!ran) return std::unexpected(std::move(ran.error()));

  const mir::BlockId body_scope = block.AddScope(std::move(body));
  return BuildCountingLoopStmt(
      unit, frame, block, count, position, body_scope, walk.Label());
}

// The loop over an associative array of `element` indexed by `key_type`, by
// its keys, which the index variable holds in turn.
auto BuildKeyedLoopStmt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const WalkedArray& array, mir::TypeId key_type, mir::TypeId element,
    std::optional<BindingOriginId> index_origin, const EntryVisit& visit)
    -> diag::Result<mir::Stmt> {
  mir::Builder block = frame.Builder();

  const mir::LocalId key = IndexLocal(frame, index_origin, key_type);
  block.AppendStmt(
      mir::LocalDeclStmt{
          .target = key,
          .init = block.Add(BuildDefaultValueExpr(unit, block, key_type))});

  mir::Block body;
  BreakTarget walk(*frame.bindings);
  LoopPreheader preheader(block.Body());
  const WalkFrame at = frame.WithLoop(walk, preheader).WithBlock(&body);
  mir::Builder body_builder = at.Builder();
  const EntryPlace place{
      .index = key, .index_type = key_type, .position = std::nullopt};
  AccessPath named = NamedIn(unit, array.path, body_builder);
  DescentStep visited = StepToVisited(unit, body_builder, place, element);
  auto ran = visit(
      at, VisitedEntry{
              .element = PathValue(
                  unit, body_builder,
                  DescendInto(std::move(named), std::move(visited))),
              .place = place});
  if (!ran) return std::unexpected(std::move(ran.error()));
  const mir::BlockId body_scope = block.AddScope(std::move(body));

  const auto array_value = [&](const WalkFrame& in) {
    mir::Builder steps = in.Builder();
    return PathValue(unit, steps, NamedIn(unit, array.path, steps));
  };
  const auto key_place = [&](const WalkFrame& in) {
    return AccessPath{
        .owner = in.Builder().LocalPlace(key, key_type), .descent = {}};
  };
  return BuildKeyLoopStmt(
      unit, frame, array_value, key_place, key_type, body_scope, walk.Label());
}

}  // namespace

auto StepToVisited(
    const mir::CompilationUnit& unit, mir::Builder block,
    const EntryPlace& place, mir::TypeId part_type) -> DescentStep {
  if (place.position.has_value()) {
    return DescentStep{
        .to =
            StepToElement{
                .position = BuildOrdinalPosition(
                    unit, block,
                    block.ReadLocal(*place.position, unit.builtins.int_type))},
        .part_type = part_type};
  }
  return DescentStep{
      .to =
          StepToAssocElement{
              .key = AsIndexExpression(
                  unit, block, block.ReadLocal(place.index, place.index_type),
                  place.index_type)},
      .part_type = part_type};
}

auto DeclaredRangeOf(const UnitLowerer& unit_lowerer, hir::TypeId type)
    -> std::optional<hir::UnpackedRange> {
  const auto* fixed =
      unit_lowerer.Hir().types.Get(type).As<hir::UnpackedArrayType>();
  if (fixed == nullptr) {
    return std::nullopt;
  }
  return fixed->dim;
}

auto WalkedArrayAt(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath path,
    std::optional<hir::UnpackedRange> declared) -> WalkedArray {
  const mir::TypeId type = PathValueType(unit, frame.Builder().Body(), path);
  return WalkedArray{
      .path = SettledForRead(unit, frame, std::move(path)),
      .type = type,
      .declared = declared};
}

auto WalkedArrayOf(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::ExprId object, std::optional<hir::UnpackedRange> declared)
    -> WalkedArray {
  const mir::ExprId owner = mir::IsPlace(frame.Builder().Get(object).data)
                                ? object
                                : MaterializedTemporary(frame, object);
  return WalkedArrayAt(
      unit, frame, AccessPath{.owner = owner, .descent = {}}, declared);
}

auto EntryCount(
    const mir::CompilationUnit& unit, mir::Builder block,
    const WalkedArray& array) -> mir::ExprId {
  const auto* fixed = unit.types.Get(array.type).As<mir::UnpackedArrayType>();
  if (fixed != nullptr) {
    const auto size = static_cast<std::int64_t>(fixed->Size());
    return mir::BuildIntLiteral(unit, block, size);
  }
  return block.Add(BuildBuiltinMethodCall(
      unit, block, support::BuiltinFn::kSize,
      PathAsPlace(unit, block, NamedIn(unit, array.path, block)), {},
      unit.builtins.int_type));
}

auto BuildEntryLoopStmt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const WalkedArray& array, std::optional<BindingOriginId> index_origin,
    const EntryVisit& visit) -> diag::Result<mir::Stmt> {
  const mir::Type& type = unit.types.Get(array.type);
  const std::optional<mir::TypeId> element = type.ContainerElementType();
  if (!element.has_value()) {
    throw InternalError(
        "BuildEntryLoopStmt: the array whose entries are visited is no "
        "unpacked array");
  }
  if (const std::optional<mir::TypeId> key_type = type.IndexType()) {
    return BuildKeyedLoopStmt(
        unit, frame, array, *key_type, *element, index_origin, visit);
  }
  return BuildPositionLoopStmt(
      unit, frame, array, *element, index_origin, visit);
}

}  // namespace lyra::lowering::hir_to_mir
