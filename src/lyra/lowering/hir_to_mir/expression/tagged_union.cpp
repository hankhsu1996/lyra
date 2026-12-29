#include "lyra/lowering/hir_to_mir/expression/tagged_union.hpp"

#include <cstdint>
#include <expected>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/packed_layout.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/concatenation.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// LRM 7.3.2 fixes a packed tagged union's layout: the tag at the most
// significant bits, the member's own bits at the least significant ones, and
// whatever lies between them undefined. Building the value is therefore the
// concatenation of those three regions, each carrying what it holds -- the
// undefined region carries the union's own default, which is what "undefined"
// resolves to for a value of this state domain. A region of zero width
// contributes nothing: a member as wide as the union leaves no undefined
// region, a `void` member contributes no bits of its own, and a union declaring
// a single member needs no tag to tell its members apart.
template <ExprLowerer Lowerer>
auto BuildPackedTaggedValue(
    Lowerer& lowerer, WalkFrame frame, const hir::PackedLayout& layout,
    const hir::TaggedUnionExpr& t, std::optional<mir::ExprId> payload,
    mir::TypeId result_type) -> mir::Expr {
  auto& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto member_width = layout.members[t.member_index.value].bit_width;
  const auto gap_width = layout.bit_width - layout.tag_bits - member_width;

  // Every region is carried in the union's own state domain, so the regions
  // compose into exactly the union's vector and only its signedness is left to
  // reconcile.
  const mir::IntegralStateKind state_kind =
      unit.types.Get(result_type).Integral().state_kind;
  std::vector<mir::ExprId> regions;
  if (layout.tag_bits > 0) {
    const mir::ExprId named = mir::BuildIntLiteral(
        unit, block, static_cast<std::int64_t>(t.member_index.value));
    regions.push_back(ConvertToType(
        unit, block, named,
        mir::PackedVectorOf(unit.types, layout.tag_bits, state_kind)));
  }
  if (gap_width > 0) {
    regions.push_back(block.Add(BuildDefaultValueExpr(
        unit, block, mir::PackedVectorOf(unit.types, gap_width, state_kind))));
  }
  if (payload.has_value()) {
    regions.push_back(ConvertToType(
        unit, block, *payload,
        mir::PackedVectorOf(unit.types, member_width, state_kind)));
  }

  return BuildValueConversion(
      unit, block, BuildBitsJoin(unit, frame, regions), result_type);
}

}  // namespace

template <ExprLowerer Lowerer>
auto LowerHirTaggedUnionExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::TaggedUnionExpr& t,
    hir::TypeId union_type, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  mir::Builder block = frame.Builder();
  const hir::Type& hir_type = lowerer.Owner().Hir().types.Get(union_type);

  std::optional<mir::ExprId> payload;
  if (t.payload.has_value()) {
    auto payload_or =
        lowerer.LowerExpr(lowerer.HirExprs().Get(*t.payload), frame);
    if (!payload_or) return std::unexpected(std::move(payload_or.error()));
    payload = block.Add(*std::move(payload_or));
  }

  if (hir_type.Is<hir::PackedUnionType>()) {
    return BuildPackedTaggedValue(
        lowerer, frame, hir::PackedLayoutOf(lowerer.Owner().Hir(), hir_type), t,
        payload, result_type);
  }

  // LRM 11.9: `tagged Member` without an operand names a `void` member, whose
  // component type has one value. Supplying that value here is what lets the
  // MIR primitive carry a payload for every tag, so nothing downstream has to
  // answer for an absent one.
  if (!payload.has_value()) {
    const mir::TypeId component = mir::TaggedComponentType(
        lowerer.Owner().Unit(), result_type, t.member_index);
    payload = block.Add(
        BuildDefaultValueExpr(lowerer.Owner().Unit(), block, component));
  } else {
    // The payload is assigned to the member, which holds what the member's own
    // declaration admits (LRM 7.10.5, 11.9).
    payload = BuildDeclaredValue(
        lowerer.Owner(), block,
        MemberTypesOf(lowerer.Owner(), hir_type).at(t.member_index.value),
        *payload);
  }
  return mir::MakeTaggedUnionExpr(*payload, t.member_index, result_type);
}

template auto LowerHirTaggedUnionExpr(
    ProcessLowerer&, WalkFrame, const hir::TaggedUnionExpr&, hir::TypeId,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirTaggedUnionExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::TaggedUnionExpr&,
    hir::TypeId, mir::TypeId) -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
