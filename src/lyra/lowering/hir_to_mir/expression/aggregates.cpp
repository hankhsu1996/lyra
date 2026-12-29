#include "lyra/lowering/hir_to_mir/expression/aggregates.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/bitstream.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/concatenation.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/container_construction.hpp"
#include "lyra/lowering/hir_to_mir/declared_initial_value.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/entry_walk.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/queue_building.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// LRM 10.10: an unpacked concatenation part that contributes its elements in
// order rather than contributing itself as one element. The array being built
// is what settles it: a part of the element type is one element however
// array-shaped that type is, and any other container spreads. Where the
// element type is itself a container, both readings fit the part's own type
// and only the destination tells them apart.
auto ContributesItsElements(
    const mir::CompilationUnit& unit, mir::TypeId part, mir::TypeId element)
    -> bool {
  return part != element &&
         unit.types.Get(part).ContainerElementType().has_value();
}

// A container whose value is built from a positional list of its elements,
// which is every array-shaped one. An associative array holds elements of one
// type like the rest and is still not among them: LRM 7.9.11 builds it from
// key-value entries, so there is no list to lay down or to repeat.
//
// What an operand contributes and what a result can be assembled as are two
// questions whose answers coincide over these three kinds and whose LRM clauses
// are not the same, so neither one stands in for the other.
auto BuildsFromAnElementList(const mir::Type& ty) -> bool {
  return ty.ContainerElementType().has_value() && !ty.IndexType().has_value();
}

// An unpacked array concatenation (LRM 10.10) whose parts are not all single
// elements of a fixed-size array, as steps appending each part, left to right,
// to a queue the steps hold -- the part itself, or, where it is a container,
// every element it holds in order:
//
//   { q = {}; q.push_back(a); foreach (e in b) q.push_back(e); ...; q }
//
// The steps stand beside each other however many parts the source lists, and
// each element is appended once. The queue is the value itself where a queue is
// what is built, and an array of another kind takes what was appended as an
// assignment between array kinds does, once, which a fixed-size array refuses
// where the counts differ (LRM 7.6, 10.10). No declaration bounds the queue, so
// a bounded variable the value is assigned to is what holds it to a bound (LRM
// 7.10.5). The empty `{}` is the queue with nothing appended.
template <ExprLowerer Lowerer>
auto BuildUnpackedConcatSteps(
    Lowerer& lowerer, const WalkFrame& frame,
    std::span<const hir::ExprId> parts, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  UnitLowerer& owner = lowerer.Owner();
  mir::CompilationUnit& unit = owner.Unit();
  const mir::TypeId element_type =
      RequiredContainerElementType(unit, result_type);
  const mir::TypeId queue_type = mir::QueueOf(unit.types, element_type);
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const mir::LocalId appended = DeclareLocal(
      steps.Frame(), body.Add(BuildDefaultValueExpr(unit, body, queue_type)));
  for (const hir::ExprId id : parts) {
    auto value = LowerAndAddOperand(lowerer, steps.Frame(), id);
    if (!value) return std::unexpected(std::move(value.error()));
    if (!ContributesItsElements(unit, body.Get(*value).type, element_type)) {
      AppendPushBack(owner.Unit(), body, appended, queue_type, *value);
      continue;
    }
    const WalkedArray array = WalkedArrayOf(
        owner.Unit(), steps.Frame(), *value,
        DeclaredRangeOf(owner, lowerer.HirExprs().Get(id).type));
    auto walked = BuildEntryLoopStmt(
        owner.Unit(), steps.Frame(), array, std::nullopt,
        [&](const WalkFrame& at,
            const VisitedEntry& entry) -> diag::Result<void> {
          AppendPushBack(
              owner.Unit(), at.Builder(), appended, queue_type, entry.element);
          return {};
        });
    if (!walked) return std::unexpected(std::move(walked.error()));
    body.AppendStmt(*std::move(walked));
  }
  const mir::ExprId held = body.ReadLocal(appended, queue_type);
  if (queue_type == result_type) {
    return steps.Build(held);
  }
  return steps.Build(
      body.Add(BuildValueConversion(unit, body, held, result_type)));
}

}  // namespace

namespace {

// The operands `ids` evaluated in the order the source wrote them.
template <ValueLowerer Lowerer>
auto LowerOperands(
    Lowerer& lowerer, const WalkFrame& frame, std::span<const hir::ExprId> ids)
    -> diag::Result<std::vector<OperandOf<Lowerer>>> {
  std::vector<OperandOf<Lowerer>> operands;
  operands.reserve(ids.size());
  for (const hir::ExprId id : ids) {
    auto operand = LowerAndAddOperand(lowerer, frame, id);
    if (!operand) return std::unexpected(std::move(operand.error()));
    operands.push_back(*operand);
  }
  return operands;
}

// The packed `type` whose bits are those of `parts`, the first the most
// significant.
template <ValueLowerer Lowerer>
auto LowerJoinedBits(
    Lowerer& lowerer, const WalkFrame& frame,
    std::span<const hir::ExprId> parts, mir::TypeId type)
    -> diag::Result<ValueOf<Lowerer>> {
  auto lowered = LowerOperands(lowerer, frame, parts);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  const auto domain = lowerer.DomainAt(frame);
  auto joined = domain.JoinBits(*lowered);
  if (!joined) return std::unexpected(std::move(joined.error()));
  return domain.ValueConversion(*joined, type);
}

// The fixed-size array `type` of the elements `items`, in order.
auto BuildFixedArrayOf(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    std::vector<mir::ExprId> items) -> mir::Expr {
  return mir::Expr{
      .data =
          mir::CompositeExpr{
              .parts = ItemsAt(unit, block, std::move(items), type)},
      .type = type};
}

// The dynamic array or queue `type` holding `items` in order, as many times
// over as `count` says and once where the source wrote none. The list is a
// block of its own, in which its items are evaluated, so what they compute
// comes in the list's turn among the operands it stands beside.
template <ExprLowerer Lowerer>
auto LowerContainerFromList(
    Lowerer& lowerer, const WalkFrame& frame,
    std::span<const hir::ExprId> items, std::optional<hir::ExprId> count,
    mir::TypeId type) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  return lowerer.DomainAt(frame).Block(
      [&](const WalkFrame& at) -> diag::Result<mir::ExprId> {
        auto lowered = LowerOperands(lowerer, at, items);
        if (!lowered) return std::unexpected(std::move(lowered.error()));
        mir::Builder block = at.Builder();
        mir::ExprId times = mir::BuildMachineIntLiteral(unit, block, 1);
        if (count.has_value()) {
          auto written = LowerAndAddOperand(lowerer, at, *count);
          if (!written) return std::unexpected(std::move(written.error()));
          times = BuildToInt64Call(unit, block, *written);
        }
        return BuildContainerFromList(
            unit, at, type, ItemsAt(unit, block, *std::move(lowered), type),
            times);
      });
}

}  // namespace

template <ValueLowerer Lowerer>
auto LowerHirIntegralConcatExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ConcatExpr& c,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>> {
  return LowerJoinedBits(lowerer, frame, c.operands, result_type);
}

// What the operator joins -- bits, characters, elements -- differs by operand
// family, so which operation this is settles here, where the family is known,
// rather than at each consumer.
template <ExprLowerer Lowerer>
auto LowerHirConcatExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ConcatExpr& c,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const auto& result_ty = unit.types.Get(result_type);
  if (!result_ty.IsDeclaredBy(support::LibraryDecl::kString) &&
      !BuildsFromAnElementList(result_ty)) {
    return LowerHirIntegralConcatExpr(lowerer, frame, c, result_type);
  }
  // A queue or a dynamic array is grown from the parts, and so is a fixed-size
  // unpacked array where one part spreads, since that part's element count is
  // the run's. One whose parts are all single elements is instead the
  // assignment pattern it coincides with (LRM 10.10.1), built by position; the
  // front end has already rejected one whose count does not match.
  if (BuildsFromAnElementList(result_ty)) {
    const mir::TypeId element_type =
        RequiredContainerElementType(unit, result_type);
    const bool spreads = std::ranges::any_of(c.operands, [&](hir::ExprId id) {
      return ContributesItsElements(
          unit, lowerer.Owner().TranslateType(lowerer.HirExprs().Get(id).type),
          element_type);
    });
    if (!result_ty.template Is<mir::UnpackedArrayType>() || spreads) {
      return BuildUnpackedConcatSteps(lowerer, frame, c.operands, result_type);
    }
  }
  auto parts = LowerOperands(lowerer, frame, c.operands);
  if (!parts) return std::unexpected(std::move(parts.error()));
  mir::Builder block = frame.Builder();
  if (result_ty.IsDeclaredBy(support::LibraryDecl::kString)) {
    return block.Get(BuildStringJoin(unit, block, *parts));
  }
  return BuildFixedArrayOf(unit, block, result_type, *std::move(parts));
}

namespace {

// The bits the operands of the stream `s` join, the first most significant. A
// program reaches the bits of an operand of any type, unpacked data and the
// elements a `with` names (LRM 11.4.14.4) included, through its storage; and
// where any part is a run of bits as long as the running program makes it, so
// is the join, which is otherwise an integral value as wide as the parts
// together.
template <ExprLowerer Lowerer>
auto JoinedStreamOperands(
    Lowerer& lowerer, const WalkFrame& frame, const hir::StreamingConcatExpr& s)
    -> diag::Result<mir::ExprId> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  std::vector<mir::ExprId> parts;
  parts.reserve(s.operands.size());
  for (const hir::StreamOperand& operand : s.operands) {
    const hir::Expr& value = lowerer.HirExprs().Get(operand.value);
    auto lowered = operand.with.has_value()
                       ? LowerArrayRange(lowerer, frame, operand)
                       : lowerer.LowerAsPlace(value, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    auto part = BuildToBitstream(
        unit, block, block.Add(*std::move(lowered)), value.span);
    if (!part) return std::unexpected(std::move(part.error()));
    parts.push_back(block.AsValue(unit.types, *part));
  }
  const bool any_part_is_run =
      std::ranges::any_of(parts, [&](mir::ExprId part) {
        return block.Get(part).type == unit.builtins.bit_vec;
      });
  if (any_part_is_run) {
    return BuildRunJoin(
        unit, block, frame.bindings->DeclareAnonymous(unit.builtins.bit_vec),
        parts);
  }
  return lowerer.DomainAt(frame).JoinBits(parts);
}

// The same in a constraint, whose stream holds only values the solver holds
// (LRM 18.3): any other is computed by the program before the stream is read,
// so each operand is its own bits.
auto JoinedStreamOperands(
    const ConstraintLowerer& lowerer, const WalkFrame& frame,
    const hir::StreamingConcatExpr& s) -> diag::Result<SymbolicValue> {
  std::vector<SymbolicValue> parts;
  parts.reserve(s.operands.size());
  for (const hir::StreamOperand& operand : s.operands) {
    if (operand.with.has_value()) {
      throw InternalError(
          "JoinedStreamOperands: a stream of the elements a `with` names "
          "reached a term, which the program computes -- please report this "
          "as a bug");
    }
    auto part = LowerAndAddOperand(lowerer, frame, operand.value);
    if (!part) return std::unexpected(std::move(part.error()));
    parts.push_back(*part);
  }
  return lowerer.DomainAt(frame).JoinBits(parts);
}

}  // namespace

// LRM 11.4.14.1: each operand contributes its own bits, appended to the right
// of what the operands before it contributed, so the first is most significant
// -- which is the order a join composes in -- and the stream is then reordered
// by its blocks (LRM 11.4.14.2).
template <ValueLowerer Lowerer>
auto LowerHirStreamingConcatExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::StreamingConcatExpr& s)
    -> diag::Result<ValueOf<Lowerer>> {
  auto joined = JoinedStreamOperands(lowerer, frame, s);
  if (!joined) return std::unexpected(std::move(joined.error()));
  return lowerer.DomainAt(frame).ReversedBlocks(*joined, s.block_bits);
}

template <ValueLowerer Lowerer>
auto LowerHirIntegralReplicationExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ReplicationExpr& r,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>> {
  auto run = LowerAndAddOperand(lowerer, frame, r.concat);
  if (!run) return std::unexpected(std::move(run.error()));
  return lowerer.DomainAt(frame).ReplicateBits(*run, result_type);
}

// Characters are repeated as many times as the multiplier evaluates to, which
// for a string need not be a constant (LRM 11.4.12.2).
template <ExprLowerer Lowerer>
auto LowerHirReplicationExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ReplicationExpr& r,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  if (unit.types.Get(result_type).IsIntegral()) {
    return LowerHirIntegralReplicationExpr(lowerer, frame, r, result_type);
  }
  auto run = LowerAndAddOperand(lowerer, frame, r.concat);
  if (!run) return std::unexpected(std::move(run.error()));
  mir::Builder block = frame.Builder();
  auto count = LowerAndAddOperand(lowerer, frame, r.count);
  if (!count) return std::unexpected(std::move(count.error()));
  return mir::MakeCallExpr(
      mir::Direct{
          .target = support::BuiltinFn::kReplicateString, .receiver = *run},
      {BuildToInt64Call(unit, block, *count)}, result_type);
}

auto BuildPositionalAggregate(
    const UnitLowerer& unit_lowerer, mir::Builder block,
    hir::TypeId hir_result_type, std::vector<mir::ExprId> elements)
    -> mir::Expr {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::TypeId result_type = unit_lowerer.TranslateType(hir_result_type);
  if (unit.types.Get(result_type).Is<mir::UnpackedArrayType>()) {
    return BuildFixedArrayOf(unit, block, result_type, std::move(elements));
  }
  // Each item is assigned to the member it lands in (LRM 10.8, 10.9.2), which
  // holds what its own declaration admits (LRM 7.10.5).
  const std::vector<hir::TypeId> members = MemberTypesOf(
      unit_lowerer, unit_lowerer.Hir().types.Get(hir_result_type));
  for (std::size_t i = 0; i < elements.size(); ++i) {
    elements[i] = BuildDeclaredValue(
        unit_lowerer, block, members[i],
        AtType(
            unit, block, elements[i], unit_lowerer.TranslateType(members[i])));
  }
  return mir::Expr{
      .data = mir::CompositeExpr{.parts = std::move(elements)},
      .type = result_type};
}

// A packed target's members share one bit plane, so the pattern joins them
// into it.
template <ValueLowerer Lowerer>
auto LowerHirIntegralAssignmentPatternExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::AssignmentPatternExpr& a,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>> {
  return LowerJoinedBits(lowerer, frame, a.elements, result_type);
}

// A pattern that states every element by position. A struct's keys reach this
// form already resolved into a member-ordered element list (LRM 10.9.2),
// because members differ in type and a key names one of them; an array's keys
// do not, and are lowered from the keys themselves.
//
// The target's shape settles how the elements are packaged: a container with
// no size of its own is built from the list, and an unpacked struct or a
// fixed-size unpacked array, whose members or elements are each a value of
// their own, is those elements and nothing more.
template <ExprLowerer Lowerer>
auto LowerHirAssignmentPatternExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::AssignmentPatternExpr& a,
    hir::TypeId hir_result_type, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  if (unit.types.Get(result_type).IsIntegral()) {
    return LowerHirIntegralAssignmentPatternExpr(
        lowerer, frame, a, result_type);
  }
  if (mir::IsLaidOutContainer(unit.types, result_type)) {
    return LowerContainerFromList(
        lowerer, frame, a.elements, std::nullopt, result_type);
  }
  auto elements = LowerOperands(lowerer, frame, a.elements);
  if (!elements) return std::unexpected(std::move(elements.error()));
  return BuildPositionalAggregate(
      lowerer.Owner(), frame.Builder(), hir_result_type, *std::move(elements));
}

namespace {

// The packed `result_type` filled with copies of the bits `run`: its elements
// share one bit plane, so the run replicated to the plane's width is the value.
// The copies keep the state kind the caller's operation gives them -- a keyed
// default the target's, a replication its items'.
template <typename Domain>
auto PackedFill(
    const mir::CompilationUnit& unit, const Domain& domain,
    typename Domain::Operand run, mir::IntegralStateKind copies_state,
    mir::TypeId result_type) -> diag::Result<typename Domain::Value> {
  const mir::TypeId copies = mir::PackedVectorOf(
      unit.types, unit.types.Get(result_type).Integral().bit_width,
      copies_state);
  auto replicated = domain.ReplicateBits(run, copies);
  if (!replicated) return std::unexpected(std::move(replicated.error()));
  return domain.ValueConversion(
      domain.Add(*std::move(replicated)), result_type);
}

// The whole target before any key names an element of it: every element holding
// the pattern's own `default`, or -- where it wrote none, which LRM 10.9.1
// allows only when every element is named -- the target type's own default
// value, which no key can leave showing.
//
// A packed array is the default replicated across its width, and an unpacked
// array's construction lays the one default down until the array is full.
// Neither counts out elements, which is what keeps a 32768-element target from
// costing its own length to describe.
template <ExprLowerer Lowerer>
auto BuildKeyedPatternBase(
    Lowerer& lowerer, WalkFrame frame, const hir::AssignmentPatternKeyedExpr& k,
    hir::TypeId hir_result_type, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  mir::Builder block = frame.Builder();
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  if (!k.default_value.has_value()) {
    return BuildDefaultValueFromHir(lowerer.Owner(), block, hir_result_type);
  }
  auto fill = LowerAndAddOperand(lowerer, frame, *k.default_value);
  if (!fill) return std::unexpected(std::move(fill.error()));

  const auto& hir_ty = lowerer.Owner().Hir().types.Get(hir_result_type);
  if (hir_ty.template Is<hir::PackedArrayType>()) {
    return PackedFill(
        unit, lowerer.DomainAt(frame), *fill,
        unit.types.Get(result_type).Integral().state_kind, result_type);
  }
  // The default is assigned to each element (LRM 10.9.1), which holds what the
  // array's own declaration admits, whatever a named element then stores in it.
  return BuildFixedArrayConstructionCall(
      unit, block, result_type,
      {BuildDeclaredValue(
          lowerer.Owner(), block, *hir_ty.ContainerElementType(), *fill)});
}

// The type of one element of the array a keyed pattern builds: a packed
// array's is the run of bits each of its elements spans, which its lowered
// type no longer names.
auto KeyedElementType(
    const mir::CompilationUnit& unit, const hir::Type& hir_ty,
    mir::TypeId result_type) -> mir::TypeId {
  if (const auto* packed = hir_ty.As<hir::PackedArrayType>()) {
    const mir::IntegralType result_integral =
        unit.types.Get(result_type).Integral();
    return mir::PackedVectorOf(
        unit.types, result_integral.bit_width / packed->dim.ElementCount(),
        result_integral.state_kind);
  }
  return unit.types.Get(result_type).Get<mir::UnpackedArrayType>().element_type;
}

// The keyed pattern `k` as a program builds it: the target filled in storage of
// its own, each named element stored over it in order, then the storage read.
template <ExprLowerer Lowerer>
auto BuildKeyedPattern(
    Lowerer& lowerer, WalkFrame frame, const hir::AssignmentPatternKeyedExpr& k,
    hir::TypeId hir_result_type, mir::TypeId result_type,
    mir::TypeId element_type) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const auto build_base = [&](WalkFrame at) -> diag::Result<mir::Expr> {
    return BuildKeyedPatternBase(lowerer, at, k, hir_result_type, result_type);
  };

  if (k.entries.empty()) {
    return build_base(frame);
  }

  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const WalkFrame& step_frame = steps.Frame();

  auto base = build_base(step_frame);
  if (!base) return std::unexpected(std::move(base.error()));
  const mir::LocalId built =
      DeclareLocal(step_frame, body.Add(*std::move(base)));

  for (const auto& entry : k.entries) {
    auto index = LowerAndAddOperand(lowerer, step_frame, entry.index);
    if (!index) return std::unexpected(std::move(index.error()));
    auto value = LowerAndAddOperand(lowerer, step_frame, entry.value);
    if (!value) return std::unexpected(std::move(value.error()));
    const mir::ExprId owner = body.LocalPlace(built, result_type);
    const AccessPath target = DescendInto(
        AccessPath{.owner = owner, .descent = {}},
        ElementStep(
            lowerer.Owner(), body, hir_result_type, *index, element_type));
    body.AppendStmt(
        mir::ExprStmt{
            .expr = body.Add(BuildStoreExpr(unit, body, target, *value))});
  }

  return steps.Build(body.LocalPlace(built, result_type));
}

}  // namespace

// LRM 10.9.1 `'{index: value, ..., default: value}`: the elements no index
// named take the default, and how many that is comes from the target type
// rather than from anything the source wrote. Keeping the default rather than
// the elements it stands for is what holds a mostly-uniform array at O(named)
// to describe where an element list would make it O(size) -- written out, a
// 32768-element array reaches the target language as a four-megabyte
// expression that no compiler accepts.
//
// So the target is built filled and the elements the pattern names are written
// over it, whatever its representation and whatever its keys. A key is an
// expression evaluated here, so which element it names is reached by descending
// onto it rather than by a position counted out while lowering: what settles a
// key may be a value the construction supplies, and every key in one pattern is
// reached the same way whether or not this one's did.
template <ExprLowerer Lowerer>
auto LowerHirAssignmentPatternKeyedExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::AssignmentPatternKeyedExpr& k,
    hir::TypeId hir_result_type, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  return BuildKeyedPattern(
      lowerer, frame, k, hir_result_type, result_type,
      KeyedElementType(
          lowerer.Owner().Unit(),
          lowerer.Owner().Hir().types.Get(hir_result_type), result_type));
}

// A constraint's value has no storage, so there the named elements are written
// into the value itself (LRM 18.3); which element a key names, and what the
// others hold, are the same. The array is packed: one of unpacked elements is
// not a value the solver holds, and the program computes it before any term
// reads it.
auto LowerHirAssignmentPatternKeyedExpr(
    const ConstraintLowerer& lowerer, WalkFrame frame,
    const hir::AssignmentPatternKeyedExpr& k, hir::TypeId hir_result_type,
    mir::TypeId result_type) -> diag::Result<SymbolicValue> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const SymbolicDomain domain = lowerer.DomainAt(frame);
  const mir::TypeId element_type = KeyedElementType(
      unit, lowerer.Owner().Hir().types.Get(hir_result_type), result_type);
  std::optional<SymbolicValue> fill;
  if (k.default_value.has_value()) {
    auto value = LowerAndAddOperand(lowerer, frame, *k.default_value);
    if (!value) return std::unexpected(std::move(value.error()));
    auto filled = PackedFill(
        unit, domain, *value, unit.types.Get(result_type).Integral().state_kind,
        result_type);
    if (!filled) return std::unexpected(std::move(filled.error()));
    fill = *filled;
  }
  std::vector<std::pair<SymbolicValue, SymbolicValue>> inserts;
  inserts.reserve(k.entries.size());
  for (const auto& entry : k.entries) {
    auto index = LowerAndAddOperand(lowerer, frame, entry.index);
    if (!index) return std::unexpected(std::move(index.error()));
    auto value = LowerAndAddOperand(lowerer, frame, entry.value);
    if (!value) return std::unexpected(std::move(value.error()));
    auto element = domain.AtType(*value, element_type);
    if (!element) return std::unexpected(std::move(element.error()));
    inserts.emplace_back(*index, *element);
  }
  return ElementsInserted(
      lowerer, frame, fill, hir_result_type, result_type, inserts);
}

// A packed target is as many copies of the items as fill it, which its own
// type states.
template <ValueLowerer Lowerer>
auto LowerHirIntegralAssignmentPatternReplicationExpr(
    Lowerer& lowerer, WalkFrame frame,
    const hir::AssignmentPatternReplicationExpr& a, mir::TypeId result_type)
    -> diag::Result<ValueOf<Lowerer>> {
  const auto domain = lowerer.DomainAt(frame);
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  auto items = LowerOperands(lowerer, frame, a.items);
  if (!items) return std::unexpected(std::move(items.error()));
  auto inner = domain.JoinBits(*items);
  if (!inner) return std::unexpected(std::move(inner.error()));
  return PackedFill(
      unit, domain, *inner,
      unit.types.Get(domain.TypeOf(*inner)).Integral().state_kind, result_type);
}

template <ExprLowerer Lowerer>
auto LowerHirAssignmentPatternReplicationExpr(
    Lowerer& lowerer, WalkFrame frame,
    const hir::AssignmentPatternReplicationExpr& a, hir::TypeId hir_result_type,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const mir::Type& result_ty = unit.types.Get(result_type);
  if (result_ty.IsIntegral()) {
    return LowerHirIntegralAssignmentPatternReplicationExpr(
        lowerer, frame, a, result_type);
  }

  // A structure's members differ in type, so there is no repeat for the target
  // to carry out: the items land in member positions here, and how many
  // positions there are is what the structure's own type says (LRM 10.9). The
  // multiplier states the same number the type does, so nothing reads it. An
  // item is stated at each position it lands in, which evaluates it once per
  // position; LRM 10.9.1 leaves that count undefined.
  if (const std::optional<std::span<const mir::TypeId>> parts =
          mir::ProductElements(unit, result_type)) {
    std::vector<hir::ExprId> positions;
    positions.reserve(parts->size());
    for (std::size_t i = 0; i < parts->size(); ++i) {
      positions.push_back(a.items[i % a.items.size()]);
    }
    auto components = LowerOperands(lowerer, frame, positions);
    if (!components) return std::unexpected(std::move(components.error()));
    return BuildPositionalAggregate(
        lowerer.Owner(), frame.Builder(), hir_result_type,
        *std::move(components));
  }

  // A fixed-size array is the items laid down until it is full, and how many
  // times that is its own type says, as a structure's does.
  if (result_ty.template Is<mir::UnpackedArrayType>()) {
    auto items = LowerOperands(lowerer, frame, a.items);
    if (!items) return std::unexpected(std::move(items.error()));
    return BuildFixedArrayConstructionCall(
        unit, frame.Builder(), result_type, *std::move(items));
  }
  return LowerContainerFromList(lowerer, frame, a.items, a.count, result_type);
}

// LRM 7.5.1 `new[N]` / `new[N](other)`. The lowered call's arguments are the
// size and, where the source wrote one, the array whose elements the new one
// starts from, truncated or padded to the size. What a slot nothing is copied
// into holds is the element type's to say, so the call states no value for it.
template <ExprLowerer Lowerer>
auto LowerHirDynamicArrayNewExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::DynamicArrayNewExpr& n,
    hir::TypeId hir_result_type, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  mir::Builder block = frame.Builder();
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::TypeId element = unit_lowerer.Hir()
                                  .types.Get(hir_result_type)
                                  .template As<hir::DynamicArrayType>()
                                  ->element_type;
  auto size_or = LowerAndAddOperand(lowerer, frame, n.size);
  if (!size_or) return std::unexpected(std::move(size_or.error()));
  const mir::ExprId size = *size_or;
  std::optional<mir::ExprId> source;
  if (n.initializer.has_value()) {
    auto init = LowerAndAddOperand(lowerer, frame, *n.initializer);
    if (!init) return std::unexpected(std::move(init.error()));
    // The new array's elements are assigned the source's (LRM 7.5.1), so the
    // source is brought to its type.
    source = ConvertToType(unit, block, *init, result_type);
  }
  const auto made = [&](mir::ExprId count, std::optional<mir::ExprId> from) {
    return BuildDynamicArrayNew(
        unit, block, result_type, BuildToInt64Call(unit, block, count), from);
  };
  if (!HoldsADeclaredEvent(unit_lowerer.Hir(), element)) {
    return made(size, source);
  }

  // Every element past those taken from the source starts at its type's
  // default value (LRM 7.5.1), which gives each event a new object: the
  // elements from the source's size on, none where it has as many as `new[N]`
  // makes. The count and the source are read a second time for that, so each
  // is evaluated once, into a local.
  const mir::TypeId int_type = unit.builtins.int_type;
  const mir::TypeId size_type = block.Get(size).type;
  const mir::LocalId held_size = DeclareLocal(frame, size);
  std::optional<mir::LocalId> held_source;
  mir::TypeId source_type{};
  if (source.has_value()) {
    source_type = block.Get(*source).type;
    held_source = DeclareLocal(frame, *source);
  }
  const mir::ExprId read_size = block.ReadLocal(held_size, size_type);
  std::optional<mir::ExprId> read_source;
  if (held_source.has_value()) {
    read_source = block.ReadLocal(*held_source, source_type);
  }
  const mir::LocalId array =
      DeclareLocal(frame, block.Add(made(read_size, read_source)));
  const mir::LocalId given = DeclareLocal(
      frame,
      held_source.has_value()
          ? block.Add(BuildBuiltinMethodCall(
                unit, block, support::BuiltinFn::kSize,
                block.LocalPlace(*held_source, source_type), {}, int_type))
          : mir::BuildIntLiteral(unit, block, 0));
  const mir::ExprId first = block.ReadLocal(given, int_type);
  const mir::ExprId lhs = ConvertToType(
      unit, block, block.ReadLocal(held_size, size_type), int_type);
  const mir::ExprId rhs = block.ReadLocal(given, int_type);
  const mir::ExprId count = block.Add(
      mir::MakeBinary(
          unit, block.Body(), mir::BinaryOp::kSub, lhs, rhs, int_type));
  GiveElementsNewEvents(
      unit_lowerer, frame, array, result_type, element, first, count);
  return block.Get(block.ReadLocal(array, result_type));
}

// LRM 7.9.11 associative literal: its (key, value) entries, and the value a
// read of an absent key answers with where it writes a `default:` clause (LRM
// 7.8.6). Like any list it is a block of its own, in which they are evaluated.
template <ExprLowerer Lowerer>
auto LowerHirAssociativeAssignmentPatternExpr(
    Lowerer& lowerer, WalkFrame frame,
    const hir::AssociativeAssignmentPatternExpr& a, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  return lowerer.DomainAt(frame).Block(
      [&](const WalkFrame& at) -> diag::Result<mir::ExprId> {
        std::vector<std::pair<mir::ExprId, mir::ExprId>> entries;
        entries.reserve(a.entries.size());
        for (const auto& entry : a.entries) {
          auto key = LowerAndAddOperand(lowerer, at, entry.key);
          if (!key) return std::unexpected(std::move(key.error()));
          auto value = LowerAndAddOperand(lowerer, at, entry.value);
          if (!value) return std::unexpected(std::move(value.error()));
          entries.emplace_back(*key, *value);
        }
        std::optional<mir::ExprId> stated_default;
        if (a.default_value.has_value()) {
          auto value = LowerAndAddOperand(lowerer, at, *a.default_value);
          if (!value) return std::unexpected(std::move(value.error()));
          stated_default = *value;
        }
        return BuildAssociativeConstruction(
            lowerer.Owner().Unit(), at, result_type, std::move(entries),
            stated_default);
      });
}

// One concrete instantiation per pass class. The handler templates are defined
// in this file rather than the header so the file-local helpers stay private,
// so each pass class's dispatcher links against the symbols emitted here.
template auto LowerHirConcatExpr(
    ProcessLowerer&, WalkFrame, const hir::ConcatExpr&, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirConcatExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::ConcatExpr&,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirStreamingConcatExpr(
    ProcessLowerer&, WalkFrame, const hir::StreamingConcatExpr&)
    -> diag::Result<ValueOf<ProcessLowerer>>;
template auto LowerHirStreamingConcatExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::StreamingConcatExpr&)
    -> diag::Result<ValueOf<const StructuralScopeLowerer>>;
template auto LowerHirStreamingConcatExpr(
    const ConstraintLowerer&, WalkFrame, const hir::StreamingConcatExpr&)
    -> diag::Result<ValueOf<const ConstraintLowerer>>;
template auto LowerHirAssignmentPatternExpr(
    ProcessLowerer&, WalkFrame, const hir::AssignmentPatternExpr&, hir::TypeId,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirAssignmentPatternExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::AssignmentPatternExpr&,
    hir::TypeId, mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirAssignmentPatternReplicationExpr(
    ProcessLowerer&, WalkFrame, const hir::AssignmentPatternReplicationExpr&,
    hir::TypeId, mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirAssignmentPatternReplicationExpr(
    const StructuralScopeLowerer&, WalkFrame,
    const hir::AssignmentPatternReplicationExpr&, hir::TypeId, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirAssignmentPatternKeyedExpr(
    ProcessLowerer&, WalkFrame, const hir::AssignmentPatternKeyedExpr&,
    hir::TypeId, mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirAssignmentPatternKeyedExpr(
    const StructuralScopeLowerer&, WalkFrame,
    const hir::AssignmentPatternKeyedExpr&, hir::TypeId, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirDynamicArrayNewExpr(
    ProcessLowerer&, WalkFrame, const hir::DynamicArrayNewExpr&, hir::TypeId,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirDynamicArrayNewExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::DynamicArrayNewExpr&,
    hir::TypeId, mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirAssociativeAssignmentPatternExpr(
    ProcessLowerer&, WalkFrame, const hir::AssociativeAssignmentPatternExpr&,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirAssociativeAssignmentPatternExpr(
    const StructuralScopeLowerer&, WalkFrame,
    const hir::AssociativeAssignmentPatternExpr&, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirReplicationExpr(
    ProcessLowerer&, WalkFrame, const hir::ReplicationExpr&, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirReplicationExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::ReplicationExpr&,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirIntegralConcatExpr(
    const ConstraintLowerer&, WalkFrame, const hir::ConcatExpr&, mir::TypeId)
    -> diag::Result<ValueOf<const ConstraintLowerer>>;
template auto LowerHirIntegralReplicationExpr(
    const ConstraintLowerer&, WalkFrame, const hir::ReplicationExpr&,
    mir::TypeId) -> diag::Result<ValueOf<const ConstraintLowerer>>;
template auto LowerHirIntegralAssignmentPatternExpr(
    const ConstraintLowerer&, WalkFrame, const hir::AssignmentPatternExpr&,
    mir::TypeId) -> diag::Result<ValueOf<const ConstraintLowerer>>;
template auto LowerHirIntegralAssignmentPatternReplicationExpr(
    const ConstraintLowerer&, WalkFrame,
    const hir::AssignmentPatternReplicationExpr&, mir::TypeId)
    -> diag::Result<ValueOf<const ConstraintLowerer>>;

}  // namespace lyra::lowering::hir_to_mir
