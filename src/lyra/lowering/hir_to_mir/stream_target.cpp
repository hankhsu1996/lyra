#include "lyra/lowering/hir_to_mir/stream_target.hpp"

#include <cstddef>
#include <cstdint>
#include <expected>
#include <numeric>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/bitstream.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// What an operand's bits are handed to once they are cut: an lvalue, given
// them read back at its type, or a stream nested in the target that re-orders
// its bits, which cuts them among its own operands in turn.
struct Recipient {
  std::variant<const StreamVariable*, const StreamTarget*> form;
  diag::SourceSpan span;
};

// The segment of the stream one operand takes, as a segment of an Erlang bit
// pattern is (LRM 11.4.14.3, 11.4.14.4): as many bits as its type fixes; the
// elements a `with` names on `array`, which the range says when its turn comes
// and which are written where they are cut; or, where its width is the running
// program's, the rest -- its empty width, and for the first such operand also
// as many whole elements as the operands after it leave room for.
struct FixedSegment {
  mir::StreamShape shape;
  Recipient recipient;
};
struct WindowSegment {
  const WindowedPlace* array;
  std::uint64_t element_width;
};
struct RestSegment {
  StreamFill fill;
  Recipient recipient;
};
using Segment = std::variant<FixedSegment, WindowSegment, RestSegment>;

// The bits an operand is given where every operand whose width the running
// program decides is empty, which is all that each of those after the first
// is given (LRM 11.4.14.4).
auto EmptyWidth(const Segment& segment) -> std::uint64_t {
  return std::visit(
      Overloaded{
          [](const FixedSegment& f) { return f.shape.width; },
          [](const WindowSegment&) -> std::uint64_t { return 0; },
          [](const RestSegment& r) { return r.fill.empty_width; }},
      segment);
}

auto SegmentOf(
    const mir::CompilationUnit& unit, const StreamTargetOperand& operand)
    -> Segment;

// The segments of the stream, one for each operand of `stream`, in the order
// the source wrote them. A stream nested in it that re-orders nothing is its
// operands laid in its place, as a nested concatenation is (LRM 11.4.14.2,
// 11.4.14.3).
void AppendSegments(
    const mir::CompilationUnit& unit, const StreamTarget& stream,
    std::vector<Segment>& segments) {
  for (const StreamTargetOperand& operand : stream.operands) {
    const auto* nested = std::get_if<StreamTarget>(&operand.form);
    if (nested != nullptr && nested->block_bits == 0) {
      AppendSegments(unit, *nested, segments);
      continue;
    }
    segments.push_back(SegmentOf(unit, operand));
  }
}

auto SegmentsOf(const mir::CompilationUnit& unit, const StreamTarget& stream)
    -> std::vector<Segment> {
  std::vector<Segment> segments;
  AppendSegments(unit, stream, segments);
  return segments;
}

// A stream nested in a stream target is given what its own operands are given
// together (LRM 11.4.14.3): as many bits as they fix, where every one does,
// and otherwise their empty widths and the steps their first operand whose
// width the program decides is given elements in.
auto NestedSegmentOf(
    const mir::CompilationUnit& unit, const StreamTarget& stream,
    const Recipient& recipient) -> Segment {
  mir::StreamShape shape{
      .width = 0, .state_kind = mir::IntegralStateKind::kTwoState};
  StreamFill fill{.empty_width = 0, .first_element = 0, .multiplier = 0};
  bool fixed = true;
  for (const Segment& segment : SegmentsOf(unit, stream)) {
    fill.empty_width += EmptyWidth(segment);
    std::visit(
        Overloaded{
            [&](const FixedSegment& f) {
              shape.width += f.shape.width;
              if (f.shape.state_kind == mir::IntegralStateKind::kFourState) {
                shape.state_kind = mir::IntegralStateKind::kFourState;
              }
            },
            [&](const WindowSegment& w) {
              fixed = false;
              if (fill.multiplier == 0) {
                fill.multiplier = w.element_width;
              }
            },
            [&](const RestSegment& r) {
              fixed = false;
              if (fill.multiplier == 0) {
                fill.first_element = r.fill.first_element;
                fill.multiplier = r.fill.multiplier;
              }
            }},
        segment);
  }
  if (fixed) {
    return FixedSegment{.shape = shape, .recipient = recipient};
  }
  return RestSegment{.fill = fill, .recipient = recipient};
}

auto SegmentOf(
    const mir::CompilationUnit& unit, const StreamTargetOperand& operand)
    -> Segment {
  return std::visit(
      Overloaded{
          [&](const StreamVariable& variable) -> Segment {
            const Recipient recipient{.form = &variable, .span = operand.span};
            if (const std::optional<mir::StreamShape> fixed =
                    mir::FixedStreamShapeOf(unit, variable.target.type)) {
              return FixedSegment{.shape = *fixed, .recipient = recipient};
            }
            return RestSegment{
                .fill = StreamFillOf(unit, variable.target.type),
                .recipient = recipient};
          },
          [&](const WindowedPlace& windowed) -> Segment {
            return WindowSegment{
                .array = &windowed,
                .element_width =
                    mir::FixedStreamShapeOf(unit, windowed.element)->width};
          },
          [&](const StreamTarget& nested) -> Segment {
            return NestedSegmentOf(
                unit, nested, Recipient{.form = &nested, .span = operand.span});
          }},
      operand.form);
}

auto Deliver(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const Recipient& recipient, mir::ExprId bits, const ShareSink& sink)
    -> diag::Result<void> {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const StreamVariable* variable) -> diag::Result<void> {
            const mir::TypeId type = variable->target.type;
            const mir::ExprId value =
                block.Get(bits).type == unit.builtins.bit_vec
                    ? BuildFromBitVec(unit, block, bits, type)
                    : BuildFromBitstream(unit, block, bits, type);
            auto shares = Shares(
                unit_lowerer, frame, variable->target,
                block.AsValue(unit.types, value));
            if (!shares) return std::unexpected(std::move(shares.error()));
            for (Share& share : *shares) sink(std::move(share));
            return {};
          },
          [&](const StreamTarget* nested) -> diag::Result<void> {
            return DistributeStreamTarget(
                unit_lowerer, frame, *nested, bits, recipient.span, sink);
          }},
      recipient.form);
}

// Where every operand's type fixes its width, each is given its bits of the
// integral stream `source`, re-ordered once and then cut among the operands
// from the most significant end. Where the stream carries more bits than the
// operands need, the surplus is at its least significant end and is dropped,
// which is why the usable bits are taken before the re-ordering rather than
// after.
auto DistributeFixedStream(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    std::span<const FixedSegment> segments, std::uint64_t block_bits,
    mir::ExprId source, const ShareSink& sink) -> diag::Result<void> {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  std::uint64_t operands_width = 0;
  for (const FixedSegment& segment : segments) {
    operands_width += segment.shape.width;
  }
  const mir::IntegralType stream =
      unit.types.Get(block.Get(source).type).Integral();
  if (stream.bit_width < operands_width) {
    throw InternalError(
        "lvalue: the front end refuses a source with fewer bits than a "
        "streaming target needs (LRM 11.4.14.3) -- please report this as a "
        "bug");
  }
  // How wide each operand's share is, and never its state domain: the bits
  // come from the source, so the stream's domain is the source's, and an
  // operand's own is applied where its share is read back at its type.
  const mir::TypeId stream_type =
      mir::PackedVectorOf(unit.types, operands_width, stream.state_kind);
  const mir::ExprId held = EvaluatedOnce(
      frame, BuildReorderedStream(
                 unit, block,
                 block.Add(BuildPackedBitsRead(
                     unit_lowerer.Unit(), block, source,
                     stream.bit_width - operands_width, stream_type)),
                 block_bits));
  std::uint64_t offset = operands_width;
  for (const FixedSegment& segment : segments) {
    offset -= segment.shape.width;
    const mir::ExprId bits = block.Add(BuildPackedBitsRead(
        unit_lowerer.Unit(), block, held, offset,
        mir::PackedVectorOf(
            unit.types, segment.shape.width, stream.state_kind)));
    auto handed = Deliver(unit_lowerer, frame, segment.recipient, bits, sink);
    if (!handed) return handed;
  }
  return {};
}

// Where some operand's bits are the running program's (LRM 11.4.14.4), the
// stream is a run of bits, and each operand is given its bits in turn from a
// position that moves as it goes, its share handed on before the next operand
// is cut, so a `with` range reads what the operands before it were given.
auto DistributeRun(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    std::span<const Segment> segments, std::uint64_t block_bits,
    mir::ExprId source, const ShareSink& sink) -> diag::Result<void> {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const mir::TypeId count_type = unit.builtins.machine_int64;
  const auto count = [&](std::uint64_t n) {
    return mir::BuildMachineCount(unit, block, n);
  };
  const auto binary = [&](mir::BinaryOp op) {
    return [&, op](mir::ExprId lhs, mir::ExprId rhs) {
      return mir::BuildMachineIntBinary(unit, block, op, lhs, rhs);
    };
  };
  const auto add = binary(mir::BinaryOp::kAdd);
  const auto sub = binary(mir::BinaryOp::kSub);
  const auto mul = binary(mir::BinaryOp::kMul);
  const auto div = binary(mir::BinaryOp::kDiv);
  const auto compare = [&](mir::BinaryOp op, mir::ExprId lhs, mir::ExprId rhs) {
    return mir::BuildMachineIntComparison(unit, block, op, lhs, rhs);
  };
  const auto require_enough = [&](mir::ExprId holds) {
    mir::AppendRunTimeCheck(
        unit, block, holds,
        base::DiagMessage(
            "a stream of bits holds fewer bits than the variables it is "
            "unpacked into need")
            .TakeText());
  };
  // The most of `n` bits that whole elements `each` bits wide cover.
  const auto whole_steps = [&](mir::ExprId n, std::uint64_t each) {
    const mir::ExprId steps = div(n, count(each));
    const mir::ExprId width = count(each);
    return mul(steps, width);
  };

  // LRM 11.4.14.4: the bits the operands are given where every one whose width
  // the program decides is empty, and past those the bits the stream holds in
  // whole elements of every `with` range and of the first other such operand,
  // each a multiple of their greatest common divisor -- the ranges drawing
  // their elements from them and that operand given what is left, every later
  // one left empty. What is past that is the surplus, at the least significant
  // end.
  std::uint64_t empty = 0;
  std::uint64_t step = 0;
  std::optional<std::size_t> greedy;
  for (std::size_t i = 0; i < segments.size(); ++i) {
    empty += EmptyWidth(segments[i]);
    std::visit(
        Overloaded{
            [](const FixedSegment&) {},
            [&](const WindowSegment& w) {
              step = std::gcd(step, w.element_width);
            },
            [&](const RestSegment& r) {
              if (!greedy.has_value()) {
                step = std::gcd(step, r.fill.multiplier);
                greedy = i;
              }
            }},
        segments[i]);
  }
  // What the operands after each are given where they are empty.
  std::vector<std::uint64_t> after(segments.size(), 0);
  for (std::size_t i = segments.size(); i-- > 1;) {
    after[i - 1] = after[i] + EmptyWidth(segments[i]);
  }

  const mir::ExprId whole =
      EvaluatedOnce(frame, BuildRunOf(unit, block, source));
  const mir::ExprId length =
      EvaluatedOnce(frame, BuildRunLength(unit, block, whole));
  require_enough(compare(mir::BinaryOp::kGreaterEqual, length, count(empty)));
  mir::ExprId usable_bits{};
  if (step == 0) {
    usable_bits = count(empty);
  } else {
    const mir::ExprId empty_bits = count(empty);
    const mir::ExprId beyond_empty = sub(length, count(empty));
    usable_bits = add(empty_bits, whole_steps(beyond_empty, step));
  }
  const mir::ExprId usable = EvaluatedOnce(frame, usable_bits);
  const mir::ExprId run =
      block_bits == 0
          ? whole
          : EvaluatedOnce(
                frame,
                BuildReorderedStream(
                    unit, block,
                    BuildRunExtract(unit, block, whole, count(0), usable),
                    block_bits));

  const mir::LocalId at = DeclareLocal(frame, count(0));
  const auto at_now = [&] { return block.ReadLocal(at, count_type); };
  const auto move_at = [&](mir::ExprId given) {
    const mir::ExprId position = block.LocalPlace(at, count_type);
    const mir::ExprId moved = add(at_now(), given);
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(BuildStoreExpr(
                unit, block, AccessPath{.owner = position, .descent = {}},
                moved))});
  };

  for (std::size_t i = 0; i < segments.size(); ++i) {
    const auto handed = std::visit(
        Overloaded{
            [&](const FixedSegment& f) -> diag::Result<void> {
              const mir::ExprId bits = EvaluatedOnce(
                  frame, BuildRunLoad(unit, block, run, at_now(), f.shape));
              move_at(count(f.shape.width));
              return Deliver(unit_lowerer, frame, f.recipient, bits, sink);
            },
            [&](const WindowSegment& w) -> diag::Result<void> {
              const WindowedPlace& windowed = *w.array;
              auto window = windowed.window(frame, windowed.array);
              if (!window) return std::unexpected(std::move(window.error()));
              const mir::ExprId bits = EvaluatedOnce(
                  frame, mul(window->count, count(w.element_width)));
              require_enough(compare(
                  mir::BinaryOp::kLessEqual, add(at_now(), bits), usable));
              const mir::TypeId elements =
                  mir::DynamicArrayOf(unit.types, windowed.element);
              const mir::ExprId read = EvaluatedOnce(
                  frame, BuildFromBitVec(
                             unit, block,
                             BuildRunExtract(unit, block, run, at_now(), bits),
                             elements));
              const mir::ExprId whole = PathValue(unit, block, windowed.array);
              // An array whose elements a position names answers its window
              // by its type's own body, handed each argument by reference.
              const mir::ExprId filled =
                  EvaluatedOnce(
                      frame,
                      block.Add(
                          mir::Expr{
                              .data =
                                  mir::CallExpr{
                                      .callee =
                                          mir::Direct{
                                              .target =
                                                  mir::TypeOperationTarget{
                                                      .type = windowed.type,
                                                      .answers =
                                                          support::BuiltinFn::
                                                              kWithWindow},
                                              .receiver = mir::Borrow(
                                                  unit, block, whole)},
                                      .arguments =
                                          {mir::Borrow(
                                               unit, block, window->start),
                                           mir::Borrow(
                                               unit, block, window->count),
                                           mir::Borrow(unit, block, read)}},
                              .type = windowed.type}));
              move_at(bits);
              sink(Share{.place = windowed.array, .value = filled});
              return {};
            },
            [&](const RestSegment& r) -> diag::Result<void> {
              // Every such operand is given its empty width, which the room
              // left after the operands behind it has to hold. The first is
              // also given, where that room holds its first element, that
              // element and as many whole steps as fit after it.
              const mir::ExprId left = sub(usable, at_now());
              const mir::ExprId kept_back =
                  count(after[i] + r.fill.empty_width);
              const mir::ExprId past =
                  EvaluatedOnce(frame, sub(left, kept_back));
              require_enough(
                  compare(mir::BinaryOp::kGreaterEqual, past, count(0)));
              const auto whole_elements_past = [&] {
                const mir::ExprId beyond = EvaluatedOnce(
                    frame, sub(past, count(r.fill.first_element)));
                const mir::ExprId short_of_first =
                    compare(mir::BinaryOp::kLessThan, beyond, count(0));
                const mir::ExprId none = count(0);
                const mir::ExprId first = count(r.fill.first_element);
                const mir::ExprId elements =
                    add(first, whole_steps(beyond, r.fill.multiplier));
                return mir::BuildMachineIntConditional(
                    unit, block, short_of_first, none, elements);
              };
              mir::ExprId given_bits{};
              if (greedy == i) {
                const mir::ExprId empty_bits = count(r.fill.empty_width);
                given_bits = add(empty_bits, whole_elements_past());
              } else {
                given_bits = count(r.fill.empty_width);
              }
              const mir::ExprId given = EvaluatedOnce(frame, given_bits);
              const mir::ExprId bits = EvaluatedOnce(
                  frame, BuildRunExtract(unit, block, run, at_now(), given));
              move_at(given);
              return Deliver(unit_lowerer, frame, r.recipient, bits, sink);
            }},
        segments[i]);
    if (!handed) return handed;
  }
  return {};
}

// One operand of a stream target: a variable, a name a view joins declarations
// under or a select of one, an array a `with` ranges, whose range is asked when
// its turn comes, a stream nested in it, or a concatenation. The front end
// holds the rest -- a pattern, a `with` on anything but one unpacked array --
// out of a stream target (LRM 11.4.14.3, 11.4.14.4).
template <ExprLowerer L>
auto LowerStreamOperand(
    L& lowerer, const hir::StreamOperand& operand, WalkFrame frame)
    -> diag::Result<StreamTargetOperand> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const hir::Expr& expr = lowerer.HirExprs().Get(operand.value);
  // A concatenation is its operands in the order written, which a stream
  // unpacks as it does a stream of them with no blocks of its own to reorder
  // (LRM 11.4.14.3).
  const auto joined_of = [&](std::vector<StreamTargetOperand> operands) {
    StreamTarget joined;
    joined.operands = std::move(operands);
    return StreamTargetOperand{.form = std::move(joined), .span = expr.span};
  };
  if (const auto* concat = std::get_if<hir::ConcatExpr>(&expr.data);
      concat != nullptr && !operand.with.has_value()) {
    std::vector<StreamTargetOperand> joined;
    joined.reserve(concat->operands.size());
    for (const hir::ExprId id : concat->operands) {
      auto lowered = LowerStreamOperand(
          lowerer, hir::StreamOperand{.value = id, .with = std::nullopt},
          frame);
      if (!lowered) return std::unexpected(std::move(lowered.error()));
      joined.push_back(*std::move(lowered));
    }
    return joined_of(std::move(joined));
  }
  const auto* nested = std::get_if<hir::StreamingConcatExpr>(&expr.data);
  if (std::holds_alternative<hir::AssignmentPatternExpr>(expr.data) ||
      (IsJoin(lowerer, expr) && operand.with.has_value())) {
    throw InternalError(
        "lvalue: a stream target holds a pattern, or a `with` on a join or a "
        "stream, which the front end refuses (LRM 11.4.14.3, 11.4.14.4)");
  }
  if (nested != nullptr) {
    auto lowered = LowerStreamTarget(lowerer, *nested, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return StreamTargetOperand{.form = *std::move(lowered), .span = expr.span};
  }
  if (!operand.with.has_value()) {
    auto target = LowerLvalue(lowerer, expr, frame);
    if (!target) return std::unexpected(std::move(target.error()));
    return StreamTargetOperand{
        .form = StreamVariable{.target = *std::move(target)},
        .span = expr.span};
  }
  auto place = lowerer.LowerLhsExpr(expr, frame);
  if (!place) return std::unexpected(std::move(place.error()));
  const mir::TypeId type = unit_lowerer.TranslateType(expr.type);
  const hir::TypeId array_type = expr.type;
  const hir::StreamRange range = *operand.with;
  const bool queue =
      unit_lowerer.Hir().types.Get(array_type).Is<hir::QueueType>();
  return StreamTargetOperand{
      .form =
          WindowedPlace{
              .array = *std::move(place),
              .type = type,
              .element =
                  *unit_lowerer.Unit().types.Get(type).ContainerElementType(),
              .window =
                  [&lowerer, array_type, range, queue](
                      const WalkFrame& at, const AccessPath& array) {
                    const SettledPath settled{
                        .named_in = at.current_block,
                        .owner = array.owner,
                        .descent = array.descent};
                    return LowerStreamWindow(
                        lowerer, queue ? at.WithSelectedQueue(&settled) : at,
                        array_type, range);
                  }},
      .span = expr.span};
}

}  // namespace

template <ExprLowerer L>
auto LowerStreamTarget(
    L& lowerer, const hir::StreamingConcatExpr& stream, WalkFrame frame)
    -> diag::Result<StreamTarget> {
  StreamTarget target{.block_bits = stream.block_bits, .operands = {}};
  target.operands.reserve(stream.operands.size());
  for (const hir::StreamOperand& operand : stream.operands) {
    auto lowered = LowerStreamOperand(lowerer, operand, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    target.operands.push_back(*std::move(lowered));
  }
  return target;
}

template auto LowerStreamTarget(
    ProcessLowerer&, const hir::StreamingConcatExpr&, WalkFrame)
    -> diag::Result<StreamTarget>;
template auto LowerStreamTarget(
    const StructuralScopeLowerer&, const hir::StreamingConcatExpr&, WalkFrame)
    -> diag::Result<StreamTarget>;

auto DistributeStreamTarget(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const StreamTarget& stream, mir::ExprId value, diag::SourceSpan span,
    const ShareSink& sink) -> diag::Result<void> {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const std::vector<Segment> segments = SegmentsOf(unit, stream);
  auto source = BuildToBitstream(unit, block, value, span);
  if (!source) return std::unexpected(std::move(source.error()));
  std::vector<FixedSegment> fixed;
  for (const Segment& segment : segments) {
    if (const auto* size = std::get_if<FixedSegment>(&segment)) {
      fixed.push_back(*size);
    }
  }
  if (fixed.size() == segments.size() &&
      unit.types.Get(block.Get(*source).type).IsIntegral()) {
    return DistributeFixedStream(
        unit_lowerer, frame, fixed, stream.block_bits, *source, sink);
  }
  return DistributeRun(
      unit_lowerer, frame, segments, stream.block_bits, *source, sink);
}

}  // namespace lyra::lowering::hir_to_mir
