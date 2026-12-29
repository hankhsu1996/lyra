#include "lyra/lowering/hir_to_mir/sequence_matches.hpp"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/support/evaluation_words.hpp"
#include "lyra/support/tick_set.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::TickSet;

// One way through a concatenation, whose head or tail is left out where that
// matches empty (LRM 16.9.2.1): `empty ##n s` is `##(n-1) s`, and `s ##n empty`
// is `s ##(n-1) 1`. The delay is from the end of the head, or from the tick the
// whole begins at.
struct WayThrough {
  bool head;
  bool tail;
  std::uint64_t least;
  std::uint64_t most;
};

auto WaysThrough(
    const hir::ProceduralBody& body, const hir::SequenceDelay& delay)
    -> std::vector<WayThrough> {
  std::vector<WayThrough> ways;
  const auto add = [&](bool head, bool tail, std::uint32_t fewer) {
    const std::uint32_t least = delay.delay.min;
    const std::optional<std::uint32_t> most = delay.delay.max;
    if (most.has_value() && *most < fewer) return;
    ways.push_back(
        WayThrough{
            .head = head,
            .tail = tail,
            .least = least > fewer ? least - fewer : 0,
            .most = most.has_value() ? *most - fewer : support::kNoLastTick});
  };
  const bool headed = delay.head.has_value();
  const bool head_empty = headed && CanMatchEmpty(body, *delay.head);
  add(headed, true, 0);
  if (head_empty) add(false, true, 1);
  if (CanMatchEmpty(body, delay.tail)) {
    add(headed, false, 1);
    if (head_empty) add(false, false, 2);
  }
  return ways;
}

auto SumOf(const TickSet& lhs, const TickSet& rhs) -> TickSet {
  TickSet sum;
  sum.AddSum(lhs, rhs);
  return sum;
}

auto Only(std::uint64_t tick) -> TickSet {
  TickSet only;
  only.AddBetween(tick, tick);
  return only;
}

// The ticks the matches of the sequence `id` that are not empty can end at,
// counted from the one it begins at.
auto EndTicksOf(const hir::ProceduralBody& body, hir::SequenceExprId id)
    -> TickSet {
  const auto of = [&](hir::SequenceExprId part) {
    return EndTicksOf(body, part);
  };
  return std::visit(
      Overloaded{
          [](const hir::SequenceBoolean&) { return Only(0); },
          [&](const hir::SequenceDelay& delay) {
            const TickSet head =
                delay.head.has_value() ? of(*delay.head) : TickSet{};
            const TickSet tail = of(delay.tail);
            TickSet ends;
            for (const WayThrough& way : WaysThrough(body, delay)) {
              TickSet waited;
              waited.AddBetween(way.least, way.most);
              if (way.head) waited = SumOf(waited, head);
              if (way.tail) waited = SumOf(waited, tail);
              ends.Add(waited);
            }
            return ends;
          },
          // Each repetition after the first adds the ticks it takes. An empty
          // one beside others adds none.
          [&](const hir::SequenceRepetition& repetition) {
            const hir::TickRange& count = repetition.count;
            if (count.max == 0) return TickSet{};
            const TickSet ends = of(repetition.body);
            const std::uint64_t least =
                CanMatchEmpty(body, repetition.body)
                    ? 1
                    : std::max(count.min, std::uint32_t{1});
            TickSet more;
            more.AddRepeated(
                SumOf(ends, Only(1)), 1, least,
                count.max.has_value() ? *count.max : support::kNoLastTick);
            return SumOf(ends, more);
          },
          // A tick can both hold and pass the Boolean by.
          [](const hir::SequenceBooleanRepetition& repetition) {
            const hir::TickRange& count = repetition.count;
            TickSet ends;
            if (count.max == 0 &&
                repetition.kind == hir::BooleanRepetition::kGoto) {
              return ends;
            }
            ends.AddBetween(
                std::max(count.min, std::uint32_t{1}) - 1,
                support::kNoLastTick);
            return ends;
          },
          [&](const hir::SequenceBinary& binary) {
            const TickSet lhs = of(binary.lhs);
            const TickSet rhs = of(binary.rhs);
            TickSet ends;
            switch (binary.op) {
              case hir::SequenceOperator::kOr:
                ends.Add(lhs);
                ends.Add(rhs);
                return ends;
              case hir::SequenceOperator::kAnd:
                ends.AddLater(lhs, rhs);
                if (CanMatchEmpty(body, binary.lhs)) ends.Add(rhs);
                if (CanMatchEmpty(body, binary.rhs)) ends.Add(lhs);
                return ends;
              case hir::SequenceOperator::kIntersect:
                ends.AddShared(lhs, rhs);
                return ends;
              case hir::SequenceOperator::kWithin: {
                if (CanMatchEmpty(body, binary.lhs)) return rhs;
                if (lhs.IsEmpty()) return ends;
                TickSet once_inside;
                once_inside.AddBetween(lhs.Least(), support::kNoLastTick);
                ends.AddShared(once_inside, rhs);
                return ends;
              }
            }
            throw InternalError("EndTicksOf: unknown sequence operator");
          },
          [&](const hir::SequenceThroughout& throughout) {
            return of(throughout.sequence);
          },
          // A later tick may be the first any match ends at, but none is where
          // an empty match has come before them all.
          [&](const hir::SequenceFirstMatch& first) {
            return CanMatchEmpty(body, first.sequence) ? TickSet{}
                                                       : of(first.sequence);
          },
          [&](const hir::SequenceMatchItems& attached) {
            return of(attached.sequence);
          },
          [&](const hir::SequenceInstance& instance) {
            return of(
                body.sequence_instantiations.Get(instance.instantiation).body);
          },
          [&](const hir::SequenceClocking& clocking) {
            return of(clocking.operand);
          }},
      body.sequence_exprs.Get(id).data);
}

}  // namespace

auto CanMatchEmpty(const hir::ProceduralBody& body, hir::SequenceExprId id)
    -> bool {
  return std::visit(
      Overloaded{
          [](const hir::SequenceBoolean&) { return false; },
          [&](const hir::SequenceDelay& delay) {
            if (!CanMatchEmpty(body, delay.tail)) return false;
            const hir::TickRange& range = delay.delay;
            if (!delay.head.has_value()) return range.min == 0;
            // Two that match empty leave no tick between them only where they
            // are one apart.
            return range.min <= 1 &&
                   (!range.max.has_value() || *range.max >= 1) &&
                   CanMatchEmpty(body, *delay.head);
          },
          [&](const hir::SequenceRepetition& repetition) {
            return repetition.count.min == 0 ||
                   CanMatchEmpty(body, repetition.body);
          },
          [](const hir::SequenceBooleanRepetition& repetition) {
            return repetition.count.min == 0;
          },
          [&](const hir::SequenceBinary& binary) {
            const bool lhs = CanMatchEmpty(body, binary.lhs);
            const bool rhs = CanMatchEmpty(body, binary.rhs);
            switch (binary.op) {
              case hir::SequenceOperator::kOr:
                return lhs || rhs;
              case hir::SequenceOperator::kAnd:
              case hir::SequenceOperator::kIntersect:
              case hir::SequenceOperator::kWithin:
                return lhs && rhs;
            }
            throw InternalError("CanMatchEmpty: unknown sequence operator");
          },
          [&](const hir::SequenceThroughout& throughout) {
            return CanMatchEmpty(body, throughout.sequence);
          },
          [&](const hir::SequenceFirstMatch& first) {
            return CanMatchEmpty(body, first.sequence);
          },
          [&](const hir::SequenceMatchItems& attached) {
            return CanMatchEmpty(body, attached.sequence);
          },
          [&](const hir::SequenceInstance& instance) {
            return CanMatchEmpty(
                body,
                body.sequence_instantiations.Get(instance.instantiation).body);
          },
          [&](const hir::SequenceClocking& clocking) {
            return CanMatchEmpty(body, clocking.operand);
          }},
      body.sequence_exprs.Get(id).data);
}

auto IsNondegenerate(const hir::ProceduralBody& body, hir::SequenceExprId id)
    -> bool {
  // Only two that have to end together ask for the ticks themselves.
  const auto is = [&](hir::SequenceExprId part) {
    return IsNondegenerate(body, part);
  };
  return std::visit(
      Overloaded{
          [](const hir::SequenceBoolean&) { return true; },
          [&](const hir::SequenceDelay& delay) {
            const bool head = delay.head.has_value() && is(*delay.head);
            const bool tail = is(delay.tail);
            return std::ranges::any_of(
                WaysThrough(body, delay), [&](const WayThrough& way) {
                  return (!way.head || head) && (!way.tail || tail);
                });
          },
          [&](const hir::SequenceRepetition& repetition) {
            return repetition.count.max != 0 && is(repetition.body);
          },
          [](const hir::SequenceBooleanRepetition& repetition) {
            return repetition.count.max != 0 ||
                   repetition.kind == hir::BooleanRepetition::kNonconsecutive;
          },
          [&](const hir::SequenceBinary& binary) {
            switch (binary.op) {
              case hir::SequenceOperator::kOr:
                return is(binary.lhs) || is(binary.rhs);
              case hir::SequenceOperator::kAnd: {
                const bool lhs = is(binary.lhs);
                const bool rhs = is(binary.rhs);
                return (lhs && rhs) ||
                       (lhs && CanMatchEmpty(body, binary.rhs)) ||
                       (rhs && CanMatchEmpty(body, binary.lhs));
              }
              case hir::SequenceOperator::kIntersect:
              case hir::SequenceOperator::kWithin:
                return !EndTicksOf(body, id).IsEmpty();
            }
            throw InternalError("IsNondegenerate: unknown sequence operator");
          },
          [&](const hir::SequenceThroughout& throughout) {
            return is(throughout.sequence);
          },
          [&](const hir::SequenceFirstMatch& first) {
            return !CanMatchEmpty(body, first.sequence) && is(first.sequence);
          },
          [&](const hir::SequenceMatchItems& attached) {
            return is(attached.sequence);
          },
          [&](const hir::SequenceInstance& instance) {
            return is(
                body.sequence_instantiations.Get(instance.instantiation).body);
          },
          [&](const hir::SequenceClocking& clocking) {
            return is(clocking.operand);
          }},
      body.sequence_exprs.Get(id).data);
}

auto CallsSubroutine(
    const hir::ProceduralBody& body, const hir::MatchItem& item) -> bool {
  return std::holds_alternative<hir::CallExpr>(
      hir::IgnoreStaticMemberBase(body.code.exprs, item.expr).data);
}

auto CallsSubroutine(const hir::ProceduralBody& body, hir::SequenceExprId id)
    -> bool {
  const hir::SequenceExpr& sequence = body.sequence_exprs.Get(id);
  const auto* attached = std::get_if<hir::SequenceMatchItems>(&sequence.data);
  bool calls =
      attached != nullptr &&
      std::ranges::any_of(attached->items, [&](const hir::MatchItem& item) {
        return CallsSubroutine(body, item);
      });
  hir::ForEachPartOf(
      sequence, body.sequence_instantiations, [](hir::ExprId) {},
      [&](hir::SequenceExprId part) {
        calls = calls || CallsSubroutine(body, part);
      });
  return calls;
}

}  // namespace lyra::lowering::hir_to_mir
