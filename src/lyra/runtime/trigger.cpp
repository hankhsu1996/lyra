#include "lyra/runtime/trigger.hpp"

#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <variant>

#include "lyra/base/fixed_array.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/part_step.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

namespace {

// The edge a machine number names, as compiled code hands an edge to the
// library. Compiled code hands only a number it took from an edge, so any other
// is a compiler bug.
auto EventEdgeOf(std::int64_t number) -> support::EventEdge {
  if (number < 0 ||
      std::cmp_greater(
          number, std::to_underlying(support::EventEdge::kBothEdges))) {
    throw InternalError(
        "EventEdgeOf: compiled code handed a number naming no edge -- please "
        "report this as a bug");
  }
  return static_cast<support::EventEdge>(number);
}

}  // namespace

Trigger::Trigger() = default;
Trigger::Trigger(const Trigger&) = default;
auto Trigger::operator=(const Trigger&) -> Trigger& = default;
Trigger::Trigger(Trigger&&) noexcept = default;
auto Trigger::operator=(Trigger&&) noexcept -> Trigger& = default;
Trigger::~Trigger() = default;

auto RunInPart(std::int64_t first, std::int64_t count)
    -> std::optional<PositionRun> {
  if (count == support::kWholePartCount) {
    return std::nullopt;
  }
  if (count == 0) {
    return PositionRun{};
  }
  return PositionRun{.first = first, .count = count};
}

Trigger::Trigger(
    WatchedPlace place, Observation observation,
    std::span<const std::int64_t> steps, std::int64_t first, std::int64_t count)
    : observable(place.ReportedTo()),
      through(place.Member()),
      part{.path = place.PathOf(steps), .run = RunInPart(first, count)},
      observation(std::move(observation)) {
  // A path that stops short of the part watches all of what it reaches, since
  // the positions given are the part's and not that; a part naming nothing
  // watches nothing however far its path goes.
  if (part.path.IsInexact() && count != 0) {
    part.run = std::nullopt;
  }
}

Trigger::Trigger(
    WatchedPlace place, Observation observation,
    std::span<const std::int64_t> steps, std::int64_t first, std::int64_t count,
    std::int64_t edge)
    : Trigger(place, std::move(observation), steps, first, count) {
  this->edge = EventEdgeOf(edge);
  // Where the path cannot name the part, no write can say what its bit did.
  if (support::IsAnEdge(this->edge) && part.path.IsInexact()) {
    throw InternalError(
        "Trigger: a wait leaves an edge for the write to tell on a part no "
        "write names -- please report this as a bug");
  }
}

auto Trigger::OfWhole(WatchedPlace place) -> Trigger {
  return {place, Observation{}, {}, 0, support::kWholePartCount};
}

auto Trigger::Place() const -> WatchedPlace {
  return through != nullptr ? WatchedPlace::Through(*through)
                            : WatchedPlace(observable);
}

Change::Change(PositionRun reached, Shape shape)
    : reached_(reached), shape_(std::move(shape)) {
}
Change::Change(const Change&) = default;
Change::Change(Change&&) noexcept = default;
auto Change::operator=(const Change&) -> Change& = default;
auto Change::operator=(Change&&) noexcept -> Change& = default;
Change::~Change() = default;

auto Change::Whole() -> Change {
  return {kEverywhere, ReachedOnly{}};
}

auto Change::Elements(std::optional<PositionRun> reached) -> Change {
  return {reached.value_or(kEverywhere), ReachedOnly{}};
}

auto Change::OfAnyWrite(std::optional<PositionRun> reached) -> Change {
  return {reached.value_or(kEverywhere), AnyWrite{}};
}

auto Change::BitWords::WordsOf(std::size_t run) -> std::span<std::uint64_t> {
  return std::span<std::uint64_t>(words).subspan(run * count, count);
}

auto Change::BitWords::WordsOf(std::size_t run) const
    -> std::span<const std::uint64_t> {
  return std::span<const std::uint64_t>(words).subspan(run * count, count);
}

auto MarksOf(PositionRun run, std::int64_t first) -> PositionMarks {
  const std::int64_t from = std::max(run.first, first);
  const std::int64_t to =
      std::min(EndOf(run), EndOf({.first = first, .count = kPositionsMarked}));
  return from < to ? value::LowBits(static_cast<std::uint64_t>(to - from))
                         << static_cast<std::uint64_t>(from - first)
                   : 0U;
}

namespace {

// The first bit of the word at `index` of a value.
auto FirstBitOf(std::size_t index) -> std::int64_t {
  return static_cast<std::int64_t>(std::uint64_t{index} * 64U);
}

// The words of `plane` from `first` on copied into `kept`, as far as the plane
// reaches; a plane a two-state value does not carry reaches none.
void KeepWords(
    std::span<const std::uint64_t> plane, std::size_t first,
    std::span<std::uint64_t> kept) {
  const std::size_t from = std::min(first, plane.size());
  const std::span<const std::uint64_t> words =
      plane.subspan(from, std::min(kept.size(), plane.size() - from));
  std::ranges::copy(words, kept.begin());
}

// The bits `bits` names, as a run of their positions.
auto RunOf(value::BitPositions bits) -> PositionRun {
  return PositionRun{
      .first = static_cast<std::int64_t>(bits.lsb),
      .count = static_cast<std::int64_t>(bits.width)};
}

}  // namespace

auto Change::Reaching(
    const value::ConstIntegralView& storage, value::BitPositions reached)
    -> Change {
  const value::WordRun words = value::WordsHolding(reached);
  const std::size_t count = words.end - words.first;
  BitWords bits{
      .first_word = words.first,
      .count = count,
      .words = base::FixedArray<std::uint64_t, 4>(BitWords::kRuns * count)};
  KeepWords(
      storage.value, bits.first_word, bits.WordsOf(BitWords::kBeforeValue));
  KeepWords(
      storage.unknown, bits.first_word, bits.WordsOf(BitWords::kBeforeUnknown));
  return {RunOf(reached), std::move(bits)};
}

void Change::SetAfter(const value::ConstIntegralView& storage) {
  auto& bits = std::get<BitWords>(shape_);
  KeepWords(
      storage.value, bits.first_word, bits.WordsOf(BitWords::kAfterValue));
  KeepWords(
      storage.unknown, bits.first_word, bits.WordsOf(BitWords::kAfterUnknown));
}

auto Change::InWord(
    std::size_t word, PlaneWords before, PlaneWords after,
    value::BitPositions reached) -> Change {
  const std::array words{
      before.value, before.unknown, after.value, after.unknown};
  return {
      RunOf(reached), BitWords{
                          .first_word = word,
                          .count = 1,
                          .words = base::FixedArray<std::uint64_t, 4>(
                              words.begin(), words.end())}};
}

auto Change::BitWords::EventsIn(std::size_t word, support::EventEdge edge) const
    -> std::uint64_t {
  return EventBits(
      PlaneWords{
          .value = WordsOf(kBeforeValue)[word],
          .unknown = WordsOf(kBeforeUnknown)[word]},
      PlaneWords{
          .value = WordsOf(kAfterValue)[word],
          .unknown = WordsOf(kAfterUnknown)[word]},
      edge);
}

auto Change::Unmoved() const -> bool {
  return std::visit(
      Overloaded{
          [](const BitWords& bits) {
            return std::ranges::equal(
                       bits.WordsOf(BitWords::kBeforeValue),
                       bits.WordsOf(BitWords::kAfterValue)) &&
                   std::ranges::equal(
                       bits.WordsOf(BitWords::kBeforeUnknown),
                       bits.WordsOf(BitWords::kAfterUnknown));
          },
          [](const ReachedOnly&) { return false; },
          [](const AnyWrite&) { return false; },
          [](const ReplacedValue&) { return false; },
      },
      shape_);
}

namespace {

// What became of a part between `was` and `now`, the part one step names
// before and after: none where neither holds one, every wait on it asked where
// one of them does not, and otherwise what the two values say.
auto ChangeOfPart(value::ValuePart was, value::ValuePart now)
    -> std::optional<Change> {
  if (was.at == nullptr || now.at == nullptr) {
    if (was.at == now.at) {
      return std::nullopt;
    }
    return Change::Whole();
  }
  return Change::Between(*now.type, was.at, now.at);
}

}  // namespace

auto Change::ReachesNothing() const -> bool {
  return reached_.count == 0;
}

namespace {

[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void EdgeAskedWithoutBits() {
  throw InternalError(
      "Change::EventsIn: a write reached a wait on an edge without saying "
      "what the bit held -- please report this as a bug");
}

// The positions `moved` of a change that does not say what any held, as the
// events for a wait on `edge` of them, which only a wait on any change has.
auto EventsWithoutBits(PositionMarks moved, support::EventEdge edge)
    -> PositionMarks {
  if (moved != 0U && support::IsAnEdge(edge)) {
    EdgeAskedWithoutBits();
  }
  return moved;
}

}  // namespace

auto Change::EventsInSlow(
    std::int64_t first, PositionMarks asked, support::EventEdge edge) const
    -> PositionMarks {
  const auto asked_and_reached = [&] {
    return asked & MarksOf(reached_, first);
  };
  return std::visit(
      Overloaded{
          [&](const ReachedOnly&) {
            return EventsWithoutBits(asked_and_reached(), edge);
          },
          [&](const AnyWrite&) { return asked_and_reached(); },
          [&](const BitWords& bits) -> PositionMarks {
            const std::int64_t offset = first - FirstBitOf(bits.first_word);
            if (offset < 0 || offset >= FirstBitOf(bits.count)) {
              return 0U;
            }
            const std::uint64_t events =
                bits.EventsIn(static_cast<std::size_t>(offset / 64), edge);
            return asked & (events >> (offset % 64));
          },
          [&](const ReplacedValue&) {
            PositionMarks moved = 0;
            for (PositionMarks left = asked; left != 0U; left &= left - 1U) {
              const int at = std::countr_zero(left);
              if (Inside(static_cast<std::uint32_t>(first + at)).has_value()) {
                moved |= PositionMarks{1} << at;
              }
            }
            return EventsWithoutBits(moved, edge);
          },
      },
      shape_);
}

auto Change::Inside(std::uint32_t step) const -> std::optional<Change> {
  const auto where_reached = [&](auto inside) -> std::optional<Change> {
    if (!IsAnEventAt(step, support::EventEdge::kAnyChange)) {
      return std::nullopt;
    }
    return inside();
  };
  return std::visit(
      Overloaded{
          [&](const ReachedOnly&) { return where_reached(Whole); },
          [&](const AnyWrite&) {
            return where_reached([] { return OfAnyWrite(std::nullopt); });
          },
          [&](const BitWords&) { return where_reached(Whole); },
          [&](const ReplacedValue& value) -> std::optional<Change> {
            if (!value.type->HasSteps()) {
              return Whole();
            }
            return ChangeOfPart(
                value.type->PartAtStep(value.before, step),
                value.type->PartAtStep(value.after, step));
          }},
      shape_);
}

auto Change::Between(
    const value::ValueType& type, const void* before, const void* after)
    -> std::optional<Change> {
  if (const value::IntegralValueType* integral = type.AsIntegral()) {
    const value::LoadedWords was = integral->Load(before);
    const value::LoadedWords is = integral->Load(after);
    return BitsBetween(
        was.View(), is.View(),
        value::BitPositions{.lsb = 0, .width = integral->Shape().width});
  }
  if (type.BitIdentical(before, after)) {
    return std::nullopt;
  }
  return Change(
      kEverywhere,
      ReplacedValue{.type = &type, .before = before, .after = after});
}

}  // namespace lyra::runtime
