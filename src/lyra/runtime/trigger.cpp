#include "lyra/runtime/trigger.hpp"

#include <algorithm>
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
#include "lyra/support/event_edge.hpp"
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
      number > std::to_underlying(support::EventEdge::kBothEdges)) {
    throw InternalError(
        "EventEdgeOf: compiled code handed a number naming no edge -- please "
        "report this as a bug");
  }
  return static_cast<support::EventEdge>(number);
}

// What became of the bits of one word of an integral value from one value to
// the next: those that moved, and of those the ones whose move is a posedge
// and the ones whose move is a negedge (LRM 9.4.2, Table 9-2) -- a posedge
// from 0 to x, z or 1 and from x or z to 1, a negedge from 1 to x, z or 0 and
// from x or z to 0, and a move between x and z neither.
struct WordTransitions {
  std::uint64_t moved = 0;
  std::uint64_t rose = 0;
  std::uint64_t fell = 0;
};

// The transitions of the bits of a word from the value and unknown planes it
// held before to the ones it holds after; a plane a two-state value does not
// carry is clear.
auto TransitionsOf(
    std::uint64_t value_before, std::uint64_t unknown_before,
    std::uint64_t value_after, std::uint64_t unknown_after) -> WordTransitions {
  const std::uint64_t zero_before = ~value_before & ~unknown_before;
  const std::uint64_t one_before = value_before & ~unknown_before;
  const std::uint64_t zero_after = ~value_after & ~unknown_after;
  const std::uint64_t one_after = value_after & ~unknown_after;
  return WordTransitions{
      .moved = (value_before ^ value_after) | (unknown_before ^ unknown_after),
      .rose = (zero_before & ~zero_after) | (unknown_before & one_after),
      .fell = (one_before & ~one_after) | (unknown_before & zero_after)};
}

// The bits among `transitions` whose move is an event for a wait on `edge` of
// them: any move, a posedge, a negedge, or either edge (LRM 9.4.2).
auto EventBits(const WordTransitions& transitions, support::EventEdge edge)
    -> std::uint64_t {
  switch (edge) {
    case support::EventEdge::kAnyChange:
      return transitions.moved;
    case support::EventEdge::kPosedge:
      return transitions.rose;
    case support::EventEdge::kNegedge:
      return transitions.fell;
    case support::EventEdge::kBothEdges:
      return transitions.rose | transitions.fell;
  }
  std::unreachable();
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
  if (count == 0) {
    return std::nullopt;
  }
  if (first < 0) {
    return PositionRun{
        .first = 0, .count = std::max<std::int64_t>(first + count, 0)};
  }
  return PositionRun{.first = first, .count = count};
}

Trigger::Trigger(
    WatchedPlace place, Observation observation,
    std::span<const std::int64_t> steps, std::int64_t first, std::int64_t count)
    : observable(place.ReportedTo()),
      through(place.Member()),
      part{.path = place.PathOf(steps), .run = std::nullopt},
      observation(std::move(observation)) {
  // A path that stops short of the part watches all of what it reaches, since
  // the positions given are the part's and not that.
  if (!part.path.IsInexact()) {
    part.run = RunInPart(first, count);
  }
}

Trigger::Trigger(
    WatchedPlace place, Observation observation,
    std::span<const std::int64_t> steps, std::int64_t first, std::int64_t count,
    std::int64_t edge)
    : Trigger(place, std::move(observation), steps, first, count) {
  const support::EventEdge named = EventEdgeOf(edge);
  // Where the path cannot name the part, no write can say what its bit did,
  // so the leaf's observation decides.
  if (part.path.IsInexact()) {
    return;
  }
  this->edge = named;
  // An edge is of the part's least significant bit (LRM 9.4.2), which a select
  // reaching below the storage leaves outside it, where no write moves it
  // (LRM 11.5.1); a change of the part is a change of any bit it holds there.
  if (support::IsAnEdge(named) && first < 0) {
    part.run = PositionRun{};
  }
}

Change::Change(Shape shape) : shape_(std::move(shape)) {
}
Change::Change(const Change&) = default;
Change::Change(Change&&) noexcept = default;
auto Change::operator=(const Change&) -> Change& = default;
auto Change::operator=(Change&&) noexcept -> Change& = default;
Change::~Change() = default;

auto Change::Whole() -> Change {
  return Change(Unknown{});
}

auto Change::Replacing(
    const value::ValueType& type, const void* before, const void* after)
    -> Change {
  return Change(ReplacedValue{.type = &type, .before = before, .after = after});
}

auto Change::Elements(std::optional<PositionRun> reached) -> Change {
  if (!reached.has_value()) {
    return Whole();
  }
  return Change(ElementRun{.reached = *reached});
}

auto Change::BitWords::WordsOf(std::size_t run) -> std::span<std::uint64_t> {
  return std::span<std::uint64_t>(words).subspan(run * count, count);
}

auto Change::BitWords::WordsOf(std::size_t run) const
    -> std::span<const std::uint64_t> {
  return std::span<const std::uint64_t>(words).subspan(run * count, count);
}

void Change::BitWords::Classify(
    std::size_t word, std::uint64_t value_after, std::uint64_t unknown_after) {
  const WordTransitions transitions = TransitionsOf(
      WordsOf(kBeforeValue)[word], WordsOf(kBeforeUnknown)[word], value_after,
      unknown_after);
  WordsOf(kMoved)[word] = transitions.moved;
  WordsOf(kRose)[word] = transitions.rose;
  WordsOf(kFell)[word] = transitions.fell;
}

namespace {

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

// The word at `index` of `plane`, clear where the plane does not reach it.
auto WordAt(std::span<const std::uint64_t> plane, std::size_t index)
    -> std::uint64_t {
  return index < plane.size() ? plane[index] : 0U;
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
  const auto first_word = static_cast<std::size_t>(reached.lsb / 64U);
  const std::size_t count =
      value::WordCountForBits(reached.lsb + reached.width) - first_word;
  BitWords bits{
      .reached = RunOf(reached),
      .first_word = first_word,
      .count = count,
      .words = base::FixedArray<std::uint64_t, 4>(BitWords::kRuns * count)};
  KeepWords(
      storage.value, bits.first_word, bits.WordsOf(BitWords::kBeforeValue));
  KeepWords(
      storage.unknown, bits.first_word, bits.WordsOf(BitWords::kBeforeUnknown));
  return Change(std::move(bits));
}

void Change::SetAfter(const value::ConstIntegralView& storage) {
  auto& bits = std::get<BitWords>(shape_);
  for (std::size_t word = 0; word < bits.count; ++word) {
    bits.Classify(
        word, WordAt(storage.value, bits.first_word + word),
        WordAt(storage.unknown, bits.first_word + word));
  }
}

auto Change::ReachingInWord(
    std::uint64_t value, std::uint64_t unknown, value::BitPositions reached)
    -> Change {
  BitWords bits{
      .reached = RunOf(reached),
      .first_word = 0,
      .count = 1,
      .words = base::FixedArray<std::uint64_t, 4>(BitWords::kRuns)};
  bits.words[BitWords::kBeforeValue] = value;
  bits.words[BitWords::kBeforeUnknown] = unknown;
  return Change(std::move(bits));
}

void Change::SetAfterInWord(std::uint64_t value, std::uint64_t unknown) {
  std::get<BitWords>(shape_).Classify(0, value, unknown);
}

auto Change::BitWords::EventsIn(std::size_t word, support::EventEdge edge) const
    -> std::uint64_t {
  return EventBits(
      WordTransitions{
          .moved = WordsOf(kMoved)[word],
          .rose = WordsOf(kRose)[word],
          .fell = WordsOf(kFell)[word]},
      edge);
}

auto Change::BitWords::FirstEvent(PositionRun at, support::EventEdge edge) const
    -> std::optional<std::int64_t> {
  const std::uint64_t base = std::uint64_t{first_word} * 64U;
  const std::uint64_t from = static_cast<std::uint64_t>(at.first) - base;
  const std::uint64_t to = from + static_cast<std::uint64_t>(at.count);
  for (std::uint64_t position = from; position < to;) {
    const auto word = static_cast<std::size_t>(position / 64U);
    const std::uint64_t offset = position % 64U;
    const std::uint64_t count =
        std::min<std::uint64_t>(64U - offset, to - position);
    const std::uint64_t events =
        EventsIn(word, edge) & (value::LowBits(count) << offset);
    if (events != 0U) {
      return static_cast<std::int64_t>(
          base + (word * 64U) +
          static_cast<std::uint64_t>(std::countr_zero(events)));
    }
    position += count;
  }
  return std::nullopt;
}

auto Change::Unmoved() const -> bool {
  return std::visit(
      Overloaded{
          [](const BitWords& bits) {
            return !bits.FirstEvent(
                            bits.reached, support::EventEdge::kAnyChange)
                        .has_value();
          },
          [](const Unknown&) { return false; },
          [](const ElementRun&) { return false; },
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
  return std::visit(
      Overloaded{
          [](const Unknown&) { return false; },
          [](const ElementRun& run) { return run.reached.count == 0; },
          [](const BitWords& bits) { return bits.reached.count == 0; },
          [](const ReplacedValue&) { return false; },
      },
      shape_);
}

auto Change::FirstMovedIn(PositionRun within) const
    -> std::optional<std::int64_t> {
  const auto first_of = [](PositionRun run) -> std::optional<std::int64_t> {
    if (run.count == 0) {
      return std::nullopt;
    }
    return run.first;
  };
  return std::visit(
      Overloaded{
          [&](const Unknown&) { return first_of(within); },
          [&](const ElementRun& run) {
            return first_of(Within(run.reached, within));
          },
          [&](const BitWords& bits) {
            return bits.FirstEvent(
                Within(bits.reached, within), support::EventEdge::kAnyChange);
          },
          [&](const ReplacedValue&) -> std::optional<std::int64_t> {
            for (std::int64_t step = within.first; step < EndOf(within);
                 ++step) {
              if (Inside(static_cast<std::uint32_t>(step)).has_value()) {
                return step;
              }
            }
            return std::nullopt;
          },
      },
      shape_);
}

namespace {

[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void EdgeAskedWithoutBits() {
  throw InternalError(
      "Change::MadeEdgeAt: a write reached a wait on an edge without saying "
      "what the bit held -- please report this as a bug");
}

}  // namespace

// Asked once for each wait on an edge a change visits, so it reads the one
// word the bit lies in and tests the bit.
auto Change::MadeEdgeAt(std::int64_t position, support::EventEdge edge) const
    -> bool {
  const auto* bits = std::get_if<BitWords>(&shape_);
  if (bits == nullptr) {
    EdgeAskedWithoutBits();
  }
  if (position < bits->reached.first ||
      position - bits->reached.first >= bits->reached.count) {
    return false;
  }
  const std::uint64_t offset = static_cast<std::uint64_t>(position) -
                               (std::uint64_t{bits->first_word} * 64U);
  return ((bits->EventsIn(static_cast<std::size_t>(offset / 64U), edge) >>
           (offset % 64U)) &
          1U) != 0U;
}

auto Change::Inside(std::uint32_t step) const -> std::optional<Change> {
  const PositionRun only{.first = step, .count = 1};
  const auto by_reach = [&]() -> std::optional<Change> {
    if (!FirstMovedIn(only).has_value()) {
      return std::nullopt;
    }
    return Whole();
  };
  return std::visit(
      Overloaded{
          [](const Unknown&) -> std::optional<Change> { return Whole(); },
          [&](const ElementRun&) { return by_reach(); },
          [&](const BitWords&) { return by_reach(); },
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
    const value::LoadedWords kept = integral->Load(before);
    Change change = Reaching(
        kept.View(),
        value::BitPositions{.lsb = 0, .width = integral->Shape().width});
    change.SetAfter(integral->Load(after).View());
    if (change.Unmoved()) {
      return std::nullopt;
    }
    return change;
  }
  if (type.BitIdentical(before, after)) {
    return std::nullopt;
  }
  return Replacing(type, before, after);
}

}  // namespace lyra::runtime
