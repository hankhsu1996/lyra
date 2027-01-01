#pragma once

#include <cstddef>
#include <cstdint>
#include <limits>
#include <optional>
#include <span>
#include <utility>
#include <variant>

#include "lyra/base/fixed_array.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/read_set.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

class Observable;
class ConnectableNet;
struct ErasedReference;

// The storage a write lands in, named so that every wait the write reaches can
// be found once the design has settled: none, for storage reached through a
// reference that nothing is told about; the place that reports what happens
// there; or a net by the name the writer's text used, whose positions every
// name of the physical nets they are shows (LRM 23.3.3.7, 10.11).
using WrittenStorage =
    std::variant<std::monostate, Observable*, ConnectableNet*>;

// A place a wait watches, as the one word it crosses to the library in: where
// occurrences are reported; the member of a scope a reference was bound into
// (LRM 23.3.3) where the place was reached through one; or any other reference
// it was reached through, such as a `ref` formal (LRM 13.5.2), whose part of
// what it reports to is where the place lies. A member is named rather than
// what it is bound to now, because a force binds it to other storage (LRM
// 10.6.2) and a wait built on it has to follow.
class WatchedPlace {
 public:
  WatchedPlace() = default;
  explicit WatchedPlace(const Observable* reported_to);

  [[nodiscard]] static auto Through(const ErasedReference& reference)
      -> WatchedPlace;
  [[nodiscard]] static auto FromWord(void* word) -> WatchedPlace;
  [[nodiscard]] auto Word() const -> void*;

  // Where occurrences at the place are reported now, none for storage nothing
  // is told about.
  [[nodiscard]] auto ReportedTo() const -> Observable*;
  // The storage a write at the place lands in.
  [[nodiscard]] auto WrittenTo() const -> WrittenStorage;
  // The member the place was reached through, none where it was reached by
  // itself.
  [[nodiscard]] auto Member() const -> const ErasedReference*;
  // The part of what occurrences are reported to that the place is.
  [[nodiscard]] auto Path() const -> PartPath;
  // The part of what occurrences are reported to that `steps` reach from the
  // place: from the part a reference names, where it was reached through one.
  [[nodiscard]] auto PathOf(std::span<const std::int64_t> steps) const
      -> PartPath;

 private:
  // The reference the place was reached through, a member or any other, none
  // where it was reached by itself.
  [[nodiscard]] auto ReachedThrough() const -> const ErasedReference*;

  std::uintptr_t word_ = 0;
};

// The run of positions a leaf or a report is told of within the storage its
// path reaches, from its first position and how many there are: none where the
// count names the whole of that storage, and an empty run, naming nothing,
// where the count is zero. The positions are already kept to those the storage
// holds (LRM 11.5.1), so the run lies within it.
[[nodiscard]] auto RunInPart(std::int64_t first, std::int64_t count)
    -> std::optional<PositionRun>;

// One leaf of a wait: a place it watches, which part of the place -- the
// positions it reads within the storage its path reaches being bits where that
// is a packed value, elements where it is an array read as a slice (LRM 7.4.5)
// -- and what decides whether what happens there is an event. A part with no
// run reads the whole of its storage, which is what a part with no bits to
// address has -- a named event among them, since the event itself carries no
// bits. A leaf for an edge watches the part its control names and says which
// edge of the part's least significant bit it waits for (LRM 9.4.2), so a
// write, which holds what that bit held before and after, passes it by unless
// the bit made that edge.
//
// Several leaves in one wait are an event list `@(a or posedge b[3])` or one
// expression over several variables `@({clk_a, clk_b})`; the wait resumes when
// any of them leads to an event. Leaves of one event expression name one
// observation between them, because the value being watched is the
// expression's and there is one of it.
//
// Every member is defined in the library: a unit stating a wait builds, copies
// and destroys these, and a definition written here would be compiled again by
// each such unit.
struct Trigger {
  Observable* observable = nullptr;
  // The member the place was reached through, none where it was reached by
  // itself or through a reference that is no member.
  const ErasedReference* through = nullptr;
  // Which part of the place it watches, the whole of it where the path is
  // empty and there is no run.
  VariablePart part;
  Observation observation;
  // The edge of the part's least significant bit that the leaf waits for, or
  // any change of the part.
  support::EventEdge edge = support::EventEdge::kAnyChange;
  // Which reads of the process the leaf stands for, where its wait was read off
  // a record of them: more than one where an implicit list reads a part twice
  // or through two names.
  support::ReadSet reads = support::ReadSet::Every();

  Trigger();
  Trigger(const Trigger&);
  auto operator=(const Trigger&) -> Trigger&;
  Trigger(Trigger&&) noexcept;
  auto operator=(Trigger&&) noexcept -> Trigger&;
  ~Trigger();

  // `steps` lead from the place to the part watched, in order: an element's
  // ordinal, a member's index.
  Trigger(
      WatchedPlace place, Observation observation,
      std::span<const std::int64_t> steps, std::int64_t first,
      std::int64_t count);
  // The same for `edge` of the part's least significant bit, as the compiler
  // names the edge, or for any change. A part waited on for an edge is one its
  // path names, since only then does a write say what its bit did.
  Trigger(
      WatchedPlace place, Observation observation,
      std::span<const std::int64_t> steps, std::int64_t first,
      std::int64_t count, std::int64_t edge);

  // The leaf watching all of what `place` reports to.
  [[nodiscard]] static auto OfWhole(WatchedPlace place) -> Trigger;
  // The place the part watched is part of.
  [[nodiscard]] auto Place() const -> WatchedPlace;
};

// Which of 64 adjacent positions of a part are meant, a bit for each from the
// lowest. The first of them is a multiple of 64, so where the positions are
// bits, they are those of one machine word of the value.
using PositionMarks = std::uint64_t;
inline constexpr std::int64_t kPositionsMarked =
    std::numeric_limits<PositionMarks>::digits;

// Which of the positions marked together `position` is among them, and the
// first of those.
[[nodiscard]] constexpr auto MarkIndexOf(std::int64_t position) -> std::size_t {
  return static_cast<std::uint64_t>(position) % kPositionsMarked;
}
[[nodiscard]] constexpr auto FirstMarkedWith(std::int64_t position)
    -> std::int64_t {
  return position - static_cast<std::int64_t>(MarkIndexOf(position));
}

// Those of the positions marked together from `first` on that `run` holds.
[[nodiscard]] auto MarksOf(PositionRun run, std::int64_t first)
    -> PositionMarks;

// One word of each plane of an integral value, at the same place in both; a
// plane a two-state value does not carry is clear.
struct PlaneWords {
  std::uint64_t value = 0;
  std::uint64_t unknown = 0;

  [[gnu::always_inline]] auto operator==(const PlaneWords&) const
      -> bool = default;
};

// The words of `value` at `word`.
[[nodiscard, gnu::always_inline]] inline auto PlaneWordsAt(
    const value::AnyConstIntegralView auto& value, std::size_t word)
    -> PlaneWords {
  return {
      .value = value::WordOrZero(value.value, word),
      .unknown = value::WordOrZero(value.unknown, word)};
}

// The bits of `words` that hold 0, and those that hold 1.
[[nodiscard]] constexpr auto Zeros(PlaneWords words) -> std::uint64_t {
  return ~words.value & ~words.unknown;
}
[[nodiscard]] constexpr auto Ones(PlaneWords words) -> std::uint64_t {
  return words.value & ~words.unknown;
}

// The bits whose move from `before` to `after` is an event for a wait on `edge`
// of them (LRM 9.4.2, Table 9-2): any move; a posedge, from 0 to x, z or 1 and
// from x or z to 1; a negedge, from 1 to x, z or 0 and from x or z to 0; or
// either edge, which a move between x and z is not.
[[nodiscard]] constexpr auto EventBits(
    PlaneWords before, PlaneWords after, support::EventEdge edge)
    -> std::uint64_t {
  const auto rose = [&] {
    return (Zeros(before) & ~Zeros(after)) | (before.unknown & Ones(after));
  };
  const auto fell = [&] {
    return (Ones(before) & ~Ones(after)) | (before.unknown & Zeros(after));
  };
  switch (edge) {
    case support::EventEdge::kAnyChange:
      return (before.value ^ after.value) | (before.unknown ^ after.unknown);
    case support::EventEdge::kPosedge:
      return rose();
    case support::EventEdge::kNegedge:
      return fell();
    case support::EventEdge::kBothEdges:
      return rose() | fell();
  }
  std::unreachable();
}

// What a write that changed a part of an observable did to that part, as far
// as a wait on the part, or on a part inside it, can be told (LRM 4.3). The
// write is what holds the value it replaced and the value it left, so it
// answers for every wait at once. Where the part is a packed value, the change
// is which bits the write reached and what the words they lie in held before
// and after it: the parts holding a bit that moved are found from those words,
// a part holding none is never visited, and a wait for an edge asks whether its
// part's least significant bit made the edge. Where the part is any other
// value whose type names its parts, the change is the value before and after
// the write, read where each lies while the waits are told, so a wait on a
// part inside it is told whether that part changed. Where neither is known,
// every wait on it is asked. Which part it was is told beside the change, by
// the part's path.
//
// It is only ever told where what it reached moved -- by a write, or by an
// interval, measured from the part's original -- so a leaf reading all of it
// is moved without being compared. What it says of any part is whether a wait
// there may be affected, never that its value is another: an observer that
// answers for a change of value itself -- a foreign callback on a value or a
// size change (LRM 38.36.1) -- compares what it reads with what it last read.
class Change {
 public:
  // Defined in the library: a unit's write builds and copies these, and a
  // definition written here would be compiled again by each such unit.
  Change(const Change&);
  Change(Change&&) noexcept;
  auto operator=(const Change&) -> Change&;
  auto operator=(Change&&) noexcept -> Change&;
  ~Change();

  // A change of which nothing more is known than that it may have happened.
  [[nodiscard]] static auto Whole() -> Change;

  // What became of a value of `type` that held what lies at `before` and now
  // holds what lies at `after`: none where the two are the same bits, and
  // otherwise its change -- of the bits, read as the type lays them out, where
  // the value is integral, and of the value, read where both lie, where it is
  // not. Both have to stay where they are until the change has been told.
  [[nodiscard]] static auto Between(
      const value::ValueType& type, const void* before, const void* after)
      -> std::optional<Change>;

  // A change of the elements `reached` of an array, by their ordinals (LRM
  // 7.6 has a slice assigned as one), which says nothing of what became of any
  // one of them: a wait on other elements is passed over, and one on any of
  // these is asked. Where there is no run, which elements changed is not
  // known, so it is a change known only to have happened.
  [[nodiscard]] static auto Elements(std::optional<PositionRun> reached)
      -> Change;

  // What a write of the bits, or the elements, `reached` may do, whatever it
  // stores there: any event at each of them. Where there is no run, it may
  // reach all there are.
  [[nodiscard]] static auto OfAnyWrite(std::optional<PositionRun> reached)
      -> Change;

  // A change of the bits `reached` of an integral value, all of which lie in
  // the word `word` of it, from `before` to `after`, which hold the same in
  // every other bit.
  [[nodiscard]] static auto InWord(
      std::size_t word, PlaneWords before, PlaneWords after,
      value::BitPositions reached) -> Change;

  // The bits of `storage` at `reached`, kept as they stand before a write that
  // reaches them and no others. The words kept are the storage's own words
  // those bits lie in, so the bits cost the words they span and no value is
  // built.
  [[nodiscard]] static auto Reaching(
      const value::ConstIntegralView& storage, value::BitPositions reached)
      -> Change;

  // The same words of the storage once the write has landed, from which what
  // became of each bit is worked out.
  void SetAfter(const value::ConstIntegralView& storage);

  // Whether the bits reached hold what they held before. Asked before the
  // change is told, so a write that moved nothing is no change.
  [[nodiscard]] auto Unmoved() const -> bool;

  // Whether the change reached nothing, so that even a wait reading the whole
  // of what it is a change of is known to be unaffected. A change is told only
  // where what it reached moved, so one that reached anything may have moved
  // every part a whole read reads; this is asked once for a change, however
  // many waits read the whole.
  [[nodiscard]] auto ReachesNothing() const -> bool;

  // The bits, or the elements, the change reached, every one outside them being
  // as it was: all there are where it does not say which.
  [[nodiscard]] auto Reached() const -> PositionRun {
    return reached_;
  }

  // Those of the bits, or the elements, `asked` marks from `first` on, all of
  // one word where they are bits, that this change may be an event for a wait
  // on `edge` of (LRM 9.4.2, Table 9-2). A wait on any change of a run of them
  // is reached exactly where there is one, and whatever its observation holds
  // then decides; an edge is decided here, so only a change saying what the
  // bits held before and after is asked for one, and every write reaching such
  // a bit is one. They are answered together because a value's bits move by the
  // word; where the elements of a value have to be compared to tell, only those
  // asked of are. Bits that lie in one word, which nearly every write moves,
  // are answered where the question is asked.
  [[nodiscard]] auto EventsIn(
      std::int64_t first, PositionMarks asked, support::EventEdge edge) const
      -> PositionMarks {
    const auto* const bits = std::get_if<BitWords>(&shape_);
    if (bits == nullptr || bits->count != 1) {
      return EventsInSlow(first, asked, edge);
    }
    const std::int64_t offset =
        first - static_cast<std::int64_t>(bits->first_word * 64U);
    if (offset < 0 || offset >= 64) {
      return 0U;
    }
    const std::span<const std::uint64_t> words(bits->words);
    const std::uint64_t events = EventBits(
        {.value = words[BitWords::kBeforeValue],
         .unknown = words[BitWords::kBeforeUnknown]},
        {.value = words[BitWords::kAfterValue],
         .unknown = words[BitWords::kAfterUnknown]},
        edge);
    return asked & (events >> offset);
  }
  // The same of the one bit, or element, at `position`.
  [[nodiscard]] auto IsAnEventAt(
      std::int64_t position, support::EventEdge edge) const -> bool {
    return EventsIn(
               FirstMarkedWith(position),
               PositionMarks{1} << MarkIndexOf(position), edge) != 0U;
  }

  // What became of the part `step` names inside the part this change is of
  // (LRM 7.2, 7.4): nothing where it is known to be as it was, and otherwise
  // what can be said of it.
  [[nodiscard]] auto Inside(std::uint32_t step) const -> std::optional<Change>;

 private:
  // Nothing known but which positions were reached.
  struct ReachedOnly {};
  // Any value at all may be stored at the positions reached.
  struct AnyWrite {};
  // The storage's words the bits reached lie in, `count` from `first_word` on,
  // as four runs one after another: the value plane and the unknown plane as
  // they stood before the write, and the two as they stand after it. Until the
  // write lands the last two are clear, as is a word a plane does not reach.
  // Bits lying in one word need no buffer.
  struct BitWords {
    static constexpr std::size_t kBeforeValue = 0;
    static constexpr std::size_t kBeforeUnknown = 1;
    static constexpr std::size_t kAfterValue = 2;
    static constexpr std::size_t kAfterUnknown = 3;
    static constexpr std::size_t kRuns = 4;

    [[nodiscard]] auto WordsOf(std::size_t run) -> std::span<std::uint64_t>;
    [[nodiscard]] auto WordsOf(std::size_t run) const
        -> std::span<const std::uint64_t>;
    // The bits of the word `word` of the run whose move is an event for a wait
    // on `edge` of them.
    [[nodiscard]] auto EventsIn(std::size_t word, support::EventEdge edge) const
        -> std::uint64_t;

    std::size_t first_word = 0;
    std::size_t count = 0;
    base::FixedArray<std::uint64_t, 4> words;
  };
  // A value before and after, each where it lies.
  struct ReplacedValue {
    const value::ValueType* type;
    const void* before;
    const void* after;
  };
  using Shape = std::variant<ReachedOnly, AnyWrite, BitWords, ReplacedValue>;

  // Every position there is.
  static constexpr PositionRun kEverywhere{
      .first = 0, .count = std::numeric_limits<std::int64_t>::max()};

  Change(PositionRun reached, Shape shape);

  // The events of a change of any shape. Few changes are of another than the
  // one answered where the question is asked, which this is kept apart from.
  [[nodiscard, gnu::noinline]] auto EventsInSlow(
      std::int64_t first, PositionMarks asked, support::EventEdge edge) const
      -> PositionMarks;

  PositionRun reached_;
  Shape shape_;
};

// What became of the bits `reached` of an integral value between `before` and
// `now`, none where none of them moved. A bit outside them holds the same in
// both. Bits in one word, which nearly every write moves, are compared where
// this stands and kept in no buffer.
template <value::AnyConstIntegralView View>
[[nodiscard, gnu::always_inline]] inline auto BitsBetween(
    const View& before, const View& now, value::BitPositions reached)
    -> std::optional<Change> {
  const value::WordRun words = value::WordsHolding(reached);
  if (words.end - words.first == 1) {
    const PlaneWords was = PlaneWordsAt(before, words.first);
    const PlaneWords is = PlaneWordsAt(now, words.first);
    if (was == is) {
      return std::nullopt;
    }
    return Change::InWord(words.first, was, is, reached);
  }
  if constexpr (requires { before.AsDynamic(); }) {
    Change change = Change::Reaching(before.AsDynamic(), reached);
    change.SetAfter(now.AsDynamic());
    if (!change.Unmoved()) {
      return change;
    }
  }
  return std::nullopt;
}

}  // namespace lyra::runtime
