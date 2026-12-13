#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <variant>

#include "lyra/base/fixed_array.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

class Observable;
class NetName;
struct ErasedReference;

// The storage a write lands in, named so that every wait the write reaches can
// be found once the design has settled: none, for storage reached through a
// reference that nothing is told about; the place that reports what happens
// there; or a net by the name the writer's text used, whose positions every
// name of the physical nets they are shows (LRM 23.3.3.7, 10.11).
using WrittenStorage = std::variant<std::monostate, Observable*, NetName*>;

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
// path reaches, from its first position and how many there are, a count of
// zero meaning the whole of that storage. A select over a name a view joins
// several declarations under names the same positions in each, so in the less
// significant ones it may begin below the storage, as a write of it does and
// lands only on what lies within (LRM 11.5.1): only the positions at or above
// the first are named, and a run lying wholly below names none, so nothing
// written there reaches it.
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
// write that holds what that bit held before and after passes it by unless the
// bit made that edge, and of an edge it is told only its observation's
// qualifier is read (LRM 9.4.2.3); where the path cannot name the part, the
// observation is the whole decision.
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
  // The member the place was reached through, which is only ever compared.
  const ErasedReference* through = nullptr;
  // Which part of the place it watches, the whole of it where the path is
  // empty and there is no run.
  VariablePart part;
  Observation observation;
  // The edge of the part's least significant bit that the leaf waits for, or
  // any change of the part.
  support::EventEdge edge = support::EventEdge::kAnyChange;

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
  // names the edge; where the path cannot name the part, for any change of
  // what it reaches.
  Trigger(
      WatchedPlace place, Observation observation,
      std::span<const std::int64_t> steps, std::int64_t first,
      std::int64_t count, std::int64_t edge);
};

// What a write that changed a part of an observable did to that part, as far
// as a wait on the part, or on a part inside it, can be told (LRM 4.3). The
// write is what holds the value it replaced and the value it left, so it
// answers for every wait at once. Where the part is a packed value, the change
// is which bits the write reached and, for the words they lie in, which of
// them moved and which of those rose or fell, worked out once as the write
// lands: the parts holding a bit that moved are found from those bits, a part
// holding none is never visited, and a wait for an edge asks whether its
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

  // A change of a value of `type` from the one at `before` to the one at
  // `after`, which are no longer equal. Both have to stay where they are until
  // the change has been told.
  [[nodiscard]] static auto Replacing(
      const value::ValueType& type, const void* before, const void* after)
      -> Change;

  // What became of a value of `type` that held what lies at `before` and now
  // holds what lies at `after`: none where the two are the same bits, and
  // otherwise its change -- of the bits, read as the type lays them out, where
  // the value is integral, and of the value, read where both lie, where it is
  // not.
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

  // The bits of `storage` at `reached`, kept as they stand before a write that
  // reaches them. The words kept are the storage's own words those bits lie
  // in, so the bits cost the words they span and no value is built.
  [[nodiscard]] static auto Reaching(
      const value::ConstIntegralView& storage, value::BitPositions reached)
      -> Change;

  // The same words of the storage once the write has landed, from which what
  // became of each bit is worked out.
  void SetAfter(const value::ConstIntegralView& storage);

  // The same two for storage that is one word in each plane, which is handed
  // over as those words; a plane a two-state value does not carry is clear.
  [[nodiscard]] static auto ReachingInWord(
      std::uint64_t value, std::uint64_t unknown, value::BitPositions reached)
      -> Change;
  void SetAfterInWord(std::uint64_t value, std::uint64_t unknown);

  // Whether the bits reached hold what they held before. Asked before the
  // change is told, so a write that moved nothing is no change.
  [[nodiscard]] auto Unmoved() const -> bool;

  // Whether the change reached nothing, so that even a wait reading the whole
  // of what it is a change of is known to be unaffected. A change is told only
  // where what it reached moved, so one that reached anything may have moved
  // every part a whole read reads; this is asked once for a change, however
  // many waits read the whole.
  [[nodiscard]] auto ReachesNothing() const -> bool;

  // The first of the bits, or the elements, at `within` that this change may
  // have changed, none where it shows every one of them as it was. A wait on
  // any change of a run of them is reached exactly where there is one, and its
  // own observation then decides.
  [[nodiscard]] auto FirstMovedIn(PositionRun within) const
      -> std::optional<std::int64_t>;

  // Whether the bit at `position` made `edge` (LRM 9.4.2, Table 9-2), which
  // decides a wait for that edge of it. Only a change saying what the bit held
  // before and after can answer, and every write reaching such a bit is one.
  [[nodiscard]] auto MadeEdgeAt(
      std::int64_t position, support::EventEdge edge) const -> bool;

  // What became of the part `step` names inside the part this change is of
  // (LRM 7.2, 7.4): nothing where it is known to be as it was, and otherwise
  // what can be said of it.
  [[nodiscard]] auto Inside(std::uint32_t step) const -> std::optional<Change>;

 private:
  // Nothing known but that the part may have changed.
  struct Unknown {};
  // A window of elements reached.
  struct ElementRun {
    PositionRun reached;
  };
  // The storage's words the bits reached lie in, `count` from `first_word` on,
  // as three runs one after another. Until the write lands the first two are
  // the value plane and the unknown plane as they stood before it; once it
  // has, the three are the transitions of those words, the bits that moved,
  // rose and fell. A word a plane does not reach is clear. Bits lying in one
  // word need no buffer.
  struct BitWords {
    static constexpr std::size_t kBeforeValue = 0;
    static constexpr std::size_t kBeforeUnknown = 1;
    static constexpr std::size_t kMoved = 0;
    static constexpr std::size_t kRose = 1;
    static constexpr std::size_t kFell = 2;
    static constexpr std::size_t kRuns = 3;

    [[nodiscard]] auto WordsOf(std::size_t run) -> std::span<std::uint64_t>;
    [[nodiscard]] auto WordsOf(std::size_t run) const
        -> std::span<const std::uint64_t>;
    // Works out the transitions of the word `word` of the run, from what it
    // held before and the planes `value_after` and `unknown_after` it holds
    // now.
    void Classify(
        std::size_t word, std::uint64_t value_after,
        std::uint64_t unknown_after);
    // The bits of the word `word` of the run whose move is an event for a wait
    // on `edge` of them.
    [[nodiscard]] auto EventsIn(std::size_t word, support::EventEdge edge) const
        -> std::uint64_t;
    // The first bit at `at`, which lies within the bits reached, that moved as
    // an event for a wait on `edge` of it; none where no bit there did.
    [[nodiscard]] auto FirstEvent(PositionRun at, support::EventEdge edge) const
        -> std::optional<std::int64_t>;

    PositionRun reached;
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
  using Shape = std::variant<Unknown, ElementRun, BitWords, ReplacedValue>;

  explicit Change(Shape shape);

  Shape shape_;
};

}  // namespace lyra::runtime
