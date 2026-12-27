#pragma once

#include <algorithm>
#include <concepts>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <memory>
#include <optional>
#include <ranges>
#include <type_traits>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/laid_out_storage.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/storage_for.hpp"
#include "lyra/runtime/tail.hpp"
#include "lyra/runtime/takeover.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/value_storage_core.hpp"
#include "lyra/runtime/waits_reached.hpp"
#include "lyra/runtime/words_storage.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/region.hpp"
#include "lyra/value/concepts.hpp"
#include "lyra/value/container_class.hpp"
#include "lyra/value/container_lease.hpp"
#include "lyra/value/formation.hpp"
#include "lyra/value/frame_bound.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/kept_copy.hpp"
#include "lyra/value/small_box.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/value_witnesses_of.hpp"
#include "lyra/value/wide.hpp"

namespace lyra::runtime {

namespace detail {

// Whether `Container` is an array whose size changes at run time, and whether
// a write one past its last element appends one, each of which an array laid
// out by its type states by its kind.
template <typename Container>
concept ChangesSizeByKind = requires { Container::kKind; } &&
                            value::ChangesSizeAtRunTime(Container::kKind);
template <typename Container>
concept AppendsPastItsLastByKind = requires { Container::kKind; } &&
                                   value::AppendsPastItsLast(Container::kKind);
template <typename Container>
concept NamedByIndexByKind =
    requires { Container::kKind; } && value::NamedByIndex(Container::kKind);

}  // namespace detail

// An array whose size changes at run time -- a dynamic array, an associative
// array, a queue (LRM 7.5, 7.8, 7.10) -- and so moves and ends its elements
// while it lies where it is itself.
template <class T>
concept ResizableArray = detail::ChangesSizeByKind<T>;

// A value a wait reads by bit position (LRM 9.4.2): an integral value, of a
// type known where it is compiled or one held as its words at a width it was
// told. A write into one says which of its bits it reached and what they held
// before and after.
template <class T>
concept BitAddressed = value::IntegralValue<T> || value::HeldAsWords<T>;

// A bit-addressed value that is one word in each plane it carries.
template <class T>
concept HeldInOneWord = value::IntegralValue<T> && T::kWords == 1;

// A value whose own bytes, kept inline by whatever holds it, are all there is
// of it, so comparing two reads nothing beyond where each lies. A string, an
// aggregate laid out by its type and an integral value held as words can lie
// elsewhere and be any size.
template <class T>
concept ComparedInPlace =
    std::is_trivially_copyable_v<T> &&
    value::LiesInline(support::Layout{.size = sizeof(T), .align = alignof(T)});

// The bits of `storage` at `reached` kept as they stand before a write that
// reaches them, every bit of it where none are named.
template <BitAddressed T>
auto KeptBefore(
    const T& storage, std::optional<value::BitPositions> reached = std::nullopt)
    -> Change {
  if constexpr (HeldInOneWord<T>) {
    const auto read = storage.View();
    return Change::ReachingInWord(
        read.value[0], value::WordOrZero(read.unknown, 0),
        reached.value_or(value::BitPositions{.lsb = 0, .width = T::kWidth}));
  } else {
    const value::ConstIntegralView read = storage.View().AsDynamic();
    return Change::Reaching(
        read,
        reached.value_or(value::BitPositions{.lsb = 0, .width = read.width}));
  }
}

// The same bits of `storage` once the write has landed.
template <BitAddressed T>
void KeepAfter(Change& change, const T& storage) {
  if constexpr (HeldInOneWord<T>) {
    const auto read = storage.View();
    change.SetAfterInWord(read.value[0], value::WordOrZero(read.unknown, 0));
  } else {
    change.SetAfter(storage.View().AsDynamic());
  }
}

// What a write into part of an owner's storage writes through (LRM 11.5.1).
// The write reaches the owner's storage and lands its part there directly; the
// owner is told once, when the write is over, whether it changed. Five things
// that takes, named for the role rather than for either owner's vocabulary.
//
// `MutationStorage` is the storage itself, so a write reaches the part it
// names and disturbs nothing else. Two things follow: a write cannot lose one
// performed through another while it was open, and what writing one element
// costs does not scale with the size of the whole value.
//
// `Watched` is whether anything reads the answer. An observable cell no wait is
// enrolled on has no one to tell (LRM 4.3), so the write finds out nothing of
// what it changed; whether the owner keeps what it held is another question,
// which `WrittenPart` answers. A driver of a net that resolves always has its
// net, which resolves again only where the driver's own contribution moved (LRM
// 6.5); the one driver deciding a net has the waits enrolled on that net, as a
// variable has its own.
//
// `AfterModify` tells the owner the write changed it: which part of the
// owner's storage the write reached, what can be said about which bits of that
// part moved, and whether the open interval accumulated the write.
//
// `WatchedInside` is whether a wait on the owner watches a part inside the
// part of its storage the write reached. A write landing on several parts of
// that part at once -- a run of an array's elements -- then keeps the whole of
// it from before, so each such wait is told whether its own part changed.
//
// `WrittenPart` is where each modification the write makes is announced,
// immediately before it: the variable `MutationStorage` is a part of, at the
// path of that part, which keeps what the part held, for the open interval or
// for a sampled read, and answers whether the interval accumulated the
// modification. A net's driver announces nowhere: a net is resolved by the
// scheduler, never modified by an interval (LRM 10.3, 10.4).
//
// Each sink claims the contract with a `static_assert(MutationSink<...>)`
// beside its own definition, the way a value type claims its `lyra::value`
// concepts; the bracket's class takes the sink unconstrained, because a sink
// names the handle in its own partial-write entry's return type and checking
// the constraint there would depend on the sink being complete. What opening
// a write asks of a sink is asked where the write is opened, by which point
// the sink is complete.
struct WrittenPart;

template <class S>
concept MutationSink = requires(
    S sink, const PartPath& reached, const Change& change, bool accumulated) {
  typename S::ValueType;
  { sink.MutationStorage() } -> std::same_as<typename S::ValueType&>;
  { sink.Watched() } -> std::same_as<bool>;
  sink.AfterModify(reached, change, accumulated);
  { sink.WatchedInside(reached) } -> std::same_as<bool>;
  { sink.WrittenPart() } -> std::same_as<WrittenPart>;
};

// A sink a write is opened on by itself, which names storage it does not
// hold, so a write with nothing to consult keeps where the storage lies and
// no sink at all. One more thing that takes.
//
// `BeginPartialWrite` has whoever uses the owner told that it is about to
// change, and answers whether the write then has nothing to do but store:
// nothing reads what it did, the owner keeps nothing of what it held, and
// nothing holds its writes aside. It is the one thing every such write asks, so
// for an owner nobody was ever told of it is answered from what the owner holds
// without a call; a write it answers yes to keeps nothing, tells nothing and
// asks nothing else, and costs the steps to its part and the store.
//
// A sink that holds the storage it names -- a view of the contents a wrapper
// of a type the library is handed lends -- is made only once its opener has
// found the write has something to consult.
template <class S>
concept SinkNamingStorageElsewhere = requires(const S& sink) {
  { sink.MutationStorage() } -> std::same_as<typename S::ValueType&>;
  { sink.BeginPartialWrite() } -> std::same_as<bool>;
};

// A sink whose writes a procedural continuous assignment can override (LRM
// 10.6), which only a variable is. Three more things that takes.
//
// `OverridesWrites` is whether a write is overridden rather than going into
// the owner as it is: one is while an assignment shows at any of a variable's
// positions, or while what a release reestablished is still to be reevaluated.
//
// `OverriddenWriteStorage` is where an overridden write lands so that it is
// kept: what a variable driven continuously holds beneath the assignment
// covering it (LRM 10.6.2). Where there is none the write lands in a copy of
// the storage it keeps itself.
//
// `ApplyOverriddenWrite` is handed what such a write left when it is over, the
// whole value it landed in, for the owner to show at every position no
// assignment shows at.
template <class S>
concept OverridableSink =
    MutationSink<S> && requires(S sink, const typename S::ValueType& left) {
      { sink.OverridesWrites() } -> std::same_as<bool>;
      { sink.OverriddenWriteStorage() } -> std::same_as<typename S::ValueType*>;
      sink.ApplyOverriddenWrite(left);
    };

// The ordinal a position names an element at (LRM 7.4.5), whether it arrives
// as the position or as the ordinal read out of one.
[[nodiscard]] inline auto OrdinalOf(const value::Position& key)
    -> std::optional<std::int64_t> {
  return value::ReadPosition(key);
}
[[nodiscard]] inline auto OrdinalOf(std::optional<std::int64_t> key)
    -> std::optional<std::int64_t> {
  return key;
}

// The path a write reports of the one step to what `key` selects in a
// `Container`: the element at the ordinal the position names, or, in an
// associative array, the stop there (LRM 7.8), whatever type its index has.
template <typename Container, typename Key>
[[nodiscard]] auto StepTo(const Key& key) -> PartPath {
  if constexpr (detail::NamedByIndexByKind<Container>) {
    return PartPath::Written(support::PartStep::kAssocElement, std::nullopt);
  } else {
    return PartPath::Written(support::PartStep::kElement, OrdinalOf(key));
  }
}

// The same step as a reference keeps it (LRM 13.5.2). A reference to an
// element of an array whose size changes goes on naming that element while
// the array grows, shrinks or is replaced around it, where it becomes an
// outdated reference to an element the array no longer holds (LRM 13.5.2,
// 7.10.3). The position it was taken at says nothing of where the element is
// later, so its path stops at the array, inexact.
template <typename Container, typename Key>
[[nodiscard]] auto RetainedStepTo(const Key& key) -> PartPath {
  if constexpr (ResizableArray<Container>) {
    return PartPath::Inexact();
  } else {
    return StepTo<Container>(key);
  }
}

// The positions of an array of `size` elements that a slice of `count`
// elements from `start` writes: those it names that the array holds, an
// element past the last skipped (LRM 7.4.5, 7.6), so they cost the elements
// written however far the slice reaches. None where `start` names no position.
[[nodiscard]] auto PositionsASliceWrites(
    std::optional<std::int64_t> start, std::int64_t count, std::int64_t size)
    -> std::ranges::iota_view<std::int64_t, std::int64_t>;

// Whether a step into the element `key` names can change the shape of
// `container` and not only one element of it: the entry of an associative
// array a write makes (LRM 7.8.7), or the element a write just past a queue's
// last appends (LRM 7.10.1). What the container held before such a step is
// kept whole.
template <typename Container, typename Key>
[[nodiscard]] auto StepCanReshape(const Container& container, const Key& key)
    -> bool {
  if constexpr (detail::AppendsPastItsLastByKind<Container>) {
    return StepTo<Container>(key) ==
           PartPath::Element(static_cast<std::int64_t>(container.Count()));
  } else {
    return detail::NamedByIndexByKind<Container>;
  }
}

// What a step did to an array whose size changes where forming the element it
// names made it (LRM 7.8.7, 7.10.1): the new element is the only one that
// changed -- the one at `element`, or none in particular where it has no
// position.
struct ElementMade {
  std::optional<PositionRun> element;

  [[nodiscard]] auto ChangeMade() const -> Change {
    return Change::Elements(element);
  }
};

// What a step into an element did, which a write through it tells: the element
// was there already; the step names none, so what it reaches belongs to
// nothing (LRM 7.4.5); or forming the element made it.
struct ElementThere {};
struct ElementNowhere {};
using StepFormed = std::variant<ElementThere, ElementNowhere, ElementMade>;

// What the step `step` into an element did, which `formed` is the array's own
// account of: an element it made is the one `step` names, or none in
// particular where the step names no position (LRM 7.8.7).
[[nodiscard]] auto StepFormedAt(value::Formation formed, const PartPath& step)
    -> StepFormed;

template <class Sink>
class ScopedMutation;

class ConnectedObject;

template <value::LyraValue T>
class VariableRef;

template <value::LyraValue T>
class Var;

template <class HeldAs>
class Cell;

// The procedural continuous assignments a variable has been put under (LRM
// 10.6), as a write that knows neither the variable's type nor how it holds its
// value asks them: whether they override the write, and, of one that writes
// part of the variable, to take it where it lands.
class VariableTakeovers {
 public:
  VariableTakeovers();
  VariableTakeovers(const VariableTakeovers&) = delete;
  auto operator=(const VariableTakeovers&) -> VariableTakeovers& = delete;
  VariableTakeovers(VariableTakeovers&&) = delete;
  auto operator=(VariableTakeovers&&) -> VariableTakeovers& = delete;
  virtual ~VariableTakeovers();

  [[nodiscard]] virtual auto OverridesWrites() const -> bool = 0;

  // A write of part of the variable while they override its writes: `write`
  // lands it in the part where it lies, and the variable then shows each
  // takeover over what it holds again, telling whoever waits on it what moved.
  // A takeover may hold some of a part and not the rest (LRM 10.6.2), so the
  // write shows wherever none holds.
  virtual void WritePart(OwnedCall write) = 0;
};

// What every variable is whatever it holds: who is told of its changes, and
// what else decides the value it shows. A write that knows the variable only as
// this -- one through a reference to a part of it, which knows the part's type
// and not the variable's -- asks it everything it needs.
//
// One word says whether there is either. Where there is, each is asked at its
// own moment: whether a write reaches the value shown comes before the value is
// compared, since what a continuous driver gives beneath a takeover is kept,
// and shown once released, though it equals what the variable shows (LRM
// 10.6.2); who is told matters only where the value shown changes (LRM 4.3).
class VariableCell : public Observable {
 public:
  VariableCell(const VariableCell&) = delete;
  auto operator=(const VariableCell&) -> VariableCell& = delete;
  VariableCell(VariableCell&&) = delete;
  auto operator=(VariableCell&&) -> VariableCell& = delete;

  // Begins a write of part of the variable, once and before it changes
  // anything: each process using the variable is told, whatever the write then
  // finds, and what is left to consult is what the write itself changes.
  // Answers whether that is nothing, so the write only stores.
  [[nodiscard, gnu::always_inline]] auto BeginPartialWrite() -> bool {
    return Quiet() || (HasUsersToTell() && BeginPartialWriteTellingUsers());
  }
  // The same where a process using the variable is still to be told.
  [[nodiscard]] auto BeginPartialWriteTellingUsers() -> bool;

  // Written here rather than in the library's own source because writes ask
  // it, and for a variable nothing ever took over it is a test of one bit.
  [[nodiscard]] auto OverridesWrites() const -> bool {
    return EverTakenOver() && TakeoversBegun().OverridesWrites();
  }
  // A write of part of the variable, asked only where one overrides it.
  void WritePart(OwnedCall write);
  // Whether a write into the variable has anyone to tell what it did, a wait
  // enrolled here (LRM 4.3). A write a procedural continuous assignment
  // overrides lands aside, and the variable tells what changed once it is
  // handed what the write left (LRM 10.6), so the write has nothing to tell.
  [[nodiscard]] auto Watched() const -> bool;
  // Where a wait on the variable enrols: here, where every write to it is
  // told (LRM 9.4.2).
  [[nodiscard]] auto ReportsTo() const -> WatchedPlace;

 protected:
  VariableCell();
  ~VariableCell();
};

// The takeovers of a variable, over how it holds its value.
template <class HeldAs>
class CellTakeovers final : public VariableTakeovers {
 public:
  using Owned = typename HeldAs::Owned;

  CellTakeovers(Cell<HeldAs>& cell, TakePositionsOf<Owned> take_positions)
      : cell_(&cell), takeovers_(take_positions) {
  }
  CellTakeovers(const CellTakeovers&) = delete;
  auto operator=(const CellTakeovers&) -> CellTakeovers& = delete;
  CellTakeovers(CellTakeovers&&) = delete;
  auto operator=(CellTakeovers&&) -> CellTakeovers& = delete;
  ~CellTakeovers() override;

  [[nodiscard]] auto OverridesWrites() const -> bool override {
    return takeovers_.OverridesWrites();
  }

  void WritePart(OwnedCall write) override;

  [[nodiscard]] auto AsTyped() -> Takeovers<Owned>& {
    return takeovers_;
  }

 private:
  Cell<HeldAs>* cell_;
  Takeovers<Owned> takeovers_;
};

template <class HeldAs>
CellTakeovers<HeldAs>::~CellTakeovers() = default;

// Writes the whole of the value of `type` at `at` by `overwrite`, which assigns
// it a value it does not equal, and answers whether it then holds another value
// (LRM 4.3). It does wherever it takes on the value assigned; one that need not
// is kept aside and compared with after, which costs the value's size.
template <class Overwrite>
[[nodiscard]] auto OverwriteLaidOut(
    const value::ValueType& type, const void* at, Overwrite overwrite) -> bool {
  if (type.AdmitsEveryValue(at)) {
    overwrite();
    return true;
  }
  const value::KeptCopy before(type, at);
  overwrite();
  return !before.IsBitIdenticalTo(at);
}

// The same of what a cell's storage holds: bits, which take on whatever is
// assigned; a value of a type known where it is compiled; or one laid out by
// the type the storage is told.
template <class HeldAs, class Overwrite>
[[nodiscard]] auto OverwriteHeld(const HeldAs& held, Overwrite overwrite)
    -> bool {
  if constexpr (BitAddressed<std::remove_cvref_t<decltype(held.Get())>>) {
    overwrite();
    return true;
  } else {
    return OverwriteLaidOut(held.Type(), &held.Get(), overwrite);
  }
}
template <class Overwrite>
[[nodiscard]] auto OverwriteHeld(
    const LaidOutStorage& held, Overwrite overwrite) -> bool {
  return OverwriteLaidOut(held.Type(), held.Get(), overwrite);
}

// Replaces the whole of the value of `type` at `at` by `overwrite`, which
// assigns it a value it does not equal, and has `tell` tell its waits what
// changed, where anything did (LRM 4.3). Where `inside_watched` says a wait
// reads only part of it, the value replaced is kept aside until the waits are
// told, a large one never in this frame, so each is told whether its own part
// changed; and so it is where the value need not take on what it is assigned.
// That costs the value's size. Otherwise every wait reads the whole, which has
// changed whatever moved.
template <class Overwrite, class Tell>
void ReplaceLaidOut(
    const value::ValueType& type, const void* at, bool inside_watched,
    Overwrite overwrite, Tell tell) {
  if (!inside_watched && type.AdmitsEveryValue(at)) {
    overwrite();
    tell(Change::Whole());
    return;
  }
  const value::KeptCopy before(type, at);
  overwrite();
  if (const std::optional<Change> change =
          Change::Between(type, before.Bytes(), at)) {
    tell(*change);
  }
}

// The same of a value of a type known where this is compiled. Bits take on
// whatever is assigned, and what is kept of them is their words from before, so
// a wait reading bits the new value leaves as they were is not visited.
template <class T, class Overwrite, class Tell>
void ReplaceWhole(
    const T& storage, bool inside_watched, Overwrite overwrite, Tell tell) {
  if constexpr (BitAddressed<T>) {
    if (!inside_watched) {
      overwrite();
      tell(Change::Whole());
      return;
    }
    Change change = KeptBefore(storage);
    overwrite();
    KeepAfter(change, storage);
    tell(change);
  } else {
    ReplaceLaidOut(
        value::TypeOfPart<T>(), &storage, inside_watched, overwrite, tell);
  }
}

// The same of what a cell's storage holds: a value of a type known where it is
// compiled, or one laid out by the type the storage is told.
template <class HeldAs, class Overwrite, class Tell>
void ReplaceHeld(
    const HeldAs& held, bool inside_watched, Overwrite overwrite, Tell tell) {
  ReplaceWhole(held.Get(), inside_watched, overwrite, tell);
}
template <class Overwrite, class Tell>
void ReplaceHeld(
    const LaidOutStorage& held, bool inside_watched, Overwrite overwrite,
    Tell tell) {
  ReplaceLaidOut(held.Type(), held.Get(), inside_watched, overwrite, tell);
}

// A variable (LRM 6.8) as the library keeps one: what every variable is,
// followed by the storage of its value. That storage is the cell's last part,
// so a value whose size the library is told lies at the cell's tail. Every
// write a variable takes follows one protocol whatever it holds, which is
// written here once; what depends on the value is asked of the storage.
template <class HeldAs>
class Cell : public VariableCell {
 public:
  // A value of the cell's type that the cell keeps for itself: what an
  // overridden write lands in, what a takeover holds.
  using Owned = typename HeldAs::Owned;

  Cell(const Cell&) = delete;
  auto operator=(const Cell&) -> Cell& = delete;
  Cell(Cell&&) = delete;
  auto operator=(Cell&&) -> Cell& = delete;

  // Commits a whole-variable write and, on a real change (LRM 4.3 update
  // event), wakes whoever waits. Whatever that asks of the engine is asked of
  // the ambient one: it has the standing of a stack pointer, so a store does
  // not carry it.
  //
  // A procedural continuous assignment overrides the procedural writes a cell
  // takes on its own at the positions it holds (LRM 10.6), so while one is in
  // effect the value arriving here is overridden there.
  void Set(const Owned& new_val);

  // The same write of what another cell of this storage holds.
  void SetFrom(const Cell& other) {
    WriteBy(
        [&] { return storage_.IsBitIdentical(other.storage_); },
        [&] { storage_.Assign(other.storage_); },
        [&] { ApplyOverriddenWrite(other.storage_.AsOwned()); });
  }

  // The same write of the value lying at `bytes` as a reference names one,
  // which the cell compares with and takes into the storage it has.
  void SetBytes(const void* bytes) {
    WriteBy(
        [&] { return storage_.IsBitIdenticalTo(bytes); },
        [&] { storage_.AssignBytes(bytes); },
        [&] { ApplyOverriddenWriteBytes(bytes); });
  }

  // A whole value a procedural continuous assignment overrode, having
  // arrived while one is in effect (LRM 10.6): what a continuous driver
  // produced is kept beneath the takeovers, and the cell shows it at every
  // position no takeover shows at, which is the whole of a write where nothing
  // drives the cell continuously. A write of part of the cell arrives here as
  // the whole value it left. Kept out of line, so that a write nothing
  // overrides stays small enough to be folded into whatever writes.
  [[gnu::noinline]] void ApplyOverriddenWrite(const Owned& written);

  // The same of the value lying at `bytes` as a reference names one.
  void ApplyOverriddenWriteBytes(const void* bytes) {
    ApplyOverriddenWrite(storage_.ToOwned(bytes));
  }

  // Starts a procedural continuous assignment at `level` over the `count`
  // positions from `first` of the cell's value, as its type numbers them,
  // superseding whatever was driving them at that level, and answers with the
  // generation its evaluation carries (LRM 10.6). `take_positions` is how the
  // takeover shows what it holds: a type the library is compiled with needs
  // none handed, and any other has to be.
  auto BeginTakeover(
      std::int64_t level, std::int64_t first, std::int64_t count,
      base::SourceLocation at, TakePositionsOf<Owned> take_positions = {})
      -> std::int64_t;

  // States what the takeover at `level` has evaluated to, as a value of the
  // cell's type of which the positions it holds are read. It reaches the cell
  // only where no higher level covers it, and is recorded either way so that
  // ending the level above it needs nobody to recompute. Answers whether the
  // evaluation offering the value still holds any position, which is how an
  // evaluation superseded by a later takeover, or ended by a `deassign` or
  // `release`, learns to stop.
  auto DriveTakeover(
      std::int64_t level, std::int64_t generation, const Owned& new_val,
      base::SourceLocation at) -> bool;

  // The same of a value handed as its bytes, laid out as what the cell holds
  // is.
  auto DriveTakeoverBytes(
      std::int64_t level, std::int64_t generation, const void* bytes,
      base::SourceLocation at) -> bool
    requires requires(const HeldAs& held) {
      { held.ToOwned(bytes) } -> std::same_as<Owned>;
    };

  // Ends the procedural continuous assignment at `level` over the `count`
  // positions from `first`, and does nothing where none at that level holds
  // any of them (LRM 10.6.2). Where a lower takeover or a continuous driver
  // lies beneath, it is reestablished, and each position released shows what
  // it holds once its reevaluation runs; any other variable is left exactly as
  // it stands, which is what a released variable keeps.
  void EndTakeover(
      std::int64_t level, std::int64_t first, std::int64_t count,
      base::SourceLocation at);

  // Whether a procedural continuous assignment holds any position of the cell.
  [[nodiscard]] auto TakenOver() const -> bool;

  // Where a write a procedural continuous assignment overrides lands so that
  // it is kept: what the cell's continuous driver last produced, held beneath
  // the assignment. None where nothing drives the cell continuously, or
  // nothing covers it.
  [[nodiscard]] auto OverriddenWriteStorage() const -> Owned* {
    Takeovers<Owned>* const takeovers = ExistingTakeovers();
    return takeovers == nullptr ? nullptr : takeovers->Beneath();
  }

  // The type of the value the cell holds.
  [[nodiscard]] auto Type() const -> const value::ValueType& {
    return storage_.Type();
  }

  // How the value is held, which says how wide it is or its type.
  [[nodiscard]] auto HeldStorage() const -> const HeldAs& {
    return storage_;
  }

  // Has the cell answer for what it held in the Preponed region of each time
  // slot from now on (LRM 16.5.1).
  void ArmSampling() {
    Observable::ArmSampling(storage_.Type(), WhereHeld(storage_));
  }

  // Where what the cell held in the Preponed region of the current time slot
  // lies -- its value before anything in that slot ran (LRM 4.4.2.1, 16.5.1)
  // -- laid out as the cell holds its value. A static variable's default
  // sampled value is the value its declaration assigns, which the declaration
  // writes without a modification keeping anything, so a cell armed before or
  // after it answers that value at time zero. Asked only of an armed cell.
  [[nodiscard]] auto SampledAt(base::SourceLocation at) -> const void* {
    const base::SourceLocationScope bound(at);
    return this->Preponed(WhereHeld(storage_));
  }

  // Tells whoever waits on the part of the cell at `reached`, on what that part
  // lies in or on what lies in it that a write changed it (LRM 4.3), passing
  // over a wait on the part whose bits `change` shows the write left alone, and
  // a per-interval observer where the open interval accumulated the write.
  void AfterModify(
      const PartPath& reached, const Change& change, bool accumulated) {
    current_runtime().WakeParkedOn(*this, reached, change, accumulated);
  }

 protected:
  Cell()
    requires std::default_initializable<HeldAs>;
  // A storage built from `args`: told what it holds, or given the value.
  template <class... Args>
  explicit Cell(const Args&... args) : storage_(args...) {
  }
  ~Cell();

  [[nodiscard]] auto Held() -> HeldAs& {
    return storage_;
  }

 private:
  // The takeovers over the cell read and write the storage they are over.
  friend class CellTakeovers<HeldAs>;

  // What the takeovers over the cell show, which reaches its storage whatever
  // overrides a write.
  void Store(const Owned& new_val) {
    ShowObserved(
        [&] { return storage_.IsBitIdentical(new_val); },
        [&] { storage_.Assign(new_val); });
  }

  // A write arriving from outside the cell, over however the value is held:
  // `already_held` answers whether the cell holds the same bits, `overwrite`
  // replaces what it holds, and `overridden` lands the write aside where a
  // procedural continuous assignment overrides it (LRM 10.6). A cell that is
  // quiet is asked nothing else, and whether one was ever begun is all nearly
  // every other is asked of that, so the write is small enough to be made where
  // it is written.
  template <class AlreadyHeld, class Overwrite, class Overridden>
  void WriteBy(
      AlreadyHeld already_held, Overwrite overwrite, Overridden overridden) {
    if (this->Quiet()) {
      overwrite();
      return;
    }
    if (this->EverTakenOver()) [[unlikely]] {
      WriteAskingTakeovers(already_held, overwrite, overridden);
      return;
    }
    ShowObserved(already_held, overwrite);
  }
  template <class AlreadyHeld, class Overwrite, class Overridden>
  [[gnu::noinline]] void WriteAskingTakeovers(
      AlreadyHeld already_held, Overwrite overwrite, Overridden overridden) {
    if (OverridesWrites()) {
      overridden();
      return;
    }
    ShowObserved(already_held, overwrite);
  }

  // Has a cell something observes show another value, telling whoever is told
  // of a change.
  template <class AlreadyHeld, class Overwrite>
  [[gnu::always_inline]] void ShowObserved(
      AlreadyHeld already_held, Overwrite overwrite) {
    this->template StoreObserved<ComparedInPlace<Owned>>(
        already_held, overwrite,
        [&] { return OverwriteHeld(storage_, overwrite); },
        [&] { ReplaceAndTell(overwrite); });
  }

  // The store of a value known to differ, where telling takes more than
  // placing waits in a queue. No copy of the value replaced is kept, except the
  // old words a packed value's moved bits are found from and the old value
  // where a wait watches a part inside it or where what is held need not become
  // the value arriving. Each call it makes is its last, so it saves nothing.
  template <class Overwrite>
  [[gnu::noinline]] void ReplaceAndTell(Overwrite overwrite) {
    if (this->HasUsersToTell()) {
      ReplaceAndTellUsersFirst(overwrite);
      return;
    }
    if (!this->HasObserverRecord()) {
      if (OverwriteHeld(storage_, overwrite) && !this->Quiet()) {
        this->WakeReachedAlone();
      }
      return;
    }
    if (this->EveryWaitReadsTheWhole()) {
      this->BeforeModifyPreponed(PartPath{});
      if (OverwriteHeld(storage_, overwrite)) {
        this->WakeEveryWait(current_runtime());
      }
      return;
    }
    StoreToldWhatChanged(overwrite);
  }

  // The same where a process using the cell is told first, which leaves none to
  // tell.
  template <class Overwrite>
  [[gnu::noinline]] void ReplaceAndTellUsersFirst(Overwrite overwrite) {
    this->BeforeActedOn();
    ReplaceAndTell(overwrite);
  }

  // The same where a wait is told what changed: one reads only some of the
  // value, or watches a part inside it, or is told per interval. Kept apart
  // from the store every other wait hears, which then holds nothing of what
  // working out a change needs.
  template <class Overwrite>
  [[gnu::noinline]] void StoreToldWhatChanged(Overwrite overwrite) {
    const bool accumulated = this->BeforeModify(
        PartPath{},
        [&](EffectStorage& into) { return NewOriginalOf(into, storage_); });
    ReplaceHeld(
        storage_, this->WatchedInside(PartPath{}), overwrite,
        [&](const Change& change) {
          AfterModify(PartPath{}, change, accumulated);
        });
  }

  // Shows what a release reestablished, as its reevaluation (LRM 10.6.2).
  void Reevaluate();

  // Has the takeover at `level` record what it evaluated to, and shows
  // whatever the highest level holding each position then holds there.
  auto RecordTakeover(
      std::int64_t level, std::int64_t generation, const Owned& evaluated)
      -> bool;

  // The takeovers over the cell, none where none was ever begun. This cell is
  // the only thing that makes them, so they are always over its own storage.
  [[nodiscard]] auto ExistingTakeovers() const -> Takeovers<Owned>* {
    if (!this->EverTakenOver()) {
      return nullptr;
    }
    return &static_cast<CellTakeovers<HeldAs>&>(this->TakeoversBegun())
                .AsTyped();
  }

  // Comes last, so that a value whose size the library is told follows it.
  HeldAs storage_;
};

// A variable of a type known where it is compiled: the cell holding the value
// itself. What the language's own operations ask of it -- the value, the
// storage a write descends into, the write a declaration makes -- is typed by
// the value.
template <value::LyraValue T>
class Var final : public Cell<ValueStorageCore<T>> {
 public:
  // A variable of a value its type builds from nothing; a container's is
  // built only from its type, below. Generated code compiled apart from the
  // library calls this one by the name its own compiler gives it, so it
  // carries no constraint, which some compilers make part of that name.
  Var();
  // A variable holding the value `T` builds from `args` from the moment it
  // exists: a container's type, or a value to begin as.
  template <class... Args>
  explicit Var(const Args&... args);
  Var(const Var&) = delete;
  auto operator=(const Var&) -> Var& = delete;
  Var(Var&&) = delete;
  auto operator=(Var&&) -> Var& = delete;
  ~Var();

  [[nodiscard]] auto Get() const noexcept -> const T& {
    return this->HeldStorage().Get();
  }
  [[nodiscard]] auto Storage() noexcept -> T& {
    return this->Held().Storage();
  }
  // The value the variable held in the Preponed region of the current time
  // slot (LRM 4.4.2.1, 16.5.1).
  [[nodiscard]] auto SampledGet(base::SourceLocation at) -> const T& {
    return *static_cast<const T*>(this->SampledAt(at));
  }
  // The write a declaration makes, which may run more than once: a declaration
  // reached again begins a fresh variable in the one storage, over the value
  // the storage has held since it was built. A variable keeps through every
  // later write what its declaration fixed, as a queue does its bound (LRM
  // 7.10.5), so this begins a value rather than assigning to the one there.
  void Initialize(const T& prototype) {
    this->Held().Emplace(prototype);
  }

  // Opens a write into the cell for the full-expression that writes. The cell's
  // own storage is designated within it, the steps into parts are taken from
  // there, and the write lands where they are dereferenced, so a part is
  // written in the cell as it lies and the cell is told once whether it
  // changed. The write is non-copyable and non-movable, so keeping it past the
  // statement is rejected at compile time.
  auto Mutate() -> ScopedMutation<VariableRef<T>>;
};

// A variable whose value lies after it, held as `HeldAs` holds it -- the
// words of an integral value wider than a word, or a tuple, a union or a
// fixed-size unpacked array laid out by its type -- told its width or type
// where it is built. Generated code knows the type and reads and writes the
// value as its bytes, so that is all this answers with.
template <class HeldAs>
class TailCell final : public Cell<HeldAs> {
 public:
  template <class Told>
  explicit TailCell(const Told& told);
  TailCell(const TailCell&) = delete;
  auto operator=(const TailCell&) -> TailCell& = delete;
  TailCell(TailCell&&) = delete;
  auto operator=(TailCell&&) -> TailCell& = delete;
  ~TailCell();

  // The write a declaration makes, which may run more than once and begins a
  // value rather than assigning to the one there.
  void Initialize(const void* bytes) {
    this->Held().EmplaceBytes(bytes);
  }

  [[nodiscard]] auto Bytes() const -> void* {
    return this->HeldStorage().Bytes();
  }

  // What the cell held in the Preponed region of the current time slot (LRM
  // 4.4.2.1, 16.5.1), where it lies.
  [[nodiscard]] auto SampledBytes(base::SourceLocation at) -> const void* {
    return this->SampledAt(at);
  }
};

// The cell a variable of `T` is.
template <class T>
struct VariableOf {
  using Type = Var<T>;
};
template <DynamicallySized T>
struct VariableOf<T> {
  using Type = TailCell<typename StorageFor<T>::Type>;
};

// A variable the library makes for itself -- a force's storage, a cell a
// branch outlives its block for -- of a value held as `HeldAs` holds one,
// told `told`, in storage of the size such a cell takes.
template <class HeldAs, class Told>
auto MakeTailCell(const Told& told) -> std::shared_ptr<TailCell<HeldAs>> {
  return MakeWithTail<TailCell<HeldAs>>(HeldAs::ValueLayoutFor(told), told);
}

// A variable the library makes for itself of the type `held` holds a value of.
template <value::LyraValue T>
auto MakeCellLike(const ValueStorageCore<T>& held) -> std::shared_ptr<Var<T>> {
  return std::make_shared<Var<T>>(held.Get());
}
template <value::StateDomain kDomain>
auto MakeCellLike(const WordsStorage<kDomain>& held)
    -> std::shared_ptr<TailCell<WordsStorage<kDomain>>> {
  return MakeTailCell<WordsStorage<kDomain>>(held.Width());
}
inline auto MakeCellLike(const LaidOutStorage& held)
    -> std::shared_ptr<TailCell<LaidOutStorage>> {
  return MakeTailCell<LaidOutStorage>(held.Held());
}

// What became of a part between `before` and `now`: the bits that moved where
// it is a packed value, so a wait reading only bits that moved back is passed
// over, the two values otherwise, so a wait on a part inside it is told what
// became of that part, and none where it is as it was. Both have to stay where
// they are until the change has been told.
template <class Part>
  requires value::LyraValue<Part> || BitAddressed<Part>
[[nodiscard]] auto ChangeBetween(const Part& before, const Part& now)
    -> std::optional<Change> {
  if constexpr (BitAddressed<Part>) {
    Change change = KeptBefore(before);
    KeepAfter(change, now);
    if (change.Unmoved()) {
      return std::nullopt;
    }
    return change;
  } else {
    return Change::Between(value::TypeOfPart<Part>(), &before, &now);
  }
}

// What a write keeps of the part it lands on, to tell afterwards what it did
// to it: a copy, compared with what the part holds once the write lands. The
// write lies in the frame of whatever writes, so the copy is kept as a frame
// keeps a value aside.
template <class Part>
class WriteOriginal {
 public:
  explicit WriteOriginal(const Part& part);
  WriteOriginal(const WriteOriginal&) = delete;
  auto operator=(const WriteOriginal&) -> WriteOriginal& = delete;
  WriteOriginal(WriteOriginal&&) = delete;
  auto operator=(WriteOriginal&&) -> WriteOriginal& = delete;
  ~WriteOriginal();

  // What the write did to `part`, none where it left it as it was.
  [[nodiscard]] auto ChangeTo(const Part& part) -> std::optional<Change>;

 private:
  value::SmallBox<Part> before_;
};

template <class Part>
WriteOriginal<Part>::WriteOriginal(const Part& part) : before_(part) {
}

template <class Part>
WriteOriginal<Part>::~WriteOriginal() = default;

template <class Part>
auto WriteOriginal<Part>::ChangeTo(const Part& part) -> std::optional<Change> {
  return ChangeBetween(*before_, part);
}

// A bit-addressed part keeps only the words it lies in, as a change reaching
// its bits, so a wait is compared on them by position. Some of a bit-addressed
// value's bits are a part a write lands on as well, kept as the words of the
// value they lie in.
template <BitAddressed Part>
class WriteOriginal<Part> {
 public:
  explicit WriteOriginal(const Part& part) : reached_(KeptBefore(part)) {
  }
  WriteOriginal(const Part& storage, value::BitPositions reached)
      : reached_(KeptBefore(storage, reached)) {
  }

  [[nodiscard]] auto ChangeTo(const Part& part) -> std::optional<Change> {
    KeepAfter(reached_, part);
    if (reached_.Unmoved()) {
      return std::nullopt;
    }
    return reached_;
  }

 private:
  Change reached_;
};

// Puts the value laid out by `type` at `kept` into `live`, and keeps what
// `live` held instead.
void ExchangeLaidOut(const value::ValueType& type, void* live, void* kept);

// A part's original, kept as the value it is: a copy, compared with the part it
// was copied from or exchanged with it. The part is one a variable reaches by
// steps that fix where it lies -- the variable itself, a member, an element of
// a fixed-size array, an array whose size changes taken whole -- so it lies
// where it is for as long as the place does.
template <value::LyraValue Part>
class ValueOriginal final : public PartOriginal {
 public:
  explicit ValueOriginal(Part& live) : live_(&live), before_(live) {
  }

  [[nodiscard]] auto Changed() -> std::optional<Change> override {
    return ChangeBetween(*before_, *live_);
  }

  void Exchange() override {
    // The part's type decides how large the value held between the two moves
    // is, so it is held where a large one is outside this frame.
    value::SmallBox<Part> held(std::move(*live_));
    *live_ = std::move(*before_);
    *before_ = std::move(*held);
  }

 private:
  Part* live_;
  value::SmallBox<Part> before_;
};

// The same of an integral value wider than a word where it lies, named by a
// view of its words: what is kept is a copy of the words, since a copy of the
// view would name the part itself.
template <value::HeldAsWords Wide>
class WordsOriginal final : public PartOriginal {
 public:
  explicit WordsOriginal(Wide live) : live_(live), before_(live.ByteSize()) {
    std::memcpy(before_.data(), live_.bytes, before_.size());
  }

  [[nodiscard]] auto Changed() -> std::optional<Change> override {
    return ChangeBetween(
        Wide{.bytes = before_.data(), .width = live_.width}, live_);
  }

  void Exchange() override {
    std::swap_ranges(
        before_.begin(), before_.end(), static_cast<std::byte*>(live_.bytes));
  }

 private:
  Wide live_;
  std::vector<std::byte> before_;
};

// The same of a value laid out by a type the library is handed, which is its
// bytes where it lies.
class LaidOutOriginal final : public PartOriginal {
 public:
  LaidOutOriginal(const value::ValueType& type, void* live)
      : type_(&type), live_(live), before_(type, live) {
  }

  [[nodiscard]] auto Changed() -> std::optional<Change> override {
    return Change::Between(*type_, before_.Bytes(), live_);
  }

  void Exchange() override {
    ExchangeLaidOut(*type_, live_, before_.Bytes());
  }

 private:
  const value::ValueType* type_;
  void* live_;
  value::KeptCopy before_;
};

// The original each kind of storage keeps of the whole value it holds, in
// bytes `into` hands out.
template <value::LyraValue T>
auto NewOriginalOf(EffectStorage& into, ValueStorageCore<T>& storage)
    -> OwnedOriginal {
  return NewOriginal<ValueOriginal<T>>(into, storage.Storage());
}
template <value::StateDomain kDomain>
auto NewOriginalOf(EffectStorage& into, WordsStorage<kDomain>& storage)
    -> OwnedOriginal {
  return NewOriginal<WordsOriginal<value::WideAt<kDomain>>>(
      into, storage.Get());
}
inline auto NewOriginalOf(EffectStorage& into, LaidOutStorage& storage)
    -> OwnedOriginal {
  return NewOriginal<LaidOutOriginal>(into, storage.Type(), storage.Bytes());
}

// Where each kind of storage holds the whole value, which a sampled read of
// the whole storage names.
template <value::LyraValue T>
auto WhereHeld(const ValueStorageCore<T>& storage) -> const void* {
  return &storage.Get();
}
template <value::StateDomain kDomain>
auto WhereHeld(const WordsStorage<kDomain>& storage) -> const void* {
  return storage.Get().bytes;
}
inline auto WhereHeld(const LaidOutStorage& storage) -> const void* {
  return storage.Get();
}

// Writes `value` into storage a reference names, at the representation the
// storage already has; the first write into a value represented at run time
// that nothing has written yet is the one that gives it one, as a local's
// declaration does.
template <value::LyraValue T>
void StoreInto(T& storage, const T& value) {
  if constexpr (RepresentedAtRunTime<T>) {
    if (!storage.IsUninitialized() && !storage.SameRepresentation(value)) {
      throw InternalError(
          "StoreInto: a value's representation does not match the storage a "
          "reference names; a required conversion was not emitted");
    }
  }
  storage = value;
}

// What a net keeps of itself, once, for the references to its own value: where
// its waits are told, what a write to it lands in, which is the net, and the
// net as a drive the run carries asks who writes the value. What a driver of a
// resolved net writes is positions of physical nets, which every name reaching
// them shows (LRM 23.3.3.7, 10.11), so the net is named as one that answers for
// them; one with no resolution is decided by its one driver and joined to
// nothing (LRM 6.6.7), so it is named as the place it reports.
struct NetHolding {
  Observable* reports_to;
  WrittenStorage written_to;
  ConnectedObject* connected;
  // Arms the net, which `reports_to` is, to answer for the sampled value of
  // its own value, whose default is the type's (LRM 16.5.1, 6.8 Table 6-7)
  // whatever the net showed before time zero.
  void (*arm_sampling)(Observable& net);
};

// The value a net shows of its own, held by that net (LRM 6.5). Only the net
// changes it -- resolving, taking its one driver's value, or a forced one --
// and the net tells its own waits when it does, so a wait reached through a
// reference to it enrols on the net, and a write through one never happens.
// One word: what the net keeps of itself for its references says the rest.
struct HeldByNet {
  const NetHolding* holding;
};

// A variable something may wait on, and how to arm it to answer for its
// sampled value (LRM 16.5.1), which only the cell's own storage knows the type
// of: a reference to a part of it knows the part's type and not the
// variable's, so the reference carries the cell's own arming beside it, as a
// trait object carries its table beside its data.
struct HeldByVariable {
  VariableCell* cell;
  void (*arm_sampling)(VariableCell& cell);
};

// What holds the storage a reference names, which is what a write through the
// reference is a write of (LRM 13.5.2): a variable something may wait on, the
// object a class property belongs to (LRM 9.4.2), a net, which nothing writes
// through a reference, or nothing anyone is told about -- a variable of a
// function, which nothing can wait on (LRM 13.4.4), and an element an index
// named none of.
using StorageHolder =
    std::variant<std::monostate, HeldByVariable, GcObject*, HeldByNet>;

// A reference in a form that names no type: where a value lies, and what holds
// that storage. What a reference does that does not depend on the type of the
// value it names is done here, once, for every reference whichever side holds
// it.
struct ErasedReference {
  StorageHolder holder;
  void* storage = nullptr;
  // The member of a scope this reference was bound into, where it was: one
  // standing for a variable a continuous assignment drives (LRM 10.3.2,
  // 23.3.3). The member is what a force acts on (LRM 10.6.2), and a copy of
  // the reference -- one handed on to a child's port, a `ref` port bound to
  // it, one a wait was built from -- still says which member it is a copy of.
  // None for a reference bound into no member.
  ErasedReference* member = nullptr;
  // Which part of what holds it the storage is: the path the reference was
  // formed by, from the whole.
  PartPath path{};
  // Whether the storage is the whole of a variable, which is when the
  // reference stands for the variable itself. Only where the reference is
  // formed can say so: a part can lie at the address its whole does.
  bool whole = false;

  // Whether the reference says which part of what holds it it names: the
  // whole, or a part by the path it was formed by. One formed by no path,
  // naming storage an object holds or storage nothing is told about, says
  // neither, so a write through it keeps nothing.
  [[nodiscard]] auto NamesItsPart() const -> bool {
    return whole || !path.IsWhole();
  }

  // Whether a write through the reference has nothing to do but store, as what
  // holds the storage answers it: storage nothing holds always has. Every
  // write through a reference asks it first, so it is written here and forced
  // inline, each holder's answer included, leaving a unit nothing of it to
  // compile again; for what nearly every write reaches it is a test or two.
  [[nodiscard, gnu::always_inline]] auto Quiet() const -> bool {
    return std::visit(
        Overloaded{
            [] [[gnu::always_inline]] (std::monostate) { return true; },
            [] [[gnu::always_inline]] (const HeldByVariable& variable) {
              return variable.cell->Quiet();
            },
            [] [[gnu::always_inline]] (const GcObject* object) {
              return object->Quiet();
            },
            [] [[gnu::always_inline]] (const HeldByNet& net) {
              return net.holding->reports_to->Quiet();
            }},
        holder);
  }

  // Begins a write of part of what the reference names, as what holds the
  // storage begins one, and answers whether the write only stores.
  [[nodiscard, gnu::always_inline]] auto BeginPartialWrite() const -> bool {
    return Quiet() || BeginWatchedPartialWrite();
  }

  // The rest are defined in the library's own source: none depends on the type
  // of the value the reference names, and none is asked by a write that has
  // nothing to do but store.

  // The same of a reference that is not quiet.
  [[nodiscard]] auto BeginWatchedPartialWrite() const -> bool;

  // What holds the storage is about to be changed, so each process using it is
  // told while it holds what it held.
  void BeforeActedOn() const;

  // Whether a write through the reference is overridden rather than landing
  // where it names. Only a variable can be put under a procedural continuous
  // assignment (LRM 10.6).
  [[nodiscard]] auto OverridesWrites() const -> bool;

  // Whether a write through the reference has anyone to tell what it did.
  [[nodiscard]] auto Watched() const -> bool;

  // Tells whoever waits on what holds the storage that a write through the
  // reference changed the part at `within` of what the reference names (LRM
  // 4.3), `change` saying what it did to that part and `accumulated` whether
  // the open interval accumulated the write. A wait on an object reevaluates
  // the expression that reached it, which decides whether the write was an
  // event, so it is told nothing about what moved.
  void AfterModify(
      const PartPath& within, const Change& change, bool accumulated) const;

  // Whether a wait on the variable watches a part inside the part `within`
  // leads to from the part the reference names, which a write replacing that
  // part keeps what it replaced for. Only a variable's waits are told which
  // part a write changed.
  [[nodiscard]] auto WatchedInside(const PartPath& within) const -> bool;

  // A step can form what it reaches, which is a write into the variable, so
  // the variable admits it first.
  void AdmitStep() const;

  // What a wait on the storage enrols on: what `Report` tells, which is the
  // variable or the object's event source. Storage that belongs to nothing
  // answers with none, since no write to it is ever told.
  [[nodiscard]] auto ReportsTo() const -> Observable*;

  // Visits each list of waits a change of the part at `within`, from the part
  // the reference names, reaches where what holds the storage tells its waits,
  // as one telling only that the part may have changed visits them.
  void ForEachWaitListReachedBy(
      const VariablePart& within,
      base::FunctionRef<void(WaitsReached)> visit) const;

  // The storage a write through the reference lands in, as the design names
  // it: none where nothing is told about the storage, the place that reports
  // it, or the net, by the name the reference was bound to, wherever its member
  // is bound later.
  [[nodiscard]] auto WrittenTo() const -> WrittenStorage;

  // States that something drives the storage continuously (LRM 10.3), which
  // is what decides what a variable shows once nothing overrides it (LRM
  // 10.6.2). Only a variable is ever overridden, so storage nothing holds, and
  // an object's, have nothing to be told.
  void DriveContinuously() const;

  // Lands a write of the part this reference names, which `write` makes where
  // the part lies, in the variable a procedural continuous assignment
  // overrides (LRM 10.6.2), which then shows each takeover over what it holds
  // again. Only a variable is ever overridden.
  void WritePart(OwnedCall write) const;

  // Arms what holds the storage to answer for the sampled value of what it
  // holds (LRM 16.5.1): a variable, or a net, which arms its own value. Storage
  // nothing holds answers its current value, and an object answers for each
  // property its class's bodies read the sampled value of from the moment it
  // is made.
  void ArmSampling() const;

  // Where what the reference named held in the Preponed region of the current
  // time slot lies (LRM 4.4.2.1, 16.5.1), laid out as that storage is, until
  // the slot ends. What holds the storage it names now answers, for a member
  // moved in the slot too, and storage nothing holds answers where it lies.
  // Asked only of a reference whose holder something armed.
  [[nodiscard]] auto Preponed() const -> const void*;

  // The reference to a part of what this one names, at `storage`, reached by
  // the further steps `within` and which forming did `formed` to. The part has
  // the same holder, which is told at once where forming it made it -- an
  // associative entry made by being bound (LRM 7.8.7) -- `accumulated` saying
  // whether the open interval accumulated that. A step naming no element names
  // storage that belongs to nothing (LRM 7.4.5).
  [[nodiscard]] auto Part(
      void* storage, const StepFormed& formed, const PartPath& within,
      bool accumulated) const -> ErasedReference;
};

// Where a write announces each modification it makes, immediately before it
// (LRM 9.2.2.2, 16.5.1): the place that is told of the write, and the path of
// what the write names within that place, or the object whose property the
// write names, which keeps what it keeps of its properties as a whole. Neither
// where the write modifies nothing anyone keeps an original of.
struct WrittenPart {
  Observable* place = nullptr;
  PartPath path{};
  GcObject* object = nullptr;

  // Whether a modification keeps an original of what it modifies. Asked by
  // every write with something to consult as it opens.
  [[nodiscard]] auto KeepsOriginals() const -> bool {
    return (place != nullptr && place->KeepsOriginals()) || object != nullptr;
  }

  // Announces that the part `within` of what the write names, which `copy`
  // copies, is about to be modified, and answers whether the open interval
  // accumulated the modification, which only a variable's can.
  template <class Copy>
  [[nodiscard]] auto BeforeModify(const PartPath& within, Copy copy) const
      -> bool {
    if (object != nullptr) {
      object->BeforeWrite();
    }
    return place != nullptr && place->BeforeModify(path.Join(within), copy);
  }

  // The same of the bits `bits` of the integral value the part `within` is,
  // whose words `live` names.
  [[nodiscard]] auto BeforeModifyBits(
      const PartPath& within, value::IntegralView live,
      value::BitPositions bits) const -> bool;
};

// Where a write through `lent` announces its modifications: the variable it
// names a part of, where it says which part.
[[nodiscard]] auto WrittenPartThrough(const ErasedReference& lent)
    -> WrittenPart;

// What keeps storage a call binds by reference in existence until the call
// returns, whatever the program does meanwhile (LRM 13.5.2, 8.29): a share of
// the object a property lies in, or a lease on the element, or the generation
// of elements, a container keeps it in. A binding takes one for each such
// thing its reference reaches through; one taken where an index names no
// element holds nothing.
class StorageLease {
 public:
  StorageLease() = default;
  explicit StorageLease(std::shared_ptr<GcObject> object)
      : owner_(std::move(object)) {
  }
  explicit StorageLease(value::ContainerLease lease)
      : owner_(std::move(lease)) {
  }

 private:
  std::variant<std::monostate, std::shared_ptr<GcObject>, value::ContainerLease>
      owner_;
};

// A reference a call binds, and the lease keeping what it names in existence
// while the call runs. Whoever binds it holds this while the call runs and
// hands the call the reference alone, which owns nothing.
class LeasedReference {
 public:
  LeasedReference(StorageLease lease, const ErasedReference& reference)
      : lease_(std::move(lease)), reference_(reference) {
  }

  [[nodiscard]] auto Erased() const -> const ErasedReference& {
    return reference_;
  }
  template <value::LyraValue T>
  [[nodiscard]] auto Reference() const -> VariableRef<T> {
    return VariableRef<T>{reference_};
  }

 private:
  StorageLease lease_;
  ErasedReference reference_;
};

// What a write of a whole value through `lent` does where what holds the
// storage has anything to consult: one the variable overrides is handed to it
// as `overridden` hands it, and one that leaves the bits as `identical` finds
// them is no change. Otherwise `announce` announces the modification, answering
// whether the open interval accumulated it. One nobody waits on is then written
// as `assign` writes it, and `replace` writes any other, handing the change to
// the function it is given, which tells whoever waits through `lent`. A value
// `kComparedInPlace` says lies where it is held is compared before whoever
// waits is looked up, as a write of the variable by name compares it. Whoever
// uses the storage is told before it changes, and where the value is compared
// first, only of a change.
template <
    bool kComparedInPlace, class Overridden, class Assign, class Identical,
    class Announce, class Replace>
[[gnu::noinline]] void SetThroughConsulting(
    const ErasedReference& lent, Overridden overridden, Assign assign,
    Identical identical, Announce announce, Replace replace) {
  if (lent.OverridesWrites()) {
    overridden();
    return;
  }
  if constexpr (kComparedInPlace) {
    if (identical()) {
      return;
    }
  }
  lent.BeforeActedOn();
  const bool watched = lent.Watched();
  if constexpr (!kComparedInPlace) {
    if (watched && identical()) {
      return;
    }
  }
  const bool accumulated = announce();
  if (!watched) {
    assign();
    return;
  }
  replace([&](const Change& change) {
    lent.AfterModify(PartPath{}, change, accumulated);
  });
}

// A write of a whole value through `lent` (LRM 4.3, 10.6): one with nothing to
// consult is written as `assign` writes it, and every other as the write above
// says. Only that first test stands where the write is made.
template <
    bool kComparedInPlace, class Overridden, class Assign, class Identical,
    class Announce, class Replace>
[[gnu::always_inline]] void SetThrough(
    const ErasedReference& lent, Overridden overridden, Assign assign,
    Identical identical, Announce announce, Replace replace) {
  if (lent.Quiet()) [[likely]] {
    assign();
    return;
  }
  SetThroughConsulting<kComparedInPlace>(
      lent, overridden, assign, identical, announce, replace);
}

// A write of a whole value laid out by `type` -- the bytes of an integral
// value, a structure, a union, a tuple, a fixed-size unpacked array -- through
// `lent`, told to whoever waits on what it names as any write through it is.
void WriteLaidOutThrough(
    const ErasedReference& lent, const value::ValueType& type,
    const void* value);

// The variable a reference to the whole of it names, as the cell of class `C`
// it is, which the reference's own type decides.
template <class C>
auto WholeVariable(const ErasedReference& reference) -> C& {
  const auto* const variable = std::get_if<HeldByVariable>(&reference.holder);
  if (!reference.whole || variable == nullptr) {
    throw InternalError(
        "WholeVariable: a reference names something other than the whole of a "
        "variable");
  }
  return static_cast<C&>(*variable->cell);
}

// What holds the storage of `variable` for a reference into it, formed where
// the cell's own type is known, which a reference knowing the cell only as a
// variable arms it through.
template <class HeldAs>
auto HolderOf(Cell<HeldAs>& variable) -> HeldByVariable {
  return {.cell = &variable, .arm_sampling = [](VariableCell& cell) {
            static_cast<Cell<HeldAs>&>(cell).ArmSampling();
          }};
}

// A reference to the whole of a variable, which names its value where every
// reference to a value of its type names one: the bytes a tuple, a union, an
// integral value wider than a word and a fixed-size unpacked array lay out,
// since no object of the runtime's stands for such a value where it lies in
// another, and the object for every other.
template <value::LyraValue T>
auto WholeReference(Var<T>& variable) -> ErasedReference {
  return {
      .holder = HolderOf(variable),
      .storage = HandleTo(variable.Storage()),
      .whole = true};
}
template <class HeldAs>
auto WholeReference(TailCell<HeldAs>& variable) -> ErasedReference {
  return {
      .holder = HolderOf(variable), .storage = variable.Bytes(), .whole = true};
}

// Storage that shows its value through a member it keeps, as a net does (LRM
// 23.3.3): a reference to that value is a copy of the member, which says it is
// one, so it follows whatever the member is bound to.
template <class Holder>
concept ShowsThroughAMember = requires(const Holder& holder) {
  { holder.Member() } -> std::same_as<const ErasedReference&>;
};

// A reference, typed by the value it names. A reference to the whole of a
// variable and one to a part of it are the same thing, so a write through
// either is the variable's write, told to whoever waits on the variable at the
// moment it lands (LRM 4.3). Copyable, so a ref formal can be forwarded as a
// ref argument to a nested call.
template <value::LyraValue T>
class VariableRef {
 public:
  using ValueType = T;

  // A null view, default-constructed as a member and bound before first use:
  // a `ref` port's child-side member is declared with the child and filled by
  // the parent during elaboration (LRM 23.3.3.2), before simulation reads it.
  VariableRef() = default;
  explicit VariableRef(Var<T>& cell)
      : erased_{
            .holder = HolderOf(cell),
            .storage = &cell.Storage(),
            .whole = true} {
  }
  explicit VariableRef(T& storage)
      : erased_{.holder = {}, .storage = &storage} {
  }
  template <ShowsThroughAMember Holder>
  explicit VariableRef(const Holder& holder) : erased_(holder.Member()) {
  }
  explicit VariableRef(const ErasedReference& erased) : erased_(erased) {
  }

  [[nodiscard]] auto Erased() const -> const ErasedReference& {
    return erased_;
  }

  // Where a wait on the storage this names enrols (LRM 13.5.2): what a write
  // through it is told to, never the reference itself.
  [[nodiscard]] auto ReportsTo() const -> WatchedPlace {
    return WatchedPlace::Through(erased_);
  }

  // The reference as a member something is bound into (LRM 23.3.3), which is
  // what binding rewrites.
  [[nodiscard]] auto AsMember() -> ErasedReference& {
    return erased_;
  }

  // Keeps, while the design resolves, a connection that gives the variable
  // this member stands for the whole of the object `source` names, of its own
  // type, unchanged and with no delay (LRM 23.3.3, 10.3). The run carries it,
  // so the design states nothing more of it.
  template <class Source>
  void DriveFrom(Source* source, base::SourceLocation at);

  [[nodiscard]] auto Get() const -> const T& {
    return Storage();
  }

  // Const: a `VariableRef` is a view, so `Set` writes the referenced storage,
  // not the handle's own pointers -- as `*p = v` is allowed through a `T* const
  // p`.
  void Set(const T& new_val) const {
    const auto assign = [&] { StoreInto(Storage(), new_val); };
    SetThrough<ComparedInPlace<T>>(
        erased_, [&] { ApplyOverriddenWrite(new_val); }, assign,
        [&] { return Storage().IsBitIdentical(new_val); },
        [&] { return BeforeModifyWhole(); },
        [&](const auto& tell) {
          ReplaceWhole(
              Storage(), erased_.WatchedInside(PartPath{}), assign, tell);
        });
  }

  // Opens a write into the referenced storage, as an observable cell itself
  // does; only storage a variable or an object holds has anyone to tell what
  // the write did.
  [[nodiscard]] auto Mutate() const -> ScopedMutation<VariableRef<T>>;

  // A procedural continuous assignment through the reference (LRM 10.6.2), by
  // the operations a variable itself answers: where the reference is a member
  // standing for a variable a continuous assignment drives, they are that
  // variable's, over the value it holds of its own.
  [[nodiscard]] auto BeginTakeover(
      std::int64_t level, std::int64_t first, std::int64_t count,
      base::SourceLocation at, TakePositionsOf<T> take_positions = {}) const
      -> std::int64_t;
  [[nodiscard]] auto DriveTakeover(
      std::int64_t level, std::int64_t generation, const T& new_val,
      base::SourceLocation at) const -> bool;
  void EndTakeover(
      std::int64_t level, std::int64_t first, std::int64_t count,
      base::SourceLocation at) const;

  // A reference to an element or a component of what this one names (LRM
  // 13.5.2), which belongs to the same variable.
  template <typename Key>
  [[nodiscard]] auto ReferElement(
      const Key& key, base::SourceLocation at) const {
    const base::SourceLocationScope bound(at);
    erased_.AdmitStep();
    const bool accumulated =
        StepCanReshape(Storage(), key) && BeforeModifyWhole();
    value::Formation formed{};
    auto& element = value::ElementMut(Storage(), key, formed);
    return VariableRef<std::remove_reference_t<decltype(element)>>{erased_.Part(
        &element, StepFormedAt(formed, StepTo<T>(key)), RetainedStepTo<T>(key),
        accumulated)};
  }

  // The same, bound by a call, with a lease on the element the array keeps,
  // which the array cannot then end before the call returns (LRM 13.5.2).
  template <typename Key>
  [[nodiscard]] auto ReferElementLeased(
      const Key& key, base::SourceLocation at) const -> LeasedReference {
    const base::SourceLocationScope bound(at);
    erased_.AdmitStep();
    const bool accumulated =
        StepCanReshape(Storage(), key) && BeforeModifyWhole();
    value::Formation formation{};
    auto& element = value::ElementMut(Storage(), key, formation);
    const StepFormed formed = StepFormedAt(formation, StepTo<T>(key));
    const ErasedReference part =
        erased_.Part(&element, formed, RetainedStepTo<T>(key), accumulated);
    if (std::holds_alternative<ElementNowhere>(formed)) {
      return {StorageLease{}, part};
    }
    return {StorageLease(value::ElementLease(Storage(), element)), part};
  }

  template <std::size_t I>
  [[nodiscard]] auto ReferComponent() const {
    auto& component = Storage().template Component<I>();
    const bool accumulated = false;
    return VariableRef<std::remove_reference_t<decltype(component)>>{
        erased_.Part(
            &component, ElementThere{},
            PartPath::Written(
                support::PartStep::kComponent, static_cast<std::int64_t>(I)),
            accumulated)};
  }

  // The `MutationSink` surface. Storage that belongs to no variable has no
  // observation at all, so nothing reads what a write did to it; that is the
  // same answer a variable gives while nothing waits on it, reached by a
  // shorter route.
  [[nodiscard]] auto OverridesWrites() const -> bool {
    return erased_.OverridesWrites();
  }
  // Only a reference to the whole of a variable knows the variable's type,
  // which is what a value kept beneath an assignment is of.
  [[nodiscard]] auto OverriddenWriteStorage() const -> T* {
    return Whole() ? Cell().OverriddenWriteStorage() : nullptr;
  }
  // A write through a reference to part of a variable lands in the part where
  // it lies, which the variable then takes as any overridden write.
  void ApplyOverriddenWrite(const T& written) const {
    if (Whole()) {
      Cell().ApplyOverriddenWrite(written);
      return;
    }
    erased_.WritePart([&] { Storage() = written; });
  }
  [[nodiscard]] auto MutationStorage() const -> T& {
    return Storage();
  }
  [[nodiscard, gnu::always_inline]] auto BeginPartialWrite() const -> bool {
    return erased_.BeginPartialWrite();
  }
  [[nodiscard]] auto Watched() const -> bool {
    return erased_.Watched();
  }

  // A reference denotes the storage it binds (LRM 23.3.3.2), so its sampled
  // value is what that storage held in the Preponed region, whichever part of
  // whatever holds it the storage is (LRM 16.5.1).
  void ArmSampling() const {
    erased_.ArmSampling();
  }
  [[nodiscard]] auto SampledGet(base::SourceLocation at) const -> const T& {
    const base::SourceLocationScope bound(at);
    return *static_cast<const T*>(erased_.Preponed());
  }

  // A write through the reference changed the part at `within` of what it
  // names, which lies where the reference's own steps led.
  void AfterModify(
      const PartPath& within, const Change& change, bool accumulated) const {
    erased_.AfterModify(within, change, accumulated);
  }
  [[nodiscard]] auto WatchedInside(const PartPath& within) const -> bool {
    return erased_.WatchedInside(within);
  }

  [[nodiscard]] auto WrittenPart() const -> runtime::WrittenPart {
    return WrittenPartThrough(erased_);
  }

 private:
  // Announces that what this names is about to be modified whole, by a write
  // through it or by a step that can make an element, and answers whether the
  // open interval accumulated that.
  [[nodiscard]] auto BeforeModifyWhole() const -> bool {
    return WrittenPart().BeforeModify(PartPath{}, [&](EffectStorage& into) {
      return NewOriginal<ValueOriginal<T>>(into, Storage());
    });
  }

  [[nodiscard]] auto Storage() const -> T& {
    return *static_cast<T*>(erased_.storage);
  }

  [[nodiscard]] auto Whole() const -> bool {
    return erased_.whole;
  }

  [[nodiscard]] auto Cell() const -> Var<T>& {
    return WholeVariable<Var<T>>(erased_);
  }

  ErasedReference erased_;
};

// The class declaring a member, and the member's type, as a pointer to the
// member states them.
template <class MemberPointer>
struct MemberOf;

template <class T, class C>
struct MemberOf<T C::*> {
  using Class = C;
  using Value = T;
};

// A reference to the property `Property` of an object (LRM 8.4), held by the
// object so a write through it tells the object as it lands (LRM 9.4.2,
// 13.5.2). The property is a step taken on the object, so the object is
// reached once.
template <auto Property>
auto ReferProperty(typename MemberOf<decltype(Property)>::Class* object)
    -> VariableRef<typename MemberOf<decltype(Property)>::Value> {
  return VariableRef<typename MemberOf<decltype(Property)>::Value>{
      ErasedReference{
          .holder = static_cast<GcObject*>(object),
          .storage = &(object->*Property)}};
}

// Keeps, on the object it lies in, what the property of type `type` that
// `property` names holds now, which is what it held before the current time
// slot first wrote the object, so a sampled read of it answers that for the
// rest of the slot (LRM 16.5.1).
void KeepSampledProperty(
    const ErasedReference& property, const value::ValueType& type);
template <value::LyraValue T>
void KeepSampledProperty(const VariableRef<T>& property) {
  KeepSampledProperty(property.Erased(), value::TypeOfPart<T>());
}

// `reference`, which names storage an object holds, bound by a call with a
// share of that object, which then stays until the call returns though the
// program lets go of every handle to it (LRM 8.29, 13.5.2).
auto LeaseObject(const ErasedReference& reference) -> LeasedReference;
template <value::LyraValue T>
auto LeaseObject(const VariableRef<T>& reference) -> LeasedReference {
  return LeaseObject(reference.Erased());
}

// States that a continuous assignment drives the storage `reference` names
// (LRM 10.3), once, as the design is built.
template <value::LyraValue T>
void DrivesContinuously(const VariableRef<T>& reference) {
  reference.Erased().DriveContinuously();
}

// Defaulted here rather than where they are declared: a constructor or
// destructor defaulted on its first declaration is not user-provided, so a unit
// constructing a cell would define it itself with everything it reaches, and a
// family stated as already compiled would not withhold it.
template <class HeldAs>
Cell<HeldAs>::Cell()
  requires std::default_initializable<HeldAs>
= default;

template <class HeldAs>
Cell<HeldAs>::~Cell() = default;

template <value::LyraValue T>
Var<T>::Var() = default;

template <value::LyraValue T>
template <class... Args>
Var<T>::Var(const Args&... args) : Cell<ValueStorageCore<T>>(args...) {
}

template <value::LyraValue T>
Var<T>::~Var() = default;

template <class HeldAs>
template <class Told>
TailCell<HeldAs>::TailCell(const Told& told) : Cell<HeldAs>(told) {
}

template <class HeldAs>
TailCell<HeldAs>::~TailCell() = default;

template <class HeldAs>
void Cell<HeldAs>::Set(const Owned& new_val) {
  WriteBy(
      [&] { return storage_.IsBitIdentical(new_val); },
      [&] { storage_.Assign(new_val); },
      [&] { ApplyOverriddenWrite(new_val); });
}

template <class HeldAs>
void Cell<HeldAs>::ApplyOverriddenWrite(const Owned& written) {
  Takeovers<Owned>& takeovers = *ExistingTakeovers();
  if (Owned* beneath = takeovers.Beneath();
      beneath != nullptr && beneath != &written) {
    *beneath = written;
  }
  value::SmallBox<Owned> shown(written);
  takeovers.Overlay(*shown);
  Store(*shown);
}

// The write lands where the part lies, which leaves the whole value it made;
// the cell takes that as any overridden write, from what it held before, so
// what its waits are told is measured against that.
template <class HeldAs>
void CellTakeovers<HeldAs>::WritePart(OwnedCall write) {
  HeldAs& held = cell_->Held();
  const auto before =
      value::SmallBox<Owned>::BuiltBy([&] { return held.AsOwned(); });
  write();
  const auto written =
      value::SmallBox<Owned>::BuiltBy([&] { return held.AsOwned(); });
  held.Assign(*before);
  cell_->ApplyOverriddenWrite(*written);
}

template <class HeldAs>
auto Cell<HeldAs>::BeginTakeover(
    std::int64_t level, std::int64_t first, std::int64_t count,
    base::SourceLocation at, TakePositionsOf<Owned> take_positions)
    -> std::int64_t {
  const base::SourceLocationScope bound(at);
  if (!this->EverTakenOver()) {
    this->KeepTakeovers(
        std::make_unique<CellTakeovers<HeldAs>>(*this, take_positions));
  }
  return std::int64_t{ExistingTakeovers()->Begin(
      TakeoverLevelOf(level), PositionsNamed(first, count))};
}

template <class HeldAs>
auto Cell<HeldAs>::DriveTakeover(
    std::int64_t level, std::int64_t generation, const Owned& new_val,
    base::SourceLocation at) -> bool {
  const base::SourceLocationScope bound(at);
  return RecordTakeover(level, generation, new_val);
}

template <class HeldAs>
auto Cell<HeldAs>::DriveTakeoverBytes(
    std::int64_t level, std::int64_t generation, const void* bytes,
    base::SourceLocation at) -> bool
  requires requires(const HeldAs& held) {
    { held.ToOwned(bytes) } -> std::same_as<Owned>;
  }
{
  const base::SourceLocationScope bound(at);
  return RecordTakeover(level, generation, storage_.ToOwned(bytes));
}

template <class HeldAs>
auto Cell<HeldAs>::RecordTakeover(
    std::int64_t level, std::int64_t generation, const Owned& evaluated)
    -> bool {
  Takeovers<Owned>* const takeovers = ExistingTakeovers();
  if (takeovers == nullptr) {
    return false;
  }
  if (!takeovers->Drive(
          TakeoverLevelOf(level), TakeoverGenerationOf(generation),
          evaluated)) {
    return false;
  }
  // A cell something drives continuously, with nothing kept beneath yet, holds
  // what that driver last produced, which is what it shows again wherever
  // nothing covers it (LRM 10.6.2).
  if (takeovers->Beneath() == nullptr &&
      current_runtime().DrivenContinuously(*this)) {
    takeovers->KeepBeneath(storage_.AsOwned());
  }
  // A takeover that just recorded shows its value only where no higher level
  // covers it. Storing whatever shows needs no question asked: where a higher
  // level covers this one, what shows has not moved, and a store that changes
  // nothing publishes nothing.
  auto shown =
      value::SmallBox<Owned>::BuiltBy([&] { return storage_.AsOwned(); });
  takeovers->Overlay(*shown);
  Store(*shown);
  return true;
}

template <class HeldAs>
void Cell<HeldAs>::EndTakeover(
    std::int64_t level, std::int64_t first, std::int64_t count,
    base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  // Ending a level nothing occupies is what a `release` on an untaken variable
  // does, and the language gives it no effect (LRM 10.6.2).
  Takeovers<Owned>* const takeovers = ExistingTakeovers();
  if (takeovers == nullptr) {
    return;
  }
  this->BeforeActedOn();
  if (!takeovers->End(TakeoverLevelOf(level), PositionsNamed(first, count))) {
    return;
  }
  // A variable nothing lies beneath keeps what it has, which is the value the
  // ended takeover last gave it. Anything else -- a lower takeover, or a
  // continuous driver -- is reestablished and shows once its reevaluation runs
  // in the Active region (LRM 10.6.2).
  if (takeovers->Beneath() == nullptr && !takeovers->Shows()) {
    return;
  }
  RuntimeEffects& runtime = current_runtime();
  runtime.Submit(
      runtime.Now(), support::Region::kActive, [this] { Reevaluate(); });
}

template <class HeldAs>
auto Cell<HeldAs>::TakenOver() const -> bool {
  const Takeovers<Owned>* const takeovers = ExistingTakeovers();
  return takeovers != nullptr && takeovers->Holds();
}

template <class HeldAs>
void Cell<HeldAs>::Reevaluate() {
  Takeovers<Owned>& takeovers = *ExistingTakeovers();
  // Each position takes what the highest takeover holding it holds there, and
  // where none does, what the continuous driver produced, or what it has.
  const Owned* beneath = takeovers.Beneath();
  auto shown = value::SmallBox<Owned>::BuiltBy([&] {
    return beneath != nullptr ? Owned(*beneath) : storage_.AsOwned();
  });
  takeovers.Overlay(*shown);
  Store(*shown);
  if (!takeovers.Shows()) {
    takeovers.DropBeneath();
  }
}

// A write learned an outcome other than the three it can have, which only a
// bracket that broke its own record can. Defined in the library's own source,
// so a test of what a write learned stands alone wherever a write makes it.
[[noreturn]] void UnknownWriteOutcome();

// One write in progress into what a sink stands for, and what it has learned
// so far about whether the write changed it (LRM 4.3). The write reaches the
// sink's storage and lands where its steps lead; what it did there is learned
// in three ways, whichever comes first settling the answer:
//
//   - a step that forms the part it reaches can change the owner by forming it
//     -- an element made by being written (LRM 7.8.7, 7.10.1) -- or reach no
//     part of it at all, where an invalid index makes the write ignored
//     (LRM 7.4.5), and either answers the question whatever is written;
//   - a slice write compares each element before writing it, so it says
//     which of them it changed, except that where a wait watches inside a
//     fixed-size array the array is kept and compared whole, as below;
//   - otherwise the part landed on is compared with its value from before the
//     write, kept only while something reads the answer.
//
// The answer reaches the sink once. It is the owner's own storage the write
// lands in, so a write is visible to everything reading the owner from the
// moment it lands (LRM 13.5.2), and a second write open over the same owner
// cannot be overwritten by this one ending.
//
// A write with nothing to consult has nothing to tell whatever it does, so it
// is where the storage lies and nothing else: it is settled from the start,
// each step reaches its part as a read would, and the store is all it does.
// What every other write learns and keeps, the sink included, is made only
// for it.
template <class Sink>
class WriteBracket {
 public:
  using ValueType = typename Sink::ValueType;

  // The sink of a write its opener already found has something to consult.
  struct SinkToConsult {
    Sink sink;
  };

  // Opens a write through a sink that names storage it does not hold. Only
  // the test of whether the write has anything to consult stands where the
  // write is opened.
  [[gnu::always_inline]] explicit WriteBracket(Sink sink)
    requires SinkNamingStorageElsewhere<Sink>
  {
    if (sink.BeginPartialWrite()) [[likely]] {
      storage_ = &sink.MutationStorage();
      return;
    }
    OpenConsulting(std::move(sink));
  }
  // Opens a write its opener already found has something to consult, through
  // a sink that may hold the storage it names.
  explicit WriteBracket(SinkToConsult opened) {
    OpenConsulting(std::move(opened.sink));
  }

  [[nodiscard]] auto Storage() const -> ValueType& {
    return *storage_;
  }

  // Announces that the part `further` leads to from the part the steps so far
  // reached, which `copy` copies, is about to be modified, so the place
  // keeps what it held there where a per-interval observer watches it (LRM
  // 9.2.2.2) or something samples it (LRM 16.5.1). Only a write whose steps are
  // still followed announces anything: one a step settled has modified only
  // what that step announced, or lands where no read reaches (LRM 7.4.5); and
  // an overridden write modifies the place only once it is over, where the
  // place announces what it takes as a whole.
  template <class Copy>
  [[gnu::always_inline]] void BeforeModify(const PartPath& further, Copy copy) {
    if (!Announces()) {
      return;
    }
    Announce(further, copy);
  }
  // The same of a part of a type known here: the part the steps so far
  // reached, whose path from there is made only where the write announces, or
  // the one `further` leads to from it.
  template <value::LyraValue Part>
  [[gnu::always_inline]] void BeforeModifyPart(Part& part) {
    if (Announces()) [[unlikely]] {
      BeforeModifyPart(part, PartPath{});
    }
  }
  template <value::LyraValue Part>
  [[gnu::always_inline]] void BeforeModifyPart(
      Part& part, const PartPath& further) {
    BeforeModify(further, [&](EffectStorage& into) {
      return NewOriginal<ValueOriginal<Part>>(into, part);
    });
  }
  // The same of the bits `bits` of the integral value the steps so far
  // reached, whose words `live` names.
  void BeforeModifyBits(value::IntegralView live, value::BitPositions bits) {
    if (!Announces()) {
      return;
    }
    NoteAccumulated(consulting_->sink.WrittenPart().BeforeModifyBits(
        consulting_->reached, live, bits));
  }

  // Whether what the write does to the part it lands on is still to be told:
  // something reads the answer, and no step has given it already.
  [[nodiscard, gnu::always_inline]] auto Tells() const -> bool {
    return Open() && consulting_->watched;
  }

  // Whether, where the write is still to tell what it did, a wait watches a
  // part inside the part the steps so far reached: a write landing on several
  // of that part's parts at once then keeps the whole of it from before.
  [[nodiscard]] auto WatchedInside() const -> bool {
    return Tells() && consulting_->sink.WatchedInside(consulting_->reached);
  }

  // Whether a modification this write is still to make has to be announced:
  // the place keeps originals of what is modified, which is settled where the
  // write opens, and no step has settled the write.
  [[nodiscard, gnu::always_inline]] auto Announces() const -> bool {
    return Open() && consulting_->keeps_originals;
  }

  // Whether the steps the write takes are followed: where it lands is what it
  // tells of, and what it announces.
  [[nodiscard, gnu::always_inline]] auto FollowsSteps() const -> bool {
    return Tells() || Announces();
  }

  // A step formed the part it reaches as `formed` says. Where forming made the
  // part, what that did to the part the step was taken from is what the write
  // tells, whatever it goes on to write there.
  void Formed(const StepFormed& formed) {
    if (!Open()) {
      return;
    }
    std::visit(
        Overloaded{
            [](const ElementThere&) {},
            [&](const ElementNowhere&) {
              consulting_->outcome = Outcome::kSettled;
            },
            [&](const ElementMade& made) {
              consulting_->outcome = Outcome::kChanged;
              consulting_->moved = made.element;
            }},
        formed);
  }

  // The write went on to an element of the part it had reached, which forming
  // did `formed` to, by the step `step_of` makes. A settled write asks
  // neither, so one with nothing to consult reaches the element as a read
  // does.
  template <class StepOf>
  [[gnu::always_inline]] void SteppedToElement(
      value::Formation formed, StepOf step_of) {
    if (!Open()) {
      return;
    }
    const PartPath step = step_of();
    Formed(StepFormedAt(formed, step));
    if (FollowsSteps()) {
      Stepped(step);
    }
  }

  // A write of a run of elements of the part reached (LRM 7.6) changed those
  // from `begin` to one before `end`, which is all it does to the part; where
  // the two are the same it changed none, which settles the write unchanged.
  void Moved(std::int64_t begin, std::int64_t end) {
    if (!Open()) {
      return;
    }
    if (begin == end) {
      consulting_->outcome = Outcome::kSettled;
      return;
    }
    consulting_->outcome = Outcome::kChanged;
    consulting_->moved = PositionRun{.first = begin, .count = end - begin};
  }

  // The write went on to a part of the one it had reached, by `step`, which
  // only a write whose steps are followed asks.
  void Stepped(const PartPath& step) {
    consulting_->reached = consulting_->reached.Join(step);
  }

  // The part landed on is not what it was, and `change` says which of its bits
  // moved where it is a value with bits to speak of.
  void Landed(const Change& change) {
    if (!Open()) {
      return;
    }
    consulting_->outcome = Outcome::kSettled;
    consulting_->sink.AfterModify(consulting_->reached, change, Accumulated());
  }

  // The end of the write, with the full-expression that opened it. A write
  // with nothing to consult has nothing to do there.
  [[gnu::always_inline]] void End() {
    if (!consulting_.has_value()) [[likely]] {
      return;
    }
    EndConsulting();
  }

 private:
  enum class Outcome : std::uint8_t { kUndecided, kChanged, kSettled };

  // What a write with something to consult learns and keeps.
  struct Consulting {
    explicit Consulting(Sink written) : sink(std::move(written)) {
    }

    Sink sink;
    bool watched = false;
    bool overridden = false;
    // What the write knows of the originals its modifications keep, read on
    // every write and held in the room of one flag: whether the place keeps
    // any, settled where the write opens; whether the write has announced a
    // modification; and whether the open interval accumulated what it
    // announced.
    bool keeps_originals : 1 = false;
    bool announced : 1 = false;
    bool accumulated : 1 = false;
    Outcome outcome = Outcome::kUndecided;
    // The part of the storage the steps taken so far reached.
    PartPath reached{};
    // The elements of that part a step or a slice's write changed before the
    // write landed anything -- the one a step made, or those the slice moved
    // -- none where no element in particular was.
    std::optional<PositionRun> moved;
    // A copy of the storage for an overridden write to land in, where the
    // sink keeps none, held as a frame keeps a value aside, since the write
    // lies in the frame of whatever writes.
    std::optional<value::SmallBox<ValueType>> discarded;
  };

  // What an overridden write hands the sink as it ends, and what any other
  // tells, where no landing told it already.
  [[gnu::noinline]] void EndConsulting() {
    if constexpr (OverridableSink<Sink>) {
      if (consulting_->overridden) {
        consulting_->sink.ApplyOverriddenWrite(*storage_);
        return;
      }
    }
    switch (consulting_->outcome) {
      case Outcome::kUndecided:
      case Outcome::kSettled:
        return;
      case Outcome::kChanged:
        if (consulting_->watched) {
          consulting_->sink.AfterModify(
              consulting_->reached, Change::Elements(consulting_->moved),
              Accumulated());
        }
        return;
    }
    UnknownWriteOutcome();
  }

  // The announcement a modification owes, made once the write found it
  // announces at all.
  template <class Copy>
  [[gnu::noinline]] void Announce(const PartPath& further, Copy copy) {
    NoteAccumulated(consulting_->sink.WrittenPart().BeforeModify(
        consulting_->reached.Join(further), copy));
  }

  // What a write with something to consult settles as it opens, keeping
  // `sink`. An overridden write (LRM 10.6) still has to reach a part to land
  // on: it lands where the sink keeps such a write, or in a copy of the
  // sink's storage that this write keeps, and the sink is handed what it left
  // when it is over. Any other lands in the sink's storage, and learns whether
  // anything reads what it did and whether the place keeps originals of what
  // it modifies.
  [[gnu::noinline]] void OpenConsulting(Sink sink) {
    Consulting& consulting = consulting_.emplace(std::move(sink));
    if constexpr (OverridableSink<Sink>) {
      if (consulting.sink.OverridesWrites()) {
        consulting.overridden = true;
        if (ValueType* kept = consulting.sink.OverriddenWriteStorage()) {
          storage_ = kept;
        } else {
          storage_ =
              &*consulting.discarded.emplace(consulting.sink.MutationStorage());
        }
        return;
      }
    }
    storage_ = &consulting.sink.MutationStorage();
    consulting.watched = consulting.sink.Watched();
    consulting.keeps_originals = consulting.sink.WrittenPart().KeepsOriginals();
  }

  // Notes whether the open interval accumulated a modification this
  // write announced. Covered belongs to each modification, and every one a
  // write announces is the part it tells of or a part holding it, announced
  // in the interval open at that moment, so the answers cannot differ within
  // one write: either the interval holds an original holding the part told of,
  // or no original was kept at all.
  void NoteAccumulated(bool accumulated) {
    if (consulting_->announced && consulting_->accumulated != accumulated) {
      throw InternalError(
          "WriteBracket: modifications of one write answer differently "
          "whether an interval accumulated them -- please report this as "
          "a bug");
    }
    consulting_->announced = true;
    consulting_->accumulated = accumulated;
  }
  [[nodiscard]] auto Accumulated() const -> bool {
    return consulting_->accumulated;
  }

  // Whether nothing has yet settled what the write did. A write with nothing
  // to consult is settled from the start.
  [[nodiscard, gnu::always_inline]] auto Open() const -> bool {
    if (!consulting_.has_value()) {
      return false;
    }
    switch (consulting_->outcome) {
      case Outcome::kUndecided:
        return true;
      case Outcome::kChanged:
      case Outcome::kSettled:
        return false;
    }
    UnknownWriteOutcome();
  }

  // Where the write lands: the sink's storage, or, for an overridden write,
  // where the sink keeps such a write or the copy the write keeps.
  ValueType* storage_ = nullptr;
  // None for a write with nothing to consult.
  std::optional<Consulting> consulting_;
};

template <class Sink, class Bits>
class DesignatedBits;

// A place designated within a write: the whole of what the write was opened
// on, or a part of it reached by the steps below. It borrows the write. The
// steps reach the parts a write lands on -- an element, reported to the write
// as it is formed, a component, and a union's member (LRM 7.2, 7.3, 7.4) --
// each answering with the part designated within the same write; bits are
// reached by a reference to them and a run of elements is written in one call,
// each telling the write what moved. Dereferencing it is where the write lands,
// which is when the value from before the write is kept.
template <class Sink, class Part>
class Designation {
 public:
  Designation(WriteBracket<Sink>& write, Part& part)
      : write_(&write), part_(&part) {
  }

  Designation(const Designation&) = delete;
  auto operator=(const Designation&) -> Designation& = delete;
  Designation(Designation&&) = delete;
  auto operator=(Designation&&) -> Designation& = delete;

  // Only a designation the write kept the part of from before has anything to
  // tell as it ends.
  [[gnu::always_inline]] ~Designation() {
    if (kept_.has_value()) [[unlikely]] {
      TellWhatLanded();
    }
  }

  // An array whose size changes moves and ends its elements as it grows and
  // shrinks (LRM 7.5, 7.8, 7.10), so it is kept whole before a step into it
  // that can change its shape; a step into an element it already holds
  // modifies that element and nothing else of it.
  template <typename Key>
  auto DesignateElement(const Key& key) {
    if constexpr (ResizableArray<Part>) {
      if (StepCanReshape(*part_, key)) {
        write_->BeforeModifyPart(*part_);
      }
    }
    value::Formation formed{};
    auto& element = value::ElementMut(*part_, key, formed);
    write_->SteppedToElement(formed, [&] { return StepTo<Part>(key); });
    return Designation<Sink, std::remove_reference_t<decltype(element)>>{
        *write_, element};
  }
  // The same of a queue, which a write of an element can grow past its bound.
  template <typename Key>
  auto DesignateElement(const Key& key, base::SourceLocation at) {
    const base::SourceLocationScope bound(at);
    return DesignateElement(key);
  }

  template <std::size_t I>
  auto DesignateComponent() {
    auto& component = part_->template Component<I>();
    if (write_->FollowsSteps()) {
      write_->Stepped(
          PartPath::Written(
              support::PartStep::kComponent, static_cast<std::int64_t>(I)));
    }
    return Designation<Sink, std::remove_reference_t<decltype(component)>>{
        *write_, component};
  }

  // A member of a tagged union lies where every other does (LRM 7.3.2), so the
  // path a write of it reports stops at the union, which every member reads,
  // and the union is what the place keeps from before the write, while the
  // write itself keeps only what it lands on below it.
  template <std::size_t I>
  auto DesignateMember() {
    auto& member = part_->template Component<I>();
    if (write_->FollowsSteps()) {
      write_->BeforeModifyPart(*part_);
      write_->Stepped(
          PartPath::Written(
              support::PartStep::kTaggedMember, static_cast<std::int64_t>(I)));
    }
    return Designation<Sink, std::remove_reference_t<decltype(member)>>{
        *write_, member};
  }

  // A reference to the bits of a value of `Bits` at `position` within the
  // part (LRM 11.5.1), written within this write. They lie in the part's own
  // words, so a write through it lands on them where they are. The place
  // keeps the words the bits written lie in as they were; a part narrower than
  // a word is that word, kept whole.
  template <typename Bits, typename Position>
  auto SliceMut(const Position& position) {
    auto bits = part_->template SliceMut<Bits>(position);
    const auto words = part_->MutableView();
    if constexpr (requires { words.AsDynamic(); }) {
      return DesignatedBits<Sink, decltype(bits)>{
          *write_, std::move(bits), words.AsDynamic()};
    } else {
      write_->BeforeModifyPart(*part_);
      return DesignatedBits<Sink, decltype(bits)>{
          *write_, std::move(bits), std::nullopt};
    }
  }

  // A run of the part's elements written over (LRM 7.6) by `kAssign`, the
  // part's own operation: a run of the run type's count from the position
  // `start`; the `count` elements from `start` an array range names (LRM
  // 11.4.14.4); and a queue's slice from `lo` through `hi` (LRM 7.10.1), each
  // reporting where it was written, `at`. The assignment compares each element
  // before writing it and answers the positions it changed, which is what this
  // answers and, unless a wait watches inside a fixed-size part, what the write
  // is told. What it may change is announced first, so a run written and
  // written back leaves the part unchanged (LRM 9.2.2.2).
  template <auto kAssign, typename Start, typename Run>
  auto AssignSlice(
      const Start& start, const Run& run, base::SourceLocation at) {
    BeforeModifySlice(
        value::ReadPosition(start), static_cast<std::int64_t>(Run::Count()));
    KeepWhereWatchedInside();
    return Tell(kAssign(*part_, start, run, at));
  }
  template <auto kAssign, typename Start, typename Run>
  auto AssignSlice(
      const Start& start, const std::int64_t& count, const Run& run,
      base::SourceLocation at) {
    BeforeModifySlice(value::ReadPosition(start), count);
    KeepWhereWatchedInside();
    return Tell(kAssign(*part_, start, count, run, at));
  }
  template <auto kAssign, typename Position, typename Run>
  auto AssignSlice(
      const Position& lo, const Position& hi, const Run& run,
      base::SourceLocation at) {
    BeforeModifySlice(value::ReadPosition(lo), 0);
    KeepWhereWatchedInside();
    return Tell(kAssign(*part_, lo, hi, run, at));
  }

  auto operator*() -> Part& {
    write_->BeforeModifyPart(*part_);
    if (write_->Tells()) {
      kept_.emplace(*part_);
    }
    return *part_;
  }

  // A member reached through the designation is reached on what `*` lands on,
  // as `p->m` is `(*p).m`.
  auto operator->() -> Part* {
    return &**this;
  }

 private:
  // What a run write of `count` elements from `first` may change, announced
  // before it writes: the whole of a part whose size changes, since such a
  // write may move its elements and an announced element would lie in storage
  // the part gives back, and of a fixed-size array each element the run
  // reaches, where it lies, a bound naming no position writing nothing (LRM
  // 7.4.5).
  void BeforeModifySlice(
      std::optional<std::int64_t> first, std::int64_t count) {
    if constexpr (detail::ChangesSizeByKind<Part>) {
      write_->BeforeModifyPart(*part_);
    } else if (write_->Announces()) {
      for (const std::int64_t ordinal : PositionsASliceWrites(
               first, count, static_cast<std::int64_t>(part_->Count()))) {
        write_->BeforeModifyPart(
            part_->GetUnchecked(static_cast<std::size_t>(ordinal)),
            PartPath::Element(ordinal));
      }
    }
  }

  // Keeps a fixed-size array a run is about to be written over, where a wait
  // watches inside it: the positions the run changed say nothing of what an
  // element held, so the write tells each element what became of it instead.
  // An array whose size changes moves its elements, so no wait is told of one
  // of them by its position.
  void KeepWhereWatchedInside() {
    if constexpr (!detail::ChangesSizeByKind<Part>) {
      if (write_->WatchedInside()) {
        kept_.emplace(*part_);
      }
    }
  }

  // The positions a run write answers it changed, told to the write, unless
  // the write kept the array and tells what it finds comparing.
  template <typename Changed>
  auto Tell(const Changed& changed) -> Changed {
    if (!kept_.has_value()) {
      write_->Moved(
          *value::ReadPosition(changed.template Component<0>()),
          *value::ReadPosition(changed.template Component<1>()));
    }
    return changed;
  }

  // Tells the write what the part it landed on now holds against what was
  // kept of it.
  [[gnu::noinline]] void TellWhatLanded() {
    if (const std::optional<Change> change = kept_->ChangeTo(*part_)) {
      write_->Landed(*change);
    }
  }

  WriteBracket<Sink>* write_;
  Part* part_;
  std::optional<WriteOriginal<Part>> kept_;
};

// A reference to bits of a bit-addressed value within a write (LRM 11.5.1),
// named by `Bits`, the reference to them the value hands out. They lie in the
// value's own words, so the write lands on them where they are, and each write
// through them keeps what they held, writes them, and tells the write which
// bits it reached. `whole` names the words of the value they lie in, of which
// the place keeps those the bits written lie in as they were; none for a value
// narrower than a word, which was announced whole already.
template <class Sink, class Bits>
class DesignatedBits {
 public:
  DesignatedBits(
      WriteBracket<Sink>& write, Bits bits,
      std::optional<value::IntegralView> whole)
      : write_(&write), bits_(std::move(bits)), whole_(whole) {
  }

  DesignatedBits(const DesignatedBits&) = delete;
  auto operator=(const DesignatedBits&) -> DesignatedBits& = delete;
  DesignatedBits(DesignatedBits&&) noexcept = default;
  auto operator=(DesignatedBits&&) -> DesignatedBits& = delete;
  ~DesignatedBits() = default;

  // A write of `value` over these, as an assignment to a part-select is.
  template <class Value>
  [[gnu::always_inline]] auto operator=(const Value& value) -> DesignatedBits& {
    Set(value);
    return *this;
  }

  // A write that has nothing to announce and nothing to tell is its store,
  // which is all that stands where the write is made.
  template <class Value>
  [[gnu::always_inline]] void Set(const Value& value) {
    if (write_->FollowsSteps()) [[unlikely]] {
      SetFollowed(value);
      return;
    }
    bits_.Set(value);
  }

  // A reference to the bits of a value of `Inner` within these, written
  // within the same write.
  template <class Inner, class Position>
  [[nodiscard]] auto SliceMut(const Position& position) const {
    auto inner = bits_.template SliceMut<Inner>(position);
    return DesignatedBits<Sink, decltype(inner)>{
        *write_, std::move(inner), whole_};
  }

 private:
  // Announces the bits about to be modified, writes them, and tells the write
  // which of them moved, where it tells. Bits that reach no position of their
  // value write and tell nothing.
  template <class Value>
  [[gnu::noinline]] void SetFollowed(const Value& value) {
    const std::optional<value::BitPositions> reached = bits_.Reached();
    if (!reached.has_value()) {
      return;
    }
    if (whole_.has_value() && write_->Announces()) {
      write_->BeforeModifyBits(*whole_, *reached);
    }
    if (!write_->Tells()) {
      bits_.Set(value);
      return;
    }
    WriteOriginal<std::remove_cvref_t<decltype(bits_.Root())>> kept(
        bits_.Root(), *reached);
    bits_.Set(value);
    if (const std::optional<Change> change = kept.ChangeTo(bits_.Root())) {
      write_->Landed(*change);
    }
  }

  WriteBracket<Sink>* write_;
  Bits bits_;
  std::optional<value::IntegralView> whole_;
};

// A write opened in the full-expression that writes, and ended with it, which
// is when the sink is told once whether the write changed it. It names no
// place itself: the whole of what the sink stands for is designated within it,
// and the steps into parts start there. Non-copyable and non-movable:
// returning it by value from the entry that opens one relies on C++17
// mandatory copy elision.
template <class Sink>
class ScopedMutation {
 public:
  using ValueType = typename Sink::ValueType;

  // Opening and ending the write are where a write with nothing to consult
  // tests and does nothing more, so both stand where the write is made.
  [[gnu::always_inline]] explicit ScopedMutation(Sink sink)
      : write_(std::move(sink)) {
  }

  ScopedMutation(const ScopedMutation&) = delete;
  auto operator=(const ScopedMutation&) -> ScopedMutation& = delete;
  ScopedMutation(ScopedMutation&&) = delete;
  auto operator=(ScopedMutation&&) -> ScopedMutation& = delete;

  [[gnu::always_inline]] ~ScopedMutation() {
    write_.End();
  }

  auto WholeRef() -> Designation<Sink, ValueType> {
    return Designation<Sink, ValueType>{write_, write_.Storage()};
  }

 private:
  WriteBracket<Sink> write_;
};

template <value::LyraValue T>
auto Var<T>::Mutate() -> ScopedMutation<VariableRef<T>> {
  return ScopedMutation<VariableRef<T>>{VariableRef<T>{*this}};
}

template <value::LyraValue T>
auto VariableRef<T>::Mutate() const -> ScopedMutation<VariableRef<T>> {
  return ScopedMutation<VariableRef<T>>{*this};
}

static_assert(OverridableSink<VariableRef<value::Logic>>);

}  // namespace lyra::runtime

namespace lyra::value {

// LRM 11.5.1: the bits of a value of `Bits` from the position `start` names,
// within the value a write in progress designates or within bits of it it
// already names: a select written within the write, which hears which bits
// moved.
template <IntegralValue Bits, class Sink, class Part, IntegralValue P>
[[nodiscard]] auto SliceOf(
    runtime::Designation<Sink, Part>& designation, const P& start) {
  return designation.template SliceMut<Bits>(start);
}
template <IntegralValue Bits, class Sink, class Part, IntegralValue P>
[[nodiscard]] auto SliceOf(
    runtime::Designation<Sink, Part>&& designation, const P& start) {
  return std::move(designation).template SliceMut<Bits>(start);
}
template <IntegralValue Bits, class Sink, class Outer, IntegralValue P>
[[nodiscard]] auto SliceOf(
    const runtime::DesignatedBits<Sink, Outer>& outer, const P& start) {
  return outer.template SliceMut<Bits>(start);
}

}  // namespace lyra::value
