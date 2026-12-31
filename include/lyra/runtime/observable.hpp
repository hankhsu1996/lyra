#pragma once

#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <new>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/part_waits.hpp"
#include "lyra/runtime/preponed_snapshot.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/runtime/waits_reached.hpp"
#include "lyra/support/region.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

class RuntimeEffects;
class UsedPlace;
class VariableTakeovers;

// A place where something happens that activations wait for: an observable cell
// or a net taking a new value (LRM 4.3 calls that an update event), a named
// event being triggered (LRM 15.5.1). The waits enrolled here are what such
// an occurrence is reported to, and beside them the place itself may keep when
// it last changed, for a process that left its wait here. An occurrence where
// neither holds has nothing to report, and may skip the work of describing
// itself. A wait stays enrolled for as long as the frame holding it does,
// parked there or not, so an occurrence where one is enrolled is described
// whether or not anything is parked at it yet.
//
// A wait is enrolled at the part of the place it watches (LRM 9.2.2.2.1 has a
// procedure's list hold parts of a variable, and 9.2.2.2 has two procedures
// assign two of them). The place keeps those waits as a tree shaped like its
// parts: the waits on the whole are at the root, but for those kept in a list
// of their own (below), and the waits on a part are at the node the part's path
// leads to, each node made when a wait first needs it. A node holds the waits
// on all of the value there and, apart, the waits on each run of its positions
// some wait reads -- bits of a packed value, elements of an array read as a
// slice (LRM 7.4.5) -- since such a run is a part as much as a member is. A
// write tells the waits at the node it wrote, at every node above it and at
// every node below it, and visits no other; at each, it visits the runs holding
// a position it moved and no other run, and in each part it reaches, a wait for
// an edge the part's least significant bit did not make is not visited either.
// Its cost so follows the parts it changed and the waits on them, however many
// other waits the place has.
//
// The order in which the waits one change reaches are told is the tool's to
// choose (LRM 4.7). What is promised is that executions stopped at one event
// control are told in the order they stopped there, that the update of the
// drives the run carries runs ahead of what the change wakes, since giving the
// names its source is given to is part of the change, and that the processes
// waiting together for a posedge, a negedge or either edge of a part are told
// ahead of every other wait for that edge of it.
//
// Nearly every wait puts something in a queue whenever the whole place
// changes, with nothing asked: a reaction, or the update of a drive the run
// carries (LRM 10.3.2). Those are kept in a list of their own, whatever else
// observes the place, which a change walks placing each and asking nothing. The
// reactions a change of some run of positions places so are kept apart from the
// other waits at their node, and are laid out in one array for a change to
// walk, from the positions it moved to the reactions reading them. The lists
// alone say who waits: the array is made from them, and is made again once one
// of those waits has joined, or has left while its reaction goes on.
//
// A place nothing observes is a value and one word, and a write of it asks that
// word alone. Whatever makes a write more than a store is reached through the
// word: that list, or a record holding it with everything rarer -- the tree of
// the other waits, the originals a per-interval observer is told from, the copy
// a sampled read answers from, when the place last changed, once a process left
// its wait here, and the procedural continuous assignments a variable was put
// under (LRM 10.6).
//
// A process that uses the place and is to be told before it is next acted on
// puts it in such a record too, but only until it is told: a place in one for
// nothing else is then as it was, so what telling costs falls on the one write
// that tells and on none after it. Linux tracks the pages a task writes the
// same way, a page being write-protected only until its first write.
//
// Deriving from this has to leave the derived cell's own address equal to the
// address of what waits on it: generated code hands a cell's address across a C
// boundary, where the pointer carries no type to adjust by.
class Observable {
  struct ObserverRecord;

 public:
  // A record the place is not in, held for it by whoever puts it back in one.
  using RecordAside = std::unique_ptr<ObserverRecord>;

  // Defined in this class's own source file: every cell a unit holds constructs
  // and destroys one, and a definition written here would be compiled again by
  // each such unit.
  Observable();
  Observable(const Observable&) = delete;
  auto operator=(const Observable&) -> Observable& = delete;
  Observable(Observable&&) = delete;
  auto operator=(Observable&&) -> Observable& = delete;
  ~Observable();

  // Whether the place keeps anything beside the list of waits a change places
  // in a queue with nothing asked, so that telling one may take more than
  // walking that list. Written here, and not in the library's own source,
  // because every store that changes a place asks it and the library's own
  // writes fold it.
  [[nodiscard]] auto HasObserverRecord() const noexcept -> bool {
    return observers_.InARecord();
  }

  // Tells the waits of a place that has some and no record that the whole place
  // changed. Never folded into a write, which then stays small enough to be
  // made where it is written and ends in a jump here.
  [[gnu::noinline]] void WakeReachedAlone();

  // Has the whole place hold another value, telling whoever is told of a
  // change (LRM 4.3). `already_held` answers whether it holds the same bits,
  // `overwrite` replaces them, and `changes` replaces them by bits known to
  // differ and answers whether the place then holds others. Where telling takes
  // more than placing waits in a queue, `replace_and_tell` does both, of a
  // value known to differ.
  //
  // The compare and the overwrite are made where the value is, and the walk
  // that places waits is handed the place alone, last, so the call is a jump. A
  // value never crosses a call, which a wide one could only do through a copy.
  // `replace_and_tell` is to be a call of what stands out of line, so that a
  // write of a place it is not needed for stays small enough to be made where
  // it is written.
  template <
      bool kComparedInPlace, class AlreadyHeld, class Overwrite, class Changes,
      class ReplaceAndTell>
  [[gnu::always_inline]] void StoreWhole(
      AlreadyHeld already_held, Overwrite overwrite, Changes changes,
      ReplaceAndTell replace_and_tell) {
    if (Quiet()) {
      overwrite();
      return;
    }
    StoreObserved<kComparedInPlace>(
        already_held, overwrite, changes, replace_and_tell);
  }

  // The same of a place something observes. Most writes of a large design give
  // a place the value it holds, so of the two questions -- whether that is so,
  // and who is told -- the one that reads less comes first: a value
  // `kComparedInPlace` says lies in the place is compared before the record of
  // its observers is read, so an equal write reads the place alone; any other
  // is compared only once someone would be told, which something sampling the
  // place is not.
  template <
      bool kComparedInPlace, class AlreadyHeld, class Overwrite, class Changes,
      class ReplaceAndTell>
  [[gnu::always_inline]] void StoreObserved(
      AlreadyHeld already_held, Overwrite overwrite, Changes changes,
      ReplaceAndTell replace_and_tell) {
    if constexpr (!kComparedInPlace) {
      if (!TellsChanges() && !HasUsersToTell()) {
        BeforeModifyPreponed(PartPath{});
        overwrite();
        return;
      }
    }
    if (already_held()) {
      return;
    }
    if (HasObserverRecord()) [[unlikely]] {
      replace_and_tell();
      return;
    }
    if (changes()) {
      WakeReachedAlone();
    }
  }

  // Whether a change of the place is to be told: some wait is enrolled on it,
  // or it keeps when it changed for one that was left.
  [[nodiscard]] auto TellsChanges() const noexcept -> bool {
    return observers_.InARecord() ? observers_.Record().HoldsWaits() ||
                                        observers_.Record().keeps_when_changed
                                  : !observers_.None();
  }

  // Has the place keep, for its life, when it last changed, so that a process
  // that left its wait here can tell whether a change passed it by.
  void KeepWhenChanged();
  // How many changes the design had told as an observer told of writes as
  // `told` says was last to be told of a change here, that change among them,
  // as far as the place kept that.
  [[nodiscard]] auto ChangedAt(WritesTold told) const noexcept -> std::uint64_t;
  // Has the place count as never having changed, in the open interval either:
  // it was filled with what a name shows while no name was kept here, which is
  // a change of none of them, whatever the place held before.
  void ForgetChanges();
  // Has the place keep when it changed where `left`, which a name now kept here
  // was kept at until now, does, counting what `left` kept as its own. No
  // interval holds an original of `left` then, so none has a change still to
  // tell of it: a place names share is written by the update giving them alone,
  // and a name goes back to one as such an update ends, and an update runs
  // between executions, where no interval is open.
  void CarryWhenChanged(const Observable& left);

  // Has the processes `used`, which is of this place, says are to be told told
  // before the place is next acted on, once.
  void TellBeforeActedOn(UsedPlace& used);

  // Asked before anything is done to the place that a process using it could
  // tell from its being left alone: its value replaced, in whole or in part, or
  // an override of it ended, which has the next assignment decide the value
  // though this one does not change it (LRM 10.6.1, 10.6.2). Each process using
  // it is told while the place still holds what it held.
  void BeforeActedOn() {
    if (HasUsersToTell()) {
      TellUsers();
    }
  }
  // Whether a process using the place is still to be told, which is no for a
  // place changed again before any of them ran.
  [[nodiscard]] auto HasUsersToTell() const noexcept -> bool {
    return observers_.InARecord() && observers_.Record().to_tell != nullptr;
  }

  // Whether a write of the place has nothing to do but store: no change of it
  // is anyone's to be told, before or after, and it was never put under a
  // procedural continuous assignment. Read off the one word a write asks, so a
  // "no" may be a place whose every observer has left, which the write that
  // follows finds out exactly. Forced inline, since every write of every place
  // stands on it.
  [[nodiscard, gnu::always_inline]] auto Quiet() const noexcept -> bool {
    return observers_.None();
  }

  // How far into the place that word lies, zero in a place `Quiet` holds of,
  // for a compiler asking it where the write stands.
  static constexpr auto ObserversOffset() -> std::size_t {
    static_assert(sizeof(Observers) == sizeof(void*));
    return offsetof(Observable, observers_);
  }
  // The bit of that word set once a takeover was ever begun over the place, for
  // the same reader.
  static constexpr auto TakenOverMark() -> std::uintptr_t {
    return Observers::kTakenOverMark;
  }

  // Whether a wait has been enrolled at a part inside the part at `at`, at a
  // run of its positions, or on an edge of it, which a write replacing that
  // part keeps what it replaced for, so each such wait is told whether what it
  // reads changed.
  [[nodiscard]] auto WatchedInside(const PartPath& at) const -> bool;

  // Enrols `membership` at `part`, until it is withdrawn or its observer ends.
  // A per-interval observer's membership has the place keep, from then on, the
  // original of each part an interval modifies.
  void Enrol(const VariablePart& part, WaitMembership& membership);
  // Takes `membership`, enrolled at `part`, off the place while its observer
  // goes on. A wait that ends with its reaction is only unlinked: a reaction
  // lasts as long as the run, and reaching one that has ended queues nothing.
  void Withdraw(const VariablePart& part, WaitMembership& membership);

  // Whether what `membership` observes is placed in the one queue design code
  // runs in once it is told of a change, asking nothing of the change or of
  // what observes.
  [[nodiscard]] static auto IsPlacedByBeingTold(
      const WaitMembership& membership) -> bool;
  // Whether that holds of every change as it lands, none being kept from it
  // until an interval ends.
  [[nodiscard]] static auto IsReachedAlone(const WaitMembership& membership)
      -> bool;

  // Tells the waits a write to the part at `written` reached, `change` being
  // what the write did to that part. The waits on the part itself are told the
  // change. The waits on each part holding it are told which of that part's
  // elements or members the write went into, so one watching only others is
  // passed over. The waits on each part inside it are told what the change
  // says became of that part, and a part it shows unchanged is passed over with
  // everything inside it. No other wait of the place is visited. Where the path
  // is inexact the write was at or inside the part, so every wait on it and
  // inside it is told only that it may have changed.
  // `accumulated` says whether the open interval holds the original of
  // what the write modified, so that a per-interval observer is told the write
  // only by the interval's net change when it ends.
  void TellChange(
      RuntimeEffects& effects, const PartPath& written, const Change& change,
      bool accumulated);

  // Whether a change of the whole place reaches every wait it has whatever the
  // change was: none is enrolled at a part of it or on an edge, and none is
  // told by an interval's net change instead. Asked only of a place with a
  // record, so it is defined in this class's own source file rather than
  // compiled again by every unit whose writes reach it.
  [[nodiscard]] auto EveryWaitReadsTheWhole() const noexcept -> bool;
  // Tells the waits on the whole of a place that it changed, one no other wait
  // of which is left to tell.
  void WakeEveryWait(RuntimeEffects& effects);

  // Whether the same holds of every wait of the place but those on runs of its
  // positions a change puts in a queue with nothing asked. A change of the
  // whole place is then told by placing what reads the positions it moved,
  // which runs nothing of the design, and then waking every other wait. Asked
  // only of a place with a record.
  [[nodiscard]] auto EveryWaitOnAPartIsReachedAlone() const noexcept -> bool;
  // Whether that is all a change of the place does to any wait it has: puts it
  // in a queue with nothing asked. Asked only of a place with a record.
  [[nodiscard]] auto EveryWaitIsReachedAlone() const noexcept -> bool;
  // Puts in their queue the readers, in such a place, of the positions `change`
  // moved.
  void PlaceReadersOfMoved(RuntimeEffects& effects, const Change& change);

  // Tells the waits on the part at `at`, on each part holding it and on each
  // part inside it that an interval left the part changed, `change`
  // being what became of it measured from its original.
  void TellIntervalChange(
      RuntimeEffects& effects, const PartPath& at, const Change& change);

  // Whether a modification of the place keeps the original of what it
  // modifies: a per-interval observer has enrolled on it, or something samples
  // it, either of which it goes on answering for the place's life. It says
  // nothing of whether anyone waits for the place to change. Written here
  // because every write that changes a place with something to consult asks it.
  [[nodiscard]] auto KeepsOriginals() const noexcept -> bool {
    return observers_.InARecord() &&
           (observers_.Record().accumulator != nullptr ||
            observers_.Record().preponed != nullptr);
  }

  // Whether something samples the place (LRM 16.5.1): every modification of it
  // then has it keep what it held in the Preponed region, whoever waits on it.
  [[nodiscard]] auto Sampled() const noexcept -> bool {
    return observers_.InARecord() && observers_.Record().preponed != nullptr;
  }

  // Asked by every modification of the part at `at` immediately before it
  // changes the part, with no code run in between. A process using the place is
  // told first, where the write has not told it already. Where the place
  // is sampled, it goes on answering for what it held in the Preponed region of
  // the current time slot. Where a per-interval observer watches, the open
  // interval keeps the part's original, which `copy` makes, unless the original
  // of a part holding it is kept already, and the answer is whether the
  // interval accumulated the modification -- an interval is open and the
  // original of the part or of a part holding it is kept. A part an inexact
  // path reaches is never kept for an interval, since what such a path names is
  // more than the part; it is accumulated only where a part holding it is.
  // Where neither keeps anything, which is nearly every place, it is a test of
  // one word.
  template <class Copy>
  [[nodiscard]] auto BeforeModify(const PartPath& at, Copy copy) -> bool {
    BeforeActedOn();
    if (!KeepsOriginals()) {
      return false;
    }
    return KeepOriginals(at, CopyOriginal(copy));
  }
  // The same of the bits `bits` of the integral value at `at`, whose words
  // `live` names: only the words they lie in are kept, so a write of a few bits
  // of a wide value keeps those few. It tells no process using the place, which
  // the write does before asking this. Out of line, since only a write that
  // found the place keeping originals then asks it.
  [[nodiscard]] auto BeforeModifyBits(
      const PartPath& at, value::IntegralView live, value::BitPositions bits)
      -> bool;

  // The same of a modification no interval accumulates -- a net moving what
  // it shows, or a write of a place none of whose waits is told per interval,
  // which tells its waits as it lands -- which matters only where something
  // samples the place or uses it.
  void BeforeModifyPreponed(const PartPath& at) {
    BeforeActedOn();
    if (Sampled()) {
      KeepPreponed(at);
    }
  }

  // Has the place, whose value of `type` lies at `live` for as long as the
  // place does, answer for what it held in the Preponed region of each time
  // slot from now on (LRM 16.5.1), for as long as it lives. Arming an armed
  // place changes nothing, since every read wants the same answer.
  void ArmSampling(const value::ValueType& type, const void* live);

  // The same, where what the place holds in the Preponed region of the current
  // slot is not what it holds now but what `show_default` has it show, as a
  // net's default sampled value at time zero is its type's default whatever it
  // shows (LRM 16.5.1). The place shows what it showed again before this
  // returns, and nothing is told of either change.
  void ArmSampling(
      const value::ValueType& type, void* live,
      base::FunctionRef<void()> show_default);

  // Has every sampled read of the place in the time slot `now` find the value
  // lying at `preponed`, which what is read through the place held then. Asked
  // only of a place something armed.
  void AnswerPreponed(const void* preponed, SimTime now);

  // Where the value the part lying at `live` held in the Preponed region of
  // the current time slot lies (LRM 16.5.1, 4.4.2.1): `live` where nothing has
  // modified the place in this slot, and the same part of what the place held
  // then otherwise, which every read of the part in the slot finds. Asked only
  // of a place something armed.
  [[nodiscard]] auto Preponed(const void* live) -> const void*;

  // Visits every wait enrolled on this place and on any part of it, with the
  // part it is enrolled at. `visit` neither enrols a wait here nor takes one
  // away.
  void ForEachEnrolled(
      base::FunctionRef<void(const VariablePart&, WaitMembership&)> visit);

  // Visits each list of waits a write of `written` reaches, whatever it changes
  // there, as a write telling only that `written` may have changed visits
  // them; a write of the whole place is handed as the whole place where its
  // waits may stand in several lists.
  void ForEachWaitListReachedBy(
      const VariablePart& written, base::FunctionRef<void(WaitsReached)> visit);

  // Visits each list holding a wait enrolled on this place or any part of it.
  void ForEachWaitList(base::FunctionRef<void(WaitsReached)> visit);

 protected:
  // Whether a takeover was ever begun over the place, in effect or not, which
  // the word a write asks says by itself.
  [[nodiscard, gnu::always_inline]] auto EverTakenOver() const noexcept
      -> bool {
    return observers_.EverTakenOver();
  }
  // Those begun over it, asked only where one was.
  [[nodiscard]] auto TakeoversBegun() const -> VariableTakeovers& {
    return *observers_.Record().takeovers;
  }
  // Has the place keep `takeovers`, made as the first begins, for its life: the
  // evaluation of one that ended goes on until it learns that it did, by a
  // generation no later takeover may carry again.
  void KeepTakeovers(std::unique_ptr<VariableTakeovers> takeovers);

 private:
  struct Runs;
  struct Children;
  // One part some wait is enrolled at or under, the whole place at the root:
  // the waits on all of it, the waits on runs of its positions, and the nodes
  // of the parts inside it, none of the last two until a wait is enrolled on
  // one. The waits on runs that place a reaction in the queue of design code
  // with nothing asked are kept apart from every other: a wait that comes and
  // goes is never among them, so they stand still while the design runs.
  struct Node {
    EdgeLists whole;
    std::unique_ptr<Runs> runs;
    std::unique_ptr<Runs> runs_reached_alone;
    std::unique_ptr<Children> children;

    // Whether no wait was ever enrolled on less than all of the part.
    [[nodiscard]] auto OnlyWhole() const noexcept -> bool {
      return runs == nullptr && runs_reached_alone == nullptr &&
             children == nullptr;
    }

    // Visits the waits on runs, those of each kind some wait is of.
    template <class Fn>
    void ForEachRuns(Fn fn) {
      for (Runs* const kind : {runs.get(), runs_reached_alone.get()}) {
        if (kind != nullptr) {
          fn(*kind);
        }
      }
    }
  };

  // Everything a write of the place may have to consult, where that is more
  // than waits a change places in a queue with nothing asked: those waits;
  // every other, as the tree of the place's parts; the originals of what an
  // interval modified, once a per-interval observer enrols; what the place held
  // in the Preponed region of the slot that last modified it, once something
  // samples the place; the takeovers of a variable, once one was begun; when
  // the place last changed, once a process left its wait here; and the
  // processes to be told before the place is next acted on, while any are. The
  // place stays for its life in one made for any but the last, so nothing a
  // walk of its waits reaches is ever moved. One for the last alone holds
  // beside them only the waits a place in no record lists.
  struct ObserverRecord {
    ObserverRecord();
    ObserverRecord(const ObserverRecord&) = delete;
    auto operator=(const ObserverRecord&) -> ObserverRecord& = delete;
    ObserverRecord(ObserverRecord&&) = delete;
    auto operator=(ObserverRecord&&) -> ObserverRecord& = delete;
    ~ObserverRecord();

    IntrusiveHList<WaitMembership> reached_alone;
    Node root;
    // Where the processes to be told are found, none where there are none.
    UsedPlace* to_tell = nullptr;
    std::unique_ptr<IntervalAccumulator> accumulator;
    std::unique_ptr<PreponedSnapshot> preponed;
    std::unique_ptr<VariableTakeovers> takeovers;
    // How many changes the design had told as the place last changed, which is
    // when an observer told of each write was last to be told, and whether that
    // is kept for a wait that was left, so that a change is told though no wait
    // stands. The same time of an observer told per interval is kept beside the
    // originals.
    std::uint64_t changed_at = 0;
    bool keeps_when_changed = false;
    // Whether the place stays in it once the processes to be told are.
    bool stays = false;

    [[nodiscard]] auto HoldsWaits() const noexcept -> bool {
      return !reached_alone.Empty() || !root.whole.Empty() || !root.OnlyWhole();
    }
  };

  // Who observes the place, in one word, which every write asks: zero where
  // nobody does; the head of a list where every observer is a wait a change of
  // the whole place puts in a queue of design code with nothing asked; and the
  // address of a record otherwise, told apart by its low bit, which no node of
  // the list has set. What a program runs is placed in the reactive region set
  // and told as every other wait is, so placing what the list holds asks
  // nothing of any of it.
  //
  // The next bit says a takeover was ever begun over the place, which a write
  // asks before it compares, so a write giving a place the value it holds
  // reads the place alone. It is never cleared: whether one overrides a write
  // now is the takeovers' own to answer.
  //
  // The third says the place shows what it held in the Preponed region of the
  // current time slot, so a sampled read (LRM 16.5.1) reads the place alone.
  // Only a place something samples has it. It is cleared before a modification
  // and set again by the first sampled read of a later slot, so nothing is done
  // to a place as a slot ends, and a clear one says only that the read asks
  // which slot the kept copy answers for.
  class Observers {
   public:
    using ReachedAloneList = IntrusiveHList<WaitMembership>;
    static constexpr std::uintptr_t kTakenOverMark = 2;

    Observers();
    Observers(const Observers&) = delete;
    auto operator=(const Observers&) -> Observers& = delete;
    // Non-movable: a list's last node points at its head's address.
    Observers(Observers&&) = delete;
    auto operator=(Observers&&) -> Observers& = delete;
    ~Observers();

    [[nodiscard, gnu::always_inline]] auto None() const noexcept -> bool {
      return std::bit_cast<std::uintptr_t>(word_) == 0;
    }
    [[nodiscard, gnu::always_inline]] auto InARecord() const noexcept -> bool {
      return (std::bit_cast<std::uintptr_t>(word_) & kRecordMark) != 0;
    }
    [[nodiscard, gnu::always_inline]] auto EverTakenOver() const noexcept
        -> bool {
      return (std::bit_cast<std::uintptr_t>(word_) & kTakenOverMark) != 0;
    }
    [[nodiscard]] auto ShowsPreponed() const noexcept -> bool {
      return (std::bit_cast<std::uintptr_t>(word_) & kShowsPreponedMark) != 0;
    }
    // Asked only where they are in a record they stay in.
    void SetShowsPreponed(bool shows);

    // Asked only where they are in a record.
    [[nodiscard, gnu::always_inline]] auto Record() const noexcept
        -> ObserverRecord& {
      return *std::bit_cast<ObserverRecord*>(
          std::bit_cast<std::uintptr_t>(word_) & ~kMarks);
    }
    // Asked only where they are not.
    [[nodiscard]] auto OnlyReachedAlone() noexcept -> ReachedAloneList& {
      return *std::launder(RoomOfTheList());
    }
    // The same waits, wherever they are kept.
    [[nodiscard]] auto ReachedAlone() noexcept -> ReachedAloneList& {
      return InARecord() ? Record().reached_alone : OnlyReachedAlone();
    }

    // The record, which they stay in from here on, made where there is none
    // yet, the list moving into it. Asked only while nothing walks the list.
    [[nodiscard]] auto EnsureRecord() -> ObserverRecord&;

    void KeepTakeovers(std::unique_ptr<VariableTakeovers> takeovers);

    // Puts them, in no record, in `record`, one holding nothing, the list
    // moving into it. Asked only while nothing walks the list, as is taking
    // them out again.
    void PutIn(RecordAside record);
    // Takes them out of the record, one they do not stay in, the list moving
    // back, which leaves the record holding nothing.
    [[nodiscard]] auto TakeOut() -> RecordAside;

   private:
    static constexpr std::uintptr_t kRecordMark = 1;
    static constexpr std::uintptr_t kShowsPreponedMark = 4;
    static constexpr std::uintptr_t kMarks =
        kRecordMark | kTakenOverMark | kShowsPreponedMark;

    using Word = std::array<std::byte, sizeof(std::uintptr_t)>;
    static_assert(sizeof(ReachedAloneList) == sizeof(Word));
    static_assert(alignof(ObserverRecord) > kMarks);

    // The word as where the list lies, while they are in no record.
    [[nodiscard]] auto RoomOfTheList() noexcept -> ReachedAloneList* {
      void* const room = word_.data();
      return static_cast<ReachedAloneList*>(room);
    }

    alignas(ReachedAloneList) Word word_{};
  };

  // The node of the part at `at`, none where no wait has needed one.
  [[nodiscard]] auto NodeOf(const PartPath& at) const -> Node*;
  // The same, made if no wait has needed it yet.
  [[nodiscard]] auto EnsureNodeOf(const PartPath& at) -> Node&;
  // What keeps the originals of the parts an interval modifies, made if no
  // per-interval observer has needed it yet.
  auto EnsureAccumulator() -> IntervalAccumulator&;

  // Places each wait of `enrolled` that is not already queued in the one queue
  // they are all placed into, an update at its front and the rest at its back,
  // the queue asked of the runtime once for them all. Placing one asks nothing
  // more and runs nothing of the design, so no wait enrols here or leaves while
  // it goes. A reaction that left some of its waits takes them up again before
  // any is placed.
  void PlaceEach(
      RuntimeEffects& effects, IntrusiveHList<WaitMembership>& enrolled);

  // What a walk of the waits does with those it comes to: with a list of them,
  // and with those on runs that are reached alone.
  template <class Tell>
  struct EachList;
  struct EachWait;

  template <class Tell>
  void TellAround(const PartPath& at, const Change& change, const Tell& tell);
  // Folded into each walk, since most writes tell one node and nothing else.
  template <class Tell>
  [[gnu::always_inline]] static void TellNode(
      Node& node, const Change& change, const Tell& tell);
  template <class Tell>
  static void TellInside(Node& holding, const Change& change, const Tell& tell);

  // Never folded into a write, since telling runs processes and a write that
  // tells no one would save registers for it.
  [[gnu::noinline]] void TellUsers();

  [[nodiscard]] auto KeepOriginals(const PartPath& at, CopyOriginal copy)
      -> bool;
  void KeepPreponed(const PartPath& at);
  // The place no longer shows its value of the Preponed region itself, a
  // modification being about to be made or an answer handed to it. Answers with
  // what keeps that value, none where nothing samples the place.
  [[nodiscard]] auto StopShowingPreponed() -> PreponedSnapshot*;

  // The region a change queues every reaction reached alone in, where design
  // code runs (LRM 4.5).
  static constexpr support::Region kRegionOfReachedAlone =
      support::Region::kActive;

  Observers observers_;
};

}  // namespace lyra::runtime
