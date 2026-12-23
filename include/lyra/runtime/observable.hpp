#pragma once

#include <memory>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/part_waits.hpp"
#include "lyra/runtime/preponed_snapshot.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/runtime/waits_reached.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// What only a variable something takes over keeps. Almost no variable is
// taken over, so this exists only once one is, beside whatever else a
// write of the variable consults. A write asks it whether a procedural
// continuous assignment overrides the write (LRM 10.6), and one through a
// reference to part of the variable, which knows the part's type and not the
// variable's, has it take the write where it lands.
class RareWriteState {
 public:
  RareWriteState();
  RareWriteState(const RareWriteState&) = delete;
  auto operator=(const RareWriteState&) -> RareWriteState& = delete;
  RareWriteState(RareWriteState&&) = delete;
  auto operator=(RareWriteState&&) -> RareWriteState& = delete;
  virtual ~RareWriteState();

  [[nodiscard]] virtual auto OverridesWrites() const -> bool = 0;

  // A write of part of the variable while a procedural continuous assignment
  // overrides its writes: `write` lands it in the part where it lies, and the
  // variable then shows each takeover over what it holds again, telling
  // whoever waits on it what moved. A takeover may hold some of a part and not
  // the rest (LRM 10.6.2), so the write shows wherever none holds.
  virtual void WritePart(OwnedCall write) = 0;
};

// A place where something happens that activations wait for: an observable cell
// or a net taking a new value (LRM 4.3 calls that an update event), a named
// event being triggered (LRM 15.5.1). The waits enrolled here are the whole of
// what such an occurrence is reported to -- nothing else reads one -- so an
// occurrence where none is enrolled has nothing to report, and may skip the
// work of describing itself. A wait stays enrolled for as long as the frame
// holding it does, parked there or not, so an occurrence where one is enrolled
// is described whether or not anything is parked at it yet.
//
// A wait is enrolled at the part of the place it watches (LRM 9.2.2.2.1 has a
// procedure's list hold parts of a variable, and 9.2.2.2 has two procedures
// assign two of them). The place keeps those waits as a tree shaped like its
// parts: the waits on the whole are at the root, and the waits on a part are
// at the node the part's path leads to, each node made when a wait first
// needs it. A node holds the waits on all of the value there and, apart, the
// waits on each run of its positions some wait reads -- bits of a packed value,
// elements of an array read as a slice (LRM 7.4.5) -- since such a run is a
// part as much as a member is. A write tells the waits at the node it wrote,
// at every node above it and at every node below it, and visits no other; at
// each, it visits the runs holding a position it moved and no other run, and
// in each part it reaches, a wait for an edge the part's least significant bit
// did not make is not visited either. Its cost so follows the parts it changed
// and the waits on them, however many other waits the place has.
//
// A write tells part by part -- each part holding the one written, that part,
// its runs, the parts inside it -- and the waits on one part in the order they
// were enrolled, whatever each waits for, but for the update of the drives the
// run carries, which is told first, since giving the names its source is given
// to is part of the change; the order across parts is the tool's to choose
// (LRM 4.7).
//
// Nearly every wait puts something in a queue whenever the whole place
// changes, with nothing asked: a reaction, or the update of a drive the run
// carries (LRM 10.3.2). Where those are every wait the place has, all placed
// into one queue, a write that changes it only places each, the lot at once.
// The place then keeps them in a list of their own and nothing more, so a
// write asks one pointer whether there is anything else to consult and walks
// that list asking nothing; the tree, the originals a per-interval observer is
// told from, the copy a sampled read answers from, and what the place's kind
// keeps are made the first time one is needed. Once any other wait enrols,
// those join it at the root, ahead of it, so they keep their place before it.
//
// Deriving from this has to leave the derived cell's own address equal to the
// address of what waits on it: generated code hands a cell's address across a C
// boundary, where the pointer carries no type to adjust by.
class Observable {
 public:
  // Defined in this class's own source file: every cell a unit holds constructs
  // and destroys one, and a definition written here would be compiled again by
  // each such unit.
  Observable();
  Observable(const Observable&) = delete;
  auto operator=(const Observable&) -> Observable& = delete;
  Observable(Observable&&) = delete;
  auto operator=(Observable&&) -> Observable& = delete;
  ~Observable();

  // Whether a write has anything to consult beyond what it places in a queue
  // with nothing asked. Written here, and not in the library's own source,
  // because every store asks it and the library's own writes fold it.
  [[nodiscard]] auto Extended() const noexcept -> bool {
    return extension_ != nullptr;
  }

  // Whether something a change of the whole place puts in a queue with
  // nothing asked is enrolled where nothing else is. Asked by every store of a
  // place with nothing else to consult.
  [[nodiscard]] auto HasReachedAlone() const noexcept -> bool {
    return !reached_alone_.Empty();
  }

  // Tells those, of a place where one is enrolled, that the whole place
  // changed, which places each that is not already queued in the one queue
  // they are all placed into, an update at its front and the rest at its back,
  // where the queue is asked of the runtime once for them all. Placing
  // one asks nothing more and runs nothing of the design, so no wait enrols
  // here or leaves while it goes. Never folded into a write, which then stays
  // small enough to be made where it is written and ends in a jump here.
  [[gnu::noinline]] void WakeReachedAlone();

  // A write of the whole place, of one with nothing to consult but what it
  // places in a queue, which is nearly every write of a variable or a net: the
  // compare and the overwrite are made where the value is, `already_held`
  // answering whether the place holds the same bits, `overwrite` replacing
  // them, and `changes` replacing them by bits known to differ and answering
  // whether the place then holds others, and the walk that places those is
  // handed the place alone, last, so the call is a jump. A value never crosses
  // a call, which a wide one could only do through a copy.
  template <class AlreadyHeld, class Overwrite, class Changes>
  void StoreReachedAlone(
      AlreadyHeld already_held, Overwrite overwrite, Changes changes) {
    if (!HasReachedAlone()) {
      overwrite();
      return;
    }
    if (already_held() || !changes()) {
      return;
    }
    WakeReachedAlone();
  }

  [[nodiscard]] auto HasEnrolled() const noexcept -> bool {
    return HasReachedAlone() ||
           (extension_ != nullptr && extension_->HoldsWaits());
  }

  // Whether a write has nothing to do but store: no wait is enrolled here and
  // there is nothing else to consult. Read off the two words a write asks
  // first, so a "no" may be a place that turns out to have nothing to tell,
  // which the write that follows finds out exactly. Forced inline, since every
  // write of every place stands on it.
  [[nodiscard, gnu::always_inline]] auto Quiet() const noexcept -> bool {
    return reached_alone_.Empty() && extension_ == nullptr;
  }

  // Whether a wait has been enrolled at a part inside the part at `at`, at a
  // run of its positions, or on an edge of it, which a write replacing that
  // part keeps what it replaced for, so each such wait is told whether what it
  // reads changed.
  [[nodiscard]] auto WatchedInside(const PartPath& at) const -> bool;

  // Enrols `membership` at `part`, for its awaiter's whole life. A
  // per-interval observer's membership has the place keep, from then on, the
  // original of each part an interval modifies.
  void Enrol(const VariablePart& part, WaitMembership& membership);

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

  // The waits a write of the whole place reaches, where they are every wait
  // the place has -- none is enrolled at a part of it -- each reads the whole
  // place and the place keeps no originals, so a change of the whole reaches
  // every one of them whatever the change was, and a write telling them keeps
  // nothing. None otherwise. Asked
  // only of a place with anything else to consult, so it is defined in this
  // class's own source file rather than compiled again by every unit whose
  // writes reach it.
  [[nodiscard]] auto WaitsAllReadingTheWhole() noexcept
      -> IntrusiveHList<WaitMembership>*;

  // Tells the waits on the part at `at`, on each part holding it and on each
  // part inside it that an interval left the part changed, `change`
  // being what became of it measured from its original.
  void TellIntervalChange(
      RuntimeEffects& effects, const PartPath& at, const Change& change);

  // Whether a modification of the place keeps the original of what it
  // modifies: a per-interval observer has enrolled on it, or something samples
  // it, either of which it goes on answering for the place's life. Written here
  // because every watched write asks it as it opens.
  [[nodiscard]] auto KeepsOriginals() const noexcept -> bool {
    return extension_ != nullptr && (extension_->accumulator != nullptr ||
                                     extension_->preponed != nullptr);
  }

  // Whether something samples the place (LRM 16.5.1): every modification of it
  // then has it keep what it held in the Preponed region, whoever waits on it.
  [[nodiscard]] auto Sampled() const noexcept -> bool {
    return extension_ != nullptr && extension_->preponed != nullptr;
  }

  // Asked by every modification of the part at `at` immediately before it
  // changes the part, with no code run in between. Where the place is sampled,
  // it goes on answering for what it held in the Preponed region of the
  // current time slot. Where a per-interval observer watches, the open interval
  // keeps the part's original, which `copy` makes, unless the original of a
  // part holding it is kept already, and the answer is whether the interval
  // accumulated the modification -- an interval is open and the original of
  // the part or of a part holding it is kept. A part an inexact path reaches is
  // never kept for an interval, since what such a path names is more than the
  // part; it is accumulated only where a part holding it is. Where neither
  // keeps anything, which is nearly every place, it is a null test.
  template <class Copy>
  [[nodiscard]] auto BeforeModify(const PartPath& at, Copy copy) -> bool {
    if (!KeepsOriginals()) {
      return false;
    }
    return KeepOriginals(at, CopyOriginal(copy));
  }
  // The same of the bits `bits` of the integral value at `at`, whose words
  // `live` names: only the words they lie in are kept, so a write of a few bits
  // of a wide value keeps those few. Out of line, since only a write that found
  // the place keeping originals as it opened asks it.
  [[nodiscard]] auto BeforeModifyBits(
      const PartPath& at, value::IntegralView live, value::BitPositions bits)
      -> bool;

  // The same of a modification no interval accumulates -- a net moving what
  // it shows, which tells its waits as it lands -- which matters only where
  // something samples the place.
  void BeforeModifyPreponed(const PartPath& at) {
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
  // the time slot `now` lies (LRM 16.5.1, 4.4.2.1): `live` where nothing has
  // modified the place in this slot, and the same part of what the place held
  // then otherwise, which every read of the part in the slot finds. Asked only
  // of a place something armed.
  [[nodiscard]] auto Preponed(const void* live, SimTime now) const -> const
      void*;

  // Visits every wait enrolled on this place and on any part of it, with the
  // part it is enrolled at. `visit` neither enrols a wait here nor takes one
  // away.
  void ForEachEnrolled(
      base::FunctionRef<void(const VariablePart&, WaitMembership&)> visit);

  // Visits each list of waits a write of `written` reaches, whatever it changes
  // there, as a write telling only that `written` may have changed visits
  // them; a write of the whole place is handed as the whole place.
  void ForEachWaitListReachedBy(
      const VariablePart& written, base::FunctionRef<void(WaitsReached)> visit);

  // Visits each list holding a wait enrolled on this place or any part of it.
  void ForEachWaitList(base::FunctionRef<void(WaitsReached)> visit);

 protected:
  // What a variable keeps once it is taken over, none until then;
  // installed once, and kept for the variable's life. Asked by every question
  // a write of a variable asks of it, so it is read where they are written.
  [[nodiscard]] auto Rare() const noexcept -> RareWriteState* {
    return extension_ == nullptr ? nullptr : extension_->rare.get();
  }
  void InstallRare(std::unique_ptr<RareWriteState> rare);

 private:
  struct Runs;
  struct Children;
  // One part some wait is enrolled at or under, the whole place at the root:
  // the waits on all of it, the waits on runs of its positions, and the nodes
  // of the parts inside it, none of the last two until a wait is enrolled on
  // one.
  struct Node {
    EdgeLists whole;
    std::unique_ptr<Runs> runs;
    std::unique_ptr<Children> children;
  };

  // Everything a write of the place consults beyond what it places in a queue
  // with nothing asked: every other wait, as the tree of its parts; the
  // originals of what an interval modified, once a per-interval observer
  // enrols; what the place held in the Preponed region of the slot that last
  // modified it, once something samples the place; and what a variable keeps
  // once it is taken over. Made the first time one is needed and kept for the
  // place's life, so nothing a walk of its waits reaches is ever moved.
  struct Extension {
    Node root;
    std::unique_ptr<IntervalAccumulator> accumulator;
    std::unique_ptr<PreponedSnapshot> preponed;
    std::unique_ptr<RareWriteState> rare;

    // Whether any wait is kept here, which is then where every wait of the
    // place is kept.
    [[nodiscard]] auto HoldsWaits() const noexcept -> bool {
      return !root.whole.Empty() || root.runs != nullptr ||
             root.children != nullptr;
    }
  };

  [[nodiscard]] auto TheExtension() -> Extension&;

  // The memberships at `part` waiting for `edge`, its node made if no wait
  // has needed it yet.
  [[nodiscard]] auto EnrolledAt(
      const VariablePart& part, support::EventEdge edge)
      -> IntrusiveHList<WaitMembership>&;

  template <class Tell>
  void TellAround(const PartPath& at, const Change& change, const Tell& tell);
  template <class Tell>
  static void TellNode(Node& node, const Change& change, const Tell& tell);
  template <class Tell>
  static void TellInside(Node& holding, const Change& change, const Tell& tell);

  [[nodiscard]] auto KeepOriginals(const PartPath& at, CopyOriginal copy)
      -> bool;
  void KeepPreponed(const PartPath& at);

  // The region set everything reached alone runs in, design code's (LRM
  // 24.3.1), whose Active region's queue a change places it all into.
  static constexpr RegionSet kRegionsOfReachedAlone = kActiveRegionSet;

  // What a change of the whole place puts in a queue of design code with
  // nothing asked, where nothing else is enrolled; empty otherwise. What a
  // program runs is placed in the reactive region set and told as every other
  // wait is, so placing these asks nothing of any of them.
  IntrusiveHList<WaitMembership> reached_alone_;
  // None until a write has anything else to consult.
  std::unique_ptr<Extension> extension_;
};

}  // namespace lyra::runtime
