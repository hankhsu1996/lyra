#pragma once

#include <memory>
#include <vector>

#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/part_waits.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// What only a variable something samples or takes over keeps. Almost no
// variable is either, so this exists only once one is, beside whatever else a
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
// needs it. A write then tells the waits at the node it wrote, at every node
// above it and at every node below it, and visits no other; at each, a wait for
// an edge the write did not make is not visited either.
//
// Nearly every wait is a reaction that any change of the whole place wakes
// into a queue with nothing asked, and where those are every wait the
// place has, all woken into one queue, a write that changes it only places
// each, the lot at once. The place then keeps them in a list of their own and
// nothing more, so a write asks one pointer whether there is anything else to
// consult and walks that list asking nothing; the tree, the originals a
// per-interval observer is told from, and what the place's kind keeps are made
// the first time one is needed. Once any other wait enrols, those reactions
// join it at the root, ahead of it, so every wait is told in the order it was
// enrolled.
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

  // Whether a write has anything to consult beyond the reactions it wakes
  // with nothing asked. Written here, and not in the library's own source,
  // because every store asks it and the library's own writes fold it.
  [[nodiscard]] auto Extended() const noexcept -> bool {
    return extension_ != nullptr;
  }

  // Whether a reaction that a change of the whole place wakes with nothing
  // asked is enrolled where nothing else is. Asked by every store of a place
  // with nothing else to consult.
  [[nodiscard]] auto HasReachedAlone() const noexcept -> bool {
    return !reached_alone_.Empty();
  }

  // Tells those reactions, of a place where one is enrolled, that the whole
  // place changed, which places each that is blocked in the one queue they are
  // all woken into. Placing one asks nothing of the runtime and runs nothing of
  // the design, so no wait enrols here or leaves while it goes. Never folded
  // into a write, which then stays small enough to be made where it is written
  // and ends in a jump here.
  [[gnu::noinline]] void WakeReachedAlone();

  // A write of the whole place, of one with nothing to consult but those
  // reactions, which is nearly every write of a variable or a net: the compare
  // and the overwrite are made where the value is, `already_held` answering
  // whether the place holds the same bits and `overwrite` replacing them, and
  // the walk that wakes the reactions is handed the place alone, last, so the
  // call is a jump. A value never crosses a call, which a wide one could only
  // do through a copy.
  template <class AlreadyHeld, class Overwrite>
  void StoreReachedAlone(AlreadyHeld already_held, Overwrite overwrite) {
    const bool wakes = HasReachedAlone();
    if (wakes && already_held()) {
      return;
    }
    overwrite();
    if (wakes) {
      WakeReachedAlone();
    }
  }

  [[nodiscard]] auto HasEnrolled() const noexcept -> bool {
    return HasReachedAlone() ||
           (extension_ != nullptr && extension_->HoldsWaits());
  }

  // Whether a wait has been enrolled at a part inside the part at `at`, or at
  // that part reading some of its positions rather than all of it -- a slice of
  // an array (LRM 7.4.5) -- which a write replacing that part keeps what it
  // replaced for, so each such wait is told whether what it reads changed.
  [[nodiscard]] auto WatchedInside(const PartPath& at) const -> bool;

  // Enrols `membership` at the part `path` leads to, the whole of this place
  // where the path is empty, for its awaiter's whole life. A per-interval
  // observer's membership has the place keep, from then on, the original of
  // each part an interval modifies.
  void Enrol(const PartPath& path, WaitMembership& membership);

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
  // place and no per-interval observer watches it, so a change of the whole
  // reaches every one of them whatever the change was. None otherwise. Asked
  // only of a place with anything else to consult, so it is defined in this
  // class's own source file rather than compiled again by every unit whose
  // writes reach it.
  [[nodiscard]] auto WaitsAllReadingTheWhole() noexcept
      -> IntrusiveList<WaitMembership>*;

  // Tells the waits on the part at `at`, on each part holding it and on each
  // part inside it that an interval left the part changed, `change`
  // being what became of it measured from its original.
  void TellIntervalChange(
      RuntimeEffects& effects, const PartPath& at, const Change& change);

  // Whether a per-interval observer has enrolled on the place, which it goes on
  // answering for the place's life, and which is when a modification of it may
  // keep an original. Written here because every watched write asks it.
  [[nodiscard]] auto WatchedPerInterval() const noexcept -> bool {
    return extension_ != nullptr && extension_->accumulator != nullptr;
  }

  // Asked by every modification of the part at `at` immediately before it
  // changes the part, with no code run in between: has the open interval keep
  // the part's original, which `copy` makes, where none of a part holding it is
  // kept already, and answers whether the interval accumulated the modification
  // -- an interval is open, a per-interval observer watches the place, and the
  // original of the part or of a part holding it is kept. A part an inexact
  // path reaches is never kept itself, since what such a path names is more
  // than the part; it is accumulated only where a part holding it is. Where no
  // per-interval observer watches, which is every place of a design built
  // without the dialect, it is a null test.
  template <class Copy>
  [[nodiscard]] auto BeforeModify(const PartPath& at, Copy copy) -> bool {
    if (!WatchedPerInterval()) {
      return false;
    }
    return Accumulate(at, CopyOriginalBy(copy));
  }
  // The same of the bits `bits` of the integral value at `at`, whose words
  // `live` names: only the words they lie in are kept, so a write of a few bits
  // of a wide value keeps those few. Out of line, since only a write that found
  // a per-interval observer enrolled on the place as it opened asks it.
  [[nodiscard]] auto BeforeModifyBits(
      const PartPath& at, value::IntegralView live, value::BitPositions bits)
      -> bool;

  // One wait enrolled here, with the path of the part it is enrolled at.
  struct Enrolled {
    PartPath path{};
    WaitMembership* membership = nullptr;
  };
  // Every wait enrolled on this place and on any part of it.
  [[nodiscard]] auto EveryEnrolled() -> std::vector<Enrolled>;

 protected:
  // What a variable keeps once it is sampled or taken over, none until then;
  // installed once, and kept for the variable's life. Asked by every question
  // a write of a variable asks of it, so it is read where they are written.
  [[nodiscard]] auto Rare() const noexcept -> RareWriteState* {
    return extension_ == nullptr ? nullptr : extension_->rare.get();
  }
  void InstallRare(std::unique_ptr<RareWriteState> rare);

 private:
  struct Children;
  // One part some wait is enrolled at or under, the whole place at the root:
  // the waits on it, the nodes of the parts inside it, none until a wait is
  // enrolled on one, and whether a wait on it reads some of its positions
  // rather than all of it, so a write replacing it keeps what it held for that
  // wait.
  struct Node {
    PartWaits enrolled;
    std::unique_ptr<Children> children;
    bool positions_read = false;
  };

  // Everything a write of the place consults beyond the reactions it wakes
  // with nothing asked: every other wait, as the tree of its parts; the
  // originals of what an interval modified, once a per-interval observer
  // enrols; and what a variable keeps once it is sampled or taken over. Made
  // the first time one is needed and kept for the place's life, so nothing a
  // walk of its waits reaches is ever moved.
  struct Extension {
    Node root;
    std::unique_ptr<IntervalAccumulator> accumulator;
    std::unique_ptr<RareWriteState> rare;

    // Whether any wait is kept here, which is then where every wait of the
    // place is kept, in the order it was enrolled.
    [[nodiscard]] auto HoldsWaits() const noexcept -> bool {
      return !root.enrolled.Empty() || root.children != nullptr;
    }
  };

  [[nodiscard]] auto TheExtension() -> Extension&;

  // The memberships at the part `path` leads to, the node made if no wait has
  // needed it yet, noted from then on as one some of whose positions a wait
  // reads where `reads_positions` says so.
  [[nodiscard]] auto EnrolledAt(const PartPath& path, bool reads_positions)
      -> PartWaits&;

  template <class Tell>
  void TellAround(const PartPath& at, const Change& change, Tell tell);
  template <class Tell>
  void TellInside(Node& holding, const Change& change, Tell tell);

  [[nodiscard]] auto Accumulate(const PartPath& at, CopyOriginal copy) -> bool;

  // The reactions that a change of the whole place wakes with nothing asked,
  // all woken into one queue, where nothing else is enrolled; empty
  // otherwise.
  IntrusiveList<WaitMembership> reached_alone_;
  // None until a write has anything else to consult.
  std::unique_ptr<Extension> extension_;
};

}  // namespace lyra::runtime
