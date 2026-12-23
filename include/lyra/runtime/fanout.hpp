#pragma once

#include <memory>
#include <utility>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

struct ConnectedName;

// The one value the targets of a source's continuous drives are kept in while
// nothing acts on any of them, where they do not read the source itself: what
// waits on any of those targets is enrolled on it. It is a variable of the
// targets' type that nothing in the design declares, so every wait, every
// sampled read and every write reaches it as it reaches any other.
class SharedValue {
 public:
  // A variable of the type `held`, the storage of a target's own value, holds
  // one of. Only a target knows what that type is where it is compiled.
  template <class HeldAs>
  [[nodiscard]] static auto Like(const HeldAs& held) -> SharedValue {
    return SharedValue(MakeCellLike(held));
  }

  // The reference to the whole of it.
  [[nodiscard]] auto Reference() const -> const ErasedReference& {
    return reference_;
  }

  // Takes the value lying at `bytes`, whoever waits on it told what moved (LRM
  // 4.3).
  void Set(const void* bytes) {
    set_(cell_.get(), bytes);
  }

 private:
  template <class C>
  explicit SharedValue(std::shared_ptr<C> cell)
      : reference_(WholeReference(*cell)),
        cell_(std::move(cell)),
        set_([](void* variable, const void* bytes) {
          static_cast<C*>(variable)->SetBytes(bytes);
        }) {
  }

  ErasedReference reference_;
  std::shared_ptr<void> cell_;
  void (*set_)(void* variable, const void* bytes);
};

// The targets a source is given to by continuous drives that each give the
// whole of it, unchanged and with no delay (LRM 10.3.2, 23.3.3), and the update
// of all of them: a change of the source queues it in the active region set,
// once however many changes come before it runs, so each target takes what the
// source holds once its writers have stopped, as each assignment evaluated then
// would give it (LRM 4.9.1). It is part of the change that queued it, so it
// runs ahead of every process that change woke: what waits on the source and
// what waits on a target are reached together, whether the target is kept in a
// value of its own or not, and the order the processes run in never depends on
// which.
//
// A target something acts on in the middle of its own change -- a procedural
// continuous assignment, a write from foreign code, a waiter run at the
// occurrence -- is kept in the value it holds of its own. Every other target is
// kept in one place with the rest: the source's own storage, where one drive
// alone writes the source and nothing acts on it either, which makes the same
// single write such an update would; and otherwise one value shared by them
// all, which the update writes once. So a change of a source costs one write
// for each target something acts on and at most one for all the rest.
//
// A target goes back to the others at the end of an update, once an update of
// an earlier time slot left the two values equal and nothing acted on the
// target since: both then hold one value now and held one value as the slot
// began, so neither a read, a wait nor a sampled read (LRM 16.5.1) can tell
// which of them the target names. Each return doubles how many updates the next
// one waits for, so a target acted on again and again goes back and forth a
// number of times logarithmic in the changes it sees.
class Fanout final : public Schedulable {
 public:
  explicit Fanout(ConnectedName& source);
  Fanout(const Fanout&) = delete;
  auto operator=(const Fanout&) -> Fanout& = delete;
  // Non-movable: the place its source lies in points at its membership.
  Fanout(Fanout&&) = delete;
  auto operator=(Fanout&&) -> Fanout& = delete;
  ~Fanout();

  // Adds `target`, kept in its own value, while the design resolves.
  void Add(ConnectedName& target);

  // The continuous drivers' turn at time zero: gives `target` what the source
  // holds, and keeps it with the others where nothing acts on it.
  void GiveFirst(RuntimeEffects& effects, ConnectedName& target);
  // Every target has been given at the turn, so what a later change writes is
  // settled.
  void EndTurn();

  // Gives what the source holds now to every target, then takes back those
  // nothing has acted on for long enough. Kept out of line, since it is short
  // enough to be folded into the one entry every execution is run through,
  // each of which would then pay for the registers it needs.
  [[gnu::noinline]] auto RunQueued(RuntimeEffects& effects) -> bool;

  // Whether something acts on `name` now, so that it is kept in its own value.
  [[nodiscard]] static auto ActedOn(ConnectedName& name) -> bool;

  // `name`, which something is about to act on, is kept in its own value from
  // here on, which holds what the name showed. What was kept with it, given
  // through it or beside it, stays as it is.
  static void Unshare(ConnectedName& name);

  // A change of the source has been told to it: queued, where no change since
  // it last ran has queued it.
  void Reached(RuntimeEffects& effects) {
    if (!Linked()) {
      effects.PlaceUpdate(*this);
    }
  }

  // Visits the storage each run of it writes, as the design names it.
  void ForEachWritten(
      base::FunctionRef<void(const WrittenStorage&)> visit) const;

 private:
  // Whether the targets kept together read the shared value, found from where
  // they are kept now.
  [[nodiscard]] auto SharedValueInUse() const -> bool;

  // Has the shared value, which no target reads, hold what `holding` names now
  // and answer for what that held as the time slot began.
  void FillSharedValue(const ErasedReference& holding);

  // Has every target kept with others in the storage `left` names, and every
  // name kept there with one of them, name what `to` does.
  void MoveSharers(
      const ErasedReference& left, const ErasedReference& to) const;

  // At the end of an update in the slot `now`: takes back each name nothing has
  // acted on for long enough, a target or the source.
  void ShareAgain(SimTime now);

  // Whether `name`, a target or the source, may be kept with others again at
  // the end of an update in the slot `now`.
  [[nodiscard]] auto MayShareAgain(ConnectedName& name, SimTime now) const
      -> bool;

  // Keeps `target` with the others, where they hold the bits it does.
  void Share(ConnectedName& target);

  // Has the targets kept together read the source itself again, where nothing
  // acts on it any longer.
  void LeaveSharedValue();

  // Some target may have come to be kept elsewhere: settles what an update
  // writes from here on, and is told of the source's changes exactly while
  // that is anything.
  void SettleWhatIsWritten();

  ConnectedName* source_;
  std::vector<ConnectedName*> targets_;
  // The targets kept in a value of their own, in the order they are given.
  std::vector<ConnectedName*> unshared_;
  // Made as a target first reads it and kept for the run, holding what the
  // source does only while one does.
  std::unique_ptr<SharedValue> shared_value_;
  // Whether an update writes the shared value. Targets move far more rarely
  // than the source changes, so it is settled as one moves and each update
  // reads it.
  bool writes_shared_value_ = false;
  WaitMembership membership_;
};

}  // namespace lyra::runtime
