#pragma once

#include <deque>
#include <functional>
#include <memory>
#include <optional>
#include <span>
#include <unordered_map>
#include <unordered_set>
#include <variant>
#include <vector>

#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/source_follower.hpp"
#include "lyra/runtime/var.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// The object a drive the run carries gives, as its target is told it: a
// variable, named by a reference to all of it, which nothing else keeps, or
// the member another net or a variable a continuous assignment drives names
// its value through, which is followed as it is bound and forced (LRM 23.3.3,
// 10.6.2).
using CarriedObject = std::variant<ErasedReference, const ErasedReference*>;

// A driver of the whole of a drive's target, given the whole of a value of the
// target's own type, lying at `bytes`.
using WholeDriver =
    std::move_only_function<void(RuntimeEffects& runtime, const void* bytes)>;

// The target of a drive the run carries -- a net, or a variable read through
// the member standing for it -- as the run asks it of a driver of the whole of
// it that gives the whole of an object of its own type, unchanged: kept by
// every net as a part of itself rather than as a base, since a base with
// virtual functions would put the net's address apart from its observable's,
// and by the bound members for each such variable.
class CarriedDriveTarget {
 public:
  CarriedDriveTarget(const CarriedDriveTarget&) = delete;
  auto operator=(const CarriedDriveTarget&) -> CarriedDriveTarget& = delete;
  CarriedDriveTarget(CarriedDriveTarget&&) = delete;
  auto operator=(CarriedDriveTarget&&) -> CarriedDriveTarget& = delete;

  // The turn of the continuous drivers has come at time zero: answers whether
  // the target shows `shown` from here on -- the object such a driver carries,
  // or the target of another drive of that object, which that drive's update
  // alone writes -- which it does where that driver alone decides the target
  // and `shown` does not already show it (LRM 23.3.3, 4.8).
  virtual auto ShowSource(const ErasedReference& shown) -> bool = 0;

  // The target is not to show what it shows through such a driver from here
  // on, whether or not it shows anything now: where it does, it shows its own
  // value again, holding what it showed. Answers whether the driver gives it
  // the changes of the object it carries from here on, which it does unless the
  // target shows another name of the one simulated net it is part of instead
  // (LRM 23.3.3.7).
  virtual auto FollowSource() -> bool = 0;

  // As the object another such drive gives: whether what it shows is written
  // by one driver alone, one of the design's continuous drivers, and by
  // nothing else now -- no procedural continuous assignment covers it.
  [[nodiscard]] virtual auto WrittenByOneDesignDriver() -> bool = 0;

 protected:
  CarriedDriveTarget();
  ~CarriedDriveTarget();
};

// The continuous drives of the run that each give a target the whole of an
// object of the target's own type, unchanged, with no delay -- a port
// connection, or a continuous assignment of a variable or a net (LRM 23.3.3,
// 10.3) -- for which nothing is compiled beyond stating them. They take the
// continuous drivers' turn at time zero as one execution (LRM 4.9.1).
//
// Each drive gives its target the value the object holds when the drive's
// update runs, as an assignment evaluated then gives it: a change overwritten
// before then does not reach the target, so no value the object held only
// within one execution does, and every read of the target and every event on
// it comes from one settled state. So a drive whose object is written by one
// design driver alone and by nothing else -- a net that one driver decides, or
// a variable that is itself the target of a drive the run carries -- has its
// target show the object where it lies (LRM 4.8 leaves open when the target
// sees the update). What allows that is how that driver writes, not that it is
// one: it writes once per evaluation, and only a change, so no observer can
// tell its writes from such an update. A target of a variable any other writer
// writes shows it the same way, for the same reason, so long as every write
// lands just before its execution stops: no read and no second write can come
// between that write and the update it stands for. That target is the first
// drive's of the variable, since its target takes each such change before any
// update runs. Any other write detaches the target first, as a procedural
// continuous assignment taking the variable over does. Of the drives of any
// other object, and of a variable once detached, one gives its target the
// object's value as it stands at the turn, and again as an update of its own,
// queued in the active region set by each change of the object and run once
// however many come first, ranked after whatever writes the object; every other
// drive of that object has its target show that drive's target, which that
// update alone writes, since its own update would give it the same value at the
// same point.
//
// A target stops showing, keeping what it shows without an event, and follows
// its object from then on, the moment that equivalence would break: before
// a force, a write from foreign code or a write a variable's target would see
// differently lands on what it shows, and as a waiter run at the occurrence
// comes to watch what it shows.
class CarriedDrives final : public Schedulable {
 public:
  // One drive, as whoever stated it keeps it. The target is asked through one
  // part of it, and given to through a closure of its own, since what a net
  // resolving positions is given lands in the drive's own contribution, of the
  // several it may have. Its update is queued as itself.
  class Drive final : public Schedulable {
   public:
    Drive();
    Drive(const Drive&) = delete;
    auto operator=(const Drive&) -> Drive& = delete;
    Drive(Drive&&) = delete;
    auto operator=(Drive&&) -> Drive& = delete;
    ~Drive();

    // The run's own work, which belongs to no procedure and runs in the
    // design's region set.
    [[nodiscard]] static auto Context() -> ExecutionContext;

    // Gives the target what the object holds now.
    auto RunQueued(RuntimeEffects& effects) -> bool;

   private:
    friend class CarriedDrives;

    CarriedDriveTarget* target_ = nullptr;
    // The member the target names its value through.
    const ErasedReference* member_ = nullptr;
    WholeDriver driver_;
    WrittenStorage written_;
    // The variable the drive carries, where it carries one, which `object_`
    // then names.
    std::optional<ErasedReference> variable_;
    const ErasedReference* object_ = nullptr;
    // What queues the update at each change of the object, where the target
    // does not show the object itself.
    std::unique_ptr<SourceFollower> follower_;
    // Whether the target may still show the object, which it may until
    // something asks that it follow the object instead.
    bool may_show_ = true;
  };

  CarriedDrives();
  CarriedDrives(const CarriedDrives&) = delete;
  auto operator=(const CarriedDrives&) -> CarriedDrives& = delete;
  CarriedDrives(CarriedDrives&&) = delete;
  auto operator=(CarriedDrives&&) -> CarriedDrives& = delete;
  ~CarriedDrives();

  // Keeps, while the design resolves, a drive of `target` through `driver`
  // that gives it the whole of `object`, for the rest of the run. `member` is
  // the member the target names its value through, and `written` the target as
  // a write to it lands, which `driver` writes.
  void Add(
      CarriedDriveTarget& target, const ErasedReference& member,
      WholeDriver driver, CarriedObject object, WrittenStorage written);

  // The drive whose target names its value through `member`, none where no
  // drive the run carries drives it.
  [[nodiscard]] auto DriveOf(const ErasedReference& member) const -> Drive*;

  [[nodiscard]] auto Context() const -> ExecutionContext;
  auto RunQueued(RuntimeEffects& effects) -> bool;

  // A waiter run at the occurrence comes to watch the storage at `watched`,
  // reached through `member` where it was reached through one, and reads it
  // as the change happens, before any drive gives the change onward (LRM 19.3,
  // 38.36.1). Where it was reached through `member`, every target showing what
  // `member` names but `member` and what it shows follows its object instead;
  // otherwise no target shows the variable at `watched` from the drivers' turn
  // on.
  void WatchedAtTheOccurrence(
      const Observable& watched, const ErasedReference* member);

  // Something other than what drives it is about to write what `member`
  // names -- a procedural continuous assignment (LRM 10.6.2) -- so every
  // target showing it through a drive of its own follows its object instead.
  void StopShowingBelow(const ErasedReference& member);

  // Foreign code is about to write what `reference` names (LRM 38.34). Where
  // that is a member, every target showing it follows its object instead, and
  // so does the member itself, where a drive gives it one: it names its own
  // value, which takes what it showed, so the write lands on the member and
  // leaves the object alone, and the drive gives it the object's next change
  // (LRM 10.3.2).
  void Deposit(const ErasedReference& reference);

  // A reference to what `reference` names is bound for longer than the
  // statement binding it. Where that is a member a drive gives an object, the
  // member names its own value from here on, whatever happens to it after,
  // and the drive follows the object instead.
  void Pin(const ErasedReference& reference);

  // A write is about to land on `variable` that a target naming its storage
  // could tell apart from a copy made when the writer stops, a procedural
  // continuous assignment is about to take it over, or a waiter run at the
  // occurrence comes to watch it: every target showing it holds what it shows
  // and follows it from here on.
  void Detach(VariableCell& variable);

 private:
  // The target of `drive` does not show the object the drive carries from here
  // on, whether or not it does now, and the drive follows that object instead.
  void FollowSource(Drive& drive);

  // The drive of each of `targets` follows its object from here on.
  void StopShowing(std::span<const ErasedReference* const> targets);

  // Has `drive` give its target each change of its object from here on, after
  // the target sharing that object, where one does, which then follows it too.
  void Follow(Drive& drive);

  // What the target of a drive shows at the drivers' turn: the object it
  // shows, none where it shows nothing, and the variable that object is where
  // the target shares it.
  struct Shown {
    const ErasedReference* source = nullptr;
    VariableCell* shared = nullptr;
  };

  // What the target of `drive` shows at the drivers' turn: its object, where
  // one design driver alone writes it, or else the target of the drive of
  // that object in `publishers`, where that target is written by that drive
  // alone, or else its object, where `drive` is the first of that object and
  // it is a variable a connection names whole that nothing holds or watches at
  // the occurrence, which every later write detaches the target from first
  // unless its writer stops just after it.
  [[nodiscard]] auto ShownAtTheTurn(
      const Drive& drive,
      const std::unordered_map<const void*, Drive*>& publishers,
      bool first_of_its_object) const -> Shown;

  // What tells one object apart from another, as drives name it: the member it
  // is named through, or the storage of a variable no member stands for.
  [[nodiscard]] static auto ObjectKey(const ErasedReference& object) -> const
      void*;

  // Whether the storage `object` names is written by one design driver alone
  // and by nothing else now.
  static auto WrittenByOneDesignDriver(const ErasedReference& object) -> bool;

  // A deque, so each drive stays where it is as others are kept.
  std::deque<Drive> drives_;
  // Each drive by the member its target names its value through.
  std::unordered_map<const ErasedReference*, Drive*> by_member_;
  // The drive whose target shows each variable a target shares, which every
  // other drive of that variable shows.
  std::unordered_map<const Observable*, Drive*> shared_by_;
  // Whether the drivers' turn has come.
  bool turn_taken_ = false;
  // What a waiter run at the occurrence came to watch before the turn: the
  // places, none of which the turn shares, and the members, which the turn
  // answers once every drive has taken it.
  std::unordered_set<const Observable*> places_watched_before_turn_;
  std::vector<const ErasedReference*> members_watched_before_turn_;
  // The run's own work, which belongs to no procedure and runs in the
  // design's region set.
  ExecutionContext context_;
};

}  // namespace lyra::runtime
