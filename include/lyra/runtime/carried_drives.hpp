#pragma once

#include <deque>
#include <functional>
#include <memory>
#include <optional>
#include <variant>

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
  // the target shows the object such a driver carries from here on, which it
  // does where that driver alone decides the target and the object does not
  // already show it (LRM 23.3.3, 4.8).
  virtual auto ShowSource() -> bool = 0;

  // The target is not to show `object`, which such a driver carries, from here
  // on, whether or not it does now: where it does, it shows its own value
  // again, holding what it showed. Answers whether the driver gives it the
  // object's changes from here on, which it does unless the target shows
  // another name of the one simulated net it is part of instead (LRM
  // 23.3.3.7).
  virtual auto FollowSource(const ErasedReference& object) -> bool = 0;

 protected:
  CarriedDriveTarget();
  ~CarriedDriveTarget();
};

// The continuous drives of the run that each give a target the whole of an
// object of the target's own type, unchanged, with no delay -- a port
// connection, or a continuous assignment of a variable or a net (LRM 23.3.3,
// 10.3) -- for which nothing is compiled beyond stating them. They take the
// continuous drivers' turn at time zero as one execution (LRM 4.9.1). A target
// one such drive alone decides shows the object where it lies from then on, so
// nothing runs to carry it (LRM 4.8 leaves open when the target of an
// assignment sees the update), unless the object already shows the target.
// Every other drive gives its target the object's value as it then stands, and
// again at each change of the object, as an update of its own once that change
// has been told.
//
// Each drive is a design's, so its update belongs to the active region set
// (LRM 4.9.1, 24.3.2); showing the object stays an update made at once only
// while nothing writes elsewhere. Once anything may write while that set is
// not executing, no target shows such an object any longer: each drive follows
// its object as the others do, and a change told while that set is not
// executing reaches the target once it runs again, as one update giving what
// the object holds then, so a change undone before then reaches nothing.
//
// A target that one drive is asked to stop showing the object of follows it the
// same way from then on, alone.
class CarriedDrives final : public Schedulable {
 public:
  // One drive, as whoever stated it keeps it. The target is asked through one
  // part of it, and given to through a closure of its own, since what a net
  // resolving positions is given lands in the drive's own contribution, of the
  // several it may have.
  class Drive {
   public:
    // The object the drive carries, as a reference to it that lasts the run,
    // which the target keeps to show it.
    [[nodiscard]] auto Object() const -> const ErasedReference& {
      return *object_;
    }

   private:
    friend class CarriedDrives;

    CarriedDriveTarget* target_ = nullptr;
    WholeDriver driver_;
    WrittenStorage written_;
    // The variable the drive carries, where it carries one, which `object_`
    // then names.
    std::optional<ErasedReference> variable_;
    const ErasedReference* object_ = nullptr;
    // What gives the target each change of the object, where the target does
    // not show the object itself.
    std::unique_ptr<SourceFollower> follower_;
    // Whether the target may still show the object, which it may until
    // something asks that it follow the object instead.
    bool may_show_ = true;
    // Whether an update giving the target what the object holds waits for the
    // active region set to run.
    bool update_waiting_ = false;
  };

  CarriedDrives();
  CarriedDrives(const CarriedDrives&) = delete;
  auto operator=(const CarriedDrives&) -> CarriedDrives& = delete;
  CarriedDrives(CarriedDrives&&) = delete;
  auto operator=(CarriedDrives&&) -> CarriedDrives& = delete;
  ~CarriedDrives();

  // Keeps, while the design resolves, a drive of `target` through `driver`
  // that gives it the whole of `object`, and answers it, which lasts the run.
  // `written` is the target as a write to it lands, which `driver` writes.
  auto Add(
      CarriedDriveTarget& target, WholeDriver driver, CarriedObject object,
      WrittenStorage written) -> Drive&;

  [[nodiscard]] auto Context() const -> ExecutionContext;
  auto RunQueued(RuntimeEffects& effects) -> bool;

  // Something may write while the active region set is not executing: no
  // target shows the object a drive carries from here on, and each drive
  // follows its object instead. Asked before every pass that may, so only the
  // first does anything.
  void FollowEverySource();

  // The target of `drive` does not show the object the drive carries from here
  // on, whether or not it does now, and the drive follows that object instead.
  void FollowSource(Drive& drive) const;

 private:
  // Has `drive` give its target each change of its object from here on.
  static void Follow(Drive& drive);

  // A change of the object `drive` carries has been told: the target is given
  // what the object holds now, where the active region set is executing, and
  // otherwise once it runs, by one update for however many changes come first.
  static void Update(Drive& drive);

  // A deque, so each drive stays where it is as others are kept.
  std::deque<Drive> drives_;
  // Whether the drivers' turn has come, and whether every drive follows its
  // object already.
  bool turn_taken_ = false;
  bool every_source_followed_ = false;
  // The run's own work, which belongs to no procedure and runs in the
  // design's region set.
  ExecutionContext context_;
};

}  // namespace lyra::runtime
