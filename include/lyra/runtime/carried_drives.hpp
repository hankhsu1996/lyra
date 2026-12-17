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

// The object a driver of the whole of a net carries, as the net is told it: a
// variable, named by a reference to all of it, which nothing else keeps, or
// the member another net or an input port names its value through, which is
// followed as it is bound and forced (LRM 23.3.3, 10.6.2).
using CarriedObject = std::variant<ErasedReference, const ErasedReference*>;

// A driver of the whole of a net, given the whole of a value of the net's own
// type, lying at `bytes`.
using WholeDriver =
    std::move_only_function<void(RuntimeEffects& runtime, const void* bytes)>;

// A net as the run asks it, at time zero, of a driver of the whole of it that
// gives the whole of an object of the net's own type, unchanged: kept by every
// net as a part of itself rather than as a base, since a base with virtual
// functions would put the net's address apart from its observable's.
class CarriedDriveNet {
 public:
  CarriedDriveNet(const CarriedDriveNet&) = delete;
  auto operator=(const CarriedDriveNet&) -> CarriedDriveNet& = delete;
  CarriedDriveNet(CarriedDriveNet&&) = delete;
  auto operator=(CarriedDriveNet&&) -> CarriedDriveNet& = delete;

  // The turn of the net's drivers has come at time zero: answers whether the
  // net shows the object such a driver carries from here on, which it does
  // where that driver alone decides the net and the object does not already
  // show it (LRM 23.3.3, 4.8).
  virtual auto ShowSource() -> bool = 0;

 protected:
  CarriedDriveNet();
  ~CarriedDriveNet();
};

// The continuous drives of the run that each give a net the whole of an object
// of the net's own type, unchanged, with no delay -- a port connection, or a
// continuous assignment of a variable or a net (LRM 23.3.3, 10.3) -- for which
// nothing is compiled beyond stating them. They take the continuous drivers'
// turn at time zero as one execution (LRM 4.9.1). A net one such drive alone
// decides shows the object where it lies from then on, so nothing runs to
// carry it (LRM 4.8 leaves open when the target of an assignment sees the
// update), unless the object already shows the net. Every other drive gives
// its net the object's value as it then stands, and again at each change of
// the object, as an update of its own once that change has been told.
class CarriedDrives final : public Schedulable {
 public:
  CarriedDrives();
  CarriedDrives(const CarriedDrives&) = delete;
  auto operator=(const CarriedDrives&) -> CarriedDrives& = delete;
  CarriedDrives(CarriedDrives&&) = delete;
  auto operator=(CarriedDrives&&) -> CarriedDrives& = delete;
  ~CarriedDrives() override;

  // Keeps, while the design resolves, a drive of `net` through `driver` that
  // gives it the whole of `object`, and answers the object as a reference to
  // it that lasts the run, which the net keeps to show it. `written` is the
  // net as a write to it lands, which `driver` writes.
  auto Add(
      CarriedDriveNet& net, WholeDriver driver, CarriedObject object,
      WrittenStorage written) -> const ErasedReference&;

  [[nodiscard]] auto Context() const -> const ExecutionContext& override;
  auto RunQueued(RuntimeEffects& effects) -> bool override;

 private:
  // The net is asked through one part of it, and given to through a closure
  // of its own, since what a net resolving positions is given lands in the
  // drive's own contribution, of the several it may have.
  struct Drive {
    CarriedDriveNet* net;
    WholeDriver driver;
    WrittenStorage written;
    // The variable the drive carries, where it carries one, which `object`
    // then names.
    std::optional<ErasedReference> variable;
    const ErasedReference* object;
    // What gives the net each change of the object, where the net does not
    // show the object itself.
    std::unique_ptr<SourceFollower> follower;
  };

  // A deque, so the reference each drive answers with stays where it is as
  // others are kept.
  std::deque<Drive> drives_;
  // The run's own work, which belongs to no procedure and runs in the
  // design's region set.
  ExecutionContext context_;
};

}  // namespace lyra::runtime
