#pragma once

#include <cstdint>
#include <deque>
#include <functional>
#include <memory>
#include <optional>
#include <unordered_map>
#include <variant>
#include <vector>

#include "lyra/base/time.hpp"
#include "lyra/runtime/fanout.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// The object a drive the run carries gives, as its target is told it: a
// variable, named by a reference to all of it, which nothing else keeps, or
// the member another net or a variable a continuous assignment drives names
// its value through (LRM 23.3.3, 10.6.2).
using CarriedObject = std::variant<ErasedReference, const ErasedReference*>;

// A driver of the whole of a drive's target, given the whole of a value of the
// target's own type, lying at `bytes`.
using WholeDriver =
    std::move_only_function<void(RuntimeEffects& runtime, const void* bytes)>;

// A net, or a variable read through the member standing for it, as the run
// asks it which storage its name may be kept in: kept by every net as a part of
// itself rather than as a base, since a base with virtual functions would put
// the net's address apart from its observable's, and by the bound members for
// each such variable.
class ConnectedObject {
 public:
  ConnectedObject(const ConnectedObject&) = delete;
  auto operator=(const ConnectedObject&) -> ConnectedObject& = delete;
  ConnectedObject(ConnectedObject&&) = delete;
  auto operator=(ConnectedObject&&) -> ConnectedObject& = delete;

  // Whether one continuous driver alone gives it its value, one of the design
  // and not of a program, whose drivers update in the reactive region set (LRM
  // 24.3.1). Settled once the design has resolved.
  [[nodiscard]] virtual auto WrittenByOneDesignDriver() -> bool = 0;

  // Whether a procedural continuous assignment overrides what drives it now, or
  // what one left has yet to be reevaluated (LRM 10.6.2).
  [[nodiscard]] virtual auto OverridesWrites() -> bool = 0;

  // The value it holds of its own, and that value's type.
  [[nodiscard]] virtual auto Own() -> ErasedReference = 0;
  [[nodiscard]] virtual auto Type() -> const value::ValueType& = 0;

  // Makes the one value it is kept in with the other names its source is given
  // to.
  [[nodiscard]] virtual auto MakeSharedValue() -> SharedValue = 0;

 protected:
  ConnectedObject();
  ~ConnectedObject();
};

// A net as a reference to its own value reaches it, to ask what only the net
// can answer.
class NetObject : public ConnectedObject {
 public:
  NetObject(const NetObject&) = delete;
  auto operator=(const NetObject&) -> NetObject& = delete;
  NetObject(NetObject&&) = delete;
  auto operator=(NetObject&&) -> NetObject& = delete;

  // What a driver of the net writes. That of a resolved net writes positions of
  // physical nets, which every name reaching them shows (LRM 23.3.3.7, 10.11),
  // so such a net answers as the one that knows them; one with no resolution is
  // decided by its one driver and joined to nothing (LRM 6.6.7), so it answers
  // as the place its waits are told.
  [[nodiscard]] virtual auto WrittenTo() -> WrittenStorage = 0;

  // Arms the net to answer for the sampled value of its own value, whose
  // default is the type's (LRM 16.5.1, 6.8 Table 6-7) whatever the net showed
  // before time zero.
  virtual void ArmOwnSampling() = 0;

 protected:
  NetObject();
  ~NetObject();
};

// One object a drive the run carries joins to another, as the target of one or
// as what others give, whether or not a drive the run carries gives it: a net,
// or a variable. It has a value of its own whatever its name reads.
struct ConnectedName {
  // What every read of it goes through: the member that stands for it, or,
  // where none does, a reference to all of it, kept here.
  const ErasedReference* reference = nullptr;
  std::optional<ErasedReference> variable;
  // The net or the variable it names. None where something other than one drive
  // writes it, a variable a process writes, say.
  ConnectedObject* object = nullptr;

  // The drive that gives it the whole of another: what gives it a value, what
  // it is given as the drive's statement names that, and the name that is. None
  // of them where no drive the run carries does, and the last only once the
  // design has resolved.
  WholeDriver driver;
  std::optional<CarriedObject> given;
  ConnectedName* source = nullptr;

  // The drives that give it to others; none where none does.
  std::unique_ptr<Fanout> fanout;

  // Whether it is kept in its own value for the rest of the run: where
  // something other than one drive of the design writes it, where a reference
  // to it is held for longer than the statement binding it, and for one name of
  // a ring of drives.
  bool pinned = false;
  // Whether it is kept in its own value now, apart from the other names of what
  // gives it. Of one no carried drive gives, whether those it is given to may
  // not read its own storage.
  bool unshared = true;
  // The time slot in which an update last left its own value and the one the
  // others read equal, with nothing having acted on it since.
  std::optional<SimTime> equal_since;
  // How many updates that find nothing acting on it a return waits for, and how
  // many of them are still to come.
  std::uint64_t skips = 1;
  std::uint64_t remaining_skips = 1;
};

// The continuous drives of the run that each give a target the whole of an
// object of the target's own type, unchanged, with no delay -- a port
// connection, or a continuous assignment of a variable or a net (LRM 23.3.3,
// 10.3) -- for which nothing is compiled beyond stating them. They take the
// continuous drivers' turn at time zero as one execution (LRM 4.9.1).
//
// Every name so driven is an object with a value of its own. Names are kept in
// one place exactly while nothing but their drives writes them and nothing acts
// in the middle of their change, since only then does no reader see which of
// them it reads. One something acts on is kept in its own value from before
// that lands, whatever it was kept with staying as it is, and goes back once
// nothing has acted on it for long enough.
class CarriedDrives final : public Schedulable {
 public:
  CarriedDrives();
  CarriedDrives(const CarriedDrives&) = delete;
  auto operator=(const CarriedDrives&) -> CarriedDrives& = delete;
  CarriedDrives(CarriedDrives&&) = delete;
  auto operator=(CarriedDrives&&) -> CarriedDrives& = delete;
  ~CarriedDrives();

  // Keeps, while the design resolves, a drive of `target` through `driver`
  // that gives it the whole of `given`, for the rest of the run. `member` is
  // the member the target names its value through.
  void Add(
      ConnectedObject& target, const ErasedReference& member,
      WholeDriver driver, CarriedObject given);

  // The design has resolved: every connection and every driver has been stated
  // and every net has settled, so the object of each drive is found, and which
  // names nothing may keep with others.
  void DesignResolved();

  // The drivers' turn: gives every target what its object holds.
  auto RunQueued(RuntimeEffects& effects) -> bool;

  // Something is about to act on what `reference` names: a procedural
  // continuous assignment (LRM 10.6.2), a write from foreign code (LRM 38.34),
  // or a waiter run at the occurrence. It is kept in its own value from here
  // on, which holds what it showed, so what is done to it reaches it and what
  // it gives, and nothing it was kept with.
  void Unshare(const ErasedReference& reference);

  // A reference to what `reference` names is held for longer than the
  // statement binding it, so it is kept in its own value for the rest of the
  // run, whatever happens to it after. Answers the reference to hold, which
  // `reference`, naming what it did before, may no longer be.
  auto Pin(const ErasedReference& reference) -> ErasedReference;

 private:
  // The name `reference` is one of, none where no drive the run carries joins
  // it to anything.
  [[nodiscard]] auto NameOf(const ErasedReference& reference) const
      -> ConnectedName*;

  // The names in an order that has every one after its source, but where a ring
  // of drives leaves none: one name of each ring is then pinned.
  [[nodiscard]] auto SourcesFirst() -> std::vector<ConnectedName*>;

  // A deque, so each stays where it is as others are made.
  std::deque<ConnectedName> names_;
  // Each by the member that stands for it.
  std::unordered_map<const ErasedReference*, ConnectedName*> by_member_;
};

}  // namespace lyra::runtime
