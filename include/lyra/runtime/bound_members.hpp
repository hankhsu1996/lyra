#pragma once

#include <cstdint>
#include <functional>
#include <memory>
#include <optional>
#include <span>
#include <unordered_map>
#include <vector>

#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/carried_drives.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/source_follower.hpp"
#include "lyra/runtime/var.hpp"

namespace lyra::runtime {

// Has the variable `own` names take, as a whole write, the value of its own
// type lying at `bytes`, whoever waits on it told what moved (LRM 4.3).
using TakeWhole = void (*)(const ErasedReference& own, const void* bytes);

// The members of scopes that references were bound into (LRM 23.3.3), and what
// a force on one needs (LRM 10.6.2).
//
// A variable one continuous assignment drives -- an input port declared as a
// variable, whose connection is that assignment, or a variable its unit's text
// assigns the whole of another object (LRM 10.3.2, 23.3.3) -- is such a member,
// and holds a value of its own: the variable its declaration makes, which the
// member names from its construction on and which an assignment computing its
// value writes. An assignment that gives it the whole of another object of its
// type, unchanged, gives the own value the object's value at the assignment's
// turn, so whoever waits on the member sees its first value arrive, and where
// one design driver alone writes the object, binds the member to that object,
// so nothing runs to carry the object across (LRM 4.8); where one does not,
// it binds the member to another target the same object is given to, whose
// update alone writes it, so one update carries the object to both. Binding
// records nothing
// but what was bound from the member in turn -- a port handed on to a child's
// port, or a `ref` port connected to it -- so a design that forces nothing
// keeps a list per port handed on and nothing else.
//
// A force of a member bound to another object gives it its own value to name
// again, together with every member bound from it and every wait enrolled
// through any of them, so that what the member drives sees the forced value and
// what drives the member does not. The object goes on holding its own value,
// untouched, and the own value follows it wherever the force holds no position,
// as the assignment would carry it; a release makes them all name the object
// again (LRM 10.6.2). A force of a member naming its own value takes that value
// over as any variable's. A write from foreign code of a member has it name its
// own value and follow the object from then on, the write landing on the
// member alone (LRM 38.34, 10.3.2).
//
// What a member shows another member may show in turn only while one driver
// alone writes it, so before a force or a write from foreign code lands on a
// member, or as a waiter run at the occurrence comes to watch it, every member
// showing it through a connection of its own stops, and
// follows what it showed from then on: the connection then gives it the
// override as an update of its own, as it would have, rather than at once.
//
// A sampled read through a member answers what the storage the member named
// when the time slot began held in the Preponed region (LRM 16.5.1), however
// often the member has moved since; every other read sees each move at once
// (LRM 10.6.2). So the first move in a time slot of a member a sampled read
// reads keeps what the member named, which a sampled read in that slot reads
// through, and each storage such a member moves to is armed as it does, so
// whatever it named when a later slot began kept its Preponed value from then.
//
// A reference bound to such a variable for longer than the statement binding
// it -- a `ref` argument of a call, which may outlast any number of forces
// (LRM 13.5.2), or one a covergroup keeps (LRM 19.3) -- is a copy that nothing
// moves, so binding one pins the member: it names its own value for the rest
// of the run, which the assignment gives each change of the object, as it
// would a variable's that nothing shows.
class BoundMembers {
 public:
  BoundMembers();
  BoundMembers(const BoundMembers&) = delete;
  auto operator=(const BoundMembers&) -> BoundMembers& = delete;
  BoundMembers(BoundMembers&&) = delete;
  auto operator=(BoundMembers&&) -> BoundMembers& = delete;
  ~BoundMembers();

  // Binds `member` to what `bound` names, and with it whatever was bound from
  // `member` before `member` itself was. Where `bound` is a member not bound
  // yet, `member` takes what it names once it is. Where `bound` follows
  // `member`, it names what `member` does already, and nothing changes.
  void Bind(ErasedReference& member, const ErasedReference& bound);

  // Whether `bound` follows `member`: it was bound from `member`, directly or
  // through other members, so it names whatever `member` names.
  [[nodiscard]] auto Follows(
      const ErasedReference& bound, ErasedReference& member) const -> bool;

  // Binds `alias` to what `bound` names, as another name of it rather than a
  // member of its own (LRM 23.3.3.2): where `bound` names a member, the alias
  // goes on naming whatever that member names, and a takeover through it acts
  // on that member.
  void Alias(ErasedReference& alias, const ErasedReference& bound);

  // Binds `member` to `own`, the variable its declaration makes, as the value
  // the member holds of its own.
  void Own(ErasedReference& member, const ErasedReference& own);

  // The value `member` holds of its own.
  [[nodiscard]] auto OwnOf(const ErasedReference& member) const
      -> const ErasedReference&;

  // Whether `member` names the value it holds of its own now.
  [[nodiscard]] auto NamesOwn(const ErasedReference& member) const -> bool;

  // Keeps, while the design resolves, a connection that gives `member` the
  // whole of `source`, an object of the member's own type, unchanged and with
  // no delay (LRM 23.3.3, 10.3). At the continuous drivers' turn at time zero
  // the member's own value takes what `source` holds, through `take`, and where
  // the run lets it show `source`, the member names `source` from then on.
  // Where `source` already follows the member, as each of a ring connected so
  // does, or something covers the own value then, the member goes on naming its
  // own value, which takes `source`'s value then and again at each change of
  // it.
  void ShowFrom(ErasedReference& member, CarriedObject source, TakeWhole take);

  // `member`, which a connection had show what it is bound from, names `own`,
  // the value it holds of its own, and so does whatever follows it: a member
  // showing something moves to `own`, which the caller has had take what it
  // showed, and one that a force had move there already stays, the force then
  // acting on `own` alone, as on any variable a continuous driver writes. No
  // move of what it showed reaches it from then on.
  void StopShowing(ErasedReference& member, const ErasedReference& own);

  // Whether what `member` names is written by the one connection that gives
  // it an object, a connection of the design, and by nothing else now.
  [[nodiscard]] auto WrittenByOneDesignDriver(
      const ErasedReference& member) const -> bool;

  // The members bound from `member`, directly or through other names of it,
  // that show what it names through a connection of their own.
  [[nodiscard]] auto ShowingThrough(const ErasedReference& member) const
      -> std::vector<const ErasedReference*>;

  // The members naming what `member` names through a connection of their own,
  // but `member` and the members it is bound from.
  [[nodiscard]] auto ShowingBesides(const ErasedReference& member) const
      -> std::vector<const ErasedReference*>;

  // Whether a force is in effect on `member`.
  [[nodiscard]] auto Forced(const ErasedReference& member) const -> bool;

  // A force has come to cover `member`. Where it names the object a connection
  // gives it, it names its own value again, which first takes what the member
  // showed, so naming it changes nothing a wait could see, and then follows the
  // object wherever the force holds no position. A member naming its own value
  // already is taken over where it is.
  void Cover(ErasedReference& member);

  // Nothing covers `member` any longer: its own value takes what drives it, as
  // any write, so whoever waits on the member is told exactly when what it
  // shows changed, and the member names what drives it again.
  void Uncover(ErasedReference& member);

  // Puts `member` under a force: it and what follows it name `forced`, and
  // each change to what drives it runs what `follow` makes of that driver,
  // which writes `forced`, until the release.
  void Force(
      ErasedReference& member, const ErasedReference& forced,
      const std::function<OwnedCall(const ErasedReference& driver)>& follow);

  // What drives `member`, which is what it names when nothing forces it.
  [[nodiscard]] auto DriverOf(const ErasedReference& member) const
      -> ErasedReference;

  // Ends the force on `member`: it and what follows it name what drives it
  // again.
  void Release(ErasedReference& member);

  // Arms what `name` names to answer for its sampled value (LRM 16.5.1). Where
  // `name` is a member, or a copy of one, a sampled read reads through the
  // member from here on, so each move of it keeps what it named when the time
  // slot began, and whatever storage it comes to name answers too.
  void ArmSampling(const ErasedReference& name);

  // What `reference` named in the Preponed region of the time slot `now`,
  // which its sampled value is read through (LRM 16.5.1): what its member named
  // then, where the member moved in this slot, and otherwise `reference`.
  [[nodiscard]] auto NamedInPreponed(
      const ErasedReference* reference, SimTime now) const
      -> const ErasedReference*;

 private:
  class CarriedDrivePart;

  // What a member named when the time slot `slot` began.
  struct NamedWhenSlotBegan {
    SimTime slot = 0;
    ErasedReference named;
  };

  struct Member {
    // The members and the `ref` ports bound from this one.
    std::vector<ErasedReference*> bound_from_it;
    // The member this one is bound from, where it is.
    const ErasedReference* bound_under = nullptr;
    // The value the member holds of its own, where its declaration makes one.
    std::optional<ErasedReference> own;
    // How the own value takes the object a connection naming storage gives the
    // member, and the member as that connection's target; none where no such
    // connection drives the member.
    TakeWhole take = nullptr;
    std::unique_ptr<CarriedDrivePart> carried_drive_part;
    // What the member named before a force made it name its own value again;
    // the force is in effect exactly while this holds one.
    std::unique_ptr<ErasedReference> driver;
    // What keeps the own value showing the driver wherever the force holds no
    // position, while the force is in effect.
    std::unique_ptr<SourceFollower> follower;
    // Whether a sampled read reads the member (LRM 16.5.1).
    bool sampled = false;
    // What the member named when the last time slot it moved in began, where a
    // sampled read read it then.
    std::optional<NamedWhenSlotBegan> named_in_preponed;
  };

  // The connection's turn has come at time zero: answers whether `member`
  // names what `shown` names from here on.
  auto StartShowing(ErasedReference& member, const ErasedReference& shown)
      -> bool;

  // The connection of `member` follows its object from here on rather than
  // having it show anything: the member names its own value, which holds what
  // it showed.
  void FollowSource(ErasedReference& member);

  // The members bound from `from`, and from those in turn, that show what it
  // names through a connection of their own. A follower among `walked_through`
  // is walked whatever it is. Of the rest, one a force covers names the
  // force's storage and is left alone; one with a connection of its own shows
  // through it, its followers left alone; and one with none names what the
  // member names as another name of it, and is walked.
  [[nodiscard]] auto CollectShowing(
      const ErasedReference& from,
      std::span<const ErasedReference* const> walked_through) const
      -> std::vector<const ErasedReference*>;

  // What a change of what `member` names reaches. A member bound from it names
  // the same storage and follows, and so on down; one that a force of its own
  // covers keeps naming that force's storage, and only what it will name once
  // released follows.
  struct Followers {
    std::vector<ErasedReference*> naming;
    std::vector<ErasedReference*> forced_below;
  };
  [[nodiscard]] auto Following(ErasedReference& member) const -> Followers;

  // The member a binding to `bound` is recorded under: the one it names, or
  // `bound` itself where its own binding has not run yet. None where it names
  // storage no member stands for.
  [[nodiscard]] static auto RecordedUnder(const ErasedReference& bound)
      -> const ErasedReference*;

  // Makes every alias among `followers` not yet named a name of `member`.
  static void NameAliases(const Followers& followers, ErasedReference& member);

  // Makes each follower name what `names` does, and enrols there every wait
  // enrolled on `from` through a member that now names it. Where a sampled
  // read reads a follower, what it named is kept first, where this is its
  // first move of the time slot, and what `names` names comes to answer it.
  void Move(
      const Followers& followers, Observable* from,
      const ErasedReference& names);

  std::unordered_map<const ErasedReference*, Member> members_;
  // The last time slot a member a sampled read reads moved in, so a sampled
  // read in any other slot reads through its reference as it stands.
  std::optional<SimTime> moved_in_;
};

// What generated code calls to bind a `ref` port, on the engine it runs under.
template <value::LyraValue T>
void BindAlias(VariableRef<T>& alias, const VariableRef<T>& bound) {
  current_runtime().Bound().Alias(alias.AsMember(), bound.Erased());
}

// What generated code calls to bind a reference an object holds, which names
// what it is bound to for as long as the object lasts and is recorded nowhere.
template <value::LyraValue T>
void BindReference(VariableRef<T>& member, const VariableRef<T>& bound) {
  member = bound;
}

// Whether a procedural continuous assignment through `reference` acts on a
// member rather than on the variable it names. A member stands for a variable
// a continuous assignment drives, an object of its own (LRM 10.3.2, 23.3.3), so
// a takeover through it, or through a `ref` port connected to it, re-points the
// member and leaves its source alone. Which of the two a reference is follows
// from how each instance is connected, so it is answered here, per reference.
[[nodiscard]] inline auto NamesAMember(const ErasedReference& reference)
    -> bool {
  return reference.member != nullptr;
}

// What generated code calls to bind a member to the value it holds of its own,
// on the engine it runs under.
template <value::LyraValue T>
void BindOwnValue(VariableRef<T>& member, const VariableRef<T>& own) {
  current_runtime().Bound().Own(member.AsMember(), own.Erased());
}

// What a write from foreign code through a member calls first, on the engine
// it runs under.
template <value::LyraValue T>
void Deposit(const VariableRef<T>& reference) {
  current_runtime().Carried().Deposit(reference.Erased());
}

// What generated code binds in place of a member, where a reference to what it
// names is bound for longer than the statement binding it, on the engine it
// runs under: the member pinned.
template <value::LyraValue T>
auto Pin(const VariableRef<T>& reference) -> VariableRef<T> {
  current_runtime().Carried().Pin(reference.Erased());
  return reference;
}

// How a variable holding a value of type `T` takes the whole of one lying at
// `bytes`, where a reference to the whole of the variable names it: as the
// cell's own write, which an assignment to the variable makes.
template <value::LyraValue T>
void TakeWholeValue(const ErasedReference& own, const void* bytes) {
  WholeVariable<typename VariableOf<T>::Type>(own).Set(
      *static_cast<const T*>(bytes));
}

// The member a procedural continuous assignment at `level` on `reference`
// acts on: the one the reference is, or is a copy of. Only a force reaches a
// variable a continuous assignment drives (LRM 10.3.2), so anything else
// arrives here only by a lowering defect.
[[nodiscard]] auto ForcedMember(
    const ErasedReference& reference, std::int64_t level) -> ErasedReference&;

// The three operations of a procedural continuous assignment (LRM 10.6)
// through a reference, on what it names, over the class `C` of the cells the
// variables it names are, at the positions `first` and `count` name of it: a
// variable is taken over where it lies, and a member is made to name the value
// it holds of its own, which is taken over as a variable is and goes on showing
// what drives the member wherever the takeovers hold no position, as the
// assignment driving the member carries it continuously (LRM 10.3.2).

template <class C>
auto BeginTakeoverThrough(
    const ErasedReference& reference, std::int64_t level, std::int64_t first,
    std::int64_t count, base::SourceLocation at,
    TakePositionsOf<typename C::Owned> take_positions) -> std::int64_t {
  if (!NamesAMember(reference)) {
    return WholeVariable<C>(reference).BeginTakeover(
        level, first, count, at, take_positions);
  }
  ErasedReference& member = ForcedMember(reference, level);
  current_runtime().Bound().Cover(member);
  return WholeVariable<C>(member).BeginTakeover(
      level, first, count, at, take_positions);
}

// `drive` states the evaluation's value to the variable under the takeover,
// answering whether that evaluation is still in effect. A member naming
// another object again has been released.
template <class C, class Drive>
auto DriveTakeoverThrough(
    const ErasedReference& reference, std::int64_t level, Drive drive) -> bool {
  if (!NamesAMember(reference)) {
    return drive(WholeVariable<C>(reference));
  }
  const ErasedReference& member = ForcedMember(reference, level);
  if (!current_runtime().Bound().NamesOwn(member)) {
    return false;
  }
  return drive(WholeVariable<C>(member));
}

// A member's own value is a variable a continuous assignment drives, so a
// release reestablishes that and schedules its reevaluation (LRM 10.6.2), as it
// does for any such variable. Once nothing holds a position of it, a member a
// force made name it names what drives it again, from the same reevaluation:
// the own value takes that value first, as any write, so whoever waits on the
// member is told exactly when the release changed what it shows, and a force
// begun before then keeps the own value.
template <class C>
void EndTakeoverThrough(
    const ErasedReference& reference, std::int64_t level, std::int64_t first,
    std::int64_t count, base::SourceLocation at) {
  if (!NamesAMember(reference)) {
    WholeVariable<C>(reference).EndTakeover(level, first, count, at);
    return;
  }
  ErasedReference& member = ForcedMember(reference, level);
  RuntimeEffects& runtime = current_runtime();
  if (!runtime.Bound().NamesOwn(member)) {
    return;
  }
  C& cell = WholeVariable<C>(member);
  cell.EndTakeover(level, first, count, at);
  if (!runtime.Bound().Forced(member) || cell.TakenOver()) {
    return;
  }
  runtime.Submit(runtime.Now(), support::Region::kActive, [&member, &cell] {
    BoundMembers& bound = current_runtime().Bound();
    if (!bound.Forced(member) || cell.TakenOver()) {
      return;
    }
    bound.Uncover(member);
  });
}

template <value::LyraValue T>
auto VariableRef<T>::BeginTakeover(
    std::int64_t level, std::int64_t first, std::int64_t count,
    base::SourceLocation at, TakePositionsOf<T> take_positions) const
    -> std::int64_t {
  return BeginTakeoverThrough<Var<T>>(
      erased_, level, first, count, at, take_positions);
}

template <value::LyraValue T>
auto VariableRef<T>::DriveTakeover(
    std::int64_t level, std::int64_t generation, const T& new_val,
    base::SourceLocation at) const -> bool {
  return DriveTakeoverThrough<Var<T>>(erased_, level, [&](Var<T>& variable) {
    return variable.DriveTakeover(level, generation, new_val, at);
  });
}

template <value::LyraValue T>
void VariableRef<T>::EndTakeover(
    std::int64_t level, std::int64_t first, std::int64_t count,
    base::SourceLocation at) const {
  EndTakeoverThrough<Var<T>>(erased_, level, first, count, at);
}

}  // namespace lyra::runtime
