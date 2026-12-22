#pragma once

#include <concepts>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <map>
#include <memory>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/fixed_array.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/bound_members.hpp"
#include "lyra/runtime/carried_drives.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/storage_for.hpp"
#include "lyra/runtime/takeover.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/waits_reached.hpp"
#include "lyra/support/strength_level.hpp"
#include "lyra/value/concepts.hpp"
#include "lyra/value/element_type.hpp"
#include "lyra/value/frame_bound.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/kept_copy.hpp"
#include "lyra/value/positions.hpp"
#include "lyra/value/small_box.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/wide.hpp"

namespace lyra::runtime {

// A value of an integral type of `count` positions with every one holding
// `fill` (LRM 6.7.1), as the type `T` lays it out: `fill` in each of its
// positions and every position above them clear.
template <BitAddressed T>
[[nodiscard]] auto FilledOver(std::uint64_t count, value::FourStateBit fill)
    -> T {
  if constexpr (value::IntegralValue<T>) {
    T out{};
    value::FillScalar(out.MutableView(), value::FourStateBit::kZero);
    value::FillScalar(out.MutableView().Truncated(count), fill);
    return out;
  } else {
    return T::Filled(count, fill);
  }
}

// The scalar a net type contributes at each position (LRM 6.7.1), which
// arrives at a net's install as the machine integer every runtime scalar is.
[[nodiscard]] auto NetFillOf(std::int64_t fill) -> value::FourStateBit;

// What decides the value a net shows. It is settled by the time a driver first
// gives a value (LRM 4.9.1): every driver has attached and every connection
// has been stated before any does. A net one driver decides has no value
// apart from what that driver last produced, because every table
// contributions resolve under leaves a lone one as it stands, its
// high-impedance positions included (LRM 6.6.1 Table 6-2, 6.6.3 Tables 6-3 and
// 6-4), strength decides only between drivers (LRM 28.12.1) once the driver
// gives neither value at high impedance (LRM 28.11), and a net with no
// resolution function has its one driver's value (LRM 6.6.7). Where that one
// driver carries the whole of another object of the net's own type unchanged,
// the net's value is that object's, so the net shows it where it lies and
// nothing runs to carry it (LRM 23.3.3 has a port connection be a continuous
// assignment, and LRM 4.8 leaves open when its target sees the update) --
// unless that object already shows this net, directly or through others, where
// the one driver decides it. Any other net shows what its contributions resolve
// to.
enum class NetDecision : std::uint8_t { kShowsSource, kOneDriver, kResolution };

// Refuses a driver attaching to a net once it is `settled`: every driver
// attaches while the design resolves, before any gives a value.
void RequireUnsettled(bool settled);

// Replaces the whole of the value `net` shows, which `shown` holds, by what
// the one driver deciding it gives, as a whole write of a variable is taken
// (LRM 4.3): what it showed is kept first where a sampled read reads it (LRM
// 16.5.1); a net no wait is enrolled on has no one to tell, so nothing is
// compared; a value it already shows moves nothing; and otherwise whoever
// waits is told what moved (LRM 9.4.2). `already_shown` answers whether the
// net shows the same bits, and `overwrite` replaces what it shows.
template <class HeldAs, class AlreadyShown, class Overwrite>
void ShowDriverValue(
    RuntimeEffects& runtime, Observable& net, HeldAs& shown,
    AlreadyShown already_shown, Overwrite overwrite) {
  if (!net.Extended()) {
    net.StoreReachedAlone(already_shown, overwrite);
    return;
  }
  net.BeforeModifyPreponed(PartPath{}, [&](EffectStorage& into) {
    return NewOriginalOf(into, shown);
  });
  if (!net.HasEnrolled()) {
    overwrite();
    return;
  }
  if (already_shown()) {
    return;
  }
  ReplaceHeld(
      shown, net.WatchedInside(PartPath{}), overwrite,
      [&](const Change& change) {
        runtime.WakeParkedOn(net, PartPath{}, change);
      });
}

// Where a write of the one driver of a net of a nettype with no resolution
// function lands, which says what follows it. It writes the value the net
// shows, and whoever waits on what moved is told, where a wait is enrolled at
// all (LRM 4.3). While a procedural continuous assignment covers the net the
// write lands in the driver's contribution, and the net shows it again, so the
// positions no takeover holds show it and the rest show it once released (LRM
// 10.6.2).
template <class T>
struct Contributing {
  T* contribution;
};
template <class T>
struct Showing {
  typename StorageFor<T>::Type* shown;
  bool watched;
};
template <class T>
using DriverLanding = std::variant<Contributing<T>, Showing<T>>;

// The driver's value as it stands, wherever its writes land, of a type the
// net holds as the value itself.
template <class T>
  requires(!DynamicallySized<T>)
[[nodiscard]] auto DriverValueAt(const DriverLanding<T>& landing) -> T& {
  return std::visit(
      Overloaded{
          [](const Contributing<T>& to) -> T& { return *to.contribution; },
          [](const Showing<T>& to) -> T& { return to.shown->Storage(); }},
      landing);
}

// Where the driver's value lies, as a reference names it.
template <class T>
[[nodiscard]] auto DriverBytesAt(const DriverLanding<T>& landing) -> void* {
  return std::visit(
      Overloaded{
          [](const Contributing<T>& to) -> void* {
            return HandleTo(*to.contribution);
          },
          [](const Showing<T>& to) -> void* { return to.shown->Bytes(); }},
      landing);
}

// Whether any contribution sits at a given level, one bit per level, so a
// resolution visits only the levels that exist. High impedance is never
// recorded, because a value given there determines no position (LRM 28.12.1)
// -- which is what leaves positions nobody drives resolving in no passes at
// all.
using OccupiedLevels = std::uint32_t;

[[nodiscard]] auto LevelBit(support::StrengthLevel level) -> OccupiedLevels;

// Some positions of nets whose values are read bit by bit: one four-state bit
// each, and how many there are. A connection cuts a net at the positions it
// names (LRM 23.3.3.7), so how many resolve together is settled while the
// design is constructed, and two nets of different declared types may reach
// the same ones; positions therefore carry no type, and everything done to
// them is done over their words at their count.
class NetPositions {
 public:
  // `count` positions each holding `bit`.
  NetPositions(std::uint32_t count, value::FourStateBit bit);

  // Defined in the library, as everything here is: a unit holding a net reaches
  // positions only through what the library has already compiled.
  NetPositions(const NetPositions&);
  NetPositions(NetPositions&&) noexcept;
  auto operator=(const NetPositions&) -> NetPositions&;
  auto operator=(NetPositions&&) noexcept -> NetPositions&;
  ~NetPositions();

  [[nodiscard]] auto Count() const -> std::uint32_t;
  [[nodiscard]] auto View() const -> value::ConstIntegralView;
  [[nodiscard]] auto MutableView() -> value::IntegralView;

  // `count` of these positions from `from`.
  [[nodiscard]] auto Part(std::uint32_t from, std::uint32_t count) const
      -> NetPositions;

 private:
  std::uint32_t count_;
  // The value plane's words, then the unknown plane's.
  base::FixedArray<std::uint64_t, 2> words_;
};

// A net type that retains nothing: its contribution to its own resolution
// holds what the declaration gave it at every position however the net is
// driven (LRM 6.6.1, 6.6.3, 6.6.5, 6.6.6).
struct NoCharge {};

// A net type that retains its last driven value once every driver lets go
// (LRM 6.6.4): its contribution takes what the drivers last decided, position
// by position. Until a resolution has decided any, every position holds what
// the declaration gave it.
struct RetainedCharge {
  // Defined in the library, as the positions it holds are.
  RetainedCharge();
  RetainedCharge(const RetainedCharge&);
  RetainedCharge(RetainedCharge&&) noexcept;
  auto operator=(const RetainedCharge&) -> RetainedCharge&;
  auto operator=(RetainedCharge&&) noexcept -> RetainedCharge&;
  ~RetainedCharge();

  std::optional<NetPositions> last_driven;
};

// Whether a net type retains the values its drivers decided.
using NetCharge = std::variant<NoCharge, RetainedCharge>;

class NetName;
class PhysicalNet;
class ConnectableNet;

// A second driver reached a net with no resolution function (LRM 6.6.7).
[[noreturn]] void NetHasNoResolution();

// What a net of an unpacked type asks of the type: how many positions a value
// has, and its positions read out whole and written in part, which is how what
// the net's positions resolve to reaches the value it shows (LRM 6.6.7).
// A type the library is compiled with states these itself, and one no net
// type resolves has none.
template <class T>
struct NetPositionNumbering {};

template <value::NetResolvable T>
struct NetPositionNumbering<T> {
  [[nodiscard]] auto PositionCount() const -> std::int64_t {
    return value::PositionCountOf<T>();
  }
  // Every position of the value lying at `value`, written into `out`. They
  // are as many as the value's bits, so they are made where a frame does not
  // keep them.
  void ToPositions(const void* value, const value::IntegralView& out) const {
    const auto positions = value::SmallBox<decltype(value::ToPositionsOf(
        std::declval<const T&>()))>::BuiltBy([&] {
      return value::ToPositionsOf(*static_cast<const T*>(value));
    });
    value::Extract(out, positions->AsWords().View(), 0);
  }
  // The positions `in` reaches of the value lying at `value`, its first
  // position standing at `start` of the value, replaced in place; answers
  // whether any changed.
  auto WritePositions(
      void* value, const value::ConstIntegralView& in, std::int64_t start,
      std::int64_t count) const -> bool {
    return value::WritePositionsOf(*static_cast<T*>(value), in, start, count);
  }
};

// A type the library was compiled without states its positions through the
// table its net was built holding, since nothing but a net asks them.
template <value::LaidOutByType T>
struct NetPositionNumbering<T> {
  const value::ValueType* type = nullptr;
  const value::NetWitnessTable* table = nullptr;

  [[nodiscard]] auto PositionCount() const -> std::int64_t {
    return table->position_count(*type);
  }
  void ToPositions(const void* value, const value::IntegralView& out) const {
    table->to_positions(*type, value, out);
  }
  auto WritePositions(
      void* value, const value::ConstIntegralView& in, std::int64_t start,
      std::int64_t count) const -> bool {
    return table->write_positions(*type, value, &in, start, count);
  }
};

// A type whose net resolves positions: one stating its positions itself, and
// one laid out by a type the design is compiled with, whose positions the
// table the net is built holding states, which a net of a type no net type
// resolves is never asked.
template <class T>
concept ResolvedNetValue = value::NetResolvable<T> || value::LaidOutByType<T>;

// A value a net holds: an integral one, whose positions resolve wherever a
// connection put them, or any other value a variable holds that the net can
// build with nothing told, since it builds the values it starts from before it
// is installed. The net types' tables resolve an integral value and an
// aggregate of them position by position (LRM 6.6.1, 6.6.3); a net of any
// other type is what an input port written with no port kind is (LRM
// 23.2.2.3), run as a net of a nettype with no resolution function (LRM
// 6.6.7).
template <class T>
concept NetValue = value::LaidOutByType<T> ||
                   (value::LyraValue<T> && std::default_initializable<T>);

template <NetValue U>
  requires BitAddressed<U>
class ResolvedNetDriver;

template <NetValue U>
  requires BitAddressed<U>
class ThreeStateNetDriver;

template <NetValue T>
  requires(!BitAddressed<T>)
class UnresolvedNetDriver;

template <NetValue T>
class UnresolvedNet;

// Which of a net's contributions a driver gives, as the net issued it when the
// driver attached.
struct ContributionId {
  std::uint32_t value;
};

// A net resolving positions as what does not know the type it shows reaches
// it: its drivers, which give it positions, and the net itself, which makes the
// name its positions resolve under only once one is needed. A driver drives
// some of the net's positions and gives them whole each time (LRM 10.3.2), so
// what it hands over is those positions, whatever type it names them by.
class DrivenNet : public CarriedDriveTarget {
 public:
  DrivenNet(const DrivenNet&) = delete;
  auto operator=(const DrivenNet&) -> DrivenNet& = delete;
  DrivenNet(DrivenNet&&) = delete;
  auto operator=(DrivenNet&&) -> DrivenNet& = delete;

  // The driver of `contribution` now gives `given`, whose positions from
  // `skip` are the ones it drives.
  virtual void Give(
      ContributionId contribution, const value::ConstIntegralView& given,
      std::uint32_t skip) = 0;

  // The three-state driver of `contribution` now gives `given` where `enable`
  // says it drives (LRM 28.6), the positions of each from `skip` being its own.
  virtual void GiveThreeState(
      ContributionId contribution, const value::ConstIntegralView& given,
      const value::ConstIntegralView& enable, std::uint32_t skip) = 0;

  // The name the net's positions resolve under, with nothing yet declared of
  // it, made the first time the net needs a resolution.
  [[nodiscard]] virtual auto MakeName() -> std::unique_ptr<NetName> = 0;

  // Where the value the net shows lies, as a member another net showing the
  // same is bound from.
  [[nodiscard]] virtual auto ShownMember() const -> const ErasedReference& = 0;

  // Every position of the value the net shows now.
  [[nodiscard]] virtual auto ShownPositions() const -> NetPositions = 0;

  // Settles what decides the value the net shows, which a net a connection
  // made one simulated net with it asks as the first of them settles.
  virtual void SettleDecision() = 0;

 protected:
  DrivenNet();
  ~DrivenNet();
};

// What a net attached for a driver of some of its positions, whatever type
// the driver gives them as: the net it gives through, the contribution it
// gives, and how many of the lowest positions of the value it gives fall below
// the net. A select of a name a modport joins declarations under writes each
// declaration the whole value at where the select starts, counted from where
// that declaration begins, and a bit outside the declaration writes nothing
// (LRM 25.5.4, 11.5.1), so such a driver drives only the positions of its
// value that land in the net. The driver is its source's, so this is what the
// source keeps, and the net keeps nothing of it but the contribution. A driver
// no net has attached yet keeps it all zero, which names no net.
struct AttachedDriver {
  DrivenNet* net;
  ContributionId contribution;
  std::uint32_t skip;
};

// A net (LRM 6.5, 6.6): readable and observable like a `Var<T>` (it extends
// `Observable`, so a process can wait on it), but never written directly. A
// value reaches it through a driver, and what it shows is what its drivers
// determine -- the value of the one driver that decides it, the object that
// driver carries, what another name of the one simulated net it is part of
// shows, or what every contribution reaching it resolves to -- published on a
// real change (LRM 9.4.2). The net owns where each driver's value lies; a
// driver names its contribution by the identity the net issued, so the storage
// stays the net's to reorganize.
//
// A net of an integral type and one of an unpacked aggregate a net type
// resolves are each a class of their own over what every net resolving
// positions shares: one holds its positions as an integral value, the other
// lays them into the parts of the aggregate it shows.
template <NetValue T>
class ResolvedNet;

// Where the value a net shows lies, named by a member of the design's bindings
// -- the kind a variable a continuous assignment drives is (LRM 10.3.2):
// the net's own value, or, for a net whose one driver carries the whole of
// another object of its type, that object's, where it lies. A net whose value
// is another name's of one simulated net names what that one's member names
// (LRM 23.3.3.7).
//
// The member names the net's own value until that driver's turn at time zero,
// as a net whose driver has given nothing shows (LRM 4.9.1). The turn binds it
// to the object, so whoever waits on the net waits on the object, and whatever
// is bound from the net follows (LRM 4.8); an object that already follows the
// member is never bound to it, and the net is then decided by its driver. A net
// showing another name's value has no turn to wait for, and is bound to that
// name's member when it settles. A procedural continuous assignment covering
// the net is a force of the member onto the net's own value, which first holds
// what the net showed, so it never reaches the object; its release binds the
// member back (LRM 10.6.2).
//
// The member names a value where it lies, as every reference does, and the net
// holds its own value as `HeldAs` holds it, which reads and takes a value
// lying anywhere as its own is laid out.
template <class HeldAs>
class NetShowing {
 public:
  NetShowing(
      Observable& net, WrittenStorage written_to, CarriedDriveTarget& carried,
      void (*arm_sampling)(Observable& net))
      : holding_{.reports_to = &net, .written_to = written_to, .carried = &carried, .arm_sampling = arm_sampling},
        own_{.holder = HeldByNet{&holding_}, .storage = nullptr, .whole = true},
        shown_(own_) {
    shown_.member = &shown_;
  }
  NetShowing(const NetShowing&) = delete;
  auto operator=(const NetShowing&) -> NetShowing& = delete;
  NetShowing(NetShowing&&) = delete;
  auto operator=(NetShowing&&) -> NetShowing& = delete;
  ~NetShowing() = default;

  // The net's own value is `own`, built after this and before anything names
  // the net, so the member names it from the net's construction on.
  void ShowOwn(HeldAs& own) {
    own_value_ = &own;
    own_.storage = own.Bytes();
    shown_.storage = own_.storage;
  }

  // Where what the net shows lies.
  [[nodiscard]] auto Shown() const noexcept -> const void* {
    return shown_.storage;
  }

  // Where the address of what the net shows is kept, which is what generated
  // code reads it through.
  [[nodiscard]] auto ShownThrough() const noexcept -> void* const* {
    return &shown_.storage;
  }

  // The member, which a wait on the net is enrolled through and another net
  // showing this one is bound from.
  [[nodiscard]] auto Member() const noexcept -> const ErasedReference& {
    return shown_;
  }

  // The net as a write to it lands.
  [[nodiscard]] auto WrittenTo() const noexcept -> WrittenStorage {
    return holding_.written_to;
  }

  // Records, while the design resolves, that a driver of the whole of the net
  // carries an object, which the net may show once that driver's turn names
  // what to show.
  void RecordCarried() {
    carried_ = true;
  }

  // Records, while the design resolves, that the net shows the member of
  // another name of the one simulated net it is part of: a reference to it that
  // lasts the run, followed as it is bound and forced.
  void RecordSource(const ErasedReference& source) {
    source_ = &source;
    carried_ = false;
  }

  // What decides the net once its drivers have all attached, `one_driver`
  // saying whether one driver alone decides it: that driver carries an object,
  // or the net shows another name, or neither.
  [[nodiscard]] auto Decide(bool one_driver) const -> NetDecision {
    if (!one_driver) {
      return NetDecision::kResolution;
    }
    return carried_ || source_ != nullptr ? NetDecision::kShowsSource
                                          : NetDecision::kOneDriver;
  }

  // The driver's turn has come at time zero, `covered` saying whether something
  // covers the net now; answers whether the net shows its source from here on:
  // `shown`, where its driver carries an object, or else the other name of the
  // one simulated net it is part of. It does not where that already follows
  // the net's member: each of a ring of nets is driven whole by the next, the
  // first of them to take its turn shows the next, and the last showing its
  // source would show itself. Such a net is decided by its driver as any net
  // one driver decides, and a force of another in the ring reaches it through
  // that driver (LRM 10.6.2).
  [[nodiscard]] auto StartShowingSource(
      bool covered, const ErasedReference& shown) -> bool {
    const ErasedReference& source = carried_ ? shown : LiveSource();
    if (current_runtime().Bound().Follows(source, shown_)) {
      return false;
    }
    source_ = &source;
    Start(covered);
    return true;
  }

  // What the net shows in place of its own value, where it lies now.
  [[nodiscard]] auto ShownSource() const -> const void* {
    return LiveSource().storage;
  }

  // Whether the driver's turn has come.
  [[nodiscard]] auto Started() const -> bool {
    return started_;
  }

  // The net is not to show what its driver's turn had it show from here on:
  // where it does, its own value takes what it showed, unless a cover holds it
  // already, and the member names that value for the rest of the run, as a
  // net that driver decides by giving. Answers whether the driver gives the
  // net from here on, which it does unless the net shows another name of the
  // one simulated net it is part of instead (LRM 23.3.3.7).
  [[nodiscard]] auto FollowSource() -> bool {
    if (!carried_) {
      return false;
    }
    if (!started_) {
      return true;
    }
    BoundMembers& bound = current_runtime().Bound();
    if (!bound.Forced(shown_)) {
      TakeIntoOwn(current_runtime(), Shown());
    }
    bound.StopShowing(shown_, own_);
    return true;
  }

  // The driver's turn has come: from here on the net shows its source wherever
  // nothing covers it. `covered` says whether something does now.
  void Start(bool covered) {
    started_ = true;
    if (!covered) {
      Uncover();
    }
  }

  // Nothing covers the net any longer: the member is bound to the source, or
  // released back to it. The net's own value first takes the source's, as any
  // write, so whoever waits on the net -- and on nothing else, since only waits
  // through the member are enrolled there -- is told exactly when what it shows
  // changed, measured against the value it shows from then on.
  void Uncover() {
    BoundMembers& bound = current_runtime().Bound();
    const bool forced = bound.Forced(shown_);
    TakeIntoOwn(
        current_runtime(),
        forced ? bound.DriverOf(shown_).storage : LiveSource().storage);
    if (forced) {
      bound.Release(shown_);
    } else {
      bound.Bind(shown_, LiveSource());
    }
  }

  // The net's own value takes the value lying at `bytes`, of the net's type,
  // as a whole write of a variable takes one, whoever waits on the net told
  // what moved (LRM 4.3).
  void TakeIntoOwn(RuntimeEffects& runtime, const void* bytes) {
    ShowDriverValue(
        runtime, *holding_.reports_to, *own_value_,
        [&] { return own_value_->IsBitIdenticalTo(bytes); },
        [&] { own_value_->AssignBytes(bytes); });
  }

  // Something now covers the net: its own value takes what it showed, and the
  // member and whatever is bound from it name that, where a covering value then
  // lands. Each change to the source from then on runs what `follow` makes of
  // it, so the positions nothing covers go on showing it.
  void Cover(
      const std::function<OwnedCall(const ErasedReference& source)>& follow) {
    BoundMembers& bound = current_runtime().Bound();
    if (!started_ || bound.Forced(shown_)) {
      return;
    }
    own_value_->AssignBytes(Shown());
    bound.Force(shown_, own_, follow);
  }

 private:
  // The source as it names its storage now.
  [[nodiscard]] auto LiveSource() const -> const ErasedReference& {
    if (source_ == nullptr) {
      throw InternalError(
          "NetShowing: a net shows a source its driver never named");
    }
    return *source_;
  }

  // The net's own value, and the reference to it, which the member is until the
  // driver's turn and while something covers the net.
  HeldAs* own_value_ = nullptr;
  NetHolding holding_;
  ErasedReference own_;
  ErasedReference shown_;
  // What the net shows in place of its own value, none until it is named.
  const ErasedReference* source_ = nullptr;
  // Whether the net's one driver carries an object, so that what it shows is
  // named at that driver's turn.
  bool carried_ = false;
  bool started_ = false;
};

// Where one declared net sits in a physical net: the net, and where among that
// net's own positions the ones the physical net covers begin. Every name in a
// physical net covers the whole of it, so how many positions it covers is the
// physical net's count, and a name reaching part of one reaches it as a
// separate physical net -- what a connection relates is positions, and
// positions related to two different things at two alignments are two physical
// nets. A net no connection reached is the one placement of its own physical
// net at offset zero.
struct NetPlacement {
  NetName* net{};
  std::uint32_t net_offset{};
};

// Some of a declared net's own positions and the physical net it reaches there,
// with which of the name's own contributions drive them. A net's reaches cover
// it exactly and in order, so a name whose positions were never split reaches
// one. A contribution drives every position of a reach or none of it, since
// attaching one cuts the reaches where its positions end.
struct NetReach {
  std::shared_ptr<PhysicalNet> physical;
  std::uint32_t net_offset{};
  std::uint32_t count{};
  std::vector<std::uint32_t> covering;
};

// One contribution to a resolution -- a driver's, or the one a net type makes
// to its own: the positions it drives, from `first`, the value it last gave
// there, and the strengths it gives a 0 and a 1 at (LRM 28.11), equal for a
// net type's own. A position a driver does not drive is no input of its
// resolution there (LRM 6.6.7), so a contribution holds no others. Strength
// rides the contribution rather than the resolved value: the value it gives
// and the strengths it gives it at are what the range of strengths it occupies
// is made of (LRM 28.12.2), so what reads the strength a position resolved to
// (LRM 21.2.1.4, 28.13) resolves it from the contributions.
//
// A three-state driver (LRM 28.6) also says, at each position, whether it
// drives it: its value where `enable` is 1, z where it is 0, and its value or z
// where it is x or z, which is an L, an H or an x at the strengths it gives
// (LRM 28.12.2). Every other driver drives each position it gives.
struct NetContribution {
  std::uint32_t first{};
  support::DriveStrength strength{};
  NetPositions positions;
  std::optional<NetPositions> enable;
};

// What writing some positions into one name changed, kept from when the name
// holds them until whoever waits on it is told, so that every name an
// occurrence changes holds what it now shows before any wait reads one (LRM
// 10.11, 23.3.3.7): the change, none where nothing moved, and, where the
// change reads the value before and after where each lies, the value the name
// showed before, which has to stay until the change is told.
struct UntoldChange {
  // Defined in the library, as a change's are.
  UntoldChange();
  UntoldChange(const UntoldChange&) = delete;
  auto operator=(const UntoldChange&) -> UntoldChange& = delete;
  UntoldChange(UntoldChange&&) = delete;
  auto operator=(UntoldChange&&) -> UntoldChange& = delete;
  ~UntoldChange();

  std::optional<Change> change;
  std::optional<value::KeptCopy> before;
};

// A declared net as the physical nets it reaches see it: which of them it
// reaches and over which of its own positions, what each of its own drivers
// contributes, and the three things showing positions asks of it -- its
// contributions as they stand over some of its positions, to hold what those
// positions now show, and to tell whoever waits on it once every name holds
// what it shows. Where the design made several names one simulated net, it is
// also how the others reach the one whose value they all show. What type the
// net's own value is does not appear, which is what lets nets of different
// types reach one physical net.
//
// Positions resolve together exactly where they agree on what reaches them
// (LRM 6.6.7 resolves each on its own): a connection placing some of them in
// a resolution with another name's cuts the reaches where its positions end,
// and so does a driver of some of them, so a write by one driver recomputes
// only the positions it drives, from only what else drives them, and where it
// is the only thing driving them, recomputes nothing.
class NetName {
 public:
  NetName(const NetName&) = delete;
  auto operator=(const NetName&) -> NetName& = delete;
  NetName(NetName&&) = delete;
  auto operator=(NetName&&) -> NetName& = delete;

  // States that `count` of this name's positions from `here`, and the same
  // many of `other`'s from `there`, are one physical net, and whether they are
  // the whole of both, which hold their values laid out alike.
  void Join(
      NetName& other, std::uint32_t here, std::uint32_t there,
      std::uint32_t count, bool whole_and_alike);

  // Gives this name the physical net its declaration makes of its `count`
  // positions, which is the first it reaches: the scalar the net type
  // contributes at each of them and the one strength it is held at, how
  // contributions of equal strength fold, and whether that contribution retains
  // what the drivers last decided. Answers what the positions resolve to before
  // any driver attaches.
  auto Declare(
      support::StrengthLevel strength, value::FourStateBit own_fill,
      value::NetResolution fold, NetCharge charge, std::uint32_t count)
      -> NetPositions;

  // Fixes what this name reaches as the design resolved it: every connection
  // and every driver of it has been stated, so the reaches are kept in order
  // for what the run reads of them, and each contribution keeps which of them
  // its positions are.
  void LayOutReaches();

  // Adds `contribution`, whose positions hold high impedance until its driver
  // first gives, and answers which it is. The reaches are cut where its
  // positions end.
  auto Attach(NetContribution contribution) -> std::uint32_t;

  // The positions the contribution `index` holds, for its driver to give into,
  // and for a three-state driver's where it drives them.
  [[nodiscard]] auto PositionsOf(std::uint32_t index) -> NetPositions&;
  [[nodiscard]] auto EnableOf(std::uint32_t index) -> NetPositions&;
  [[nodiscard]] auto FirstOf(std::uint32_t index) const -> std::uint32_t;

  // Fixes which names reach the positions this name reaches: no connection
  // joins or cuts them, and no driver attaches, from here on. Each physical
  // net it reaches settles then, and so does every other name of the simulated
  // net it is part of, where it is one.
  void SettleReaches();

  // The name whose value this one shows: the one every name of the physical
  // net this name is shows, where the design made them one simulated net
  // (LRM 23.3.3.7), and this name otherwise. Read once settled.
  [[nodiscard]] auto ShownBy() -> NetName&;

  // Whether the contribution `index` alone decides every position it drives --
  // each physical net those positions are shows its one driver -- and every
  // name reaching them reads them where this one holds them: none other
  // reaches them, or every name shows this one's value. Read once settled.
  [[nodiscard]] auto DecidesAlone(std::uint32_t index) const -> bool;

  // Where the value this name shows lies, as a member another name showing the
  // same is bound from.
  [[nodiscard]] auto ShownMember() const -> const ErasedReference&;

  // A procedural continuous assignment has come to cover what this name shows,
  // or has released `released` of its positions (LRM 10.6.2), whichever name
  // it was made by.
  virtual void Covered() = 0;
  virtual void ShowReleased(value::BitPositions released) = 0;

  // How many contributions this name's drivers make.
  [[nodiscard]] auto ContributionCount() const -> std::size_t;

  // How many positions this name has.
  [[nodiscard]] auto Count() const -> std::uint32_t;

  // Shows again, under every name reaching them, the positions the
  // contribution `index` drives, which it has just given. Every name holds
  // what it now shows before any wait on one is told, as one change of one net
  // (LRM 10.11, 23.3.3.7).
  void Gave(RuntimeEffects& runtime, std::uint32_t index);

  // Shows again every physical net some of `within` is, as a contribution's
  // giving is shown, once what covers them has changed.
  void Reresolve(RuntimeEffects& runtime, value::BitPositions within);

  // Visits each list of waits a write of `written` of this name reaches, as one
  // telling only that the part may have changed visits them: under every name
  // of the physical nets its positions are, as their resolution shows them
  // under each. A write of every position of the name is handed as the whole
  // net.
  void ForEachWaitListReachedBy(
      const VariablePart& written, base::FunctionRef<void(WaitsReached)> visit);

  // Visits each list of waits a write of every position of the name reaches,
  // under every name of its physical nets: what the whole net handed over by
  // the walk above stands for.
  void ForEachWaitListOfWhole(base::FunctionRef<void(WaitsReached)> visit);

  // Visits each list of waits enrolled under this name alone, as a change of
  // every position of it reaches them.
  virtual void ForEachWaitListUnderThisNameAlone(
      base::FunctionRef<void(WaitsReached)> visit) = 0;

  // Whether a procedural continuous assignment in force covers any of the
  // positions this name reaches (LRM 10.6.2).
  [[nodiscard]] auto Overridden() const -> bool;

  // Puts `held` of this name's positions under a procedural continuous
  // assignment at `level`, drives it with `forced`, a value as wide as the
  // name, and takes some of them back out (LRM 10.6.2). What a takeover
  // overrides is the drivers of the physical nets those positions are, so it
  // shows under every name reaching them; one over positions of several
  // physical nets is one takeover of each, under one generation of this
  // name's. Driving answers the positions the takeover spans, none where it no
  // longer holds any, and ending whether there was anything to end.
  auto BeginTakeover(support::TakeoverLevel level, value::BitPositions held)
      -> std::uint32_t;
  auto DriveTakeover(
      support::TakeoverLevel level, std::uint32_t generation,
      const value::ConstIntegralView& forced)
      -> std::optional<value::BitPositions>;
  auto EndTakeover(support::TakeoverLevel level, value::BitPositions released)
      -> bool;

  // The net owns its name, which it makes as its own type's.
  virtual ~NetName();

 protected:
  // The name of `net`, which a write of every position of it is handed as.
  explicit NetName(ConnectableNet& net);

 private:
  friend class PhysicalNet;

  ConnectableNet* net_;

  // One takeover of this name's, as the takeovers of each physical net it
  // reaches carry it: the generation each gave it there.
  struct TakeoverPart {
    PhysicalNet* physical;
    std::uint32_t net_offset;
    std::uint32_t generation;
  };
  struct NameTakeover {
    support::TakeoverLevel level{};
    std::uint32_t generation{};
    std::vector<TakeoverPart> parts;
  };

  std::uint32_t count_ = 0;
  // One reach, the name's own, until a connection or a driver of some of these
  // positions cuts them where its positions end, since what resolves together
  // is what agrees on what reaches it. While the design resolves, the reaches
  // are kept by the position each begins at, so a cut anywhere in a name of
  // many reaches costs what finding that one costs; once it has resolved they
  // are laid out in order, which is how every read of them while the design
  // runs takes them.
  std::map<std::uint32_t, NetReach> reach_set_;
  std::vector<NetReach> reaches_;
  std::vector<NetContribution> contributions_;
  // Which of the reaches each contribution's positions are, as the first and
  // one past the last, laid out with the reaches, so a driver giving finds
  // them without searching.
  std::vector<std::pair<std::size_t, std::size_t>> reaches_of_contributions_;
  // Whether any of this net's own contributions sits at a given level, which a
  // resolution reads from every name reaching it. Recording it per name is what
  // leaves a driver attached after a connection needing nothing propagated, and
  // a connection made after one needing nothing rebuilt.
  OccupiedLevels occupied_{};
  // Whether any of this net's own contributions can give a signal of
  // ambiguous strength (LRM 28.12.2), recorded per name for the same reason:
  // one giving a 0 and a 1 at different strengths, whose x runs from one to the
  // other, or a three-state driver's, whose value or z runs from the value to
  // high impedance (LRM 28.6). Only then can a position occupy a range of
  // strengths with a different value at each end, so a resolution none of whose
  // names records it folds each level once.
  bool gives_ambiguous_strengths_ = false;
  std::vector<NameTakeover> takeovers_;
  std::uint32_t takeover_generation_ = 0;

  // Folds each of this name's contributions giving both values at `level` that
  // drives the positions `group` holds into `group` under `fold`, those
  // positions beginning at `offset` among this name's own -- every one of them
  // at some level, for a resolution no name reaching which records strengths
  // that may be ambiguous.
  void FoldContributions(
      support::StrengthLevel level, value::NetResolution fold,
      std::uint32_t offset, NetPositions& group) const;

  // The same for one end of the range each of this name's contributions
  // occupies: what that end gives at `level`, folded into `group` under
  // `fold`.
  void FoldContributionEnds(
      support::StrengthLevel level, value::StrengthRangeEnd end,
      value::NetResolution fold, std::uint32_t offset,
      NetPositions& group) const;

  // Forgets each of this name's takeovers at `level` that holds no position of
  // any physical net any more: a later one at its level took them all, or a
  // release ended it, whether or not its evaluation runs again (LRM 10.6.2).
  void ForgetEndedTakeovers(support::TakeoverLevel level);

  // Writes those of `positions` that land `within` this name's own into the
  // value it shows, the first of them standing at its position `start`, and
  // keeps in `untold` what that moved.
  virtual void LayPositions(
      const value::ConstIntegralView& positions, std::int64_t start,
      value::BitPositions within, UntoldChange& untold) = 0;

  // Tells whoever waits on this name of `change`, which laying positions into
  // it made (LRM 9.4.2).
  virtual void Tell(RuntimeEffects& runtime, const Change& change) = 0;

  // Shows the reaches from `begin` to `end` under every name reaching them, and
  // only then tells whoever waits on any of them, as one occurrence. What each
  // name moved is kept apart for each reach, from its first write to its
  // telling, since two reaches can be parts of one physical net.
  void ShowReaches(RuntimeEffects& runtime, std::size_t begin, std::size_t end);

  // Settles what decides the value this name shows, which a physical net whose
  // names are one simulated net asks of every other name as the first settles.
  void SettleDecision();

  // Which of this name's own positions a write of `written` of it lands in,
  // which only the net's type says, and the lists of waits a change of
  // `positions` of them reaches under this name alone, each visited.
  [[nodiscard]] virtual auto PositionsWrittenBy(
      const VariablePart& written) const -> value::BitPositions = 0;
  virtual void ForEachWaitListReachedUnderThisName(
      value::BitPositions positions,
      base::FunctionRef<void(WaitsReached)> visit) = 0;

  // The reach holding `position`.
  [[nodiscard]] auto ReachHolding(std::uint32_t position) const -> std::size_t;

  // The reaches holding some of `within`, as the first and one past the last.
  [[nodiscard]] auto ReachesWithin(value::BitPositions within) const
      -> std::pair<std::size_t, std::size_t>;

  // The reach of this net that begins at `position`, cutting what it reaches
  // so that one does and so that it covers no more than `within` positions. A
  // connection or a driver names some of a net's own positions; what the net
  // reaches there was fixed by whatever came before, so the two are made to
  // agree here.
  auto ReachAt(std::uint32_t position, std::uint32_t within) -> NetReach&;

  // Cuts a physical net in two, `cut` positions from its start, and gives every
  // name reaching it the two reaches that replace the one, each driven by what
  // drove the one.
  static void CutPhysical(
      const std::shared_ptr<PhysicalNet>& physical, std::uint32_t cut);

  // Makes one physical net of two that cover the same positions, leaving every
  // name of either reaching it, `whole_and_alike` saying whether the
  // connection doing so joins two whole nets of one type. Nothing resolves:
  // until a driver first gives, every driver's contribution is high impedance,
  // so the two resolve to what the one net type they state contributes, which
  // is what every name of either already shows.
  static void MergePhysical(
      std::shared_ptr<PhysicalNet> one, std::shared_ptr<PhysicalNet> other,
      bool whole_and_alike);
};

// A physical net: the positions that resolve together. LRM 10.11 names it,
// declaring alias members as signals "whose bits share the same physical nets"
// and an alias itself as multiple names "for the same physical net, or bits
// within a net"; LRM 23.3.3.7 calls the one a port connection forms a simulated
// net. Which declared nets reach it, and over which of their positions, is the
// connectivity of the elaborated design, so this exists only while the design
// runs and nothing compiles against one.
//
// It carries the answers a resolution needs and a name does not: the fold, the
// contribution the net type makes to its own resolution, and any procedural
// continuous assignment in force over the positions. That is what lets two
// positions of one name resolve under different net types, which a
// concatenation of dissimilar nets across a bidirectional port produces --
// LRM 23.3.3.7's table is read per bit range, because different bits may have
// different net types.
//
// A name keeps its own contributions, its own observers, and the value it
// shows -- a copy of what these positions produced over the ones it reaches,
// its one driver's value where that decides it, or the value of the one name
// every name of a simulated net shows -- so reading a net never reaches into
// a physical net.
class PhysicalNet {
 public:
  PhysicalNet(
      support::StrengthLevel own_strength, value::FourStateBit own_fill,
      value::NetResolution fold, NetCharge charge, std::uint32_t count);

  PhysicalNet(const PhysicalNet&) = delete;
  auto operator=(const PhysicalNet&) -> PhysicalNet& = delete;
  PhysicalNet(PhysicalNet&&) = delete;
  auto operator=(PhysicalNet&&) -> PhysicalNet& = delete;
  ~PhysicalNet();

  // How many positions resolve together here.
  [[nodiscard]] auto Count() const -> std::uint32_t;

  // What these positions resolve to, from the contributions every name reaching
  // them has made. Between levels the stronger contribution determines every
  // position it drives and leaves the rest (LRM 28.12.1); within one level the
  // fold decides -- tri-state, wired-and, or wired-or (LRM 6.6.1 Table 6-2, LRM
  // 6.6.3 Tables 6-3 and 6-4, LRM 28.12.4). The net type's own contribution
  // takes part like any other, so positions nothing drives resolve to it, and
  // every level starts from the all-`z` value every fold treats as its
  // identity, so a level nothing occupies and positions with no drivers are not
  // cases of their own.
  //
  // A contribution giving a 0 and a 1 at different strengths makes an x it
  // gives occupy a range of strengths (LRM 28.12.2). A position then shows what
  // every combination of the strengths its contributions could each be at
  // resolves to, spanned (LRM 28.12.4), which is the range from what the
  // contributions' low ends resolve to, a tie going to the 0, to what their
  // high ends resolve to, a tie going to the 1 -- or both to the value a wired
  // net's table picks.
  [[nodiscard]] auto Resolve() const -> NetPositions;

  // How many names showing these positions writes into: every name reaching
  // them, or only the one every name shows, where there is one. Read once
  // settled.
  [[nodiscard]] auto NamesLaidInto() const -> std::size_t;

  // Shows these positions under every name reaching them, keeping in `untold`,
  // one for each name written into, what that moved: where one contribution
  // decides them and nothing covers them, that contribution as it is, and
  // otherwise what they resolve to. One resolution serves every name, however
  // many a connection joined, because what resolves is this rather than any of
  // them.
  void Show(std::span<UntoldChange> untold);

  // Tells whoever waits on each name showing these positions wrote into what
  // `untold` kept of it.
  void Tell(RuntimeEffects& runtime, std::span<UntoldChange> untold);

  // Puts these positions under a procedural continuous assignment and takes
  // them back out (LRM 10.6.2). What a force overrides is the drivers of the
  // physical net, so it shows under every name reaching these positions. A
  // takeover is driven with a value, of which it keeps as many positions as
  // resolve here, from `from`.
  auto BeginTakeover(support::TakeoverLevel level, value::BitPositions held)
      -> std::uint32_t;
  auto DriveTakeover(
      support::TakeoverLevel level, std::uint32_t generation,
      const value::ConstIntegralView& forced, std::uint32_t from) -> bool;
  auto EndTakeover(support::TakeoverLevel level, value::BitPositions released)
      -> bool;

 private:
  friend class NetName;

  // Fixes, once and for every name reaching these positions, what decides
  // them: no name joins them and they are not cut from here on, how many
  // contributions drive them is counted, and whether the one there is decides
  // them as it stands. Where every name is exactly them laid out alike, one
  // name is chosen for every name to show -- the one whose contribution is the
  // only one, so that contribution lands where every name reads it, or else
  // the first. Where one is chosen, every name other than `asking` then
  // settles too, before any value it shows moves.
  void Settle(const NetName& asking);

  // What the net type contributes at each of these positions: what it was
  // declared with, or what the drivers last decided, where it retains that.
  // Taken to the positions only at the net type's own strength, where a
  // resolution folds it.
  [[nodiscard]] auto OwnPositions() const -> NetPositions;

  // Whether the net type's contribution retains what the drivers last decided
  // (LRM 6.6.4).
  [[nodiscard]] auto RetainsCharge() const -> bool;

  // Writes `positions`, the first of which stands at position `at` of these,
  // into every name reaching them, over the positions it reaches (LRM
  // 23.3.3.7) -- or only into the name every name shows, where there is one.
  void Lay(
      const value::ConstIntegralView& positions, std::int64_t at,
      std::span<UntoldChange> untold);

  // Visits each list of waits a change of `positions` of these positions
  // reaches, under every name over them, each at its own positions.
  void ForEachWaitListReachedAt(
      value::BitPositions positions,
      base::FunctionRef<void(WaitsReached)> visit) const;

  // These positions cut in two at `cut`, which keeps the low part and hands
  // back the high one. Every name here covers the whole of these positions, so
  // each is placed in both halves, the high one at that name's own offset
  // advanced by the cut. A cut is what a connection reaching part of these
  // positions asks for: the part it reaches goes on to resolve with whatever it
  // is coupled to, and the rest of these positions is a resolution of its own.
  [[nodiscard]] auto Split(std::uint32_t cut) -> std::shared_ptr<PhysicalNet>;

  // What these positions resolve to where every contribution gives both values
  // at one strength, from the levels `occupied` holds.
  [[nodiscard]] auto ResolveLevels(OccupiedLevels occupied) const
      -> NetPositions;

  // What one end of the range each contribution occupies resolves to, from
  // the levels `occupied` holds.
  [[nodiscard]] auto ResolveStrengthRangeEnd(
      OccupiedLevels occupied, value::StrengthRangeEnd end) const
      -> NetPositions;

  std::uint32_t count_;
  // The net type's own contribution: the one strength it is held at and the
  // scalar it contributes at every position, as its declaration states them
  // (LRM 6.6.5, 6.6.6), and whether it retains a charge, with what the drivers
  // last decided once a resolution has (LRM 6.6.4). Two nets state the same
  // net type when they agree on the strength, the scalar, whether a charge is
  // retained and the fold -- and on nothing about how many positions either
  // has, which is what lets a connection reach fewer than a whole net, and lets
  // a cut or a merge copy the statement without computing any positions.
  support::StrengthLevel own_strength_;
  value::FourStateBit own_fill_;
  value::NetResolution fold_;
  NetCharge charge_;
  // The names over these positions, in no order, each at the offset among its
  // own where these positions begin. A name sits here once for each run of its
  // own positions that is these positions, so no name and offset appear twice.
  std::vector<NetPlacement> placements_;
  // Whether every name reaching these positions is exactly these positions and
  // holds its value laid out as every other does, so that what one shows can
  // stand for what each shows, as the nets a port merges are one simulated net
  // (LRM 23.3.3.7). A declaration makes such a physical net, and so does a
  // connection of two whole nets of one type joining two of them; a cut leaves
  // none.
  bool whole_and_alike_ = true;
  // Set once these positions have settled, after which no name joins them,
  // they are not cut, and no driver of them attaches.
  bool names_settled_ = false;
  // How many contributions, of every name reaching these positions, drive
  // them, counted as they settle.
  std::size_t driving_ = 0;
  // The one contribution driving these positions, where it decides them as it
  // stands, settled with the count: it gives neither value at high impedance,
  // which would show that value as a z (LRM 28.11), and drives every position
  // it gives, where a three-state driver's value or z shows as neither its
  // value nor a z (LRM 28.12.2); and the net type contributes at high
  // impedance, which takes no part (LRM 28.12.1), and keeps nothing it was
  // driven with (LRM 6.6.4). Every fold leaves a lone contribution as it
  // stands, so these positions then show it as it is. It is named by its name
  // and index, with where its first position stands among these.
  struct DecidingContribution {
    const NetName* name;
    std::uint32_t index;
    std::int64_t at;
  };
  std::optional<DecidingContribution> deciding_;
  // The name every name reaching these positions shows, where each is exactly
  // them laid out alike, chosen as they settle; none otherwise.
  NetName* shown_by_ = nullptr;
  // The procedural continuous assignments these positions have been put under
  // (LRM 10.6.2), absent until the first one starts, so positions nobody forces
  // carry neither the storage nor the work of maintaining it.
  std::unique_ptr<Takeovers<NetPositions>> takeovers_;
};

// The object `source` names whole, of a net's own type, as a driver of the
// whole of that net carrying it tells the net (LRM 23.3.3): a variable, named
// as a reference to the whole of it names it, or another net or a variable a
// continuous assignment drives, named by the member it shows its value through.
template <class V>
auto CarriedObjectOf(Var<V>* source) -> CarriedObject
  requires(!DynamicallySized<V>)
{
  return WholeReference(*source);
}
template <class HeldAs>
auto CarriedObjectOf(TailCell<HeldAs>* source) -> CarriedObject {
  return WholeReference(*source);
}
template <class V>
auto CarriedObjectOf(ResolvedNet<V>* source) -> CarriedObject {
  return &source->Member();
}
template <class V>
auto CarriedObjectOf(UnresolvedNet<V>* source) -> CarriedObject {
  return &source->Member();
}
inline auto CarriedObjectOf(ErasedReference* source) -> CarriedObject {
  return source;
}
template <class V>
auto CarriedObjectOf(VariableRef<V>* source) -> CarriedObject {
  return &source->AsMember();
}

template <value::LyraValue T>
template <class Source>
void VariableRef<T>::DriveFrom(Source* source, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  current_runtime().Bound().ShowFrom(
      erased_, CarriedObjectOf(source), &TakeWholeValue<T>);
}

// The nets a connection has made one simulated net whole (LRM 23.3.3.7) while
// none of them has a name made: every one of them, and the one a driver
// reaches, where one does, which is the net every one of them shows -- the
// first where none does. A second driver makes them need a resolution. Set
// once the first of them has settled what decides it, which settles the rest.
struct WholeJoin {
  std::vector<ConnectableNet*> nets;
  ConnectableNet* driven = nullptr;
  bool settled = false;
};

// A net as a connection reaches it: the name its positions resolve under. A
// connection relates positions of two nets (LRM 23.3.3.7, 10.11), and positions
// are held the same way whatever type either net gives its own value, so this
// is what one net takes of another it is joined to without naming the other's
// type.
//
// A net whose value no resolution decides has no name made for it. Its net
// type contributes nothing (LRM 28.12.1); at most one driver reaches it, which
// gives every position, neither value at high impedance (LRM 28.11), and is
// no three-state driver (LRM 28.6); and any net a connection joins it to is
// the whole of it, laid out alike, reached by no other driver. Every table its
// contributions would resolve under leaves that one driver's value as it
// stands (LRM 6.6.1, 6.6.3), so the net shows it, and every net joined to it
// shows the same. The net keeps what the design stated of it, a few words, and
// makes the name only once something stated needs it -- a second driver, a
// driver of part of it, of a strength range or of three states, a connection
// of part of it, or a procedural continuous assignment -- stating there again
// all it kept, as though the name had been made from the start. Most nets of a
// design are driven by one continuous assignment or one port, so most never
// make one.
//
// Deriving from this has to leave the net's own address equal to the address
// of this part, for the reason an observable's does: generated code hands a
// net's address across a C boundary, where the pointer carries no type to
// adjust by.
class ConnectableNet : public Observable {
 public:
  ConnectableNet(const ConnectableNet&) = delete;
  auto operator=(const ConnectableNet&) -> ConnectableNet& = delete;
  ConnectableNet(ConnectableNet&&) = delete;
  auto operator=(ConnectableNet&&) -> ConnectableNet& = delete;

  // The name the net's positions resolve under, made with that of every net a
  // connection made one simulated net with it, where it has none yet.
  [[nodiscard]] auto Name() -> NetName&;

  // The name, none where it has not been made.
  [[nodiscard]] auto MadeName() const -> NetName* {
    return name_.get();
  }

  // How many positions the net has.
  [[nodiscard]] auto Count() const -> std::uint32_t {
    return count_;
  }

  // Where the value the net shows lies, as a member another net showing the
  // same is bound from.
  [[nodiscard]] auto ShownMember() const -> const ErasedReference& {
    return driven_->ShownMember();
  }

  // Settles what decides the value the net shows.
  void SettleDecision() {
    driven_->SettleDecision();
  }

  // Whether a procedural continuous assignment in force covers any of the
  // net's positions (LRM 10.6.2).
  [[nodiscard]] auto Overridden() const -> bool;

  // Whether a driver of the net belongs to a program, whose continuous
  // assignments update their targets in the reactive region set (LRM 24.3.1).
  [[nodiscard]] auto DrivenFromProgram() const -> bool;

  // The design has resolved: every connection and every driver of the net has
  // been stated, so what its name reaches is laid out, where it has one.
  void DesignResolved();

  // Visits each list of waits a write of `written` of the net reaches, under
  // every name of the physical nets its positions are. A net with no name is
  // written only by its one driver, which gives every position, so its write is
  // handed as the whole net.
  void ForEachWaitListWrittenReaches(
      const VariablePart& written, base::FunctionRef<void(WaitsReached)> visit);

  // Visits each list of waits a write of every position of the net reaches,
  // under every net of the simulated net it is part of.
  void ForEachWaitListOfWhole(base::FunctionRef<void(WaitsReached)> visit);

  // Visits each list of waits enrolled under this net alone, as a change of
  // every position of it reaches them: those on whatever its member names now,
  // which every wait enrolled through the member follows as it is bound, and
  // those on the net itself, where a wait reached by any other way stays.
  void ForEachWaitListUnderThisNameAlone(
      base::FunctionRef<void(WaitsReached)> visit);

  // Attaches a new driver whose value lands on the net's positions from
  // `first`, giving a 0 at `strength0` and a 1 at `strength1`, the strengths
  // its source drives at. Only the positions of the value within the
  // `reached_count` from `reached_first`, and in the net, are driven: the run
  // of the part the driver names that the net has, which a select's position
  // may leave short of the whole value (LRM 7.4.5, 11.5.1). The contribution
  // starts at the non-driving one, so a driver that has not yet driven leaves
  // the resolution exactly as it was -- attaching is not itself an act of
  // driving. The positions are what a driver names of the net, whatever type
  // its value is, so the net attaches one the same way whatever type its own
  // value is.
  auto AttachDriverOfPositions(
      std::int64_t strength0, std::int64_t strength1, std::int64_t first,
      std::int64_t reached_first, std::int64_t reached_count,
      base::SourceLocation at) -> AttachedDriver;

  // The same for a three-state driver (LRM 28.6), which says each time it
  // gives where it drives.
  auto AttachThreeStateDriverOfPositions(
      std::int64_t strength0, std::int64_t strength1, std::int64_t first,
      std::int64_t reached_first, std::int64_t reached_count,
      base::SourceLocation at) -> AttachedDriver;

  // States that `count` positions of this net from `here`, and the same many of
  // `other` from `there`, are one physical net (LRM 23.3.3.7, 10.11). Every
  // driver reaching either side becomes a contribution to the same fold, at the
  // strengths it drives at, which is what makes the connection
  // non-strength-reducing (LRM 23.3.3); no net's resolved value is ever an
  // input to another's resolution. Stating the same positions twice over is a
  // connection restating what another established, which is a shape a design
  // writes rather than a mistake.
  //
  // One physical net has one net type, so the two have to state the same one.
  // Where they differ the standard names a dominating type per pair of nets
  // (LRM 23.3.3.7 Table 23-1), which does not extend to the set a chain of
  // connections joins -- the relation it tabulates is not transitive. The
  // report names what the design wrote rather than which net type won, because
  // which net type a net is, is not something below the net's declaration knows
  // or should learn.
  //
  // The other net may be of another type, as nets of two widths joined over
  // some of their positions are, or an unpacked aggregate one: what the two
  // share is positions, which carry no type.
  //
  // Each side joins only what lies within the run of the part it names that
  // its net has, from `*_reached_first`, which a select's position may leave
  // short of the whole part (LRM 7.4.5, 11.5.1), so the positions joined are
  // those both sides have.
  void Join(
      ConnectableNet* other, std::int64_t here, std::int64_t there,
      std::int64_t count, std::int64_t here_reached_first,
      std::int64_t here_reached_count, std::int64_t there_reached_first,
      std::int64_t there_reached_count, base::SourceLocation at);

  // States that the whole of this net and the whole of `other`, which holds
  // its value laid out as this one does, are one simulated net (LRM 23.3.3.7,
  // 10.11), so every name of it shows one value, where it lies.
  void JoinWhole(ConnectableNet* other, base::SourceLocation at);

 protected:
  explicit ConnectableNet(DrivenNet& driven);
  ~ConnectableNet();

  // Fixes, once, what the net's declared net type states over its `count`
  // positions: the scalar it contributes at each and the one strength it is
  // held at, how contributions of equal strength fold, and whether that
  // contribution retains what the drivers last decided (LRM 6.6, 6.7.1).
  // Answers what the positions show before any driver attaches. The run is
  // told of the net, which hears from it once the design has resolved.
  auto Declare(
      support::StrengthLevel strength, value::FourStateBit own_fill,
      value::NetResolution fold, NetCharge charge, std::uint32_t count)
      -> NetPositions;

  // Where no name has been made: the member of the net that every net a
  // connection made one simulated net with this one shows -- the one a driver
  // reaches, or the first where none does -- where that is another net.
  [[nodiscard]] auto MemberShownWithoutName() const -> const ErasedReference*;

  // Where no name has been made: whether a driver reaches this net.
  [[nodiscard]] auto DrivenWithoutName() const -> bool;

  // Where no name has been made: this net has settled what decides it, so
  // every net a connection made one simulated net with it settles too, the
  // first time any of them does, before any value it shows moves.
  void SettleJoinedWithoutName();

 private:
  // The positions a driver drives: the run of the part it gives that it
  // reaches, within the net.
  [[nodiscard]] auto DrivenRun(
      std::int64_t reached_first, std::int64_t reached_count) const
      -> PositionRun;

  // The handle to the contribution `index`, which drives `driven` of a value
  // landing on the net from `first`.
  [[nodiscard]] auto Issued(
      std::uint32_t index, PositionRun driven, std::int64_t first) const
      -> AttachedDriver;

  // Whether a driver of `driven` of the net, giving at `strength`, leaves it
  // with no name: no name has been made, the driver gives every position and
  // neither value at high impedance, and no other driver reaches the net or
  // any net a connection made one simulated net with it.
  [[nodiscard]] auto KeepsNoName(
      PositionRun driven, support::DriveStrength strength) const -> bool;

  // Makes the name of this net and of every net a connection made one
  // simulated net with it, joined as the connections joined them. Once the
  // design has resolved, what each reaches is laid out and settled at once,
  // since nothing will tell it to later.
  void MakeNames();

  // Makes this net's own name and declares in it the net type the net kept,
  // with the net's one driver attached, where one is, as its first
  // contribution, holding what the net shows where the design has resolved and
  // the driver may have given.
  void MakeOwnName();

  // The nets a connection made one simulated net with this one whole, kept
  // from the first such connection.
  [[nodiscard]] auto Joined() -> WholeJoin&;

  // The name, once made.
  std::unique_ptr<NetName> name_;
  DrivenNet* driven_;
  // Where no name has been made and a connection made this net one simulated
  // net with others: every one of them.
  std::shared_ptr<WholeJoin> joined_;
  std::uint32_t count_ = 0;
  // What the net type of a net with no name states: the scalar it contributes
  // at each position and how contributions of equal strength fold. It is held
  // at high impedance and retains no charge, or the net would have a name.
  value::FourStateBit fill_ = value::FourStateBit::kHighImpedance;
  value::NetResolution fold_ = value::NetResolution::kTriState;
  // Where no name has been made: the strengths the one driver of this net
  // gives at, where one reaches it.
  std::optional<support::DriveStrength> lone_;
  // Set once the design has resolved.
  bool resolved_ = false;
  bool driven_from_program_ = false;
};

// What a net resolving positions is, whatever type it shows them as: a name
// for some positions, the contributions its drivers make to the positions each
// drives, and the value it shows -- what those positions last resolved to, the
// object its one driver carries, or what another name of the one simulated
// net it is part of shows. A procedural continuous assignment may override
// what the drivers determine (LRM 10.6.2). `Self` is the net, which says how
// what its positions resolve to is laid into the value it shows and how the
// positions of a value of its type are read out.
//
// What resolves is not the net. A port connection merging nets and an `alias`
// each state that positions across several nets are the same physical net
// (LRM 23.3.3.7, 10.11), so what resolves is that and every name reaching it
// shows what it produced. A net no connection reached is the one name of the
// physical nets covering it, which is the same walk over them.
template <class Self, NetValue T>
class PositionalNet : public ConnectableNet {
 public:
  using HeldAs = typename StorageFor<T>::Type;

  PositionalNet(const PositionalNet&) = delete;
  auto operator=(const PositionalNet&) -> PositionalNet& = delete;
  PositionalNet(PositionalNet&&) = delete;
  auto operator=(PositionalNet&&) -> PositionalNet& = delete;

  // Where what the net shows lies, as a reference names it.
  [[nodiscard]] auto Shown() const noexcept -> const void* {
    return showing_.Shown();
  }
  [[nodiscard]] auto ShownThrough() const noexcept -> void* const* {
    return showing_.ShownThrough();
  }
  [[nodiscard]] auto Member() const noexcept -> const ErasedReference& {
    return showing_.Member();
  }
  // Where a wait on the net enrols: whatever its member names, reached through
  // the member, so the wait follows it as it is bound and forced.
  [[nodiscard]] auto ReportsTo() const -> WatchedPlace {
    return WatchedPlace::Through(Member());
  }

  // A sampled read of the net reads what its member names, as a wait on it
  // does, so it is armed through the member (LRM 16.5.1).
  void ArmSampling() {
    ArmSamplingThrough(Member());
  }

  // Where what the net showed in the Preponed region of the current time slot
  // lies, laid out as its value is, until the slot ends (LRM 16.5.1).
  [[nodiscard]] auto SampledBytes(base::SourceLocation at) const -> const
      void* {
    const base::SourceLocationScope bound(at);
    return Member().Preponed([&](EffectStorage& into, void* live) {
      return Itself().NewOriginalAt(into, live);
    });
  }
  // The same, of a type held as the value itself.
  [[nodiscard]] auto SampledGet(base::SourceLocation at) const -> const T&
    requires(!DynamicallySized<T>)
  {
    return *static_cast<const T*>(SampledBytes(at));
  }

  // Puts the positions `first` to `first + count` under a procedural
  // continuous assignment and takes them back out (LRM 10.6.2). A `force` on a
  // net overrides every driver rather than joining them, so what these change
  // is what the positions show, never the contributions -- which go on being
  // updated underneath and are what they answer with again once released.
  //
  // What is forced is the physical nets those positions are, so the value
  // shows under every name reaching them, and whatever shows that value
  // through a drive of its own follows it from then on instead.
  auto BeginTakeover(
      std::int64_t level, std::int64_t first, std::int64_t count,
      base::SourceLocation at) -> std::int64_t {
    const base::SourceLocationScope bound(at);
    current_runtime().Carried().StopShowingBelow(ShowingName().ShownMember());
    return std::int64_t{this->Name().BeginTakeover(
        TakeoverLevelOf(level), PositionsNamed(first, count))};
  }

  void EndTakeover(
      std::int64_t level, std::int64_t first, std::int64_t count,
      base::SourceLocation at) {
    const base::SourceLocationScope bound(at);
    const value::BitPositions released = PositionsNamed(first, count);
    // A net with no name has never been taken over, so there is nothing to end.
    NetName* const name = this->MadeName();
    if (name == nullptr ||
        !name->EndTakeover(TakeoverLevelOf(level), released)) {
      return;
    }
    ShowingName().ShowReleased(released);
  }

  // Fixes, once, what the net's declared net type states, one entry per
  // resolution: the scalar it contributes at each position and the strength
  // it holds it at (LRM 6.7.1), which truth table resolves contributions of
  // equal strength -- tri-state, wired-and or wired-or (LRM 6.6.1 Table 6-2,
  // 6.6.3 Tables 6-3 and 6-4) -- and whether that contribution retains what
  // the drivers last decided, which is how a net stores a value (LRM 6.6.4).
  // The net is then a readable observable before any driver attaches, showing
  // what that contribution resolves to. Installing twice is a lowering defect.
  void InitializeTriState(std::int64_t fill, std::int64_t strength) {
    Install(fill, strength, value::NetResolution::kTriState, NoCharge{});
  }
  void InitializeWiredAnd(std::int64_t fill, std::int64_t strength) {
    Install(fill, strength, value::NetResolution::kWiredAnd, NoCharge{});
  }
  void InitializeWiredOr(std::int64_t fill, std::int64_t strength) {
    Install(fill, strength, value::NetResolution::kWiredOr, NoCharge{});
  }
  void InitializeRetaining(std::int64_t fill, std::int64_t strength) {
    Install(fill, strength, value::NetResolution::kTriState, RetainedCharge{});
  }

  // Attaches a new driver giving a value of type `U` that lands on the net's
  // positions from `first`, driving those of them within the `reached_count`
  // from `reached_first`, and answers a handle to it giving them as such a
  // value.
  template <NetValue U>
  auto AttachDriver(
      std::int64_t strength0, std::int64_t strength1, std::int64_t first,
      std::int64_t reached_first, std::int64_t reached_count,
      base::SourceLocation at) -> ResolvedNetDriver<U> {
    return ResolvedNetDriver<U>(AttachDriverOfPositions(
        strength0, strength1, first, reached_first, reached_count, at));
  }

  // The same for a three-state driver (LRM 28.6).
  template <NetValue U>
  auto AttachThreeStateDriver(
      std::int64_t strength0, std::int64_t strength1, std::int64_t first,
      std::int64_t reached_first, std::int64_t reached_count,
      base::SourceLocation at) -> ThreeStateNetDriver<U> {
    return ThreeStateNetDriver<U>(AttachThreeStateDriverOfPositions(
        strength0, strength1, first, reached_first, reached_count, at));
  }

  // States, while the design resolves, a driver of the whole of the net that
  // gives it the whole of the object `source` names, of the net's own type,
  // unchanged, giving a 0 at `strength0` and a 1 at `strength1` (LRM 23.3.3,
  // 10.3). The run carries it, so the design states nothing more of it: where
  // it alone decides the net, the net shows what the run names at its turn.
  template <class Source>
  void DriveFrom(
      Source* source, std::int64_t strength0, std::int64_t strength1,
      base::SourceLocation at) {
    const std::uint32_t index =
        AttachDriverOfPositions(
            strength0, strength1, 0, 0, std::int64_t{this->Count()}, at)
            .contribution.value;
    current_runtime().Carried().Add(
        driven_, showing_.Member(),
        [this, index](RuntimeEffects& runtime, const void* bytes) {
          GiveWhole(runtime, index, bytes);
        },
        CarriedObjectOf(source), showing_.WrittenTo());
    showing_.RecordCarried();
  }

 protected:
  PositionalNet() : ConnectableNet(driven_) {
  }
  ~PositionalNet() = default;

  // Has the takeover at `level` of `generation` record `forced`, the positions
  // of what it evaluated to, as many as the net has, and shows whatever the
  // highest level in effect then holds. The takeover began, so the net has a
  // name.
  auto DriveTakeoverPositions(
      std::int64_t level, std::int64_t generation,
      const value::ConstIntegralView& forced) -> bool {
    NetName& name = this->Name();
    const bool was_covered = name.Overridden();
    const std::optional<value::BitPositions> spans = name.DriveTakeover(
        TakeoverLevelOf(level), TakeoverGenerationOf(generation), forced);
    if (!spans.has_value()) {
      return false;
    }
    if (!was_covered) {
      ShowingName().Covered();
    }
    name.Reresolve(current_runtime(), *spans);
    return true;
  }

  // What the net shows and where, as a net of every kind keeps it.
  [[nodiscard]] auto Showing() -> NetShowing<HeldAs>& {
    return showing_;
  }
  [[nodiscard]] auto Showing() const -> const NetShowing<HeldAs>& {
    return showing_;
  }

 private:
  // This net as the physical nets it reaches see it, made only once the net
  // needs a resolution. It is apart from the net rather than something the net
  // is, so the net stays the one thing a wait registers on, at the address its
  // storage has.
  class NamePart final : public NetName {
   public:
    explicit NamePart(PositionalNet& net) : NetName(net), net_(&net) {
    }

    void Covered() override {
      net_->Covered();
    }
    void ShowReleased(value::BitPositions released) override {
      net_->ShowReleased(released);
    }

   private:
    void LayPositions(
        const value::ConstIntegralView& positions, std::int64_t start,
        value::BitPositions within, UntoldChange& untold) override {
      net_->LayPositions(positions, start, within, untold);
    }
    void Tell(RuntimeEffects& runtime, const Change& change) override {
      runtime.WakeParkedOn(*net_, PartPath{}, change);
    }
    [[nodiscard]] auto PositionsWrittenBy(const VariablePart& written) const
        -> value::BitPositions override {
      return net_->PositionsWrittenBy(written);
    }
    void ForEachWaitListReachedUnderThisName(
        value::BitPositions positions,
        base::FunctionRef<void(WaitsReached)> visit) override {
      net_->ForEachWaitListReachedUnderThisName(positions, visit);
    }
    void ForEachWaitListUnderThisNameAlone(
        base::FunctionRef<void(WaitsReached)> visit) override {
      net_->ForEachWaitListUnderThisNameAlone(visit);
    }

    PositionalNet* net_;
  };

  // This net as what does not know its type reaches it, a part of the net for
  // the reason its name is apart.
  class DrivenPart final : public DrivenNet {
   public:
    explicit DrivenPart(PositionalNet& net) : net_(&net) {
    }

   private:
    void Give(
        ContributionId contribution, const value::ConstIntegralView& given,
        std::uint32_t skip) override {
      net_->Give(contribution.value, given, skip);
    }
    void GiveThreeState(
        ContributionId contribution, const value::ConstIntegralView& given,
        const value::ConstIntegralView& enable, std::uint32_t skip) override {
      net_->GiveThreeState(contribution.value, given, enable, skip);
    }
    auto ShowSource(const ErasedReference& shown) -> bool override {
      return net_->StartShowingSource(shown);
    }
    auto FollowSource() -> bool override {
      return net_->FollowSource();
    }
    [[nodiscard]] auto WrittenByOneDesignDriver() -> bool override {
      return net_->WrittenByOneDesignDriver();
    }
    [[nodiscard]] auto MakeName() -> std::unique_ptr<NetName> override {
      return std::make_unique<NamePart>(*net_);
    }
    [[nodiscard]] auto ShownMember() const -> const ErasedReference& override {
      return net_->Member();
    }
    [[nodiscard]] auto ShownPositions() const -> NetPositions override {
      return net_->ShownPositions();
    }
    void SettleDecision() override {
      net_->Settle();
    }

    PositionalNet* net_;
  };

  [[nodiscard]] auto Itself() -> Self& {
    return static_cast<Self&>(*this);
  }
  [[nodiscard]] auto Itself() const -> const Self& {
    return static_cast<const Self&>(*this);
  }

  // The declaration's own contribution, over as many positions as the net's
  // type numbers, which the net then shows.
  void Install(
      std::int64_t fill, std::int64_t strength, value::NetResolution resolution,
      NetCharge charge) {
    if (installed_) {
      throw InternalError(
          "ResolvedNet: the net's declaration is installed twice");
    }
    installed_ = true;
    const NetPositions declared = this->Declare(
        static_cast<support::StrengthLevel>(strength), NetFillOf(fill),
        resolution, std::move(charge), Itself().PositionCount());
    // Nothing is yet enrolled to be told of what it moved.
    UntoldChange untold;
    LayPositions(
        declared.View(), 0, {.lsb = 0, .width = declared.Count()}, untold);
  }

  // Writes those of `positions` landing `within` the net's own into the value
  // it shows, the first standing at its position `start`, keeping in `untold`
  // what moved. What its own value held is kept first where a sampled read
  // reads it (LRM 16.5.1).
  void LayPositions(
      const value::ConstIntegralView& positions, std::int64_t start,
      value::BitPositions within, UntoldChange& untold) {
    this->BeforeModifyPreponed(PartPath{}, [&](EffectStorage& into) {
      return NewOriginalOf(into, Itself().held_);
    });
    Itself().LayPositions(positions, start, within, untold);
  }

  // Arms the net, as `net`, to answer for the sampled value of its own value:
  // at time zero its type's default in every position, whatever it shows then,
  // and in every later time slot what it held in the Preponed region (LRM
  // 16.5.1, 6.8 Table 6-7).
  static void ArmOwnSampling(Observable& net) {
    auto& self = static_cast<Self&>(static_cast<PositionalNet&>(net));
    if (current_runtime().Now() != 0) {
      self.Observable::ArmSampling();
      return;
    }
    self.Observable::ArmSampling(PartPath{}, [&](EffectStorage& into) {
      OwnedOriginal original = NewOriginalOf(into, self.held_);
      UntoldChange untold;
      self.LayPositions(
          NetPositions(self.PositionCount(), value::FourStateBit::kUnknown)
              .View(),
          0, {.lsb = 0, .width = self.PositionCount()}, untold);
      original->Exchange();
      return original;
    });
  }

  // Which of the net's own positions a write of `written` lands in, and the
  // lists of waits a change of `positions` of them reaches, each visited:
  // those on whatever the member names now, which every wait enrolled through
  // the member follows as it is bound, and those on the net itself, where a
  // wait reached by any other way stays. An integral net's positions are bits
  // of its value, so a run a write names of the whole is those bits, the ones
  // the net has (LRM 11.5.1). An aggregate's are numbered part by part as only
  // its type knows, while a run names elements (LRM 7.4.5), so a write or a
  // change of some of them is taken as one of the whole: a reader more and
  // never one fewer. Such a change is handed as the whole name, which every
  // change of the net's positions reaches alike.
  [[nodiscard]] auto PositionsWrittenBy(const VariablePart& written) const
      -> value::BitPositions {
    const std::uint64_t count = this->Count();
    if constexpr (BitAddressed<T>) {
      if (written.path.IsWhole() && written.run.has_value()) {
        const PositionRun landed = Within(
            *written.run,
            {.first = 0, .count = static_cast<std::int64_t>(count)});
        return {
            .lsb = static_cast<std::uint64_t>(landed.first),
            .width = static_cast<std::uint64_t>(landed.count)};
      }
    }
    return {.lsb = 0, .width = count};
  }
  void ForEachWaitListReachedUnderThisName(
      value::BitPositions positions,
      base::FunctionRef<void(WaitsReached)> visit) {
    if constexpr (BitAddressed<T>) {
      const VariablePart part{
          .path = {},
          .run = PositionRun{
              .first = static_cast<std::int64_t>(positions.lsb),
              .count = static_cast<std::int64_t>(positions.width)}};
      this->ForEachWaitListReachedBy(part, visit);
      Member().ForEachWaitListReachedBy(part, visit);
    } else {
      visit(WholeNameAlone{.net = this});
    }
  }

  // Every position of the value the net shows now.
  [[nodiscard]] auto ShownPositions() const -> NetPositions {
    NetPositions shown(this->Count(), value::FourStateBit::kHighImpedance);
    Itself().ReadPositions(Shown(), shown);
    return shown;
  }

  // The contribution `index` takes the positions of the value lying at
  // `bytes`, of the net's own type, which its driver gives every position of.
  void TakeIntoDriverContribution(std::uint32_t index, const void* bytes) {
    Itself().ReadPositions(bytes, this->Name().PositionsOf(index));
  }

  // An override has come to cover the net, which has a name since only a name
  // is covered. A driver keeps its contribution whatever covers it, so only a
  // net showing the object its driver carries has anything to do: it goes back
  // to its own storage, so the object is never forced with it, and that
  // driver's contribution then holds what the object holds, which the cover
  // keeps following the object (LRM 10.6.2).
  void Covered() {
    switch (Decision()) {
      case NetDecision::kResolution:
      case NetDecision::kOneDriver:
        return;
      case NetDecision::kShowsSource:
        showing_.Cover([this](const ErasedReference& source) {
          return OwnedCall([this, &source] {
            TakeIntoDriverContribution(0, source.storage);
            this->Name().Reresolve(
                current_runtime(), {.lsb = 0, .width = this->Count()});
          });
        });
        TakeIntoDriverContribution(0, Itself().OwnBytes());
        return;
    }
  }

  // An override has released `released` of the net's positions, which it
  // named by the net's name. The object its driver carries is what a net
  // showing it shows once nothing covers it, from the driver's turn on; before
  // that it shows what an undriven net does. Any other net shows what its
  // drivers produced meanwhile (LRM 10.6.2), which their contributions took
  // while covered.
  void ShowReleased(value::BitPositions released) {
    switch (Decision()) {
      case NetDecision::kShowsSource:
        if (!this->Overridden() && showing_.Started()) {
          showing_.Uncover();
          return;
        }
        break;
      case NetDecision::kResolution:
      case NetDecision::kOneDriver:
        break;
    }
    this->Name().Reresolve(current_runtime(), released);
  }

  // The name whose value this net shows, which is what a cover or a release
  // by this net's name acts on.
  [[nodiscard]] auto ShowingName() -> NetName& {
    Settle();
    return this->Name().ShownBy();
  }

  // What decides this net, settled the first time it is asked, and moved once
  // more at its driver's turn where the object that driver carries already
  // shows the net.
  [[nodiscard]] auto Decision() -> NetDecision {
    Settle();
    return *decision_;
  }

  // Settles, once, what decides this net: the object its one driver carries,
  // where that driver alone decides every position of the net and carries one;
  // otherwise what its contributions resolve to, which positions one
  // contribution decides show as that contribution is. Where the design made
  // this net one simulated net with others and the value it shows is
  // another's, its member is bound to that one's at once: the other's member
  // names what it shows from its construction on, so nothing waits for a
  // driver's turn.
  void Settle() {
    if (decision_.has_value()) {
      return;
    }
    bool one_driver = false;
    if (NetName* const name = this->MadeName(); name != nullptr) {
      name->SettleReaches();
      if (const NetName& shown = name->ShownBy(); &shown != name) {
        showing_.RecordSource(shown.ShownMember());
        showing_.Start(false);
      }
      one_driver = name->ContributionCount() == 1 && name->FirstOf(0) == 0 &&
                   name->PositionsOf(0).Count() == this->Count() &&
                   name->DecidesAlone(0);
    } else {
      if (const ErasedReference* const shown = this->MemberShownWithoutName();
          shown != nullptr) {
        showing_.RecordSource(*shown);
        showing_.Start(false);
      }
      one_driver = this->DrivenWithoutName();
    }
    decision_ = showing_.Decide(one_driver);
    if (this->MadeName() == nullptr) {
      this->SettleJoinedWithoutName();
    }
  }

  // The turn of this net's drivers has come at time zero. One that may show
  // what its one driver carries shows `shown` from here on, and that driver has
  // nothing left to give; one `shown` already shows is decided by that driver
  // instead.
  auto StartShowingSource(const ErasedReference& shown) -> bool {
    switch (Decision()) {
      case NetDecision::kShowsSource:
        if (showing_.StartShowingSource(this->Overridden(), shown)) {
          return true;
        }
        decision_ = NetDecision::kOneDriver;
        return false;
      case NetDecision::kOneDriver:
      case NetDecision::kResolution:
        return false;
    }
    throw InternalError("ResolvedNet: unknown net decision");
  }

  // The net is not to show what its one driver's turn had it show from here
  // on: it is decided by that driver, whose contribution takes what it showed,
  // since a release reresolves from it. Answers whether the driver gives the
  // net from here on.
  auto FollowSource() -> bool {
    switch (Decision()) {
      case NetDecision::kShowsSource: {
        const void* const shown =
            showing_.Started() ? showing_.ShownSource() : nullptr;
        if (!showing_.FollowSource()) {
          return false;
        }
        if (shown != nullptr && this->MadeName() != nullptr) {
          TakeIntoDriverContribution(0, shown);
        }
        decision_ = NetDecision::kOneDriver;
        return true;
      }
      case NetDecision::kOneDriver:
      case NetDecision::kResolution:
        return true;
    }
    throw InternalError("ResolvedNet: unknown net decision");
  }

  // Whether what the net shows is written by its one driver alone, a driver
  // of the design, and by nothing else now. A net one driver decides shows
  // that driver's value, or the object it carries, which the same holds of;
  // a resolution folds several, and a procedural continuous assignment
  // overrides them (LRM 10.6.2).
  [[nodiscard]] auto WrittenByOneDesignDriver() -> bool {
    switch (Decision()) {
      case NetDecision::kShowsSource:
      case NetDecision::kOneDriver:
        return !this->Overridden() && !this->DrivenFromProgram();
      case NetDecision::kResolution:
        return false;
    }
    throw InternalError("ResolvedNet: unknown net decision");
  }

  // The driver of the contribution `index` gives `given`, of which the
  // positions from `skip` are its own. A net with no name has one driver,
  // which gives every position, so the net shows what it gave.
  void Give(
      std::uint32_t index, const value::ConstIntegralView& given,
      std::uint32_t skip) {
    RequireDriverGives();
    if (NetName* const name = this->MadeName(); name != nullptr) {
      value::Extract(name->PositionsOf(index).MutableView(), given, skip);
      name->Gave(current_runtime(), index);
      return;
    }
    UntoldChange untold;
    LayPositions(
        given, -std::int64_t{skip}, {.lsb = 0, .width = this->Count()}, untold);
    if (untold.change.has_value()) {
      current_runtime().WakeParkedOn(*this, PartPath{}, *untold.change);
    }
  }

  // The driver of the contribution `index`, which drives every position of the
  // net, gives the whole of the value lying at `bytes`, of the net's type.
  void GiveWhole(
      RuntimeEffects& runtime, std::uint32_t index, const void* bytes) {
    RequireDriverGives();
    if (NetName* const name = this->MadeName(); name != nullptr) {
      TakeIntoDriverContribution(index, bytes);
      name->Gave(runtime, index);
      return;
    }
    showing_.TakeIntoOwn(runtime, bytes);
  }

  // A driver gives, which it does only where the net does not show the object
  // it carries: once the net shows it, nothing has anything to give.
  void RequireDriverGives() {
    switch (Decision()) {
      case NetDecision::kShowsSource:
        throw InternalError(
            "ResolvedNet: a driver whose net shows the object it carries "
            "gives, though nothing gives once the net shows it");
      case NetDecision::kOneDriver:
      case NetDecision::kResolution:
        return;
    }
  }

  // The three-state driver of the contribution `index` gives `given` where
  // `enable` says it drives; the value then reaches the net as any driver's
  // does, and such a driver never decides its positions alone, so the net has
  // a name.
  void GiveThreeState(
      std::uint32_t index, const value::ConstIntegralView& given,
      const value::ConstIntegralView& enable, std::uint32_t skip) {
    value::Extract(this->Name().EnableOf(index).MutableView(), enable, skip);
    Give(index, given, skip);
  }

  DrivenPart driven_{*this};
  NetShowing<HeldAs> showing_{
      *this, static_cast<ConnectableNet*>(this), driven_,
      &PositionalNet::ArmOwnSampling};
  bool installed_ = false;
  std::optional<NetDecision> decision_;
};

// A net of an integral type, whose positions are its value's bits.
template <NetValue T>
  requires BitAddressed<T>
class ResolvedNet<T> : public PositionalNet<ResolvedNet<T>, T> {
  using Positional = PositionalNet<ResolvedNet<T>, T>;

 public:
  using typename Positional::HeldAs;

  // A net is built told how many positions its declared type has, which the
  // type laying its value out does not say where it lays out a narrower one;
  // one of a type that does say it is built at that. A net of a value wider
  // than a word lays the words out after itself at that width.
  ResolvedNet()
    requires(!value::HeldAsWords<T>);
  explicit ResolvedNet(std::uint64_t count);

  ResolvedNet(const ResolvedNet&) = delete;
  auto operator=(const ResolvedNet&) -> ResolvedNet& = delete;
  ResolvedNet(ResolvedNet&&) = delete;
  auto operator=(ResolvedNet&&) -> ResolvedNet& = delete;
  ~ResolvedNet();

  // What the net shows, of a type it holds as the value itself.
  [[nodiscard]] auto Get() const noexcept -> const T&
    requires(!value::HeldAsWords<T>)
  {
    return *static_cast<const T*>(this->Showing().Shown());
  }

  auto DriveTakeover(
      std::int64_t level, std::int64_t generation, const T& value,
      base::SourceLocation at) -> bool {
    const base::SourceLocationScope bound(at);
    return this->DriveTakeoverPositions(
        level, generation, value.AsWords().View());
  }

  // The same of a value handed as its bytes, as wide as what the net holds.
  auto DriveTakeoverBytes(
      std::int64_t level, std::int64_t generation, const void* bytes,
      base::SourceLocation at) -> bool
    requires value::TakesBytesInPlace<T>
  {
    const base::SourceLocationScope bound(at);
    return this->DriveTakeoverPositions(
        level, generation, value::WideViewAt(bytes, count_, T::kDomain));
  }

 private:
  friend Positional;

  [[nodiscard]] auto PositionCount() const -> std::uint32_t {
    return count_;
  }

  // Writes the positions into the net's value where they lie, and keeps in
  // `untold` what moved, which what is kept of them from before says.
  void LayPositions(
      const value::ConstIntegralView& positions, std::int64_t start,
      value::BitPositions within, UntoldChange& untold) {
    auto&& own = Own();
    WriteOriginal<std::remove_cvref_t<decltype(own)>> kept(own, within);
    value::InsertWithin(own.MutableView(), positions, start, within);
    untold.change = kept.ChangeTo(own);
  }

  // Sets `into`, as many positions as the net has, to the positions of the
  // value lying at `bytes`, of the net's own type: its bits.
  void ReadPositions(const void* bytes, NetPositions& into) const {
    if constexpr (value::HeldAsWords<T>) {
      value::Extract(
          into.MutableView(), value::WideViewAt(bytes, count_, T::kDomain), 0);
    } else {
      value::Extract(
          into.MutableView(), static_cast<const T*>(bytes)->AsWords().View(),
          0);
    }
  }

  [[nodiscard]] auto OwnBytes() -> void* {
    return held_.Bytes();
  }

  // The original of the whole value of the net's type lying at `live`.
  [[nodiscard]] auto NewOriginalAt(EffectStorage& into, void* live) const
      -> OwnedOriginal {
    if constexpr (value::HeldAsWords<T>) {
      return NewOriginal<WordsOriginal<value::WideAt<T::kDomain>>>(
          into, value::WideAt<T::kDomain>{.bytes = live, .width = count_});
    } else {
      return NewOriginal<ValueOriginal<T>>(into, *static_cast<T*>(live));
    }
  }

  // The storage of a net of `count` positions, which keeps words at its tail
  // at that width and holds any other value as itself.
  [[nodiscard]] static auto HeldFor(std::uint64_t count) -> HeldAs {
    if constexpr (value::HeldAsWords<T>) {
      return HeldAs(count);
    } else {
      return HeldAs();
    }
  }

  // The net's own value, to write positions into where it lies: the value
  // itself, or its words with their width.
  [[nodiscard]] auto Own() -> decltype(auto) {
    if constexpr (value::HeldAsWords<T>) {
      return held_.Get();
    } else {
      return held_.Storage();
    }
  }

  // How many positions the declared type has.
  std::uint32_t count_;
  // The net's own value, last, so words it lays out after itself lie where
  // the net ends.
  HeldAs held_;
};

// A net of an unpacked aggregate a net type resolves (LRM 6.7.1): a structure,
// an untagged union, or a fixed-size array, every bit of which is a bit of an
// integral value. It resolves position by position as an integral net does,
// each position of each part on its own (LRM 6.6.7), numbered part by part as
// a procedural continuous assignment numbers them, and lays what its positions
// resolve to into the aggregate it shows in place, reaching only the parts
// they lie in. So a driver of one element costs that element whatever the
// aggregate's size.
template <NetValue T>
  requires(!BitAddressed<T> && ResolvedNetValue<T>)
class ResolvedNet<T> : public PositionalNet<ResolvedNet<T>, T> {
  using Positional = PositionalNet<ResolvedNet<T>, T>;

 public:
  using typename Positional::HeldAs;

  ResolvedNet()
    requires(!value::LaidOutByType<T>);
  ResolvedNet(
      const value::ElementType& held, const value::NetWitnessTable& witnesses)
    requires value::LaidOutByType<T>;

  ResolvedNet(const ResolvedNet&) = delete;
  auto operator=(const ResolvedNet&) -> ResolvedNet& = delete;
  ResolvedNet(ResolvedNet&&) = delete;
  auto operator=(ResolvedNet&&) -> ResolvedNet& = delete;
  ~ResolvedNet();

  // What the net shows, of a type it holds as the value itself.
  [[nodiscard]] auto Get() const noexcept -> const T&
    requires(!value::LaidOutByType<T>)
  {
    return *static_cast<const T*>(this->Showing().Shown());
  }

  // What a force names of the net is positions of its value, which its type
  // numbers part by part, and it forces those of the physical nets they are.
  auto DriveTakeover(
      std::int64_t level, std::int64_t generation, const T& value,
      base::SourceLocation at) -> bool {
    return DriveTakeoverBytes(level, generation, HandleTo(value), at);
  }

  // The same of a value handed as its bytes, laid out by the net's type.
  auto DriveTakeoverBytes(
      std::int64_t level, std::int64_t generation, const void* bytes,
      base::SourceLocation at) -> bool {
    const base::SourceLocationScope bound(at);
    NetPositions forced(this->Count(), value::FourStateBit::kHighImpedance);
    numbering_.ToPositions(bytes, forced.MutableView());
    return this->DriveTakeoverPositions(level, generation, forced.View());
  }

 private:
  friend Positional;

  // How many positions the net's type numbers: every bit of its value is one
  // (LRM 6.7.1).
  [[nodiscard]] auto PositionCount() const -> std::uint32_t {
    return static_cast<std::uint32_t>(numbering_.PositionCount());
  }

  // Lays the positions into the aggregate where it lies, reaching only the
  // parts they lie in, which says whether what it shows moved, and keeps in
  // `untold` what did: where a wait watches a part of it, the aggregate it
  // showed is kept with it, so each such wait is told whether its own part
  // changed. The type writes a run of positions it is handed whole, so where
  // they reach past `within`, the ones within are taken apart first.
  void LayPositions(
      const value::ConstIntegralView& positions, std::int64_t start,
      value::BitPositions within, UntoldChange& untold) {
    const auto lay = [&] {
      const auto first = static_cast<std::int64_t>(within.lsb);
      const auto count = static_cast<std::int64_t>(within.width);
      if (start == first && positions.width == within.width) {
        return numbering_.WritePositions(OwnBytes(), positions, first, count);
      }
      NetPositions reached(
          static_cast<std::uint32_t>(within.width),
          value::FourStateBit::kHighImpedance);
      value::Extract(reached.MutableView(), positions, first - start);
      return numbering_.WritePositions(
          OwnBytes(), reached.View(), first, count);
    };
    if (!this->WatchedInside(PartPath{})) {
      if (lay()) untold.change = Change::Whole();
      return;
    }
    const value::ValueType& type = held_.Type();
    const value::KeptCopy& before = untold.before.emplace(type, OwnBytes());
    if (lay()) {
      untold.change = Change::Between(type, before.Bytes(), OwnBytes());
    }
  }

  // Sets `into`, as many positions as the net has, to the positions of the
  // value lying at `bytes`, of the net's own type, as its type numbers them.
  void ReadPositions(const void* bytes, NetPositions& into) const {
    numbering_.ToPositions(bytes, into.MutableView());
  }

  // The net's own value where it lies, which its positions are written into.
  [[nodiscard]] auto OwnBytes() -> void* {
    return held_.Bytes();
  }

  // The original of the whole value of the net's type lying at `live`.
  [[nodiscard]] auto NewOriginalAt(EffectStorage& into, void* live) const
      -> OwnedOriginal {
    if constexpr (value::LaidOutByType<T>) {
      return NewOriginal<LaidOutOriginal>(into, held_.Type(), live);
    } else {
      return NewOriginal<ValueOriginal<T>>(into, *static_cast<T*>(live));
    }
  }

  [[no_unique_address]] NetPositionNumbering<T> numbering_;
  // The net's own value, last, so a value it lays out after itself lies where
  // the net ends.
  HeldAs held_;
};

// A net of a nettype with no resolution function (LRM 6.6.7): one of a type no
// net type resolves -- a real, a string, a class handle, or an aggregate
// holding one, none of which has bits a net type's table reads -- which only
// an input port written with no port kind declares (LRM 23.2.2.3). It has no
// strength levels and so no contribution of its own (LRM 28.12): its one driver
// decides it whole, where none does it shows its type's default, and a second
// driver is the design's error.
template <NetValue T>
class UnresolvedNet : public Observable {
 public:
  using HeldAs = typename StorageFor<T>::Type;

  UnresolvedNet()
    requires(!value::LaidOutByType<T>);
  explicit UnresolvedNet(const value::ElementType& held)
    requires value::LaidOutByType<T>;

  // Fixes what the net shows where nothing drives it, `prototype`, its type's
  // default. Installing twice is a lowering defect.
  void InitializeUnresolved(const T& prototype) {
    if (installed_) {
      throw InternalError(
          "UnresolvedNet: the net's declaration is installed twice");
    }
    installed_ = true;
    value::RebuildFrom(nondriving_, [&] { return prototype; });
    held_.Assign(nondriving_);
  }

  UnresolvedNet(const UnresolvedNet&) = delete;
  auto operator=(const UnresolvedNet&) -> UnresolvedNet& = delete;
  UnresolvedNet(UnresolvedNet&&) = delete;
  auto operator=(UnresolvedNet&&) -> UnresolvedNet& = delete;
  ~UnresolvedNet();

  [[nodiscard]] auto Shown() const noexcept -> const void* {
    return showing_.Shown();
  }
  [[nodiscard]] auto Get() const noexcept -> const T&
    requires(!value::LaidOutByType<T>)
  {
    return *static_cast<const T*>(showing_.Shown());
  }
  [[nodiscard]] auto ShownThrough() const noexcept -> void* const* {
    return showing_.ShownThrough();
  }
  [[nodiscard]] auto Member() const noexcept -> const ErasedReference& {
    return showing_.Member();
  }
  [[nodiscard]] auto ReportsTo() const -> WatchedPlace {
    return WatchedPlace::Through(Member());
  }

  // A sampled read of the net reads what its member names, as a wait on it
  // does, so it is armed through the member (LRM 16.5.1).
  void ArmSampling() {
    ArmSamplingThrough(Member());
  }

  // Where what the net showed in the Preponed region of the current time slot
  // lies, laid out as its value is, until the slot ends (LRM 16.5.1).
  [[nodiscard]] auto SampledBytes(base::SourceLocation at) const -> const
      void* {
    const base::SourceLocationScope bound(at);
    return Member().Preponed([&](EffectStorage& into, void* live) {
      return NewOriginalAt(into, live);
    });
  }
  // The same, of a type held as the value itself.
  [[nodiscard]] auto SampledGet(base::SourceLocation at) const -> const T&
    requires(!value::LaidOutByType<T>)
  {
    return *static_cast<const T*>(SampledBytes(at));
  }

  [[nodiscard]] auto ToOwned(const void* bytes) const -> T
    requires value::LaidOutByType<T>
  {
    return held_.ToOwned(bytes);
  }

  // Puts the net under a procedural continuous assignment and takes it back
  // out (LRM 10.6.2), positions of its value as its type numbers them.
  // Whatever shows the net's value through a drive of its own follows it from
  // then on instead.
  auto BeginTakeover(
      std::int64_t level, std::int64_t first, std::int64_t count,
      base::SourceLocation at, TakePositionsOf<T> take_positions = {})
      -> std::int64_t {
    const base::SourceLocationScope bound(at);
    current_runtime().Carried().StopShowingBelow(Member());
    if (takeovers_ == nullptr) {
      takeovers_ = std::make_unique<Takeovers<T>>(take_positions);
    }
    return std::int64_t{takeovers_->Begin(
        TakeoverLevelOf(level), PositionsNamed(first, count))};
  }
  // Has the takeover at `level` record what it evaluated to, and shows
  // whatever the highest level in effect then holds.
  auto DriveTakeover(
      std::int64_t level, std::int64_t generation, const T& value,
      base::SourceLocation at) -> bool {
    const base::SourceLocationScope bound(at);
    if (takeovers_ == nullptr) {
      return false;
    }
    const bool was_covered = Overridden();
    if (!takeovers_->Drive(
            TakeoverLevelOf(level), TakeoverGenerationOf(generation), value)) {
      return false;
    }
    if (!was_covered) {
      Covered();
    }
    Reresolve(current_runtime());
    return true;
  }
  auto DriveTakeoverBytes(
      std::int64_t level, std::int64_t generation, const void* bytes,
      base::SourceLocation at) -> bool
    requires value::LaidOutByType<T>
  {
    return DriveTakeover(level, generation, held_.ToOwned(bytes), at);
  }
  void EndTakeover(
      std::int64_t level, std::int64_t first, std::int64_t count,
      base::SourceLocation at) {
    const base::SourceLocationScope bound(at);
    if (takeovers_ == nullptr ||
        !takeovers_->End(
            TakeoverLevelOf(level), PositionsNamed(first, count))) {
      return;
    }
    // The object its driver carries is what such a net shows once nothing
    // covers it, from the driver's turn on; before that it shows what an
    // undriven net does. Any other shows what its driver produced meanwhile
    // (LRM 10.6.2), which its contribution took while covered.
    switch (Decision()) {
      case NetDecision::kShowsSource:
        if (!Overridden() && showing_.Started()) {
          showing_.Uncover();
          return;
        }
        break;
      case NetDecision::kOneDriver:
      case NetDecision::kResolution:
        break;
    }
    Reresolve(current_runtime());
  }

  // Attaches the net's one driver and answers it, which its source keeps. Its
  // value starts at the type's default, so attaching is not itself an act of
  // driving. A second driver is the design's error (LRM 6.6.7), reported where
  // it is written.
  auto AttachWholeDriver(base::SourceLocation at) -> UnresolvedNetDriver<T>;

  // Attaches the net's one driver as one that gives it the whole of the object
  // `source` names, of the net's own type, unchanged (LRM 23.3.3, 10.3). The
  // run carries it, so the design states nothing more of it: the net shows
  // what the run names at the driver's turn.
  template <class Source>
  void DriveFrom(Source* source, base::SourceLocation at) {
    const base::SourceLocationScope bound(at);
    AttachOneDriver();
    current_runtime().Carried().Add(
        carried_drive_part_, showing_.Member(),
        [this](RuntimeEffects& runtime, const void* bytes) {
          GiveWhole(runtime, bytes);
        },
        CarriedObjectOf(source), showing_.WrittenTo());
    showing_.RecordCarried();
  }

 private:
  friend class UnresolvedNetDriver<T>;

  // This net as the run asks it, at its driver's turn, whether it shows the
  // object that driver carries.
  class CarriedDrivePart final : public CarriedDriveTarget {
   public:
    explicit CarriedDrivePart(UnresolvedNet& net) : net_(&net) {
    }

   private:
    auto ShowSource(const ErasedReference& shown) -> bool override {
      return net_->StartShowingSource(shown);
    }
    auto FollowSource() -> bool override {
      return net_->FollowSource();
    }
    [[nodiscard]] auto WrittenByOneDesignDriver() -> bool override {
      return net_->driven_.has_value() && !net_->driven_from_program_ &&
             !net_->Overridden();
    }

    UnresolvedNet* net_;
  };

  // Attaches the net's one driver, whose value starts at the type's default.
  void AttachOneDriver() {
    RequireUnsettled(decision_.has_value());
    if (driven_.has_value()) {
      NetHasNoResolution();
    }
    driven_.emplace(nondriving_);
    driven_from_program_ = current_runtime().ResolvingProgramScope();
  }

  // The one driver gives the whole of the value lying at `bytes`, of the net's
  // own type.
  void GiveWhole(RuntimeEffects& runtime, const void* bytes) {
    std::visit(
        Overloaded{
            [&](const Contributing<T>&) {
              TakeIntoDriverContribution(bytes);
              Reresolve(runtime);
            },
            [&](const Showing<T>& to) {
              ShowDriverValue(
                  runtime, *this, *to.shown,
                  [&] { return to.shown->IsBitIdenticalTo(bytes); },
                  [&] { to.shown->AssignBytes(bytes); });
            }},
        Landing());
  }

  // An override has come to cover the net. Its one driver gave what the net
  // shows, which its contribution now holds, so that what it gives from here
  // on shows wherever the override holds no position (LRM 10.6.2). One showing
  // the object its driver carries goes back to its own storage, so the object
  // is never forced with it; the driver's contribution then holds what the
  // object holds, and the cover keeps it following the object.
  void Covered() {
    switch (Decision()) {
      case NetDecision::kResolution:
        return;
      case NetDecision::kOneDriver:
        TakeIntoDriverContribution(held_.Bytes());
        return;
      case NetDecision::kShowsSource:
        showing_.Cover([this](const ErasedReference& source) {
          return OwnedCall([this, &source] {
            TakeIntoDriverContribution(source.storage);
            Reresolve(current_runtime());
          });
        });
        TakeIntoDriverContribution(held_.Bytes());
        return;
    }
  }

  // The original of the whole value of the net's type lying at `live`.
  [[nodiscard]] auto NewOriginalAt(EffectStorage& into, void* live) const
      -> OwnedOriginal {
    if constexpr (value::LaidOutByType<T>) {
      return NewOriginal<LaidOutOriginal>(into, held_.Type(), live);
    } else {
      return NewOriginal<ValueOriginal<T>>(into, *static_cast<T*>(live));
    }
  }

  // Sets the one driver's contribution to the value lying at `bytes`, of the
  // net's own type, built where the contribution lies, since a value of it may
  // be larger than a frame keeps.
  void TakeIntoDriverContribution(const void* bytes) {
    value::RebuildFrom(
        DriverValue(), [&] -> T { return held_.ToOwned(bytes); });
  }

  // Shows the one driver's value, or the type's default where none drives
  // the net, displaced by a takeover (LRM 10.6.2), published only where it
  // moved (LRM 9.4.2).
  void Reresolve(RuntimeEffects& runtime) {
    value::SmallBox<T> shown(driven_.has_value() ? *driven_ : nondriving_);
    if (takeovers_ != nullptr) {
      takeovers_->Overlay(*shown);
    }
    if (held_.IsBitIdentical(*shown)) {
      return;
    }
    this->BeforeModifyPreponed(PartPath{}, [&](EffectStorage& into) {
      return NewOriginalOf(into, held_);
    });
    ReplaceHeld(
        held_, this->WatchedInside(PartPath{}), [&] { held_.Assign(*shown); },
        [&](const Change& change) {
          runtime.WakeParkedOn(*this, PartPath{}, change);
        });
  }

  // What decides this net, settled the first time it is asked: its one driver
  // wherever it has one, or the object that driver carries, until the driver's
  // turn finds that object already showing the net.
  [[nodiscard]] auto Decision() -> NetDecision {
    if (!decision_.has_value()) {
      decision_ = showing_.Decide(driven_.has_value());
    }
    return *decision_;
  }

  // The turn of this net's driver has come at time zero. A net that may show
  // what its driver carries shows `shown` from here on, and the driver has
  // nothing left to give; one `shown` already shows is decided by the driver
  // instead.
  auto StartShowingSource(const ErasedReference& shown) -> bool {
    switch (Decision()) {
      case NetDecision::kShowsSource:
        if (showing_.StartShowingSource(Overridden(), shown)) {
          return true;
        }
        decision_ = NetDecision::kOneDriver;
        return false;
      case NetDecision::kOneDriver:
      case NetDecision::kResolution:
        return false;
    }
    throw InternalError("UnresolvedNet: unknown net decision");
  }

  // The net is not to show what its driver's turn had it show from here on: it
  // is decided by that driver. A cover kept the driver's value following what
  // it showed, and an uncovered net's own value takes what it showed. Answers
  // whether the driver gives the net from here on.
  auto FollowSource() -> bool {
    switch (Decision()) {
      case NetDecision::kShowsSource:
        if (!showing_.FollowSource()) {
          return false;
        }
        decision_ = NetDecision::kOneDriver;
        return true;
      case NetDecision::kOneDriver:
      case NetDecision::kResolution:
        return true;
    }
    throw InternalError("UnresolvedNet: unknown net decision");
  }

  [[nodiscard]] auto Overridden() const -> bool {
    return takeovers_ != nullptr && takeovers_->Shows();
  }

  // Where a write of the net's one driver lands. Where a sampled read reads the
  // net, it lands in the driver's contribution, which the net then shows as a
  // whole, keeping what it showed (LRM 16.5.1).
  [[nodiscard]] auto Landing() -> DriverLanding<T> {
    switch (Decision()) {
      case NetDecision::kResolution:
        return Contributing<T>{.contribution = &DriverValue()};
      case NetDecision::kOneDriver:
        if (Overridden() || this->Sampled()) {
          return Contributing<T>{.contribution = &DriverValue()};
        }
        return Showing<T>{.shown = &held_, .watched = this->HasEnrolled()};
      case NetDecision::kShowsSource:
        throw InternalError(
            "UnresolvedNet: a driver whose net shows the object it carries "
            "gives, though nothing gives once the net shows it");
    }
    throw InternalError("UnresolvedNet: unknown net decision");
  }

  void SetDriver(RuntimeEffects& runtime, const T& value) {
    std::visit(
        Overloaded{
            [&](const Contributing<T>& to) {
              *to.contribution = value;
              Reresolve(runtime);
            },
            [&](const Showing<T>& to) {
              ShowDriverValue(
                  runtime, *this, *to.shown,
                  [&] { return to.shown->IsBitIdentical(value); },
                  [&] { to.shown->Assign(value); });
            }},
        Landing());
  }

  // The same of a value handed as its bytes, laid out as the driver's value
  // is. A contribution already holding them moves nothing.
  void SetDriverBytes(RuntimeEffects& runtime, const void* bytes)
    requires value::TakesBytesInPlace<T>
  {
    std::visit(
        Overloaded{
            [&](const Contributing<T>& to) {
              if (to.contribution->IsBitIdenticalTo(bytes)) {
                return;
              }
              to.contribution->AssignBytes(bytes);
              Reresolve(runtime);
            },
            [&](const Showing<T>& to) {
              ShowDriverValue(
                  runtime, *this, *to.shown,
                  [&] { return to.shown->IsBitIdenticalTo(bytes); },
                  [&] { to.shown->AssignBytes(bytes); });
            }},
        Landing());
  }

  // A write into part of the driver's value is over, having changed it. A
  // contribution is shown again unless the write landed on the whole of it and
  // is known to have moved nothing.
  void DriverWrote(
      RuntimeEffects& runtime, const PartPath& reached, const Change& change) {
    std::visit(
        Overloaded{
            [&](const Contributing<T>&) {
              if (!reached.IsWhole() || !change.ReachesNothing()) {
                Reresolve(runtime);
              }
            },
            [&](const Showing<T>&) {
              runtime.WakeParkedOn(*this, reached, change);
            }},
        Landing());
  }

  // What the net's one driver last gave, where its writes land while it does
  // not show them itself.
  [[nodiscard]] auto DriverValue() -> T& {
    if (!driven_.has_value()) {
      throw InternalError("UnresolvedNet: the net has no driver attached");
    }
    return *driven_;
  }

  // Arms the net, as `net`, to answer for the sampled value of its own value:
  // at time zero its type's default, whatever it shows then, and in every
  // later time slot what it held in the Preponed region (LRM 16.5.1, 6.8 Table
  // 6-7).
  static void ArmOwnSampling(Observable& net) {
    auto& self = static_cast<UnresolvedNet&>(net);
    if (current_runtime().Now() != 0) {
      self.Observable::ArmSampling();
      return;
    }
    self.Observable::ArmSampling(PartPath{}, [&](EffectStorage& into) {
      OwnedOriginal original = NewOriginalOf(into, self.held_);
      self.held_.Assign(self.nondriving_);
      original->Exchange();
      return original;
    });
  }

  NetShowing<HeldAs> showing_{
      *this, static_cast<Observable*>(this), carried_drive_part_,
      &UnresolvedNet::ArmOwnSampling};
  // What the net shows where nothing drives it, its type's default.
  T nondriving_{};
  bool installed_ = false;
  // Whether the net's one driver belongs to a program, whose continuous
  // assignments update their targets in the reactive region set (LRM 24.3.1).
  bool driven_from_program_ = false;
  std::optional<NetDecision> decision_;
  CarriedDrivePart carried_drive_part_{*this};
  // The procedural continuous assignments the net has been put under (LRM
  // 10.6.2), absent until the first one starts.
  std::unique_ptr<Takeovers<T>> takeovers_;
  // What the net's one driver last gave, absent until one attaches.
  std::optional<T> driven_;
  // The net's own value, last, so a value it lays out after itself lies where
  // the net ends.
  HeldAs held_;
};

// Defaulted here rather than where they are declared, for the reason a variable
// cell's are: one defaulted on its first declaration is defined by every unit
// that holds a net.
template <NetValue T>
  requires BitAddressed<T>
ResolvedNet<T>::ResolvedNet()
  requires(!value::HeldAsWords<T>)
    : ResolvedNet(T::kWidth) {
}

template <NetValue T>
  requires BitAddressed<T>
ResolvedNet<T>::ResolvedNet(std::uint64_t count)
    : count_(static_cast<std::uint32_t>(count)), held_(HeldFor(count)) {
  // A value the type lays out wider than the net's positions holds nothing
  // above them, as every integral value holds nothing above its width; the
  // install lays the positions themselves.
  value::FillScalar(Own().MutableView(), value::FourStateBit::kZero);
  this->Showing().ShowOwn(held_);
}

template <NetValue T>
  requires BitAddressed<T>
ResolvedNet<T>::~ResolvedNet() = default;

template <NetValue T>
  requires(!BitAddressed<T> && ResolvedNetValue<T>)
ResolvedNet<T>::ResolvedNet()
  requires(!value::LaidOutByType<T>)
{
  this->Showing().ShowOwn(held_);
}

template <NetValue T>
UnresolvedNet<T>::UnresolvedNet()
  requires(!value::LaidOutByType<T>)
{
  showing_.ShowOwn(held_);
}

template <NetValue T>
UnresolvedNet<T>::UnresolvedNet(const value::ElementType& held)
  requires value::LaidOutByType<T>
    : held_(held) {
  showing_.ShowOwn(held_);
}

template <NetValue T>
UnresolvedNet<T>::~UnresolvedNet() = default;

template <NetValue T>
  requires(!BitAddressed<T> && ResolvedNetValue<T>)
ResolvedNet<T>::ResolvedNet(
    const value::ElementType& held, const value::NetWitnessTable& witnesses)
  requires value::LaidOutByType<T>
    : numbering_{.type = &held.Type(), .table = &witnesses}, held_(held) {
  this->Showing().ShowOwn(held_);
}

template <NetValue T>
  requires(!BitAddressed<T> && ResolvedNetValue<T>)
ResolvedNet<T>::~ResolvedNet() = default;

// The drive capability for a net resolving positions: a handle to one driver,
// which gives the positions it drives as one integral value of type `U` --
// the part of an integral net they are, or an aggregate part's positions laid
// out as one value (LRM 10.3.2). The source keeps the handle, which names the
// contribution the net keeps for it; a source's handle starts unbound and is
// bound by attaching, during Resolve. A driver's value is given only through
// this handle, and where it lies is the net's to say (LRM 6.5).
template <NetValue U>
  requires BitAddressed<U>
class ResolvedNetDriver {
 public:
  using ValueType = U;

  ResolvedNetDriver() = default;
  explicit ResolvedNetDriver(const AttachedDriver& attached)
      : attached_(attached) {
  }

  // Gives this driver's whole value, which every name its positions reach
  // publishes on a real change. It carries the capability family's store name
  // because a store through a handle reaches whatever that handle addresses,
  // and what this one addresses is a driver's value.
  void Set(const U& value) const {
    Driven().Give(
        attached_.contribution, value.AsWords().View(), attached_.skip);
  }

  // The same of a value handed as its bytes, `width` positions wide, which is
  // how wide the value of the part it drives is.
  void SetBytes(const void* bytes, std::uint64_t width) const
    requires value::TakesBytesInPlace<U>
  {
    Driven().Give(
        attached_.contribution, value::WideViewAt(bytes, width, U::kDomain),
        attached_.skip);
  }

 private:
  [[nodiscard]] auto Driven() const -> DrivenNet& {
    if (attached_.net == nullptr) {
      throw InternalError("ResolvedNetDriver: driver is not attached");
    }
    return *attached_.net;
  }

  AttachedDriver attached_;
};

// The drive capability of a three-state driver (LRM 28.6): a handle to one
// driver of a net resolving positions, kept and bound as a `ResolvedNetDriver`
// is, which gives with its value of type `U` whether it drives each position.
template <NetValue U>
  requires BitAddressed<U>
class ThreeStateNetDriver {
 public:
  using ValueType = U;

  ThreeStateNetDriver() = default;
  explicit ThreeStateNetDriver(const AttachedDriver& attached)
      : attached_(attached) {
  }

  // Gives `value` with whether it drives each position, `enable` (LRM 28.6),
  // which every name the positions reach publishes on a real change.
  void Set(const U& value, const U& enable) const {
    Driven().GiveThreeState(
        attached_.contribution, value.AsWords().View(), enable.AsWords().View(),
        attached_.skip);
  }

  // The same of a value and an enable handed as their bytes, `width` positions
  // wide, which is how wide the value of the part it drives is.
  void SetBytes(
      const void* value, const void* enable, std::uint64_t width) const
    requires value::TakesBytesInPlace<U>
  {
    Driven().GiveThreeState(
        attached_.contribution, value::WideViewAt(value, width, U::kDomain),
        value::WideViewAt(enable, width, U::kDomain), attached_.skip);
  }

 private:
  [[nodiscard]] auto Driven() const -> DrivenNet& {
    if (attached_.net == nullptr) {
      throw InternalError("ThreeStateNetDriver: driver is not attached");
    }
    return *attached_.net;
  }

  AttachedDriver attached_;
};

// The drive capability for a net of a nettype with no resolution function: a
// handle to the one driver of an `UnresolvedNet`, issued by the net and kept
// by its source as a driver of a net resolving positions is.
//
// A source that drives only part of the net opens the same partial-write
// bracket an observable cell offers: the write lands in this driver's own value
// and reaches only the part it names, so the rest holds the type's default,
// since no other driver may drive it (LRM 6.6.7).
template <NetValue T>
  requires(!BitAddressed<T>)
class UnresolvedNetDriver {
 public:
  using ValueType = T;

  UnresolvedNetDriver() = default;
  explicit UnresolvedNetDriver(UnresolvedNet<T>& net) : net_(&net) {
  }

  // Gives this driver's whole value, which every name it reaches publishes on a
  // real change. It carries the capability family's store name because a store
  // through a handle reaches whatever that handle addresses, and what this one
  // addresses is a driver's value.
  void Set(const T& value) const {
    Driven().SetDriver(current_runtime(), value);
  }

  // The same of a value handed as its bytes, laid out as the driver's value is.
  void SetBytes(const void* bytes) const
    requires value::TakesBytesInPlace<T>
  {
    Driven().SetDriverBytes(current_runtime(), bytes);
  }

  // This driver's own value as it currently stands, of a type the net holds as
  // the value itself.
  [[nodiscard]] auto Get() const -> const T&
    requires(!DynamicallySized<T>)
  {
    return DriverValueAt(Landing());
  }

  // Where this driver's own value lies, as a reference names it.
  [[nodiscard]] auto Bytes() const -> void* {
    return DriverBytesAt(Landing());
  }
  // How the net holds a value it keeps after itself, which says how wide it
  // is or its type.
  [[nodiscard]] auto HeldStorage() const -> const typename StorageFor<T>::Type&
    requires DynamicallySized<T>
  {
    return Driven().held_;
  }

  [[nodiscard]] auto Mutate() const -> ScopedMutation<UnresolvedNetDriver>
    requires(!DynamicallySized<T>)
  {
    return ScopedMutation<UnresolvedNetDriver>{*this};
  }

  // The `MutationSink` surface, each answer read off where this driver's
  // writes land. A driver's write is never overridden: under an override it
  // lands in its contribution.
  [[nodiscard]] auto MutationStorage() const -> T&
    requires(!DynamicallySized<T>)
  {
    return DriverValueAt(Landing());
  }
  [[nodiscard]] auto Watched() const -> bool {
    return std::visit(
        Overloaded{
            [](const Contributing<T>&) { return true; },
            [](const Showing<T>& to) { return to.watched; }},
        Landing());
  }
  // A driver's write has something to do beyond the store exactly where
  // anything reads what it did.
  [[nodiscard, gnu::always_inline]] auto Quiet() const -> bool {
    return !Watched();
  }
  // A driver's write announces nowhere, so no interval accumulated it.
  void AfterModify(
      const PartPath& reached, const Change& change, bool accumulated) const {
    if (accumulated) {
      throw InternalError(
          "UnresolvedNetDriver: an interval accumulated a driver's write -- "
          "please report this as a bug");
    }
    Driven().DriverWrote(current_runtime(), reached, change);
  }
  // A net showing the driver's value tells its waits what the write did to
  // each part; one resolving it keeps what it showed and compares that itself.
  [[nodiscard]] auto WatchedInside(const PartPath& reached) const -> bool {
    return std::visit(
        Overloaded{
            [](const Contributing<T>&) { return false; },
            [&](const Showing<T>&) { return Driven().WatchedInside(reached); }},
        Landing());
  }
  // A net keeps no original of what it shows: it is resolved by the
  // scheduler, never modified by an interval.
  static auto WrittenPart() -> runtime::WrittenPart {
    return {};
  }

 private:
  [[nodiscard]] auto Landing() const -> DriverLanding<T> {
    return Driven().Landing();
  }

  [[nodiscard]] auto Driven() const -> UnresolvedNet<T>& {
    if (net_ == nullptr) {
      throw InternalError("UnresolvedNetDriver: driver is not attached");
    }
    return *net_;
  }

  UnresolvedNet<T>* net_;
};

template <NetValue T>
auto UnresolvedNet<T>::AttachWholeDriver(base::SourceLocation at)
    -> UnresolvedNetDriver<T> {
  const base::SourceLocationScope bound(at);
  AttachOneDriver();
  return UnresolvedNetDriver<T>(*this);
}

}  // namespace lyra::runtime
