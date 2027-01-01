#pragma once

#include <concepts>
#include <cstddef>
#include <cstdint>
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
#include "lyra/runtime/fanout.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/net_update_storage.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/open_write.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/storage_for.hpp"
#include "lyra/runtime/takeover.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/waits_reached.hpp"
#include "lyra/support/strength_level.hpp"
#include "lyra/support/takeover_level.hpp"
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

namespace lyra::value {
class String;
struct StrengthRange;
}  // namespace lyra::value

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

// Replaces the whole of the value `net` shows, which `shown` holds, by one
// known to differ, which `overwrite` writes: what the net showed is kept first
// where a sampled read reads it (LRM 16.5.1), and whoever waits is told what
// moved (LRM 9.4.2).
template <class HeldAs, class Overwrite>
[[gnu::noinline]] void ReplaceShownAndTell(
    RuntimeEffects& runtime, Observable& net, HeldAs& shown,
    Overwrite overwrite) {
  net.BeforeModifyPreponed(PartPath{});
  ReplaceHeld(
      shown, net.WatchedInside(PartPath{}), overwrite,
      [&](const Change& change) {
        runtime.WakeParkedOn(net, PartPath{}, change);
      });
}

// Has `net` show a value of its whole, as a whole write of a variable is taken
// (LRM 4.3): a value it already shows moves nothing.
// `already_shown` answers whether the net shows the same bits, and `overwrite`
// replaces what it shows, which `shown` holds.
template <class HeldAs, class AlreadyShown, class Overwrite>
void ShowNetValue(
    RuntimeEffects& runtime, Observable& net, HeldAs& shown,
    AlreadyShown already_shown, Overwrite overwrite) {
  net.StoreWhole<ComparedInPlace<typename HeldAs::Owned>>(
      already_shown, overwrite, [&] { return OverwriteHeld(shown, overwrite); },
      [&] { ReplaceShownAndTell(runtime, net, shown, overwrite); });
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
  StorageFor<T>::Type* shown;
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

// A driver gave a value before its net attached it, which generated code never
// has one do.
[[noreturn]] void DriverIsNotAttached();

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
class PartNetDriver;

template <NetValue T>
class WholeNetDriver;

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
// it: its drivers, and the net itself, which makes the name its positions
// resolve under only once one is needed. A driver gives all it drives each time
// (LRM 10.3.2): one of some positions hands over those positions, whatever type
// it names them by, and one of the whole net a value of the net's own type,
// where it lies, which the net alone needs to know the type of.
class DrivenNet : public ConnectedObject {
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

  // The driver of `contribution`, which drives the whole net, now gives the
  // value lying at `bytes`, of the net's own type.
  virtual void GiveWhole(ContributionId contribution, const void* bytes) = 0;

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

  // Settles whether one driver alone decides the net and which net's value it
  // shows, once what every net reaches is laid out.
  virtual void Settle() = 0;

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
struct AttachedPositionsDriver {
  DrivenNet* net;
  ContributionId contribution;
  std::uint32_t skip;
};

// What a net attached for a driver of the whole of it, kept by its source as
// an `AttachedPositionsDriver` is: the net it gives through and the
// contribution it gives. A value of the net's own type covers the net exactly,
// so nothing says where it lands.
struct AttachedWholeDriver {
  DrivenNet* net;
  ContributionId contribution;
};

// A net (LRM 6.5, 6.6): readable and observable like a `Var<T>` (it extends
// `Observable`, so a process can wait on it), but never written directly. A
// value reaches it through a driver, and what it shows is what its drivers
// determine -- the value of the one driver that decides it, what another name
// of the one simulated net it is part of shows, or what every contribution
// reaching it resolves to -- published on a real change (LRM 9.4.2). The net
// owns where each driver's value lies; a driver names its contribution by the
// identity the net issued, so the storage stays the net's to reorganize.
//
// A net of an integral type and one of an unpacked aggregate a net type
// resolves are each a class of their own over what every net resolving
// positions shares: one holds its positions as an integral value, the other
// lays them into the parts of the aggregate it shows.
template <NetValue T>
class ResolvedNet;

// Where the value a net shows lies, named by a member of the design's bindings
// -- the kind a variable a continuous assignment drives is (LRM 10.3.2). It
// names the net's own value from the net's construction on, and another value
// only where that always shows the same: the one every net a connection made
// one simulated net with it shows (LRM 23.3.3.7), or the one a drive the run
// carries keeps it in with others.
//
// The member names a value where it lies, as every reference does, and the net
// holds its own value as `HeldAs` holds it, which reads and takes a value
// lying anywhere as its own is laid out.
template <class HeldAs>
class NetShowing {
 public:
  NetShowing(
      Observable& net, WrittenStorage written_to, ConnectedObject& connected,
      void (*arm_sampling)(Observable& net))
      : holding_{.reports_to = &net, .written_to = written_to, .connected = &connected, .arm_sampling = arm_sampling},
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

  // The net's own value, whatever the member names.
  [[nodiscard]] auto Own() const noexcept -> const ErasedReference& {
    return own_;
  }

  // The net shows what `other` does for the whole run, the member of another
  // name of the one simulated net it is part of. No driver has given yet, so
  // both show what the one net type they state contributes.
  void ShowAnotherName(const ErasedReference& other) {
    CurrentRuntime().Bound().Bind(shown_, other);
  }

  // The net's own value takes the value lying at `bytes`, of the net's type,
  // as a whole write of a variable takes one, whoever waits on the net told
  // what moved (LRM 4.3).
  void TakeIntoOwn(RuntimeEffects& runtime, const void* bytes) {
    ShowNetValue(
        runtime, *holding_.reports_to, *own_value_,
        [&] { return own_value_->IsBitIdenticalTo(bytes); },
        [&] { own_value_->AssignBytes(bytes); });
  }

 private:
  HeldAs* own_value_ = nullptr;
  NetHolding holding_;
  ErasedReference own_;
  ErasedReference shown_;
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
//
// `first_reach` is the reach its first position lies in, known once the reaches
// are laid out, so a driver of a part of a net of many reaches finds its own
// without searching them.
struct NetContribution {
  std::uint32_t first{};
  support::DriveStrength strength{};
  NetPositions positions;
  std::optional<NetPositions> enable;
  std::size_t first_reach = 0;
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
// and so does a driver of some of them. A driver giving a new value has the
// positions it changed shown again and no others, from only what else drives
// them, and where it is the only thing driving them, nothing is resolved.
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
  // for what the run reads of them, and each contribution keeps where among
  // them it begins.
  void LayOutReaches();

  // Adds `contribution`, whose positions hold high impedance until its driver
  // first gives, and answers which it is. The reaches are cut where its
  // positions end.
  auto Attach(NetContribution contribution) -> std::uint32_t;

  // The driver of the contribution `index` gives `given`, of which the
  // positions from `skip` are its own, and a three-state driver gives with it
  // where `enable` says it drives. Shows again, under every name reaching them,
  // the positions at which what it gives changed: every name holds what it now
  // shows before any wait on one is told, as one change of one net (LRM 10.11,
  // 23.3.3.7). What a position shows follows the contributions there as they
  // stand (LRM 6.6.7), so one whose contribution did not change shows what it
  // did, and a driver giving what it gave last does nothing.
  void Give(
      RuntimeEffects& runtime, std::uint32_t index,
      const value::ConstIntegralView& given, std::uint32_t skip);
  void GiveThreeState(
      RuntimeEffects& runtime, std::uint32_t index,
      const value::ConstIntegralView& given,
      const value::ConstIntegralView& enable, std::uint32_t skip);

  // Whether the contribution `index` is of every position this name has.
  [[nodiscard]] auto DrivesEveryPosition(std::uint32_t index) const -> bool;

  // Fixes which names reach the positions this name reaches: no connection
  // joins or cuts them, and no driver attaches, from here on. Each physical
  // net it reaches settles then.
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

  // The strengths the net occupies at `position`, which now shows `shown` (LRM
  // 28.12.2). Read once settled.
  [[nodiscard]] auto StrengthAt(
      std::uint32_t position, value::FourStateBit shown) const
      -> value::StrengthRange;

  // How many contributions this name's drivers make.
  [[nodiscard]] auto ContributionCount() const -> std::size_t;

  // How many positions this name has.
  [[nodiscard]] auto Count() const -> std::uint32_t;

  // Shows again the positions `within`, as a contribution's giving is shown,
  // once what covers them has changed.
  void Reresolve(RuntimeEffects& runtime, value::BitPositions within);

  // Visits each list of waits a write of `written` of this name reaches, as one
  // telling only that the part may have changed visits them: under every name
  // of the physical nets its positions are, as their resolution shows them
  // under each. A write of every position of the name is handed as the whole
  // net.
  void ForEachWaitListReachedBy(
      const VariablePart& written, base::FunctionRef<void(WaitsReached)> visit);

  // Whether one driver alone, attached under any name, drives each position a
  // write of `written` of this name lands in; and every net having a name over
  // one of those positions, visited, some of them more than once. Read once
  // settled.
  [[nodiscard]] auto OneDriverDecides(const VariablePart& written) const
      -> bool;
  void ForEachNetSharing(
      const VariablePart& written,
      base::FunctionRef<void(const ConnectableNet&)> visit) const;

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

  // Adds the positions `changed` names of word `word` of what `contribution`
  // gives to those of the update `storage` holds, each in the reach it lies in.
  // They stand past every position added before.
  void AddChanged(
      NetUpdateStorage& storage, const NetContribution& contribution,
      std::size_t word, std::uint64_t changed) const;

  // Shows the positions added of the update under every name reaching them, and
  // only then tells whoever waits on any of them, as one occurrence. All of a
  // contribution has been taken by then: two of a name's own positions can be
  // one position of a physical net, which resolved with one of them new and
  // the other not would show a value no driver gives. What each name moved is
  // kept apart for each reach, from its first write to its telling, since two
  // reaches can be parts of one physical net.
  void ShowChanged(RuntimeEffects& runtime, NetUpdateStorage& storage);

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

  // Writes into `out` what the positions `run` resolve to, from the
  // contributions every name reaching them has made, a word of them at a time,
  // since each resolves on its own (LRM 6.6.7) and a word of positions is held
  // in the frame. Between levels the stronger contribution determines every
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
  void Resolve(value::BitPositions run, const value::IntegralView& out) const;

  // The strengths `position` of these occupies, which now shows `shown`: those
  // of what it resolves to, or, where a procedural continuous assignment shows
  // there, of a strong driver giving what it holds, since LRM 10.6.2 has it
  // override the drivers and states no strength for it. Read once settled.
  [[nodiscard]] auto StrengthAt(
      std::uint32_t position, value::FourStateBit shown) const
      -> value::StrengthRange;

  // Shows the positions `changed` of these under every name reaching them,
  // keeping in `storage` each name that moved: what the one contribution gives
  // where it decides them, and otherwise what they resolve to, with what covers
  // any of them over it. One resolution serves every name, however many a
  // connection joined, because what resolves is this rather than any of them.
  void Show(value::BitPositions changed, NetUpdateStorage& storage);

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
  // the first.
  void Settle();

  // What the net type contributes at each position of `run`: what it was
  // declared with, or what the drivers last decided, where it retains that.
  // Taken to the positions only at the net type's own strength, where a
  // resolution folds it.
  [[nodiscard]] auto OwnPositions(value::BitPositions run) const
      -> NetPositions;

  // Whether the net type's contribution retains what the drivers last decided
  // (LRM 6.6.4).
  [[nodiscard]] auto RetainsCharge() const -> bool;

  // Writes those of `positions`, the first of which stands at position `at` of
  // these, that land `within` these into every name reaching them, over the
  // positions it reaches (LRM 23.3.3.7) -- or only into the name every name
  // shows, where there is one -- and keeps in `storage` each that moved.
  void Lay(
      const value::ConstIntegralView& positions, std::int64_t at,
      value::BitPositions within, NetUpdateStorage& storage);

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

  // What the positions `run` resolve to where every contribution gives both
  // values at one strength, from the levels `occupied` holds.
  [[nodiscard]] auto ResolveLevels(
      OccupiedLevels occupied, value::BitPositions run) const -> NetPositions;

  // What one end of the range each contribution occupies resolves to at each
  // position of `run`, from the levels `occupied` holds.
  [[nodiscard]] auto ResolveStrengthRangeEnd(
      OccupiedLevels occupied, value::StrengthRangeEnd end,
      value::BitPositions run) const -> NetPositions;

  // What every contribution gives at `level` at one end of the range it
  // occupies, folded, at each position of `run`.
  [[nodiscard]] auto FoldLevelOfRangeEnd(
      support::StrengthLevel level, value::StrengthRangeEnd end,
      value::BitPositions run) const -> NetPositions;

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
  CurrentRuntime().Bound().DriveFrom(
      erased_, CarriedObjectOf(source), kOwnValue<T>);
}

// The nets a connection has made one simulated net whole (LRM 23.3.3.7) while
// none of them has a name made: every one of them, and the one a driver
// reaches, where one does, which is the net every one of them shows -- the
// first where none does. A second driver makes them need a resolution.
struct WholeJoin {
  std::vector<ConnectableNet*> nets;
  ConnectableNet* driven = nullptr;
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

  // Whether a procedural continuous assignment in force covers any of the
  // net's positions (LRM 10.6.2).
  [[nodiscard]] auto Overridden() const -> bool;

  // Whether a driver of the net belongs to a program, whose continuous
  // assignments update their targets in the reactive region set (LRM 24.3.1).
  [[nodiscard]] auto DrivenFromProgram() const -> bool;

  // The design has resolved: every connection and every driver of the net has
  // been stated, so what its name reaches is laid out, where it has one.
  void DesignResolved();

  // The same is so of every net, so the net settles whether one driver alone
  // decides it and which net's value it shows, before anything of the design
  // reads, waits on, forces or drives one.
  void Settle() {
    driven_->Settle();
  }

  // Visits each list of waits a write of `written` of the net reaches, under
  // every name of the physical nets its positions are. A net with no name is
  // written only by its one driver, which gives every position, so its write is
  // handed as the whole net.
  void ForEachWaitListWrittenReaches(
      const VariablePart& written, base::FunctionRef<void(WaitsReached)> visit);

  // Whether one driver alone drives each position a write of `written` of the
  // net lands in, under whatever name it was attached. Read once settled.
  [[nodiscard]] auto OneDriverDecides(const VariablePart& written) const
      -> bool;

  // Visits every net showing a position a write of `written` of this one lands
  // in, this one included, some of them more than once. Read once settled.
  void ForEachNetSharing(
      const VariablePart& written,
      base::FunctionRef<void(const ConnectableNet&)> visit) const;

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
      base::SourceLocation at) -> AttachedPositionsDriver;

  // The same for a driver of the whole net, which gives a value of the net's
  // own type.
  auto AttachDriverOfWhole(
      std::int64_t strength0, std::int64_t strength1, base::SourceLocation at)
      -> AttachedWholeDriver;

  // The same as a driver of positions for a three-state driver (LRM 28.6),
  // which says each time it gives where it drives.
  auto AttachThreeStateDriverOfPositions(
      std::int64_t strength0, std::int64_t strength1, std::int64_t first,
      std::int64_t reached_first, std::int64_t reached_count,
      base::SourceLocation at) -> AttachedPositionsDriver;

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

  // The text `%v` writes `count` positions of the net from `first` as (LRM
  // 21.2.1.4). Only those within the `reached_count` from `reached_first`, and
  // in the net, are the net's: a select naming no bit reads an x (LRM 7.4.5,
  // 11.5.1), which no net gives, so each other position reads as an x of a
  // variable does.
  [[nodiscard]] auto StrengthText(
      std::int64_t first, std::int64_t count, std::int64_t reached_first,
      std::int64_t reached_count) const -> value::String;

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

 private:
  // The positions of the net a part of it reaches, which may name some the net
  // does not have.
  [[nodiscard]] auto ReachedRun(
      std::int64_t reached_first, std::int64_t reached_count) const
      -> PositionRun;

  // Where no name has been made: the strengths the one driver of the simulated
  // net gives at, none where no driver reaches it.
  [[nodiscard]] auto StrengthWithoutName() const
      -> std::optional<support::DriveStrength>;

  // The handle to the contribution `index`, which drives `driven` of a value
  // landing on the net from `first`.
  [[nodiscard]] auto Issued(
      std::uint32_t index, PositionRun driven, std::int64_t first) const
      -> AttachedPositionsDriver;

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
// drives, and the value it shows -- what those positions last resolved to, or
// what another name of the one simulated net it is part of shows. A procedural
// continuous assignment may override what the drivers determine (LRM 10.6.2).
// `Self` is the net, which says how what its positions resolve to is laid into
// the value it shows and how the positions of a value of its type are read out.
//
// What resolves is not the net. A port connection merging nets and an `alias`
// each state that positions across several nets are the same physical net
// (LRM 23.3.3.7, 10.11), so what resolves is that and every name reaching it
// shows what it produced. A net no connection reached is the one name of the
// physical nets covering it, which is the same walk over them.
template <class Self, NetValue T>
class PositionalNet : public ConnectableNet {
 public:
  using HeldAs = StorageFor<T>::Type;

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
  // the member, so the wait follows it to whatever it names later.
  [[nodiscard]] auto ReportsTo() const -> WatchedPlace {
    return WatchedPlace::Through(Member());
  }

  // A sampled read of the net reads what its member names, as a wait on it
  // does, so it is armed through the member (LRM 16.5.1).
  void ArmSampling() {
    Member().ArmSampling();
  }

  // Where what the net showed in the Preponed region of the current time slot
  // lies, laid out as its value is (LRM 16.5.1).
  [[nodiscard]] auto SampledBytes(base::SourceLocation at) const -> const
      void* {
    const base::SourceLocationScope bound(at);
    return Member().Preponed();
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
  // shows under every name reaching them, and under no other a drive kept the
  // net in one value with.
  auto BeginTakeover(
      std::int64_t level, std::int64_t first, std::int64_t count,
      base::SourceLocation at) -> std::int64_t {
    const base::SourceLocationScope bound(at);
    CurrentRuntime().Carried().Unshare(Member());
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
    name->Reresolve(CurrentRuntime(), released);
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
  auto AttachPartDriver(
      std::int64_t strength0, std::int64_t strength1, std::int64_t first,
      std::int64_t reached_first, std::int64_t reached_count,
      base::SourceLocation at) -> PartNetDriver<U> {
    return PartNetDriver<U>(AttachDriverOfPositions(
        strength0, strength1, first, reached_first, reached_count, at));
  }

  // Attaches a new driver of the whole net and answers a handle to it, which
  // gives a value of the net's own type.
  auto AttachWholeDriver(
      std::int64_t strength0, std::int64_t strength1, base::SourceLocation at)
      -> WholeNetDriver<T> {
    return WholeNetDriver<T>(AttachDriverOfWhole(strength0, strength1, at));
  }

  // The same as `AttachPartDriver` for a three-state driver (LRM 28.6).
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
  // 10.3). The run carries it, so the design states nothing more of it.
  template <class Source>
  void DriveFrom(
      Source* source, std::int64_t strength0, std::int64_t strength1,
      base::SourceLocation at) {
    const ContributionId contribution =
        AttachDriverOfWhole(strength0, strength1, at).contribution;
    CurrentRuntime().Carried().Add(
        driven_, showing_.Member(),
        [this, contribution](RuntimeEffects& runtime, const void* bytes) {
          GiveWhole(runtime, contribution.value, bytes);
        },
        CarriedObjectOf(source));
  }

 protected:
  ~PositionalNet() = default;

  // Has the takeover at `level` of `generation` record `forced`, the positions
  // of what it evaluated to, as many as the net has, and shows whatever the
  // highest level in effect then holds. The takeover began, so the net has a
  // name.
  auto DriveTakeoverPositions(
      std::int64_t level, std::int64_t generation,
      const value::ConstIntegralView& forced) -> bool {
    NetName& name = this->Name();
    const std::optional<value::BitPositions> spans = name.DriveTakeover(
        TakeoverLevelOf(level), TakeoverGenerationOf(generation), forced);
    if (!spans.has_value()) {
      return false;
    }
    name.Reresolve(CurrentRuntime(), *spans);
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
  // Only `Self` builds this, so nothing is taken for a net it is not.
  friend Self;

  PositionalNet() : ConnectableNet(driven_) {
  }

  // This net as the physical nets it reaches see it, made only once the net
  // needs a resolution. It is apart from the net rather than something the net
  // is, so the net stays the one thing a wait registers on, at the address its
  // storage has.
  class NamePart final : public NetName {
   public:
    explicit NamePart(PositionalNet& net) : NetName(net), net_(&net) {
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
    void GiveWhole(ContributionId contribution, const void* bytes) override {
      net_->GiveWhole(CurrentRuntime(), contribution.value, bytes);
    }
    void GiveThreeState(
        ContributionId contribution, const value::ConstIntegralView& given,
        const value::ConstIntegralView& enable, std::uint32_t skip) override {
      net_->GiveThreeState(contribution.value, given, enable, skip);
    }
    [[nodiscard]] auto WrittenByOneDesignDriver() -> bool override {
      return net_->one_driver_ && !net_->DrivenFromProgram();
    }
    [[nodiscard]] auto OverridesWrites() -> bool override {
      return net_->Overridden();
    }
    [[nodiscard]] auto Own() -> const ErasedReference& override {
      return net_->showing_.Own();
    }
    [[nodiscard]] auto Type() -> const value::ValueType& override {
      return net_->Itself().held_.Type();
    }
    [[nodiscard]] auto MakeSharedValue() -> SharedValue override {
      return SharedValue::Like(net_->Itself().held_);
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
    void Settle() override {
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
    this->BeforeModifyPreponed(PartPath{});
    Itself().LayPositions(positions, start, within, untold);
  }

  // Arms the net, as `net`, to answer for the sampled value of its own value:
  // at time zero its type's default in every position, whatever it shows then,
  // and in every later time slot what it held in the Preponed region (LRM
  // 16.5.1, 6.8 Table 6-7).
  static void ArmOwnSampling(Observable& net) {
    auto& self = static_cast<Self&>(static_cast<PositionalNet&>(net));
    const value::ValueType& type = self.held_.Type();
    if (CurrentRuntime().Now() != 0) {
      self.Observable::ArmSampling(type, self.held_.Bytes());
      return;
    }
    auto show_default = [&] {
      UntoldChange untold;
      self.LayPositions(
          NetPositions(self.PositionCount(), value::FourStateBit::kUnknown)
              .View(),
          0, {.lsb = 0, .width = self.PositionCount()}, untold);
    };
    self.Observable::ArmSampling(
        type, self.held_.Bytes(), base::FunctionRef<void()>(show_default));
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
    Itself().ReadPositions(Shown(), [&](const value::ConstIntegralView& all) {
      value::Extract(shown.MutableView(), all, 0);
    });
    return shown;
  }

  // Settles whether one driver alone decides every position of this net, and
  // so what the net shows: every table contributions resolve under leaves a
  // lone one as it stands, its high-impedance positions included (LRM 6.6.1
  // Table 6-2, 6.6.3 Tables 6-3 and 6-4), and strength decides only between
  // drivers (LRM 28.12.1). A net the design made one simulated net with others
  // shows the value of the one of them that holds it from here on.
  void Settle() {
    if (NetName* const name = this->MadeName(); name != nullptr) {
      name->SettleReaches();
      if (const NetName& shown = name->ShownBy(); &shown != name) {
        showing_.ShowAnotherName(shown.ShownMember());
      }
      one_driver_ = name->ContributionCount() == 1 &&
                    name->DrivesEveryPosition(0) && name->DecidesAlone(0);
      return;
    }
    if (const ErasedReference* const shown = this->MemberShownWithoutName();
        shown != nullptr) {
      showing_.ShowAnotherName(*shown);
    }
    one_driver_ = this->DrivenWithoutName();
  }

  // The driver of the contribution `index` gives `given`, of which the
  // positions from `skip` are its own. A net with no name has one driver,
  // which gives every position, so the net shows what it gave.
  void Give(
      std::uint32_t index, const value::ConstIntegralView& given,
      std::uint32_t skip) {
    if (NetName* const name = this->MadeName(); name != nullptr) {
      name->Give(CurrentRuntime(), index, given, skip);
      return;
    }
    UntoldChange untold;
    LayPositions(
        given, -std::int64_t{skip}, {.lsb = 0, .width = this->Count()}, untold);
    if (untold.change.has_value()) {
      CurrentRuntime().WakeParkedOn(*this, PartPath{}, *untold.change);
    }
  }

  // The driver of the contribution `index`, which drives every position of the
  // net, gives the whole of the value lying at `bytes`, of the net's type.
  void GiveWhole(
      RuntimeEffects& runtime, std::uint32_t index, const void* bytes) {
    if (NetName* const name = this->MadeName(); name != nullptr) {
      Itself().ReadPositions(bytes, [&](const value::ConstIntegralView& given) {
        name->Give(runtime, index, given, 0);
      });
      return;
    }
    showing_.TakeIntoOwn(runtime, bytes);
  }

  // The three-state driver of the contribution `index` gives `given` where
  // `enable` says it drives. Such a driver never decides its positions alone,
  // so the net has a name.
  void GiveThreeState(
      std::uint32_t index, const value::ConstIntegralView& given,
      const value::ConstIntegralView& enable, std::uint32_t skip) {
    this->Name().GiveThreeState(CurrentRuntime(), index, given, enable, skip);
  }

  DrivenPart driven_{*this};
  NetShowing<HeldAs> showing_{
      *this, static_cast<ConnectableNet*>(this), driven_,
      &PositionalNet::ArmOwnSampling};
  bool installed_ = false;
  // Whether one driver alone decides every position, fixed as the net settles.
  bool one_driver_ = false;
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
    WriteBits(
        own.View(), within,
        [&] {
          value::InsertWithin(own.MutableView(), positions, start, within);
        },
        [&](const Change& change) { untold.change = change; });
  }

  // Answers what `read` does of every position of the value lying at `bytes`,
  // of the net's own type: its bits.
  template <class Read>
  auto ReadPositions(const void* bytes, const Read& read) const {
    if constexpr (value::HeldAsWords<T>) {
      return read(value::WideViewAt(bytes, count_, T::kDomain));
    } else {
      return read(static_cast<const T*>(bytes)->AsWords().View());
    }
  }

  [[nodiscard]] auto OwnBytes() -> void* {
    return held_.Bytes();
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
    return ReadPositions(bytes, [&](const value::ConstIntegralView& forced) {
      return this->DriveTakeoverPositions(level, generation, forced);
    });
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
  // changed. The positions cover all of `within`. The type writes a run of
  // positions it is handed whole, so where they reach past `within`, the ones
  // within are taken apart first: a word of them, which nearly every change
  // is, as a shift, and more in the room the run keeps for a net's positions,
  // since only what a driver gives reaches past them and that lies elsewhere.
  void LayPositions(
      const value::ConstIntegralView& positions, std::int64_t start,
      value::BitPositions within, UntoldChange& untold) {
    const auto lay = [&] {
      const auto first = static_cast<std::int64_t>(within.lsb);
      const auto count = static_cast<std::int64_t>(within.width);
      if (start == first && positions.width == within.width) {
        return numbering_.WritePositions(OwnBytes(), positions, first, count);
      }
      if (within.width <= 64) {
        const auto skipped = static_cast<std::uint64_t>(first - start);
        const std::uint64_t value =
            value::BitsAt(positions.value, skipped, within.width);
        const std::uint64_t unknown =
            value::BitsAt(positions.unknown, skipped, within.width);
        return numbering_.WritePositions(
            OwnBytes(),
            value::ConstIntegralView{
                .value = std::span(&value, 1),
                .unknown = std::span(&unknown, 1),
                .width = within.width},
            first, count);
      }
      const value::IntegralView reached =
          CurrentRuntime().StorageForNetUpdates().RoomForPositions(
              within.width);
      value::Extract(reached, positions, first - start);
      return numbering_.WritePositions(
          OwnBytes(), reached.AsConst(), first, count);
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

  // Answers what `read` does of every position of the value lying at `bytes`,
  // of the net's own type, as its type numbers them.
  template <class Read>
  auto ReadPositions(const void* bytes, const Read& read) const {
    NetPositions numbered(this->Count(), value::FourStateBit::kHighImpedance);
    numbering_.ToPositions(bytes, numbered.MutableView());
    return read(numbered.View());
  }

  // The net's own value where it lies, which its positions are written into.
  [[nodiscard]] auto OwnBytes() -> void* {
    return held_.Bytes();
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
  using HeldAs = StorageFor<T>::Type;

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
    Member().ArmSampling();
  }

  // Where what the net showed in the Preponed region of the current time slot
  // lies, laid out as its value is (LRM 16.5.1).
  [[nodiscard]] auto SampledBytes(base::SourceLocation at) const -> const
      void* {
    const base::SourceLocationScope bound(at);
    return Member().Preponed();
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
  // out (LRM 10.6.2), positions of its value as its type numbers them. What
  // covers it shows under no other name a drive kept it in one value with.
  auto BeginTakeover(
      std::int64_t level, std::int64_t first, std::int64_t count,
      base::SourceLocation at, TakePositionsOf<T> take_positions = {})
      -> std::int64_t {
    const base::SourceLocationScope bound(at);
    CurrentRuntime().Carried().Unshare(Member());
    StartKeepingContribution();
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
    if (takeovers_ == nullptr ||
        !takeovers_->Drive(
            TakeoverLevelOf(level), TakeoverGenerationOf(generation), value)) {
      return false;
    }
    Reresolve(CurrentRuntime());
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
    Reresolve(CurrentRuntime());
  }

  // Attaches the net's one driver and answers it, which its source keeps. Its
  // value starts at the type's default, so attaching is not itself an act of
  // driving. A second driver is the design's error (LRM 6.6.7), reported where
  // it is written.
  auto AttachDriver(base::SourceLocation at) -> UnresolvedNetDriver<T>;

  // Attaches the net's one driver as one that gives it the whole of the object
  // `source` names, of the net's own type, unchanged (LRM 23.3.3, 10.3). The
  // run carries it, so the design states nothing more of it.
  template <class Source>
  void DriveFrom(Source* source, base::SourceLocation at) {
    const base::SourceLocationScope bound(at);
    AttachOneDriver();
    CurrentRuntime().Carried().Add(
        connected_part_, showing_.Member(),
        [this](RuntimeEffects& runtime, const void* bytes) {
          GiveWhole(runtime, bytes);
        },
        CarriedObjectOf(source));
  }

 private:
  friend class UnresolvedNetDriver<T>;

  // This net as the drives the run carries reach it.
  class ConnectedPart final : public ConnectedObject {
   public:
    explicit ConnectedPart(UnresolvedNet& net) : net_(&net) {
    }

   private:
    [[nodiscard]] auto WrittenByOneDesignDriver() -> bool override {
      return net_->driven_.has_value() && !net_->driven_from_program_;
    }
    [[nodiscard]] auto OverridesWrites() -> bool override {
      return net_->Overridden();
    }
    [[nodiscard]] auto Own() -> const ErasedReference& override {
      return net_->showing_.Own();
    }
    [[nodiscard]] auto Type() -> const value::ValueType& override {
      return net_->held_.Type();
    }
    [[nodiscard]] auto MakeSharedValue() -> SharedValue override {
      return SharedValue::Like(net_->held_);
    }

    UnresolvedNet* net_;
  };

  // Attaches the net's one driver, whose value starts at the type's default.
  void AttachOneDriver() {
    if (driven_.has_value()) {
      NetHasNoResolution();
    }
    driven_.emplace(nondriving_);
    driven_from_program_ = CurrentRuntime().ResolvingProgramScope();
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
              ShowNetValue(
                  runtime, *this, *to.shown,
                  [&] { return to.shown->IsBitIdenticalTo(bytes); },
                  [&] { to.shown->AssignBytes(bytes); });
            }},
        Landing());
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
    ShowNetValue(
        runtime, *this, held_, [&] { return held_.IsBitIdentical(*shown); },
        [&] { held_.Assign(*shown); });
  }

  // Whether a procedural continuous assignment in force covers any of the net
  // (LRM 10.6.2).
  [[nodiscard]] auto Overridden() const -> bool {
    return takeovers_ != nullptr && takeovers_->Holds();
  }

  // Whether what the one driver gives is kept apart from what the net shows:
  // where something may cover it, so that it shows again once released (LRM
  // 10.6.2), and where a sampled read reads the net, which then shows it as a
  // whole, keeping what it showed (LRM 16.5.1).
  [[nodiscard]] auto KeepsContribution() const -> bool {
    return Overridden() || this->Sampled();
  }

  // Has what the one driver gives kept apart from here on. Until then the net
  // shows what that driver gave last, so its contribution starts from there.
  void StartKeepingContribution() {
    if (driven_.has_value() && !KeepsContribution()) {
      TakeIntoDriverContribution(held_.Bytes());
    }
  }

  // Where a write of the net's one driver lands.
  [[nodiscard]] auto Landing() -> DriverLanding<T> {
    if (KeepsContribution()) {
      return Contributing<T>{.contribution = &DriverValue()};
    }
    return Showing<T>{.shown = &held_, .watched = this->TellsChanges()};
  }

  void SetDriver(RuntimeEffects& runtime, const T& value) {
    std::visit(
        Overloaded{
            [&](const Contributing<T>& to) {
              *to.contribution = value;
              Reresolve(runtime);
            },
            [&](const Showing<T>& to) {
              ShowNetValue(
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
              ShowNetValue(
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

  // Whether a write into part of the driver's value is told what became of
  // each part inside that one: a net showing the value tells its waits so, and
  // one resolving it keeps what it showed and compares that itself.
  [[nodiscard]] auto DriverWatchedInside(const PartPath& reached) -> bool {
    return std::visit(
        Overloaded{
            [](const Contributing<T>&) { return false; },
            [&](const Showing<T>&) { return this->WatchedInside(reached); }},
        Landing());
  }

  // What a write into part of the driver's value asks of the net. It announces
  // nothing before it modifies, so no interval accumulates one.
  static constexpr WriteDestinationOperations kDriverDestination{
      .tell =
          [](void* net, const PartPath& part, const Change& change, bool) {
            static_cast<UnresolvedNet*>(net)->DriverWrote(
                CurrentRuntime(), part, change);
          },
      .watched_inside =
          [](void* net, const PartPath& part) {
            return static_cast<UnresolvedNet*>(net)->DriverWatchedInside(part);
          },
      .before_modify = [](void*, const PartPath&,
                          CopyOriginal) { return false; },
      .before_modify_bits = [](void*, const PartPath&, value::IntegralView,
                               value::BitPositions) { return false; }};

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
    self.StartKeepingContribution();
    const value::ValueType& type = self.held_.Type();
    if (CurrentRuntime().Now() != 0) {
      self.Observable::ArmSampling(type, self.held_.Bytes());
      return;
    }
    auto show_default = [&] { self.held_.Assign(self.nondriving_); };
    self.Observable::ArmSampling(
        type, self.held_.Bytes(), base::FunctionRef<void()>(show_default));
  }

  NetShowing<HeldAs> showing_{
      *this, static_cast<Observable*>(this), connected_part_,
      &UnresolvedNet::ArmOwnSampling};
  // What the net shows where nothing drives it, its type's default.
  T nondriving_{};
  bool installed_ = false;
  // Whether the net's one driver belongs to a program, whose continuous
  // assignments update their targets in the reactive region set (LRM 24.3.1).
  bool driven_from_program_ = false;
  ConnectedPart connected_part_{*this};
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

// The drive capability of a driver of part of a net resolving positions: a
// handle to it, which gives the positions it drives as one integral value of
// type `U` -- the part of an integral net they are, or an aggregate part's
// positions laid out as one value (LRM 10.3.2). The source keeps the handle,
// which names the contribution the net keeps for it; a source's handle starts
// unbound and is bound by attaching, during Resolve. A driver's value is given
// only through this handle, and where it lies is the net's to say (LRM 6.5).
template <NetValue U>
  requires BitAddressed<U>
class PartNetDriver {
 public:
  using ValueType = U;

  PartNetDriver() = default;
  explicit PartNetDriver(const AttachedPositionsDriver& attached)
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
      DriverIsNotAttached();
    }
    return *attached_.net;
  }

  AttachedPositionsDriver attached_;
};

// The drive capability of a driver of the whole of a net resolving positions: a
// handle to one driver, kept and bound as a `PartNetDriver` is, which gives
// a value of the net's own type `T`. The value reaches the net as it lies, so
// giving one costs what taking a value of the type does, and only a net whose
// positions resolve under a name reads it as positions.
template <NetValue T>
class WholeNetDriver {
 public:
  using ValueType = T;

  WholeNetDriver() = default;
  explicit WholeNetDriver(const AttachedWholeDriver& attached)
      : attached_(attached) {
  }

  // Gives this driver's whole value, which every name of the net publishes on a
  // real change.
  void Set(const T& value) const {
    SetBytes(HandleTo(value));
  }

  // The same of a value handed as its bytes, laid out as the net's value is.
  void SetBytes(const void* bytes) const {
    Driven().GiveWhole(attached_.contribution, bytes);
  }

 private:
  [[nodiscard]] auto Driven() const -> DrivenNet& {
    if (attached_.net == nullptr) {
      DriverIsNotAttached();
    }
    return *attached_.net;
  }

  AttachedWholeDriver attached_;
};

// The drive capability of a three-state driver (LRM 28.6): a handle to one
// driver of a net resolving positions, kept and bound as a `PartNetDriver`
// is, which gives with its value of type `U` whether it drives each position.
template <NetValue U>
  requires BitAddressed<U>
class ThreeStateNetDriver {
 public:
  using ValueType = U;

  ThreeStateNetDriver() = default;
  explicit ThreeStateNetDriver(const AttachedPositionsDriver& attached)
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
      DriverIsNotAttached();
    }
    return *attached_.net;
  }

  AttachedPositionsDriver attached_;
};

// The drive capability for a net of a nettype with no resolution function: a
// handle to the one driver of an `UnresolvedNet`, issued by the net and kept
// by its source as a driver of a net resolving positions is.
//
// A source that drives only part of the net opens a write as one into part of a
// variable is opened: it lands in this driver's own value and reaches only the
// part it names, so the rest holds the type's default, since no other driver
// may drive it (LRM 6.6.7).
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
    Driven().SetDriver(CurrentRuntime(), value);
  }

  // The same of a value handed as its bytes, laid out as the driver's value is.
  void SetBytes(const void* bytes) const
    requires value::TakesBytesInPlace<T>
  {
    Driven().SetDriverBytes(CurrentRuntime(), bytes);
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

  [[nodiscard]] auto Mutate() const -> ScopedMutation<UnresolvedNetDriver>
    requires(!DynamicallySized<T>)
  {
    return ScopedMutation<UnresolvedNetDriver>{*this};
  }

  // What opening a write of part of the driver's value asks: the storage, of a
  // type the net holds as the value itself; whether the write only stores
  // there; and, where it does not, where it goes, each read off where this
  // driver's writes land.
  [[nodiscard]] auto Storage() const -> T&
    requires(!DynamicallySized<T>)
  {
    return DriverValueAt(Landing());
  }
  // The write is about to change what the net shows, at once or once the net is
  // resolved, so each process using the net is told. The write has something to
  // do beyond the store exactly where anything reads what it did.
  [[nodiscard, gnu::always_inline]] auto BeginPartialWrite() const -> bool {
    Driven().BeforeActedOn();
    return !std::visit(
        Overloaded{
            [](const Contributing<T>&) { return true; },
            [](const Showing<T>& to) { return to.watched; }},
        Landing());
  }
  // A driver's write is never overridden, since under an override it lands in
  // its contribution. A net keeps no original of what it shows: the scheduler
  // resolves it, and no interval modifies it (LRM 10.3, 10.4).
  [[nodiscard]] auto Destination() const -> WriteDestination {
    return WriteDestination(
        Bytes(), {.object = &Driven(),
                  .operations = &UnresolvedNet<T>::kDriverDestination,
                  .path = PartPath{},
                  .watched = true,
                  .keeps_originals = false});
  }

 private:
  [[nodiscard]] auto Landing() const -> DriverLanding<T> {
    return Driven().Landing();
  }

  [[nodiscard]] auto Driven() const -> UnresolvedNet<T>& {
    if (net_ == nullptr) {
      DriverIsNotAttached();
    }
    return *net_;
  }

  UnresolvedNet<T>* net_;
};

template <NetValue T>
auto UnresolvedNet<T>::AttachDriver(base::SourceLocation at)
    -> UnresolvedNetDriver<T> {
  const base::SourceLocationScope bound(at);
  AttachOneDriver();
  return UnresolvedNetDriver<T>(*this);
}

}  // namespace lyra::runtime
