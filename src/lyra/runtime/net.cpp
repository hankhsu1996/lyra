#include "lyra/runtime/net.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/bound_members.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/net_update_storage.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/takeover.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/waits_reached.hpp"
#include "lyra/support/strength_level.hpp"
#include "lyra/support/takeover_level.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/strength_range.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

auto NetFillOf(std::int64_t fill) -> value::FourStateBit {
  return static_cast<value::FourStateBit>(fill);
}

NetPositions::NetPositions(std::uint32_t count, value::FourStateBit bit)
    : count_(count), words_(2 * value::WordCountForBits(count)) {
  value::FillScalar(MutableView(), bit);
}

NetPositions::NetPositions(const NetPositions&) = default;
NetPositions::NetPositions(NetPositions&&) noexcept = default;
auto NetPositions::operator=(const NetPositions&) -> NetPositions& = default;
auto NetPositions::operator=(NetPositions&&) noexcept
    -> NetPositions& = default;
NetPositions::~NetPositions() = default;

auto NetPositions::Count() const -> std::uint32_t {
  return count_;
}

auto NetPositions::View() const -> value::ConstIntegralView {
  const std::span<const std::uint64_t> all(words_.data(), words_.size());
  return value::ConstIntegralView{
      .value = all.first(all.size() / 2),
      .unknown = all.subspan(all.size() / 2),
      .width = count_,
      .signedness = value::Signedness::kUnsigned};
}

auto NetPositions::MutableView() -> value::IntegralView {
  const std::span<std::uint64_t> all(words_.data(), words_.size());
  return value::IntegralView{
      .value = all.first(all.size() / 2),
      .unknown = all.subspan(all.size() / 2),
      .width = count_};
}

auto LevelBit(support::StrengthLevel level) -> OccupiedLevels {
  if (level == support::StrengthLevel::kHighImpedance) {
    return 0U;
  }
  return OccupiedLevels{1} << static_cast<unsigned>(level);
}

namespace {

// The levels a contribution's two values sit at.
auto LevelBits(support::DriveStrength strength) -> OccupiedLevels {
  return LevelBit(strength.strength0) | LevelBit(strength.strength1);
}

// Folds what one end of the range `contribution` occupies gives at `level`
// into `group` under `fold`, the positions `group` holds beginning at `from`
// among the contribution's own.
void FoldStrengthRangeEnd(
    const NetContribution& contribution, std::uint32_t from,
    support::StrengthLevel level, value::StrengthRangeEnd end,
    value::NetResolution fold, NetPositions& group) {
  const bool zeros_here = contribution.strength.strength0 == level;
  const bool ones_here = contribution.strength.strength1 == level;
  if (!zeros_here && !ones_here) {
    return;
  }
  NetPositions given(group.Count(), value::FourStateBit::kHighImpedance);
  value::Extract(given.MutableView(), contribution.positions.View(), from);
  if (contribution.enable.has_value()) {
    NetPositions enable(group.Count(), value::FourStateBit::kZero);
    value::Extract(enable.MutableView(), contribution.enable->View(), from);
    value::TakeThreeStateRangeEnd(
        given.MutableView(), given.View(), enable.View(), zeros_here, ones_here,
        end);
  } else {
    value::TakeStrengthRangeEnd(
        given.MutableView(), given.View(), zeros_here, ones_here, end);
  }
  value::Resolve(group.MutableView(), group.View(), given.View(), fold);
}

// The fold one end of a range resolves a level under (LRM 28.12.4): a tie of a
// 0 and a 1 is an x on a tri-state net, so the low end takes the 0 and the
// high end the 1, as wired-and and wired-or take them; a wired net's own table
// decides a tie at both ends.
auto StrengthRangeEndFold(
    value::NetResolution fold, value::StrengthRangeEnd end)
    -> value::NetResolution {
  switch (fold) {
    case value::NetResolution::kTriState:
      switch (end) {
        case value::StrengthRangeEnd::kLow:
          return value::NetResolution::kWiredAnd;
        case value::StrengthRangeEnd::kHigh:
          return value::NetResolution::kWiredOr;
      }
      break;
    case value::NetResolution::kWiredAnd:
    case value::NetResolution::kWiredOr:
      return fold;
  }
  throw InternalError("StrengthRangeEndFold: unknown resolution or range end");
}

}  // namespace

auto NetPositions::Part(std::uint32_t from, std::uint32_t count) const
    -> NetPositions {
  NetPositions part(count, value::FourStateBit::kHighImpedance);
  value::Extract(part.MutableView(), View(), from);
  return part;
}

RetainedCharge::RetainedCharge() = default;
RetainedCharge::RetainedCharge(const RetainedCharge&) = default;
RetainedCharge::RetainedCharge(RetainedCharge&&) noexcept = default;
auto RetainedCharge::operator=(const RetainedCharge&)
    -> RetainedCharge& = default;
auto RetainedCharge::operator=(RetainedCharge&&) noexcept
    -> RetainedCharge& = default;
RetainedCharge::~RetainedCharge() = default;

NetName::NetName(ConnectableNet& net) : net_(&net) {
}
NetName::~NetName() = default;

auto NetName::ShownMember() const -> const ErasedReference& {
  return net_->ShownMember();
}

DrivenNet::DrivenNet() = default;
DrivenNet::~DrivenNet() = default;

NetShowing::NetShowing() = default;

void NetShowing::ShowOwn(const ErasedReference& own) {
  shown_ = own;
  shown_.member = &shown_;
}

void NetShowing::ShowAnotherName(const ErasedReference& other) {
  CurrentRuntime().Bound().Bind(shown_, other);
}

ConnectableNet::ConnectableNet(DrivenNet& driven, std::uint32_t count)
    : driven_(&driven), count_(count) {
}

namespace {

// The strengths a driver gives a 0 and a 1 at, as generated code hands them.
auto DriveStrengthOf(std::int64_t strength0, std::int64_t strength1)
    -> support::DriveStrength {
  return support::DriveStrength{
      .strength0 = static_cast<support::StrengthLevel>(strength0),
      .strength1 = static_cast<support::StrengthLevel>(strength1)};
}

// The positions of a contribution over `driven` before its driver first
// gives, which drive none of them.
auto Undriven(PositionRun driven) -> NetPositions {
  return {
      static_cast<std::uint32_t>(driven.count),
      value::FourStateBit::kHighImpedance};
}

}  // namespace

auto ConnectableNet::Declare(
    support::StrengthLevel strength, value::FourStateBit own_fill,
    value::NetResolution fold, NetCharge charge) -> NetPositions {
  CurrentRuntime().RegisterNet(*this);
  // A net type contributing at high impedance takes no part in a resolution
  // (LRM 28.12.1), and one that retains no charge holds nothing its drivers
  // decided (LRM 6.6.4), so a net of such a type leaves its one driver's value
  // as it stands; any other is a resolution from its declaration on.
  const bool contributes = LevelBit(strength) != 0U ||
                           std::holds_alternative<RetainedCharge>(charge);
  if (contributes) {
    name_ = driven_->MakeName();
    return name_->Declare(strength, own_fill, fold, std::move(charge), count_);
  }
  fill_ = own_fill;
  fold_ = fold;
  // Nothing drives the positions yet and the net type takes no part, so they
  // resolve to high impedance.
  return {count_, value::FourStateBit::kHighImpedance};
}

void ConnectableNet::DesignResolved() {
  resolved_ = true;
  if (name_ != nullptr) {
    name_->LayOutReaches();
  }
}

auto ConnectableNet::Overridden() const -> bool {
  return name_ != nullptr && name_->Overridden();
}

auto ConnectableNet::DrivenFromProgram() const -> bool {
  return driven_from_program_;
}

auto ConnectableNet::AttachDriverOfPositions(
    std::int64_t strength0, std::int64_t strength1, std::int64_t first,
    std::int64_t reached_first, std::int64_t reached_count,
    base::SourceLocation at) -> AttachedPositionsDriver {
  const base::SourceLocationScope bound(at);
  driven_from_program_ |= CurrentRuntime().ResolvingProgramScope();
  const PositionRun driven = ReachedRun(reached_first, reached_count);
  const support::DriveStrength strength = DriveStrengthOf(strength0, strength1);
  if (KeepsNoName(driven, strength)) {
    lone_ = strength;
    if (joined_ != nullptr) {
      joined_->driven = this;
    }
    // Were a name made later, this driver is its first contribution.
    return Issued(0, driven, first);
  }
  return Issued(
      Name().Attach(
          NetContribution{
              .first = static_cast<std::uint32_t>(driven.first),
              .strength = strength,
              .positions = Undriven(driven),
              .enable = std::nullopt}),
      driven, first);
}

auto ConnectableNet::AttachDriverOfWhole(
    std::int64_t strength0, std::int64_t strength1, base::SourceLocation at)
    -> AttachedWholeDriver {
  const AttachedPositionsDriver attached = AttachDriverOfPositions(
      strength0, strength1, 0, 0, std::int64_t{count_}, at);
  return AttachedWholeDriver{
      .net = attached.net, .contribution = attached.contribution};
}

auto ConnectableNet::AttachThreeStateDriverOfPositions(
    std::int64_t strength0, std::int64_t strength1, std::int64_t first,
    std::int64_t reached_first, std::int64_t reached_count,
    base::SourceLocation at) -> AttachedPositionsDriver {
  const base::SourceLocationScope bound(at);
  driven_from_program_ |= CurrentRuntime().ResolvingProgramScope();
  const PositionRun driven = ReachedRun(reached_first, reached_count);
  return Issued(
      Name().Attach(
          NetContribution{
              .first = static_cast<std::uint32_t>(driven.first),
              .strength = DriveStrengthOf(strength0, strength1),
              .positions = Undriven(driven),
              .enable = Undriven(driven)}),
      driven, first);
}

auto ConnectableNet::KeepsNoName(
    PositionRun driven, support::DriveStrength strength) const -> bool {
  if (name_ != nullptr || lone_.has_value()) {
    return false;
  }
  if (joined_ != nullptr && joined_->driven != nullptr) {
    return false;
  }
  return driven.first == 0 && std::cmp_equal(driven.count, count_) &&
         LevelBit(strength.strength0) != 0U &&
         LevelBit(strength.strength1) != 0U;
}

auto ConnectableNet::ReachedRun(
    std::int64_t reached_first, std::int64_t reached_count) const
    -> PositionRun {
  // The run reached lies within the part named, so only the net's own positions
  // bound it further.
  return Within(
      {.first = reached_first, .count = reached_count},
      {.first = 0, .count = count_});
}

auto ConnectableNet::Issued(
    std::uint32_t index, PositionRun driven, std::int64_t first) const
    -> AttachedPositionsDriver {
  return AttachedPositionsDriver{
      .net = driven_,
      .contribution = ContributionId{.value = index},
      .skip = static_cast<std::uint32_t>(
          std::max<std::int64_t>(driven.first - first, 0))};
}

void ConnectableNet::Join(
    ConnectableNet* other, std::int64_t here, std::int64_t there,
    std::int64_t count, std::int64_t here_reached_first,
    std::int64_t here_reached_count, std::int64_t there_reached_first,
    std::int64_t there_reached_count, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  // Each side's run, as offsets into the `count` positions the two lay over
  // each other, and the offsets both keep.
  const PositionRun here_kept = Within(
      {.first = here, .count = count},
      {.first = here_reached_first, .count = here_reached_count});
  const PositionRun there_kept = Within(
      {.first = there, .count = count},
      {.first = there_reached_first, .count = there_reached_count});
  const PositionRun shared = Within(
      {.first = here_kept.first - here, .count = here_kept.count},
      {.first = there_kept.first - there, .count = there_kept.count});
  if (shared.count == 0) {
    return;
  }
  Name().Join(
      other->Name(), static_cast<std::uint32_t>(here + shared.first),
      static_cast<std::uint32_t>(there + shared.first),
      static_cast<std::uint32_t>(shared.count), false);
}

void ConnectableNet::JoinWhole(ConnectableNet* other, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  if (count_ != other->count_) {
    throw InternalError(
        "ConnectableNet: two whole nets of one type joined whole have "
        "equally many positions");
  }
  // Two nets with no name stating one net type are one simulated net whose
  // nets each show the same, which needs no name while one driver at most
  // reaches it. Two net types that differ are left to the names to refuse.
  if (name_ == nullptr && other->name_ == nullptr && fill_ == other->fill_ &&
      fold_ == other->fold_) {
    WholeJoin& mine = Joined();
    WholeJoin& theirs = other->Joined();
    if (&mine == &theirs) {
      return;
    }
    const bool second_driver =
        mine.driven != nullptr && theirs.driven != nullptr;
    // The smaller set moves into the larger, so a net moves each time the set
    // it is in at least doubles.
    const bool mine_is_smaller = mine.nets.size() < theirs.nets.size();
    const std::shared_ptr<WholeJoin> keep =
        mine_is_smaller ? other->joined_ : joined_;
    const std::shared_ptr<WholeJoin> folded =
        mine_is_smaller ? joined_ : other->joined_;
    if (keep->driven == nullptr) {
      keep->driven = folded->driven;
    }
    for (ConnectableNet* const net : folded->nets) {
      keep->nets.push_back(net);
      net->joined_ = keep;
    }
    if (second_driver) {
      MakeNames();
    }
    return;
  }
  Name().Join(other->Name(), 0, 0, count_, true);
}

auto ConnectableNet::StrengthWithoutName() const
    -> std::optional<support::DriveStrength> {
  if (joined_ == nullptr) {
    return lone_;
  }
  return joined_->driven != nullptr ? joined_->driven->lone_ : std::nullopt;
}

auto ConnectableNet::StrengthText(
    std::int64_t first, std::int64_t count, std::int64_t reached_first,
    std::int64_t reached_count) const -> value::String {
  const PositionRun reached = ReachedRun(reached_first, reached_count);
  const NetPositions shown = driven_->ShownPositions();
  auto range_of = [&](std::uint64_t offset) {
    const std::int64_t position = first + static_cast<std::int64_t>(offset);
    if (position < reached.first || position >= reached.first + reached.count) {
      return value::StrengthRangeOf(
          value::FourStateBit::kUnknown, support::kStrongDrive);
    }
    const auto at = static_cast<std::uint32_t>(position);
    const value::FourStateBit bit = value::ScalarAt(shown.View(), at);
    if (name_ != nullptr) {
      return name_->StrengthAt(at, bit);
    }
    const std::optional<support::DriveStrength> strength =
        StrengthWithoutName();
    return strength.has_value() ? value::StrengthRangeOf(bit, *strength)
                                : value::StrengthRange{};
  };
  return value::String::FromLiteralText(
      value::StrengthText(
          static_cast<std::uint64_t>(count),
          base::FunctionRef<value::StrengthRange(std::uint64_t)>(range_of)));
}

ConnectableNet::~ConnectableNet() = default;

auto ConnectableNet::Name() -> NetName& {
  if (name_ == nullptr) {
    MakeNames();
  }
  return *name_;
}

auto ConnectableNet::DrivenWithoutName() const -> bool {
  return lone_.has_value();
}

auto ConnectableNet::Joined() -> WholeJoin& {
  if (joined_ == nullptr) {
    joined_ = std::make_shared<WholeJoin>(WholeJoin{
        .nets = {this}, .driven = lone_.has_value() ? this : nullptr});
  }
  return *joined_;
}

auto ConnectableNet::MemberShownWithoutName() const -> const ErasedReference* {
  if (joined_ == nullptr) {
    return nullptr;
  }
  const ConnectableNet* const shown =
      joined_->driven != nullptr ? joined_->driven : joined_->nets.front();
  return shown == this ? nullptr : &shown->ShownMember();
}

void ConnectableNet::MakeNames() {
  // A net no connection joined is a simulated net of its own.
  const std::vector<ConnectableNet*> nets =
      joined_ != nullptr ? std::move(joined_->nets)
                         : std::vector<ConnectableNet*>{this};
  for (ConnectableNet* const net : nets) {
    net->MakeOwnName();
    net->joined_ = nullptr;
  }
  // The first stays where every other is joined, so it is the one every net
  // shows where no driver decides them, as it was with no name.
  for (ConnectableNet* const net : nets | std::views::drop(1)) {
    nets.front()->name_->Join(*net->name_, 0, 0, count_, true);
  }
  if (!resolved_) {
    return;
  }
  for (ConnectableNet* const net : nets) {
    net->name_->LayOutReaches();
  }
  for (ConnectableNet* const net : nets) {
    net->name_->SettleReaches();
  }
}

void ConnectableNet::MakeOwnName() {
  name_ = driven_->MakeName();
  // What the positions resolve to with no driver is not laid into the net,
  // which shows it already, or shows what its one driver gave.
  name_->Declare(
      support::StrengthLevel::kHighImpedance, fill_, fold_, NoCharge{}, count_);
  if (lone_.has_value()) {
    name_->Attach(
        NetContribution{
            .first = 0,
            .strength = *lone_,
            .positions =
                resolved_
                    ? driven_->ShownPositions()
                    : NetPositions(count_, value::FourStateBit::kHighImpedance),
            .enable = std::nullopt});
    lone_.reset();
  }
}

void ConnectableNet::ForEachWaitListWrittenReaches(
    const VariablePart& written, base::FunctionRef<void(WaitsReached)> visit) {
  if (name_ != nullptr) {
    name_->ForEachWaitListReachedBy(written, visit);
    return;
  }
  visit(WholeNet{.net = this});
}

// A net with no name has one driver at most.
auto ConnectableNet::OneDriverDecides(const VariablePart& written) const
    -> bool {
  return name_ == nullptr || name_->OneDriverDecides(written);
}

void ConnectableNet::ForEachNetSharing(
    const VariablePart& written,
    base::FunctionRef<void(const ConnectableNet&)> visit) const {
  if (name_ != nullptr) {
    name_->ForEachNetSharing(written, visit);
    return;
  }
  if (joined_ == nullptr) {
    visit(*this);
    return;
  }
  for (const ConnectableNet* const net : joined_->nets) {
    visit(*net);
  }
}

void ConnectableNet::ForEachWaitListOfWhole(
    base::FunctionRef<void(WaitsReached)> visit) {
  if (name_ != nullptr) {
    name_->ForEachWaitListOfWhole(visit);
    return;
  }
  if (joined_ == nullptr) {
    ForEachWaitListUnderThisNameAlone(visit);
    return;
  }
  for (ConnectableNet* const net : joined_->nets) {
    net->ForEachWaitListUnderThisNameAlone(visit);
  }
}

void ConnectableNet::ForEachWaitListUnderThisNameAlone(
    base::FunctionRef<void(WaitsReached)> visit) {
  ForEachWaitListReachedBy({}, visit);
  ShownMember().ForEachWaitListReachedBy({}, visit);
}

void NetHasNoResolution() {
  // LRM 6.7.1, 6.6.7.
  throw SimulationError(
      "a net whose data type no net type resolves -- a real, a string, a "
      "class handle, or an aggregate holding one -- has more than one "
      "driver");
}

void DriverIsNotAttached() {
  throw InternalError(
      "a net's driver gives a value before its net attached it");
}

void NetName::SettleReaches() {
  if (reaches_.empty()) {
    throw InternalError(
        "NetName: a net settles what decides it once the design has resolved, "
        "which is after what it reaches is laid out");
  }
  for (const NetReach& reach : reaches_) {
    reach.physical->Settle();
  }
}

auto NetName::ShownBy() -> NetName& {
  // A name every name of a physical net shows is exactly that physical net,
  // so it reaches nothing else.
  NetName* const shown = reaches_.front().physical->shown_by_;
  return shown != nullptr ? *shown : *this;
}

auto NetName::Attach(NetContribution contribution) -> std::uint32_t {
  const auto index = static_cast<std::uint32_t>(contributions_.size());
  const support::DriveStrength strength = contribution.strength;
  const std::uint32_t first = contribution.first;
  const std::uint32_t count = contribution.positions.Count();
  gives_ambiguous_strengths_ = gives_ambiguous_strengths_ ||
                               strength.strength0 != strength.strength1 ||
                               contribution.enable.has_value();
  occupied_ |= LevelBits(strength);
  contributions_.push_back(std::move(contribution));
  std::uint32_t position = first;
  std::uint32_t remaining = count;
  while (remaining > 0) {
    NetReach& reach = ReachAt(position, remaining);
    reach.covering.push_back(index);
    position += reach.count;
    remaining -= reach.count;
  }
  return index;
}

namespace {

// A three-state driver was attached as one that always drives.
[[noreturn]] void ContributionHasNoEnable() {
  throw InternalError(
      "NetName: a three-state driver names no three-state contribution");
}

// The positions of `within`, some of a name's own, that `reach` covers,
// counted among the physical net's own.
auto CoveredByReach(const NetReach& reach, value::BitPositions within)
    -> value::BitPositions {
  const std::uint64_t low =
      std::max<std::uint64_t>(within.lsb, reach.net_offset);
  const std::uint64_t high = std::min<std::uint64_t>(
      within.lsb + within.width, std::uint64_t{reach.net_offset} + reach.count);
  return {.lsb = low - reach.net_offset, .width = high - low};
}

}  // namespace

void NetName::Give(
    RuntimeEffects& runtime, std::uint32_t index,
    const value::ConstIntegralView& given, std::uint32_t skip) {
  if (index >= contributions_.size()) {
    DriverIsNotAttached();
  }
  NetContribution& contribution = contributions_[index];
  const value::IntegralView held = contribution.positions.MutableView();
  NetUpdateStorage& storage = runtime.StorageForNetUpdates();
  storage.Reaches().clear();
  for (std::size_t i = 0; i < held.value.size(); ++i) {
    AddChanged(
        storage, contribution, i, value::ExtractWordOver(held, given, skip, i));
  }
  ShowChanged(runtime, storage);
}

void NetName::GiveThreeState(
    RuntimeEffects& runtime, std::uint32_t index,
    const value::ConstIntegralView& given,
    const value::ConstIntegralView& enable, std::uint32_t skip) {
  if (index >= contributions_.size()) {
    DriverIsNotAttached();
  }
  NetContribution& contribution = contributions_[index];
  if (!contribution.enable.has_value()) {
    ContributionHasNoEnable();
  }
  const value::IntegralView held = contribution.positions.MutableView();
  const value::IntegralView held_enable = contribution.enable->MutableView();
  NetUpdateStorage& storage = runtime.StorageForNetUpdates();
  storage.Reaches().clear();
  for (std::size_t i = 0; i < held.value.size(); ++i) {
    AddChanged(
        storage, contribution, i,
        value::ExtractWordOver(held, given, skip, i) |
            value::ExtractWordOver(held_enable, enable, skip, i));
  }
  ShowChanged(runtime, storage);
}

auto NetName::DrivesEveryPosition(std::uint32_t index) const -> bool {
  const NetContribution& contribution = contributions_.at(index);
  return contribution.first == 0 && contribution.positions.Count() == count_;
}

auto NetName::StrengthAt(std::uint32_t position, value::FourStateBit shown)
    const -> value::StrengthRange {
  const NetReach& reach = reaches_[ReachHolding(position)];
  return reach.physical->StrengthAt(position - reach.net_offset, shown);
}

auto NetName::ContributionCount() const -> std::size_t {
  return contributions_.size();
}

auto NetName::Count() const -> std::uint32_t {
  return count_;
}

auto NetName::DecidesAlone(std::uint32_t index) const -> bool {
  const NetContribution& contribution = contributions_.at(index);
  const auto [begin, end] = ReachesWithin(
      {.lsb = contribution.first, .width = contribution.positions.Count()});
  for (std::size_t r = begin; r < end; ++r) {
    // This contribution drives every position of the reach, so a physical net
    // there shown by its one driver is shown by this one.
    const PhysicalNet& physical = *reaches_[r].physical;
    const bool every_name_shows_this =
        physical.placements_.size() == 1 || physical.shown_by_ == this;
    if (!physical.deciding_.has_value() || !every_name_shows_this) {
      return false;
    }
  }
  return true;
}

void NetName::Reresolve(RuntimeEffects& runtime, value::BitPositions within) {
  NetUpdateStorage& storage = runtime.StorageForNetUpdates();
  storage.Reaches().clear();
  const auto [begin, end] = ReachesWithin(within);
  for (std::size_t r = begin; r < end; ++r) {
    storage.Reaches().push_back(
        {.reach = r, .positions = CoveredByReach(reaches_[r], within)});
  }
  ShowChanged(runtime, storage);
}

void NetName::AddChanged(
    NetUpdateStorage& storage, const NetContribution& contribution,
    std::size_t word, std::uint64_t changed) const {
  std::vector<NetUpdateStorage::ChangedReach>& reaches = storage.Reaches();
  const std::uint64_t at = contribution.first + (std::uint64_t{word} * 64);
  const auto end_of = [&](std::size_t r) {
    return std::uint64_t{reaches_[r].net_offset} + reaches_[r].count;
  };
  while (changed != 0) {
    const std::uint64_t first =
        at + static_cast<std::uint64_t>(std::countr_zero(changed));
    // The positions ascend, so most lie in the reach the last did or in the
    // one after it.
    std::size_t r =
        reaches.empty() ? contribution.first_reach : reaches.back().reach;
    if (first >= end_of(r)) {
      ++r;
      if (first >= end_of(r)) {
        r = ReachHolding(static_cast<std::uint32_t>(first));
      }
    }
    const std::uint64_t here = changed & value::LowBits(end_of(r) - at);
    const std::uint64_t end =
        at + static_cast<std::uint64_t>(std::bit_width(here));
    const std::uint64_t offset = reaches_[r].net_offset;
    if (!reaches.empty() && reaches.back().reach == r) {
      value::BitPositions& positions = reaches.back().positions;
      positions.width = end - offset - positions.lsb;
    } else {
      reaches.push_back(
          {.reach = r,
           .positions = {.lsb = first - offset, .width = end - first}});
    }
    changed &= ~here;
  }
}

void NetName::ShowChanged(RuntimeEffects& runtime, NetUpdateStorage& storage) {
  if (storage.Reaches().empty()) {
    return;
  }
  for (const NetUpdateStorage::ChangedReach& changed : storage.Reaches()) {
    reaches_[changed.reach].physical->Show(changed.positions, storage);
  }
  // What telling wakes to run at the occurrence may update a net itself, once
  // everything here has been told, and so finds the storage free.
  auto tell = [&] {
    for (std::size_t i = 0; i < storage.NamesKept(); ++i) {
      const NetUpdateStorage::ChangedName& shown = storage.Name(i);
      shown.name->Tell(runtime, *shown.untold.change);
    }
    storage.ForgetNames();
  };
  runtime.TellOneOccurrence(base::FunctionRef<void()>(tell));
}

auto NetName::Overridden() const -> bool {
  return std::ranges::any_of(reaches_, [](const NetReach& reach) {
    const PhysicalNet& physical = *reach.physical;
    return physical.takeovers_ != nullptr && physical.takeovers_->Holds();
  });
}

void NetName::FoldContributions(
    support::StrengthLevel level, value::NetResolution fold,
    std::uint32_t offset, NetPositions& group) const {
  NetPositions contribution(group.Count(), value::FourStateBit::kHighImpedance);
  for (const std::uint32_t index : reaches_[ReachHolding(offset)].covering) {
    const NetContribution& driver = contributions_[index];
    if (driver.strength == support::DriveBothAt(level)) {
      value::Extract(
          contribution.MutableView(), driver.positions.View(),
          offset - driver.first);
      value::Resolve(
          group.MutableView(), group.View(), contribution.View(), fold);
    }
  }
}

void NetName::FoldContributionEnds(
    support::StrengthLevel level, value::StrengthRangeEnd end,
    value::NetResolution fold, std::uint32_t offset,
    NetPositions& group) const {
  for (const std::uint32_t index : reaches_[ReachHolding(offset)].covering) {
    const NetContribution& driver = contributions_[index];
    FoldStrengthRangeEnd(
        driver, offset - driver.first, level, end, fold, group);
  }
}

auto NetName::ReachHolding(std::uint32_t position) const -> std::size_t {
  const auto after = std::ranges::upper_bound(
      reaches_, position, std::less<>{}, &NetReach::net_offset);
  if (after == reaches_.begin()) {
    throw InternalError(
        "NetName: a net's own reaches cover every position it has, so a "
        "position of it lies in one");
  }
  return static_cast<std::size_t>(after - reaches_.begin()) - 1;
}

auto NetName::ReachesWithin(value::BitPositions within) const
    -> std::pair<std::size_t, std::size_t> {
  if (within.width == 0) {
    return {0, 0};
  }
  const auto first = static_cast<std::uint32_t>(within.lsb);
  const auto last = static_cast<std::uint32_t>(within.lsb + within.width - 1);
  return {ReachHolding(first), ReachHolding(last) + 1};
}

namespace {

// Every give of a driver checks for this, so the throw lives out of line: the
// check costs the give one compare, and building and throwing the error stays
// out of its code.
[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void LaidBeforeSettled() {
  throw InternalError(
      "PhysicalNet: positions show something once the design has resolved, "
      "which is after the names reaching them have settled");
}

}  // namespace

void NetName::ForEachWaitListReachedBy(
    const VariablePart& written, base::FunctionRef<void(WaitsReached)> visit) {
  const value::BitPositions within = PositionsWrittenBy(written);
  if (within.lsb == 0 && within.width == Count()) {
    visit(WholeNet{.net = net_});
    return;
  }
  const auto [begin, end] = ReachesWithin(within);
  for (std::size_t r = begin; r < end; ++r) {
    reaches_[r].physical->ForEachWaitListReachedAt(
        CoveredByReach(reaches_[r], within), visit);
  }
}

auto NetName::OneDriverDecides(const VariablePart& written) const -> bool {
  const auto [begin, end] = ReachesWithin(PositionsWrittenBy(written));
  for (std::size_t r = begin; r < end; ++r) {
    if (reaches_[r].physical->driving_ != 1) {
      return false;
    }
  }
  return true;
}

void NetName::ForEachNetSharing(
    const VariablePart& written,
    base::FunctionRef<void(const ConnectableNet&)> visit) const {
  const auto [begin, end] = ReachesWithin(PositionsWrittenBy(written));
  for (std::size_t r = begin; r < end; ++r) {
    for (const NetPlacement& placement : reaches_[r].physical->placements_) {
      visit(*placement.net->net_);
    }
  }
}

void NetName::ForEachWaitListOfWhole(
    base::FunctionRef<void(WaitsReached)> visit) {
  for (const NetReach& reach : reaches_) {
    reach.physical->ForEachWaitListReachedAt(
        {.lsb = 0, .width = reach.count}, visit);
  }
}

auto NetName::BeginTakeover(
    support::TakeoverLevel level, value::BitPositions held) -> std::uint32_t {
  NameTakeover takeover{
      .level = level, .generation = ++takeover_generation_, .parts = {}};
  const auto [begin, end] = ReachesWithin(held);
  for (std::size_t r = begin; r < end; ++r) {
    const NetReach& reach = reaches_[r];
    takeover.parts.push_back(
        TakeoverPart{
            .physical = reach.physical.get(),
            .net_offset = reach.net_offset,
            .generation = reach.physical->BeginTakeover(
                level, CoveredByReach(reach, held))});
  }
  ForgetEndedTakeovers(level);
  const std::uint32_t generation = takeover.generation;
  takeovers_.push_back(std::move(takeover));
  return generation;
}

auto NetName::DriveTakeover(
    support::TakeoverLevel level, std::uint32_t generation,
    const value::ConstIntegralView& forced)
    -> std::optional<value::BitPositions> {
  const auto found =
      std::ranges::find_if(takeovers_, [&](const NameTakeover& takeover) {
        return takeover.level == level && takeover.generation == generation;
      });
  if (found == takeovers_.end()) {
    return std::nullopt;
  }
  std::optional<std::uint64_t> low;
  std::uint64_t high = 0;
  for (const TakeoverPart& part : found->parts) {
    if (!part.physical->DriveTakeover(
            level, part.generation, forced, part.net_offset)) {
      continue;
    }
    low =
        std::min(low.value_or(part.net_offset), std::uint64_t{part.net_offset});
    high =
        std::max(high, std::uint64_t{part.net_offset} + part.physical->Count());
  }
  if (!low.has_value()) {
    takeovers_.erase(found);
    return std::nullopt;
  }
  return value::BitPositions{.lsb = *low, .width = high - *low};
}

auto NetName::EndTakeover(
    support::TakeoverLevel level, value::BitPositions released) -> bool {
  bool ended = false;
  const auto [begin, end] = ReachesWithin(released);
  for (std::size_t r = begin; r < end; ++r) {
    const NetReach& reach = reaches_[r];
    ended =
        reach.physical->EndTakeover(level, CoveredByReach(reach, released)) ||
        ended;
  }
  ForgetEndedTakeovers(level);
  return ended;
}

void NetName::ForgetEndedTakeovers(support::TakeoverLevel level) {
  std::erase_if(takeovers_, [&](const NameTakeover& takeover) {
    return takeover.level == level &&
           std::ranges::none_of(takeover.parts, [&](const TakeoverPart& part) {
             return part.physical->takeovers_ != nullptr &&
                    part.physical->takeovers_->Holds(level, part.generation);
           });
  });
}

auto PhysicalNet::Count() const -> std::uint32_t {
  return count_;
}

PhysicalNet::PhysicalNet(
    support::StrengthLevel own_strength, value::FourStateBit own_fill,
    value::NetResolution fold, NetCharge charge, std::uint32_t count)
    : count_(count),
      own_strength_(own_strength),
      own_fill_(own_fill),
      fold_(fold),
      charge_(std::move(charge)) {
}

auto PhysicalNet::OwnPositions(value::BitPositions run) const -> NetPositions {
  const auto from = static_cast<std::uint32_t>(run.lsb);
  const auto count = static_cast<std::uint32_t>(run.width);
  return std::visit(
      Overloaded{
          [&](const NoCharge&) { return NetPositions(count, own_fill_); },
          [&](const RetainedCharge& retained) {
            if (retained.last_driven.has_value()) {
              return retained.last_driven->Part(from, count);
            }
            return NetPositions(count, own_fill_);
          }},
      charge_);
}

auto PhysicalNet::StrengthAt(std::uint32_t position, value::FourStateBit shown)
    const -> value::StrengthRange {
  if (takeovers_ != nullptr && takeovers_->ShowsAt(position)) {
    return value::StrengthRangeOf(shown, support::kStrongDrive);
  }
  // What one contribution decides is what the position shows: a value the run
  // carries to the net from where another lies is written there alone, and not
  // into the contribution.
  if (deciding_.has_value()) {
    return value::StrengthRangeOf(
        shown, deciding_->name->contributions_[deciding_->index].strength);
  }
  // What an end of the range resolves to is what the highest level giving
  // anything there gives (LRM 28.12.1).
  const auto resolved_at = [&](value::StrengthRangeEnd end) {
    for (std::size_t level = support::kStrengthLevelCount; level-- > 1;) {
      const auto at = static_cast<support::StrengthLevel>(level);
      const NetPositions given =
          FoldLevelOfRangeEnd(at, end, {.lsb = position, .width = 1});
      const value::FourStateBit bit = value::ScalarAt(given.View(), 0);
      if (bit != value::FourStateBit::kHighImpedance) {
        return value::StrengthRangeOf(bit, support::DriveBothAt(at));
      }
    }
    return value::StrengthRange{};
  };
  return value::StrengthRange{
      .low = resolved_at(value::StrengthRangeEnd::kLow).low,
      .high = resolved_at(value::StrengthRangeEnd::kHigh).high};
}

auto PhysicalNet::RetainsCharge() const -> bool {
  return std::visit(
      Overloaded{
          [](const NoCharge&) { return false; },
          [](const RetainedCharge&) { return true; }},
      charge_);
}

PhysicalNet::~PhysicalNet() = default;

void PhysicalNet::Settle() {
  if (names_settled_) {
    return;
  }
  names_settled_ = true;
  NetName* driving_name = nullptr;
  std::optional<DecidingContribution> driving;
  for (const NetPlacement& placement : placements_) {
    NetName& name = *placement.net;
    const std::vector<std::uint32_t>& covering =
        name.reaches_[name.ReachHolding(placement.net_offset)].covering;
    driving_ += covering.size();
    if (!covering.empty()) {
      driving_name = &name;
      const std::uint32_t index = covering.front();
      driving = DecidingContribution{
          .name = &name,
          .index = index,
          .at = static_cast<std::int64_t>(name.contributions_[index].first) -
                static_cast<std::int64_t>(placement.net_offset)};
    }
  }
  if (driving.has_value() && driving_ == 1) {
    const NetContribution& lone = driving->name->contributions_[driving->index];
    if (LevelBit(lone.strength.strength0) != 0U &&
        LevelBit(lone.strength.strength1) != 0U && !lone.enable.has_value() &&
        !RetainsCharge() && LevelBit(own_strength_) == 0U) {
      deciding_ = driving;
    }
  }
  if (whole_and_alike_) {
    shown_by_ = driving_ == 1 ? driving_name : placements_.front().net;
  }
}

void PhysicalNet::Resolve(
    value::BitPositions run, const value::IntegralView& out) const {
  OccupiedLevels occupied = LevelBit(own_strength_);
  bool ambiguous = false;
  for (const NetPlacement& placement : placements_) {
    occupied |= placement.net->occupied_;
    ambiguous = ambiguous || placement.net->gives_ambiguous_strengths_;
  }
  const auto resolve_word = [&](value::BitPositions word) {
    if (!ambiguous) {
      return ResolveLevels(occupied, word);
    }
    const NetPositions low =
        ResolveStrengthRangeEnd(occupied, value::StrengthRangeEnd::kLow, word);
    const NetPositions high =
        ResolveStrengthRangeEnd(occupied, value::StrengthRangeEnd::kHigh, word);
    NetPositions shown(low.Count(), value::FourStateBit::kHighImpedance);
    value::ShowStrengthRange(shown.MutableView(), low.View(), high.View());
    return shown;
  };
  for (std::size_t i = 0; i < out.value.size(); ++i) {
    const std::uint64_t from = std::uint64_t{i} * 64;
    const NetPositions word = resolve_word(
        {.lsb = run.lsb + from,
         .width = std::min<std::uint64_t>(run.width - from, 64)});
    value::SetWord(out.value, i, value::WordAt(word.View().value, 0));
    value::SetWord(out.unknown, i, value::WordAt(word.View().unknown, 0));
  }
}

auto PhysicalNet::ResolveLevels(
    OccupiedLevels occupied, value::BitPositions run) const -> NetPositions {
  const auto from = static_cast<std::uint32_t>(run.lsb);
  const auto count = static_cast<std::uint32_t>(run.width);
  NetPositions resolved(count, value::FourStateBit::kHighImpedance);
  for (std::size_t level = support::kStrengthLevelCount; level-- > 0;) {
    const auto at = static_cast<support::StrengthLevel>(level);
    if ((occupied & LevelBit(at)) == 0U) {
      continue;
    }
    NetPositions group =
        own_strength_ == at
            ? OwnPositions(run)
            : NetPositions(count, value::FourStateBit::kHighImpedance);
    for (const NetPlacement& placement : placements_) {
      placement.net->FoldContributions(
          at, fold_, placement.net_offset + from, group);
    }
    value::Dominate(resolved.MutableView(), resolved.View(), group.View());
  }
  return resolved;
}

auto PhysicalNet::ResolveStrengthRangeEnd(
    OccupiedLevels occupied, value::StrengthRangeEnd end,
    value::BitPositions run) const -> NetPositions {
  NetPositions resolved(
      static_cast<std::uint32_t>(run.width),
      value::FourStateBit::kHighImpedance);
  for (std::size_t level = support::kStrengthLevelCount; level-- > 0;) {
    const auto at = static_cast<support::StrengthLevel>(level);
    if ((occupied & LevelBit(at)) == 0U) {
      continue;
    }
    const NetPositions group = FoldLevelOfRangeEnd(at, end, run);
    value::Dominate(resolved.MutableView(), resolved.View(), group.View());
  }
  return resolved;
}

auto PhysicalNet::FoldLevelOfRangeEnd(
    support::StrengthLevel level, value::StrengthRangeEnd end,
    value::BitPositions run) const -> NetPositions {
  const auto from = static_cast<std::uint32_t>(run.lsb);
  const value::NetResolution fold = StrengthRangeEndFold(fold_, end);
  NetPositions group = own_strength_ == level
                           ? OwnPositions(run)
                           : NetPositions(
                                 static_cast<std::uint32_t>(run.width),
                                 value::FourStateBit::kHighImpedance);
  if (own_strength_ == level) {
    // The group starts as the net type's own contribution, since folding it
    // into an all-`z` group leaves it as it is; it is taken at this end as any
    // contribution is, giving both values at its one strength.
    value::TakeStrengthRangeEnd(
        group.MutableView(), group.View(), true, true, end);
  }
  for (const NetPlacement& placement : placements_) {
    placement.net->FoldContributionEnds(
        level, end, fold, placement.net_offset + from, group);
  }
  return group;
}

void PhysicalNet::Show(value::BitPositions changed, NetUpdateStorage& storage) {
  const bool covered = takeovers_ != nullptr && takeovers_->Shows();
  if (deciding_.has_value() && !covered) {
    Lay(deciding_->name->contributions_[deciding_->index].positions.View(),
        deciding_->at, changed, storage);
    return;
  }
  const value::IntegralView shown = storage.RoomForPositions(changed.width);
  const auto first = static_cast<std::int64_t>(changed.lsb);
  if (deciding_.has_value()) {
    value::Extract(
        shown,
        deciding_->name->contributions_[deciding_->index].positions.View(),
        first - deciding_->at);
  } else {
    if constexpr (kKeepsStatistics) {
      TheKeptWork().counts.net_names_folded += placements_.size();
    }
    Resolve(changed, shown);
    // A net type that retains a charge holds what its drivers last decided, so
    // its own contribution takes the resolution it just took part in: the
    // positions something drove are what it now carries, and the positions
    // nothing drove are the ones it decided itself, which leaves them as they
    // were (LRM 6.6.4). A takeover displaces what the positions show and not
    // what they hold, so this happens before one is consulted (LRM 10.6.2).
    std::visit(
        Overloaded{
            [](NoCharge&) {},
            [&](RetainedCharge& retained) {
              if (!retained.last_driven.has_value()) {
                retained.last_driven.emplace(count_, own_fill_);
              }
              value::InsertWithin(
                  retained.last_driven->MutableView(), shown.AsConst(), first,
                  changed);
            }},
        charge_);
  }
  if (covered) {
    takeovers_->Overlay(shown, changed.lsb);
  }
  Lay(shown.AsConst(), first, changed, storage);
}

void PhysicalNet::Lay(
    const value::ConstIntegralView& positions, std::int64_t at,
    value::BitPositions within, NetUpdateStorage& storage) {
  if (!names_settled_) {
    LaidBeforeSettled();
  }
  const auto lay_into = [&](NetName& name, std::uint32_t offset) {
    if constexpr (kKeepsStatistics) {
      ++TheKeptWork().counts.net_names_written;
    }
    UntoldChange& untold = storage.EntryFor(name).untold;
    name.LayPositions(
        positions, static_cast<std::int64_t>(offset) + at,
        {.lsb = offset + within.lsb, .width = within.width}, untold);
    if (untold.change.has_value()) {
      storage.KeepName();
    } else {
      untold.before.reset();
    }
  };
  if (shown_by_ != nullptr) {
    lay_into(*shown_by_, 0);
    return;
  }
  for (const NetPlacement& placement : placements_) {
    lay_into(*placement.net, placement.net_offset);
  }
}

void PhysicalNet::ForEachWaitListReachedAt(
    value::BitPositions positions,
    base::FunctionRef<void(WaitsReached)> visit) const {
  for (const NetPlacement& placement : placements_) {
    placement.net->ForEachWaitListReachedUnderThisName(
        {.lsb = placement.net_offset + positions.lsb, .width = positions.width},
        visit);
  }
}

auto PhysicalNet::BeginTakeover(
    support::TakeoverLevel level, value::BitPositions held) -> std::uint32_t {
  if (takeovers_ == nullptr) {
    takeovers_ = std::make_unique<Takeovers<NetPositions>>();
  }
  return takeovers_->Begin(level, held);
}

auto PhysicalNet::DriveTakeover(
    support::TakeoverLevel level, std::uint32_t generation,
    const value::ConstIntegralView& forced, std::uint32_t from) -> bool {
  if (takeovers_ == nullptr) {
    return false;
  }
  NetPositions evaluated(Count(), value::FourStateBit::kHighImpedance);
  value::Extract(evaluated.MutableView(), forced, from);
  return takeovers_->Drive(level, generation, evaluated);
}

auto PhysicalNet::EndTakeover(
    support::TakeoverLevel level, value::BitPositions released) -> bool {
  return takeovers_ != nullptr && takeovers_->End(level, released);
}

auto PhysicalNet::Split(std::uint32_t cut) -> std::shared_ptr<PhysicalNet> {
  if (cut == 0 || cut >= Count()) {
    throw InternalError(
        "PhysicalNet: a cut falls inside these positions, since a cut at "
        "either end asks for the positions that are already here");
  }
  if (takeovers_ != nullptr || names_settled_) {
    throw InternalError(
        "PhysicalNet: every connection is stated while the design "
        "resolves, which is before any procedural continuous assignment "
        "can have taken these positions over and before any net reaching "
        "them settles what decides it");
  }
  // Nothing has resolved here, so no charge is retained yet and each half's own
  // contribution is what the declaration states.
  auto high = std::make_shared<PhysicalNet>(
      own_strength_, own_fill_, fold_, charge_, Count() - cut);
  high->placements_.reserve(placements_.size());
  for (const NetPlacement& placement : placements_) {
    high->placements_.push_back(
        NetPlacement{
            .net = placement.net, .net_offset = placement.net_offset + cut});
  }
  count_ = cut;
  whole_and_alike_ = false;
  high->whole_and_alike_ = false;
  return high;
}

auto NetName::Declare(
    support::StrengthLevel strength, value::FourStateBit own_fill,
    value::NetResolution fold, NetCharge charge, std::uint32_t count)
    -> NetPositions {
  count_ = count;
  auto physical = std::make_shared<PhysicalNet>(
      strength, own_fill, fold, std::move(charge), count);
  // With no name over them yet, the positions resolve to what the net type
  // alone contributes.
  NetPositions shown(count, value::FourStateBit::kHighImpedance);
  physical->Resolve({.lsb = 0, .width = count}, shown.MutableView());
  physical->placements_.push_back(NetPlacement{.net = this, .net_offset = 0});
  reach_set_.emplace(
      0, NetReach{
             .physical = std::move(physical),
             .net_offset = 0,
             .count = count,
             .covering = {}});
  return shown;
}

void NetName::LayOutReaches() {
  reaches_.reserve(reach_set_.size());
  for (NetReach& reach : reach_set_ | std::views::values) {
    reaches_.push_back(std::move(reach));
  }
  reach_set_.clear();
  for (NetContribution& contribution : contributions_) {
    contribution.first_reach = ReachHolding(contribution.first);
  }
}

void NetName::Join(
    NetName& other, std::uint32_t here, std::uint32_t there,
    std::uint32_t count, bool whole_and_alike) {
  std::uint32_t position_here = here;
  std::uint32_t position_there = there;
  std::uint32_t remaining = count;
  // The two sides reach physical nets whose reaches fall wherever earlier
  // connections left them, so the coupling is taken in the pieces both sides
  // have whole. Each piece cuts what is longer than it, which is what leaves
  // every physical net covered entirely by every name in it.
  while (remaining > 0) {
    // Each side is asked in turn and cuts as it answers, so asking the first
    // again after the second has answered is what settles the piece: a cut for
    // one side reaches every name in the physical net it cut, the other side
    // among them.
    std::uint32_t piece = ReachAt(position_here, remaining).count;
    piece = other.ReachAt(position_there, piece).count;
    std::shared_ptr<PhysicalNet> mine = ReachAt(position_here, piece).physical;
    std::shared_ptr<PhysicalNet> theirs =
        other.ReachAt(position_there, piece).physical;
    MergePhysical(std::move(mine), std::move(theirs), whole_and_alike);
    position_here += piece;
    position_there += piece;
    remaining -= piece;
  }
}

auto NetName::ReachAt(std::uint32_t position, std::uint32_t within)
    -> NetReach& {
  if (reach_set_.empty()) {
    throw InternalError(
        "NetName: every connection and every driver is stated while the "
        "design resolves, which is before what a net reaches is laid out");
  }
  auto holding = reach_set_.upper_bound(position);
  if (holding == reach_set_.begin()) {
    throw InternalError(
        "NetName: a net's own reaches cover every position it has, so a "
        "position of it lies in one");
  }
  --holding;
  NetReach& reach = holding->second;
  if (position > reach.net_offset) {
    CutPhysical(reach.physical, position - reach.net_offset);
    return ReachAt(position, within);
  }
  if (reach.count > within) {
    CutPhysical(reach.physical, within);
  }
  return reach;
}

void NetName::CutPhysical(
    const std::shared_ptr<PhysicalNet>& physical, std::uint32_t cut) {
  const std::shared_ptr<PhysicalNet> above = physical->Split(cut);
  for (const NetPlacement& placement : above->placements_) {
    std::map<std::uint32_t, NetReach>& reaches = placement.net->reach_set_;
    NetReach& below = reaches.at(placement.net_offset - cut);
    reaches.emplace(
        placement.net_offset, NetReach{
                                  .physical = above,
                                  .net_offset = placement.net_offset,
                                  .count = below.count - cut,
                                  .covering = below.covering});
    below.count = cut;
  }
}

void NetName::MergePhysical(
    std::shared_ptr<PhysicalNet> one, std::shared_ptr<PhysicalNet> other,
    bool whole_and_alike) {
  // A connection stated again, or one of a name's positions to themselves,
  // finds them one physical net already.
  if (one == other) {
    return;
  }
  if (one->fold_ != other->fold_ ||
      one->RetainsCharge() != other->RetainsCharge() ||
      one->own_strength_ != other->own_strength_ ||
      one->own_fill_ != other->own_fill_) {
    // LRM 23.3.3.7, 10.11.
    throw SimulationError::LimitOfTheTool(
        "a connection makes one physical net of positions whose nets state "
        "dissimilar net types; a resolution over net types that resolve "
        "differently is not yet supported");
  }
  // The physical net fewer names reach moves into the other, so a name moves
  // each time the physical net it reaches at least doubles, and a net joined to
  // the ports of N instances moves each name at most log N times.
  const bool one_is_smaller =
      one->placements_.size() < other->placements_.size();
  const std::shared_ptr<PhysicalNet> keep = one_is_smaller ? other : one;
  const std::shared_ptr<PhysicalNet> folded = one_is_smaller ? one : other;
  keep->whole_and_alike_ =
      keep->whole_and_alike_ && folded->whole_and_alike_ && whole_and_alike;
  // Both cover the same number of positions and the coupling puts their first
  // ones together, so each name keeps the offset it had among its own, where
  // its reach of the folded positions begins.
  for (const NetPlacement& placement : folded->placements_) {
    keep->placements_.push_back(placement);
    placement.net->reach_set_.at(placement.net_offset).physical = keep;
  }
}

}  // namespace lyra::runtime
