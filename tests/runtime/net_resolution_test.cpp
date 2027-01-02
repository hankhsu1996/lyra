#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <format>
#include <functional>
#include <gtest/gtest.h>
#include <optional>
#include <random>
#include <string>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/runtime/net.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/support/strength_level.hpp"
#include "lyra/support/takeover_level.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "tests/base/written_at.hpp"

// What a net shows is defined bit by bit (LRM 6.6.7: each element of a vector
// net is resolved and updated independently): at each position, every
// combination of the strengths its contributions could each be at resolves as
// signals of one strength do -- the stronger decides, and the net type's table
// a tie (LRM 28.12.1, 6.6.1, 6.6.3) -- and the position shows the range those
// results span (LRM 28.12.2, 28.12.4). A net groups positions however it likes
// to compute that; this test holds every grouping to the definition, written
// here position by position, over drivers of random parts of either of two
// joined nets, or of the whole of one, at random strengths, changing every
// position they drive or only a few, under each net type, with part of one net
// forced. Each net, what the two share and what is forced are wider than a
// word, and none begins or ends where a word does. Half the seeds give
// some drivers their 0 and their 1 at different strengths, high impedance among
// them. Some drivers are three-state ones (LRM 28.6), each giving with its
// value whether it drives it.
namespace {

using lyra::runtime::ResolvedNet;
using lyra::support::DriveBothAt;
using lyra::support::DriveStrength;
using lyra::support::StrengthLevel;
using lyra::support::TakeoverLevel;
using lyra::value::FourStateBit;

constexpr std::uint32_t kWidth = 200;
using Bus = lyra::value::LogicVector<kWidth>;

// A second net of the same type, `kJoinedCount` of whose positions from
// `kJoinedThere` are one physical net with the bus's from `kJoinedHere` (LRM
// 23.3.3.7): what drives either name there drives both.
constexpr std::uint32_t kOtherWidth = 110;
using OtherBus = lyra::value::LogicVector<kOtherWidth>;
constexpr std::uint32_t kJoinedHere = 50;
constexpr std::uint32_t kJoinedThere = 20;
constexpr std::uint32_t kJoinedCount = 70;

// Every position of the two nets as one physical position: the bus's first,
// then the other net's that are not the bus's.
constexpr std::uint32_t kPhysicalCount = kWidth + kOtherWidth - kJoinedCount;

auto PhysicalOfBus(std::uint32_t position) -> std::uint32_t {
  return position;
}

auto PhysicalOfOther(std::uint32_t position) -> std::uint32_t {
  if (position >= kJoinedThere && position < kJoinedThere + kJoinedCount) {
    return kJoinedHere + (position - kJoinedThere);
  }
  return kWidth + position - (position < kJoinedThere ? 0 : kJoinedCount);
}

// The net types under test, as the table they resolve a tie under and what
// they contribute themselves.
enum class NetKind : std::uint8_t { kWire, kWand, kWor, kTri0, kTrireg };

// What one driver gives at one position: a value at its strengths, and for a
// three-state driver whether it drives it there.
struct Contribution {
  FourStateBit bit;
  DriveStrength strength;
  FourStateBit enable = FourStateBit::kOne;
};

// A signal at one position as LRM 28.12.2 describes it: the range of strengths
// it occupies on the scale Figure 28-2 draws, from supply0 at -7 through high
// impedance at 0 to supply1 at 7.
struct Range {
  int low;
  int high;
};

auto DrivenRangeOf(const Contribution& c) -> Range {
  const int zero = -static_cast<int>(c.strength.strength0);
  const int one = static_cast<int>(c.strength.strength1);
  switch (c.bit) {
    case FourStateBit::kZero:
      return {.low = zero, .high = zero};
    case FourStateBit::kOne:
      return {.low = one, .high = one};
    case FourStateBit::kUnknown:
      return {.low = zero, .high = one};
    case FourStateBit::kHighImpedance:
      break;
  }
  return {.low = 0, .high = 0};
}

// A driver that is not enabled gives a z, and one that may be gives its value
// or a z, an L or an H, which spans high impedance too (LRM 28.6, 28.12.2).
auto RangeOf(const Contribution& c) -> Range {
  const Range driven = DrivenRangeOf(c);
  switch (c.enable) {
    case FourStateBit::kOne:
      return driven;
    case FourStateBit::kZero:
      return {.low = 0, .high = 0};
    case FourStateBit::kUnknown:
    case FourStateBit::kHighImpedance:
      break;
  }
  return {.low = std::min(driven.low, 0), .high = std::max(driven.high, 0)};
}

// Two signals of one strength each meeting on a net of `kind` (LRM 28.12.1,
// 6.6.1, 6.6.3): the stronger decides, and a tie of a 0 and a 1 is an x
// across both on a wire, the 0 on a wand and the 1 on a wor.
auto Meet(NetKind kind, int a, int b) -> Range {
  if (std::abs(a) != std::abs(b)) {
    const int stronger = std::abs(a) > std::abs(b) ? a : b;
    return {.low = stronger, .high = stronger};
  }
  if (a == b) return {.low = a, .high = a};
  const int level = std::abs(a);
  switch (kind) {
    case NetKind::kWand:
      return {.low = -level, .high = -level};
    case NetKind::kWor:
      return {.low = level, .high = level};
    case NetKind::kWire:
    case NetKind::kTri0:
    case NetKind::kTrireg:
      break;
  }
  return {.low = -level, .high = level};
}

// Two signals of any range meeting (LRM 28.12.4): every combination of the
// strengths each could be at, met, and the range the results span.
auto Combine(NetKind kind, Range a, Range b) -> Range {
  Range spanned{.low = 7, .high = -7};
  for (int p = a.low; p <= a.high; ++p) {
    for (int q = b.low; q <= b.high; ++q) {
      const Range met = Meet(kind, p, q);
      spanned.low = std::min(spanned.low, met.low);
      spanned.high = std::max(spanned.high, met.high);
    }
  }
  return spanned;
}

// The value a range shows (LRM 21.2.1.4 Table 21-5): high impedance alone is
// z, a range of 0s alone a 0 and of 1s alone a 1, and anything else -- an x,
// an L, an H -- is x.
auto Shown(Range range) -> FourStateBit {
  if (range.low == 0 && range.high == 0) return FourStateBit::kHighImpedance;
  if (range.high < 0) return FourStateBit::kZero;
  if (range.low > 0) return FourStateBit::kOne;
  return FourStateBit::kUnknown;
}

// What one position resolves to from what reaches it. Meeting ranges is
// associative, so taking them two at a time covers every combination of all
// of them.
auto Resolve(NetKind kind, const std::vector<Contribution>& reaching)
    -> FourStateBit {
  Range resolved{.low = 0, .high = 0};
  for (const Contribution& c : reaching) {
    resolved = Combine(kind, resolved, RangeOf(c));
  }
  return Shown(resolved);
}

template <std::size_t W>
auto ValueOf(const std::array<FourStateBit, W>& bits)
    -> lyra::value::LogicVector<W> {
  std::array<std::uint64_t, lyra::value::LogicVector<W>::kWords> value{};
  std::array<std::uint64_t, lyra::value::LogicVector<W>::kWords> unknown{};
  for (std::size_t i = 0; i < W; ++i) {
    const auto encoded = static_cast<std::uint64_t>(bits.at(i));
    value.at(i / 64) |= (encoded & 1U) << (i % 64);
    unknown.at(i / 64) |= ((encoded >> 1U) & 1U) << (i % 64);
  }
  return lyra::value::LogicVector<W>::FromWords(value, unknown);
}

template <std::size_t W>
auto BitOf(const lyra::value::LogicVector<W>& bus, std::uint32_t position)
    -> FourStateBit {
  return lyra::value::ScalarAt(bus.View(), position);
}

// One driver as the definition sees it: the physical positions its part
// lies at, how strongly it drives each value, and what it last gave at each,
// with whether it drove it there.
struct ModelDriver {
  std::vector<std::uint32_t> physical;
  DriveStrength strength;
  std::vector<FourStateBit> given;
  std::vector<FourStateBit> enabled;
};

auto RandomBit(std::mt19937& random) -> FourStateBit {
  return static_cast<FourStateBit>(random() % 4U);
}

// A value a gate gives, which reads a z as an x and so never gives one (LRM
// Table 28-5).
auto RandomGateBit(std::mt19937& random) -> FourStateBit {
  constexpr std::array<FourStateBit, 3> kGiven{
      FourStateBit::kZero, FourStateBit::kOne, FourStateBit::kUnknown};
  return kGiven.at(random() % kGiven.size());
}

constexpr std::array<StrengthLevel, 3> kStrengths{
    StrengthLevel::kStrong, StrengthLevel::kPull, StrengthLevel::kWeak};

constexpr std::array<NetKind, 5> kNetKinds{
    NetKind::kWire, NetKind::kWand, NetKind::kWor, NetKind::kTri0,
    NetKind::kTrireg};

// What a net of `kind` contributes to its own resolution at every position:
// nothing on a wire and the wired nets, a pull 0 on a tri0 (LRM 6.6.5), and on
// a trireg the x it holds until a driver decides it (LRM 6.6.4).
auto OwnContributionOf(NetKind kind) -> Contribution {
  switch (kind) {
    case NetKind::kWire:
    case NetKind::kWand:
    case NetKind::kWor:
      break;
    case NetKind::kTri0:
      return {
          .bit = FourStateBit::kZero,
          .strength = DriveBothAt(StrengthLevel::kPull)};
    case NetKind::kTrireg:
      return {
          .bit = FourStateBit::kUnknown,
          .strength = DriveBothAt(StrengthLevel::kMedium)};
  }
  return {
      .bit = FourStateBit::kHighImpedance,
      .strength = DriveBothAt(StrengthLevel::kHighImpedance)};
}

// Declares `net` as a net of `kind`.
template <typename Net>
void InitializeAs(NetKind kind, Net& net) {
  const auto fill = [](FourStateBit bit) {
    return static_cast<std::int64_t>(bit);
  };
  const auto level = [](StrengthLevel at) {
    return static_cast<std::int64_t>(at);
  };
  switch (kind) {
    case NetKind::kWire:
      net.InitializeTriState(
          fill(FourStateBit::kHighImpedance),
          level(StrengthLevel::kHighImpedance));
      break;
    case NetKind::kWand:
      net.InitializeWiredAnd(
          fill(FourStateBit::kHighImpedance),
          level(StrengthLevel::kHighImpedance));
      break;
    case NetKind::kWor:
      net.InitializeWiredOr(
          fill(FourStateBit::kHighImpedance),
          level(StrengthLevel::kHighImpedance));
      break;
    case NetKind::kTri0:
      net.InitializeTriState(
          fill(FourStateBit::kZero), level(StrengthLevel::kPull));
      break;
    case NetKind::kTrireg:
      net.InitializeRetaining(
          fill(FourStateBit::kUnknown), level(StrengthLevel::kMedium));
      break;
  }
}

// The levels a driver giving its two values at different strengths takes each
// of them at; high impedance it may take for one of them but not both (LRM
// 28.11).
constexpr std::array<StrengthLevel, 4> kEitherStrengths{
    StrengthLevel::kStrong, StrengthLevel::kPull, StrengthLevel::kWeak,
    StrengthLevel::kHighImpedance};

// Two nets of one kind joined over some of their positions, the drivers
// attached to either, and what the definition says each shows. Each driver
// gives a value of one of a few widths, which is the part of its net it
// drives.
class Harness {
 public:
  Harness(NetKind kind, std::uint32_t seed, bool strengths_differ)
      : kind_(kind), strengths_differ_(strengths_differ), random_(seed) {
    own_.fill(OwnContributionOf(kind));
    InitializeAs(kind, net_);
    InitializeAs(kind, other_);
  }

  // Drivers of random parts of either net, the two nets joined once half of
  // them have attached, so the join meets physical nets that already carry
  // contributions and cuts them where its positions end.
  void AttachRandomDrivers(std::size_t count) {
    for (std::size_t i = 0; i < count; ++i) {
      if (i == count / 2) {
        net_.Join(
            &other_, kJoinedHere, kJoinedThere, kJoinedCount, kJoinedHere,
            kJoinedCount, kJoinedThere, kJoinedCount, lyra::test::kWrittenAt);
      }
      const bool on_other = random_() % 3U == 0;
      switch (random_() % 4U) {
        case 0:
          AttachTo<1>(on_other);
          break;
        case 1:
          AttachTo<20>(on_other);
          break;
        case 2:
          AttachTo<90>(on_other);
          break;
        default:
          AttachWholeTo(on_other);
          break;
      }
    }
    run_.EndResolution();
  }

  // Each driver in turn gives a random value, and after each the net shows
  // what the definition says.
  void DriveAndCheck(std::size_t writes) {
    for (std::size_t i = 0; i < writes; ++i) {
      const std::size_t which = random_() % writers_.size();
      writers_[which]();
      Check(std::format("after write {} by driver {}", i, which));
      if (i == writes / 3) Force();
      if (i == 2 * writes / 3) Release();
    }
  }

 private:
  template <std::size_t W>
  void AttachTo(bool on_other) {
    if (on_other) {
      Attach<W>(other_, PhysicalOfOther);
    } else {
      Attach<W>(net_, PhysicalOfBus);
    }
  }

  void AttachWholeTo(bool on_other) {
    if (on_other) {
      AttachWhole(other_, PhysicalOfOther);
    } else {
      AttachWhole(net_, PhysicalOfBus);
    }
  }

  // A driver of the whole of `net`, giving a value of its own type.
  template <std::size_t N>
  void AttachWhole(
      ResolvedNet<lyra::value::LogicVector<N>>& net,
      std::uint32_t (*physical_of)(std::uint32_t)) {
    const DriveStrength strength = RandomStrength();
    const std::size_t index = ModelDriverOf<N>(physical_of, 0, strength);
    WriteThrough<N>(
        net.AttachWholeDriver(
            static_cast<std::int64_t>(strength.strength0),
            static_cast<std::int64_t>(strength.strength1),
            lyra::test::kWrittenAt),
        index);
  }

  // States to the definition a driver of `W` positions of a net from `first`,
  // and answers which of the model's drivers it is.
  template <std::size_t W>
  auto ModelDriverOf(
      std::uint32_t (*physical_of)(std::uint32_t), std::uint32_t first,
      DriveStrength strength) -> std::size_t {
    std::vector<std::uint32_t> physical;
    for (std::uint32_t p = first; p < first + W; ++p) {
      physical.push_back(physical_of(p));
    }
    model_.push_back(
        ModelDriver{
            .physical = std::move(physical),
            .strength = strength,
            .given = std::vector<FourStateBit>(W, FourStateBit::kHighImpedance),
            .enabled = std::vector<FourStateBit>(W, FourStateBit::kOne)});
    return model_.size() - 1;
  }

  // What a driver that last gave `given` gives next: every position drawn
  // again, or about one in ten, or one in a hundred, so some gives change one
  // word of several, some a few apart, and some nothing.
  template <std::size_t W>
  auto Redrawn(
      const std::vector<FourStateBit>& given,
      FourStateBit (*draw)(std::mt19937&)) -> std::array<FourStateBit, W> {
    constexpr std::array<std::uint32_t, 3> kOneIn{1, 10, 100};
    const std::uint32_t one_in = kOneIn.at(random_() % kOneIn.size());
    std::array<FourStateBit, W> bits{};
    for (std::size_t i = 0; i < W; ++i) {
      bits.at(i) = random_() % one_in == 0 ? draw(random_) : given.at(i);
    }
    return bits;
  }

  // A writer giving random values of `W` positions through `driver`, which the
  // definition knows as the model's driver `index`.
  template <std::size_t W, typename Driver>
  void WriteThrough(Driver driver, std::size_t index) {
    writers_.push_back([this, driver, index] {
      const std::array<FourStateBit, W> bits =
          Redrawn<W>(model_[index].given, RandomBit);
      model_[index].given.assign(bits.begin(), bits.end());
      driver.Set(ValueOf(bits));
    });
  }

  template <std::size_t W, std::size_t N>
  void Attach(
      ResolvedNet<lyra::value::LogicVector<N>>& net,
      std::uint32_t (*physical_of)(std::uint32_t)) {
    const auto first = static_cast<std::uint32_t>(random_() % (N - W + 1));
    const DriveStrength strength = RandomStrength();
    const std::size_t index = ModelDriverOf<W>(physical_of, first, strength);
    if (random_() % 3U == 0) {
      auto driver =
          net.template AttachThreeStateDriver<lyra::value::LogicVector<W>>(
              static_cast<std::int64_t>(strength.strength0),
              static_cast<std::int64_t>(strength.strength1), first, first, W,
              lyra::test::kWrittenAt);
      // A gate drives nothing until it first gives, and never gives a z.
      model_[index].given.assign(W, FourStateBit::kUnknown);
      model_[index].enabled.assign(W, FourStateBit::kZero);
      writers_.push_back([this, driver, index] {
        const std::array<FourStateBit, W> bits =
            Redrawn<W>(model_[index].given, RandomGateBit);
        const std::array<FourStateBit, W> enable =
            Redrawn<W>(model_[index].enabled, RandomBit);
        model_[index].given.assign(bits.begin(), bits.end());
        model_[index].enabled.assign(enable.begin(), enable.end());
        driver.Set(ValueOf(bits), ValueOf(enable));
      });
      return;
    }
    WriteThrough<W>(
        net.template AttachPartDriver<lyra::value::LogicVector<W>>(
            static_cast<std::int64_t>(strength.strength0),
            static_cast<std::int64_t>(strength.strength1), first, first, W,
            lyra::test::kWrittenAt),
        index);
  }

  // One level for both values, or where strengths differ, each value's own,
  // which may be high impedance for one of them.
  auto RandomStrength() -> DriveStrength {
    if (!strengths_differ_) {
      return DriveBothAt(kStrengths.at(random_() % kStrengths.size()));
    }
    const StrengthLevel zero =
        kEitherStrengths.at(random_() % kEitherStrengths.size());
    const std::size_t ones = zero == StrengthLevel::kHighImpedance
                                 ? kEitherStrengths.size() - 1
                                 : kEitherStrengths.size();
    return {
        .strength0 = zero, .strength1 = kEitherStrengths.at(random_() % ones)};
  }

  void Force() {
    forced_first_ =
        static_cast<std::uint32_t>(random_() % (kWidth - kForcedCount));
    std::array<FourStateBit, kWidth> bits{};
    for (FourStateBit& bit : bits) bit = RandomBit(random_);
    forced_ = bits;
    const auto level = static_cast<std::int64_t>(TakeoverLevel::kForce);
    const std::int64_t generation = net_.BeginTakeover(
        level, forced_first_, kForcedCount, lyra::test::kWrittenAt);
    net_.DriveTakeover(
        level, generation, ValueOf(bits), lyra::test::kWrittenAt);
    Check("after a force");
  }

  void Release() {
    net_.EndTakeover(
        static_cast<std::int64_t>(TakeoverLevel::kForce), forced_first_,
        kForcedCount, lyra::test::kWrittenAt);
    forced_.reset();
    Check("after a release");
  }

  void Check(const std::string& when) {
    std::array<FourStateBit, kPhysicalCount> expected{};
    for (std::uint32_t p = 0; p < kPhysicalCount; ++p) {
      std::vector<Contribution> reaching{own_.at(p)};
      for (const ModelDriver& d : model_) {
        for (std::size_t i = 0; i < d.physical.size(); ++i) {
          if (d.physical[i] == p) {
            reaching.push_back(
                Contribution{
                    .bit = d.given[i],
                    .strength = d.strength,
                    .enable = d.enabled[i]});
          }
        }
      }
      expected.at(p) = Resolve(kind_, reaching);
    }
    // Charge takes what the drivers decided wherever one decided (LRM 6.6.4).
    if (kind_ == NetKind::kTrireg) {
      for (std::uint32_t p = 0; p < kPhysicalCount; ++p) {
        own_.at(p).bit = expected.at(p);
      }
    }
    // A force of the bus is driven with a value as wide as the bus and shows
    // it at the positions it holds (LRM 10.6.2), under every name reaching
    // them.
    if (forced_.has_value()) {
      for (std::uint32_t p = forced_first_; p < forced_first_ + kForcedCount;
           ++p) {
        expected.at(PhysicalOfBus(p)) = forced_->at(p);
      }
    }
    const Bus& shown = net_.Get();
    for (std::uint32_t p = 0; p < kWidth; ++p) {
      ASSERT_EQ(BitOf(shown, p), expected.at(PhysicalOfBus(p)))
          << "position " << p << " of the bus " << when;
    }
    const OtherBus& other_shown = other_.Get();
    for (std::uint32_t p = 0; p < kOtherWidth; ++p) {
      ASSERT_EQ(BitOf(other_shown, p), expected.at(PhysicalOfOther(p)))
          << "position " << p << " of the joined net " << when;
    }
  }

  static constexpr std::uint32_t kForcedCount = 75;

  NetKind kind_;
  bool strengths_differ_;
  std::mt19937 random_;
  lyra::runtime::Runtime run_;
  ResolvedNet<Bus> net_;
  ResolvedNet<OtherBus> other_;
  std::array<Contribution, kPhysicalCount> own_{};
  std::vector<ModelDriver> model_;
  std::vector<std::function<void()>> writers_;
  std::optional<std::array<FourStateBit, kWidth>> forced_;
  std::uint32_t forced_first_ = 0;
};

class NetResolution
    : public ::testing::TestWithParam<std::tuple<NetKind, std::uint32_t>> {};

TEST_P(NetResolution, EveryPositionIsWhatItsDriversResolveTo) {
  const auto [kind, seed] = GetParam();
  Harness harness(kind, seed, seed % 2 == 1);
  harness.AttachRandomDrivers(2 + (seed % 6));
  harness.DriveAndCheck(60);
}

INSTANTIATE_TEST_SUITE_P(
    EveryNetType, NetResolution,
    ::testing::Combine(
        ::testing::ValuesIn(kNetKinds),
        ::testing::Range<std::uint32_t>(0, 12)));

// Which kind of driver a net attaches: of part of it, of the whole of it, or a
// three-state one of part of it (LRM 28.6).
enum class DriverKind : std::uint8_t { kPart, kWhole, kThreeState };

// One driver, of the whole bus or over positions of it from two before where
// the join begins to two past where it ends, alone on them under each net type
// and at each pair of strengths it may give a 0 and a 1 at. Each value it can
// give takes each position in turn, and for a three-state driver each value of
// the enable does too (LRM 28.6). After each, every position of the bus, and of
// the other net where the two are joined, shows what the definition makes of
// the lone driver and what the net type contributes. A position one driver
// decides may be shown without resolving it, which is what this holds to the
// definition wherever that is done.
template <DriverKind Kind>
void HoldALoneDriverToTheDefinition() {
  constexpr bool kThreeState = Kind == DriverKind::kThreeState;
  constexpr std::uint32_t kFirst =
      Kind == DriverKind::kWhole ? 0 : kJoinedHere - 2;
  constexpr std::size_t kDriven =
      Kind == DriverKind::kWhole ? kWidth : kJoinedCount + 4;
  constexpr std::array<FourStateBit, 4> kValues{
      FourStateBit::kZero, FourStateBit::kOne, FourStateBit::kUnknown,
      FourStateBit::kHighImpedance};
  constexpr std::array<FourStateBit, 3> kGateValues{
      FourStateBit::kZero, FourStateBit::kOne, FourStateBit::kUnknown};
  for (const NetKind kind : kNetKinds) {
    for (const StrengthLevel zero : kEitherStrengths) {
      for (const StrengthLevel one : kEitherStrengths) {
        if (zero == StrengthLevel::kHighImpedance &&
            one == StrengthLevel::kHighImpedance) {
          continue;
        }
        for (const bool joined : {false, true}) {
          SCOPED_TRACE(
              std::format(
                  "net kind {}, strengths {} {}, {}", static_cast<int>(kind),
                  static_cast<int>(zero), static_cast<int>(one),
                  joined ? "joined" : "apart"));
          lyra::runtime::Runtime run;
          ResolvedNet<Bus> net;
          ResolvedNet<OtherBus> other;
          InitializeAs(kind, net);
          InitializeAs(kind, other);
          if (joined) {
            net.Join(
                &other, kJoinedHere, kJoinedThere, kJoinedCount, kJoinedHere,
                kJoinedCount, kJoinedThere, kJoinedCount,
                lyra::test::kWrittenAt);
          }
          using Driven = lyra::value::LogicVector<kDriven>;
          const auto strength0 = static_cast<std::int64_t>(zero);
          const auto strength1 = static_cast<std::int64_t>(one);
          std::function<void(
              const std::array<FourStateBit, kDriven>&,
              const std::array<FourStateBit, kDriven>&)>
              give;
          if constexpr (Kind == DriverKind::kWhole) {
            auto driver = net.AttachWholeDriver(
                strength0, strength1, lyra::test::kWrittenAt);
            give = [driver](const auto& bits, const auto&) {
              driver.Set(ValueOf(bits));
            };
          } else if constexpr (Kind == DriverKind::kThreeState) {
            auto driver = net.AttachThreeStateDriver<Driven>(
                strength0, strength1, kFirst, kFirst, kDriven,
                lyra::test::kWrittenAt);
            give = [driver](const auto& bits, const auto& enable) {
              driver.Set(ValueOf(bits), ValueOf(enable));
            };
          } else {
            auto driver = net.AttachPartDriver<Driven>(
                strength0, strength1, kFirst, kFirst, kDriven,
                lyra::test::kWrittenAt);
            give = [driver](const auto& bits, const auto&) {
              driver.Set(ValueOf(bits));
            };
          }
          run.EndResolution();
          std::array<Contribution, kPhysicalCount> own{};
          own.fill(OwnContributionOf(kind));
          const std::size_t values =
              kThreeState ? kGateValues.size() : kValues.size();
          const std::size_t enables = kThreeState ? kValues.size() : 1;
          for (std::size_t r = 0; r < values; ++r) {
            for (std::size_t e = 0; e < enables; ++e) {
              std::array<FourStateBit, kDriven> bits{};
              std::array<FourStateBit, kDriven> enable{};
              for (std::size_t i = 0; i < kDriven; ++i) {
                bits.at(i) = kThreeState ? kGateValues.at((i + r) % values)
                                         : kValues.at((i + r) % values);
                enable.at(i) = kThreeState ? kValues.at((i + e) % enables)
                                           : FourStateBit::kOne;
              }
              give(bits, enable);
              std::array<FourStateBit, kPhysicalCount> expected{};
              for (std::uint32_t p = 0; p < kPhysicalCount; ++p) {
                std::vector<Contribution> reaching{own.at(p)};
                for (std::uint32_t i = 0; i < kDriven; ++i) {
                  if (PhysicalOfBus(kFirst + i) == p) {
                    reaching.push_back(
                        Contribution{
                            .bit = bits.at(i),
                            .strength = {.strength0 = zero, .strength1 = one},
                            .enable = enable.at(i)});
                  }
                }
                expected.at(p) = Resolve(kind, reaching);
              }
              // Charge takes what the drivers decided (LRM 6.6.4).
              if (kind == NetKind::kTrireg) {
                for (std::uint32_t p = 0; p < kPhysicalCount; ++p) {
                  own.at(p).bit = expected.at(p);
                }
              }
              for (std::uint32_t p = 0; p < kWidth; ++p) {
                ASSERT_EQ(BitOf(net.Get(), p), expected.at(PhysicalOfBus(p)))
                    << "position " << p << " of the bus, values turned " << r
                    << ", enable turned " << e;
              }
              if (!joined) continue;
              for (std::uint32_t p = 0; p < kOtherWidth; ++p) {
                ASSERT_EQ(
                    BitOf(other.Get(), p), expected.at(PhysicalOfOther(p)))
                    << "position " << p << " of the joined net, values turned "
                    << r << ", enable turned " << e;
              }
            }
          }
        }
      }
    }
  }
}

TEST(LoneDriver, EveryPositionIsWhatADriverOfPartResolvesTo) {
  HoldALoneDriverToTheDefinition<DriverKind::kPart>();
}

TEST(LoneDriver, EveryPositionIsWhatADriverOfTheWholeResolvesTo) {
  HoldALoneDriverToTheDefinition<DriverKind::kWhole>();
}

TEST(LoneDriver, EveryPositionIsWhatAThreeStateDriverResolvesTo) {
  HoldALoneDriverToTheDefinition<DriverKind::kThreeState>();
}

// A value a driver gives at high impedance is a z (LRM 28.11), so a net's one
// driver giving its 0s there shows a z for each, and an x from high impedance
// to its 1 strength shows an x, an H (LRM 28.12.2).
TEST(NetStrength, AValueGivenAtHighImpedanceIsAZEvenFromTheOneDriver) {
  lyra::runtime::Runtime run;
  ResolvedNet<lyra::value::LogicVector<4>> net;
  net.InitializeTriState(
      static_cast<std::int64_t>(FourStateBit::kHighImpedance), 0);
  auto driver = net.AttachPartDriver<lyra::value::LogicVector<4>>(
      static_cast<std::int64_t>(StrengthLevel::kHighImpedance),
      static_cast<std::int64_t>(StrengthLevel::kStrong), 0, 0, 4,
      lyra::test::kWrittenAt);
  run.EndResolution();
  driver.Set(ValueOf(
      std::array<FourStateBit, 4>{
          FourStateBit::kZero, FourStateBit::kOne, FourStateBit::kUnknown,
          FourStateBit::kHighImpedance}));
  const std::array<FourStateBit, 4> expected{
      FourStateBit::kHighImpedance, FourStateBit::kOne, FourStateBit::kUnknown,
      FourStateBit::kHighImpedance};
  for (std::uint32_t p = 0; p < 4; ++p) {
    EXPECT_EQ(BitOf(net.Get(), p), expected.at(p)) << "position " << p;
  }
}

// A net narrower than the word its value is kept in holds no bit above its
// positions, as every integral value holds none above its width, whichever
// scalar its net type contributes.
TEST(NetStorage, ANetNarrowerThanItsWordHoldsNothingAboveItsPositions) {
  constexpr std::uint32_t kCount = 5;
  for (const FourStateBit fill :
       {FourStateBit::kHighImpedance, FourStateBit::kUnknown,
        FourStateBit::kOne}) {
    lyra::runtime::Runtime run;
    ResolvedNet<lyra::value::LogicVector<8>> net(kCount);
    net.InitializeTriState(static_cast<std::int64_t>(fill), 0);
    const lyra::value::ConstIntegralView held = net.Get().AsWords().View();
    EXPECT_EQ(held.value[0] >> kCount, 0U) << static_cast<int>(fill);
    EXPECT_EQ(held.unknown[0] >> kCount, 0U) << static_cast<int>(fill);
  }
}

// A design has a net for nearly every port of every instance, so what each
// keeps is paid at every one of them. The size is stated exactly, so that one
// more member is a choice somebody makes: a member belongs in every net only
// where nets differ in it and every net uses it.
TEST(NetStorage, ANetOfOneBitKeepsOnlyWhatEveryNetNeeds) {
  EXPECT_EQ(sizeof(ResolvedNet<lyra::value::LogicVector<1>>), 152U);
}

}  // namespace
