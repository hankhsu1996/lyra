#pragma once

#include <bit>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>

namespace lyra::runtime {

// A seed the design states: the argument of `$urandom(seed)` (LRM 18.13.1) or
// of `srandom` (LRM 18.13.3), both of which the standard types as `int`.
struct RandomSeed {
  std::uint32_t value;
};

// A generator's start, split off its creator's as one word, as Java's
// `SplittableRandom` splits one off as a `long`: what something holds where its
// generator is made only once it first draws, which most of the static
// processes of a design never do.
struct SplitSeed {
  std::uint64_t value;
};

// The generator a randomization system call draws from. A process has one (LRM
// 18.14.2), and so does code that runs on no thread -- the static
// initialization of a container (LRM 18.14.1), a deferred body. No two share
// one, which is what makes the values each observes independent of the order
// the rest run in.
//
// The standard fixes nothing about the algorithm, and what it does fix decides
// one: every thread and every class object has a generator, each started from a
// value drawn out of the one that created it (LRM 18.14.1), so there are as
// many of them as a testbench has objects and each is made by another. That is
// the splittable generator, and this is the L64X128 member of the LXM family
// (Steele and Vigna, "LXM: better splittable pseudorandom number generators",
// 2021): a linear congruential state and a xoroshiro128 state stepped side by
// side, their sum mixed into each output, with the congruential addend chosen
// per generator so that two generators walk different cycles and not two
// stretches of one.
class DrawRng {
 public:
  // The generator a stated seed names. The same seed names the same generator
  // every time, which is what makes it replay (LRM 18.13.1). The seed is
  // spread over the whole state by mixers unlike the generator's own step, so
  // that neighbouring seeds name unrelated generators.
  explicit DrawRng(RandomSeed seed) : DrawRng(SpreadOver(Spread(seed))) {
  }

  // The generator a split seed starts, spread over the whole state the same
  // way.
  explicit DrawRng(SplitSeed seed) : DrawRng(SpreadOver(seed.value)) {
  }

  // The width is the standard's rather than this generator's: `$urandom`
  // returns 32 unsigned bits whatever engine produced them (LRM 18.13.1). They
  // are the high half of a step.
  [[nodiscard]] auto NextValue() -> std::uint32_t {
    return static_cast<std::uint32_t>(Step() >> 32U);
  }

  // The hierarchical-seeding step (LRM 18.14.1): the generator of something
  // this one's owner creates. It takes its whole state from here, four steps
  // of it, so that as many distinct generators can be made as the state has
  // values and not as a 32-bit seed has.
  [[nodiscard]] auto Split() -> DrawRng {
    const std::uint64_t addend = (Step() << 1U) | 1U;
    const std::uint64_t congruential = Step();
    const std::uint64_t xor_low = Step();
    const std::uint64_t xor_high = Step();
    return DrawRng{addend, congruential, xor_low, xor_high};
  }

  // The same step, handing over one word, from which the generator is made
  // where it is first drawn from. It takes one step of this one's state.
  [[nodiscard]] auto SplitToSeed() -> SplitSeed {
    return SplitSeed{Step()};
  }

  // Steps as `SplitToSeed` does and hands over nothing, as a standard engine's
  // `discard` steps past values nobody reads: the seed of something created
  // that can never draw.
  void DiscardSplitSeed() {
    Step();
  }

  // The generator of the next piece of work this one's owner hands over to run
  // where no thread runs it, which steps nothing a draw steps: handing work
  // over is no draw and creates no thread, so it may not move what the owner
  // draws next (LRM 18.14). It is made from the state and from how many have
  // been handed over since the generator was last set, spread by mixers unlike
  // its own step, as a stated seed is, so that two of them, and the owner's
  // own later draws, are unrelated; and setting the generator -- a seed, a
  // state text, a split -- starts the count again, so one seed decides what
  // is handed over after it as it decides what is drawn (LRM 18.14.1).
  [[nodiscard]] auto HandOff() -> DrawRng {
    const std::uint64_t spread = MixMurmur(handed_off_++ ^ kSilverRatio);
    return DrawRng{
        MixMurmur(addend_ ^ spread) | 1U, MixStafford(congruential_ ^ spread),
        MixStafford(xor_low_ ^ spread ^ kGoldenRatio),
        MixLea(xor_high_ ^ spread)};
  }

  void Reseed(RandomSeed seed) {
    *this = DrawRng{seed};
  }

  // What `get_randstate` answers (LRM 18.13.4), a text whose length and format
  // the standard leaves to the implementation: the four words of the state in
  // decimal, separated by single spaces.
  [[nodiscard]] auto StateText() const -> std::string;

  // The generator a state text names, for `set_randstate` (LRM 18.13.5). Only
  // a text that writes a state this generator can be in names one; the
  // standard leaves any other undefined, and here it names none.
  [[nodiscard]] static auto FromStateText(std::string_view text)
      -> std::optional<DrawRng>;

 private:
  friend class RunSeed;

  static constexpr std::uint64_t kGoldenRatio = 0x9e3779b97f4a7c15ULL;
  static constexpr std::uint64_t kSilverRatio = 0x6a09e667f3bcc909ULL;
  static constexpr std::uint64_t kMultiplier = 0xd1342543de82ef95ULL;

  static auto Spread(RandomSeed seed) -> std::uint64_t {
    return std::uint64_t{seed.value} ^ kSilverRatio;
  }

  // The generator whose state is spread from `word` by mixers unlike the step.
  static auto SpreadOver(std::uint64_t word) -> DrawRng {
    return DrawRng{
        MixMurmur(word) | 1U, 1, MixStafford(word),
        MixStafford(word + kGoldenRatio)};
  }

  DrawRng(
      std::uint64_t addend, std::uint64_t congruential, std::uint64_t xor_low,
      std::uint64_t xor_high)
      : addend_(addend),
        congruential_(congruential),
        xor_low_(xor_low),
        xor_high_(xor_high) {
    // The xoroshiro half never leaves the all-zero state.
    if ((xor_low_ | xor_high_) == 0) {
      xor_low_ = MixStafford(congruential_ + kGoldenRatio);
      xor_high_ = MixStafford(congruential_ + (2 * kGoldenRatio));
    }
  }

  static auto MixMurmur(std::uint64_t value) -> std::uint64_t {
    value = (value ^ (value >> 33U)) * 0xff51afd7ed558ccdULL;
    value = (value ^ (value >> 33U)) * 0xc4ceb9fe1a85ec53ULL;
    return value ^ (value >> 33U);
  }

  static auto MixStafford(std::uint64_t value) -> std::uint64_t {
    value = (value ^ (value >> 30U)) * 0xbf58476d1ce4e5b9ULL;
    value = (value ^ (value >> 27U)) * 0x94d049bb133111ebULL;
    return value ^ (value >> 31U);
  }

  static auto MixLea(std::uint64_t value) -> std::uint64_t {
    value = (value ^ (value >> 32U)) * 0xdaba0b6eb09322e3ULL;
    value = (value ^ (value >> 32U)) * 0xdaba0b6eb09322e3ULL;
    return value ^ (value >> 32U);
  }

  auto Step() -> std::uint64_t {
    const std::uint64_t result = MixLea(congruential_ + xor_low_);
    congruential_ = (kMultiplier * congruential_) + addend_;
    std::uint64_t low = xor_low_;
    std::uint64_t high = xor_high_;
    high ^= low;
    low = std::rotl(low, 24) ^ high ^ (high << 16U);
    high = std::rotl(high, 37);
    xor_low_ = low;
    xor_high_ = high;
    return result;
  }

  std::uint64_t addend_;
  std::uint64_t congruential_;
  std::uint64_t xor_low_;
  std::uint64_t xor_high_;
  std::uint64_t handed_off_ = 0;
};

// The one number every random sequence the design does not seed begins from:
// the default seed of LRM 18.14.1, whose value the standard leaves to the
// implementation, and the start of `$random` with no seed (LRM 20.14.1).
//
// A testbench often hands one number both to the run and to `srandom`, so every
// seed of the run but the default is mixed, and names another generator than a
// stated seed of that number does: the threads a process creates after such an
// `srandom` would otherwise draw what every container's first ones draw.
class RunSeed {
 public:
  // The seed of a run that is given none.
  static constexpr std::uint32_t kDefault = 1;

  explicit RunSeed(std::uint64_t value)
      : departure_(DrawRng::MixMurmur(value ^ kDefault)) {
  }

  // The generator every container's initialization generator starts as.
  [[nodiscard]] auto InitializationGenerator() const -> DrawRng {
    return DrawRng::SpreadOver(
        DrawRng::Spread(RandomSeed{kDefault}) ^ departure_);
  }

  // Where the stream of every `$random` called with no seed starts. The
  // default's is zero, which the algorithm itself replaces with its own
  // constant (LRM Annex N).
  [[nodiscard]] auto UnseededRandomStart() const -> std::int32_t {
    return static_cast<std::int32_t>(departure_);
  }

 private:
  // How far this seed's starts are from the default's, none for the default.
  std::uint64_t departure_;
};

// LRM 18.14.1: what the static processes and static initializers of one module,
// interface, or program instance, or of one package, are started from. The
// language can neither seed it nor read its state, so the only thing observable
// about it is the generators it hands out, in order. Every container's starts
// from the seed of the run, which is what keeps two instances of one module
// drawing alike and keeps a change elsewhere in the design from moving what
// either of them sees.
class InitializationRng {
 public:
  explicit InitializationRng(RunSeed seed)
      : source_(seed.InitializationGenerator()) {
  }

  [[nodiscard]] auto Split() -> DrawRng {
    return source_.Split();
  }
  [[nodiscard]] auto SplitToSeed() -> SplitSeed {
    return source_.SplitToSeed();
  }

  // Skips the seed of a static process that can never draw, which still holds
  // its place among the ones handed out, so what every later one is handed
  // does not depend on whether a process before it draws.
  void DiscardSplitSeed() {
    source_.DiscardSplitSeed();
  }

 private:
  DrawRng source_;
};

// Uniform 64 bits from `rng`.
[[nodiscard]] auto NextWord(DrawRng& rng) -> std::uint64_t;

// A uniform draw in [0, `span`) from `rng`, for a span of 1 to 2^32.
[[nodiscard]] auto DrawBelow(DrawRng& rng, std::uint64_t span) -> std::uint64_t;

}  // namespace lyra::runtime
