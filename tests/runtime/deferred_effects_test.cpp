#include "lyra/runtime/deferred_effects.hpp"

#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <memory>
#include <new>
#include <ranges>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/effect_storage.hpp"

namespace {

using lyra::runtime::ClosureBase;
using lyra::runtime::DeferredEffects;
using lyra::runtime::EffectStorage;

using Log = std::vector<int>;

// A closure laid out as the program lays out one a region keeps: made in the
// storage the effects hand out, by a placement new-expression naming them, and
// then kept there. What it captures is shared with the test, so the test sees
// whether it was ended by whether the share was let go of.
class ProgramEffect final : public ClosureBase<ProgramEffect> {
 public:
  ProgramEffect(std::shared_ptr<Log> log, int id)
      : log_(std::move(log)), id_(id) {
  }

  void operator()() {
    log_->push_back(id_);
  }

 private:
  std::shared_ptr<Log> log_;
  int id_;
};

// What a placement new-expression naming the effects does, then the commit:
// storage from them, the closure made there, and then kept by its address.
auto MakeProgramEffect(
    DeferredEffects& effects, const std::shared_ptr<Log>& log, int id)
    -> void* {
  return std::construct_at(
      static_cast<ProgramEffect*>(operator new(
          sizeof(ProgramEffect), &effects)),
      log, id);
}

void KeepProgramEffect(
    DeferredEffects& effects, const std::shared_ptr<Log>& log, int id) {
  effects.Commit(MakeProgramEffect(effects, log, id));
}

void RunAll(DeferredEffects& effects) {
  effects.Drain([](const auto&, const auto& effect) { effect(); });
}

// LRM 4.6: the effects run in the order they were kept, whether the program
// made them or the library did, and however many blocks of storage they took
// (five thousand fill several blocks); each is ended once it has run.
TEST(DeferredEffectsTest, RunsInTheOrderKeptAndEndsEachOnce) {
  auto log = std::make_shared<Log>();
  EffectStorage storage;
  DeferredEffects effects(storage);
  constexpr int kCount = 5000;
  for (int id = 0; id < kCount; ++id) {
    if (id % 2 == 0) {
      KeepProgramEffect(effects, log, id);
    } else {
      effects.Emplace([log, id] { log->push_back(id); });
    }
  }
  RunAll(effects);
  ASSERT_EQ(log->size(), static_cast<std::size_t>(kCount));
  for (int id = 0; id < kCount; ++id) {
    EXPECT_EQ(log->at(static_cast<std::size_t>(id)), id);
  }
  EXPECT_EQ(log.use_count(), 1);
  EXPECT_TRUE(effects.Empty());

  KeepProgramEffect(effects, log, kCount);
  RunAll(effects);
  EXPECT_EQ(log->back(), kCount);
  EXPECT_EQ(log.use_count(), 1);
}

// An effect never run -- the run ended first -- is ended all the same, when
// the effects holding it end, whichever turn it was to run in.
TEST(DeferredEffectsTest, EndsWhatWasNeverRun) {
  auto log = std::make_shared<Log>();
  EffectStorage storage;
  {
    DeferredEffects effects(storage);
    KeepProgramEffect(effects, log, 1);
    const std::uint64_t turn = storage.TakeTurn();
    effects.Emplace([log] { log->push_back(2); });
    effects.EmplaceInTurn(turn, [log] { log->push_back(3); });
    EXPECT_EQ(log.use_count(), 4);
  }
  EXPECT_TRUE(log->empty());
  EXPECT_EQ(log.use_count(), 1);
}

// An effect a run leaves by raising is ended on the way out, and what was not
// reached yet is ended with the effects.
TEST(DeferredEffectsTest, EndsAnEffectARunLeavesByRaising) {
  auto log = std::make_shared<Log>();
  EffectStorage storage;
  {
    DeferredEffects effects(storage);
    KeepProgramEffect(effects, log, 1);
    effects.Emplace([] { throw lyra::InternalError("leaves"); });
    KeepProgramEffect(effects, log, 3);
    EXPECT_THROW(RunAll(effects), lyra::InternalError);
    EXPECT_EQ(*log, Log{1});
    EXPECT_EQ(log.use_count(), 2);
  }
  EXPECT_EQ(log.use_count(), 1);
}

// A region's effects appended to those a pass holds come after what the pass
// already holds, each where it was made, and each is ended once.
TEST(DeferredEffectsTest, AppendsBehindWhatItHolds) {
  auto log = std::make_shared<Log>();
  EffectStorage storage;
  DeferredEffects pass(storage);
  DeferredEffects region(storage);
  KeepProgramEffect(pass, log, 1);
  for (int id = 2; id < 2000; ++id) {
    KeepProgramEffect(region, log, id);
  }
  pass.Append(region);
  EXPECT_TRUE(region.Empty());
  KeepProgramEffect(pass, log, 2000);
  RunAll(pass);
  ASSERT_EQ(log->size(), std::size_t{2000});
  for (std::size_t at = 0; at < log->size(); ++at) {
    EXPECT_EQ(log->at(at), static_cast<int>(at) + 1);
  }
  EXPECT_EQ(log.use_count(), 1);
}

// LRM 4.6: an effect kept long after its turn was taken runs where that turn
// puts it, in whatever order such effects come and whichever effects they join,
// and between two effects that share a turn the one kept first runs first. The
// ids are the order the turns were taken in.
TEST(DeferredEffectsTest, RunsEachInItsTurnHoweverLateItCame) {
  constexpr int kLate = 1000;
  // Each way the late ones come: as they went, reversed, and in strides that
  // leave many short ascending runs.
  for (const int stride : {1, kLate - 1, 7, 389}) {
    auto log = std::make_shared<Log>();
    EffectStorage storage;
    DeferredEffects pass(storage);
    DeferredEffects region(storage);
    std::vector<std::uint64_t> turns;
    int id = 0;
    std::vector<int> ids;
    for (int late = 0; late < kLate; ++late) {
      KeepProgramEffect(region, log, id++);
      KeepProgramEffect(region, log, id++);
      turns.push_back(storage.TakeTurn());
      ids.push_back(id++);
    }
    for (int at = 0; at < kLate; ++at) {
      const auto late = static_cast<std::size_t>((at * stride) % kLate);
      DeferredEffects& kept_in = at % 2 == 0 ? pass : region;
      kept_in.EmplaceInTurn(
          turns.at(late), [log, runs = ids.at(late)] { log->push_back(runs); });
    }
    KeepProgramEffect(region, log, id++);
    pass.Append(region);
    KeepProgramEffect(pass, log, id++);
    RunAll(pass);
    ASSERT_EQ(log->size(), static_cast<std::size_t>(id));
    for (int at = 0; at < id; ++at) {
      ASSERT_EQ(log->at(static_cast<std::size_t>(at)), at);
    }
    EXPECT_EQ(log.use_count(), 1);

    // What was put in order goes on taking effects behind it.
    KeepProgramEffect(pass, log, id);
    RunAll(pass);
    EXPECT_EQ(log->back(), id);
    EXPECT_TRUE(pass.Empty());
  }
}

// Effects an effect has run next run right behind it, in their turns among
// themselves, whichever turns the effects still to run have; those then follow
// as they stood. One with none to add changes nothing.
TEST(DeferredEffectsTest, RunsWhatAnEffectAddsRightBehindIt) {
  auto log = std::make_shared<Log>();
  EffectStorage storage;
  DeferredEffects pass(storage);
  DeferredEffects added(storage);
  const std::uint64_t before = storage.TakeTurn();
  const std::uint64_t late = storage.TakeTurn();
  KeepProgramEffect(pass, log, 1);
  pass.Emplace([log, &pass, &added] {
    log->push_back(2);
    pass.RunNext(added);
  });
  KeepProgramEffect(pass, log, 6);
  pass.EmplaceInTurn(before, [log] { log->push_back(0); });
  const std::uint64_t after = storage.TakeTurn();
  KeepProgramEffect(added, log, 5);
  added.EmplaceInTurn(late, [log] { log->push_back(3); });
  added.EmplaceInTurn(after, [log] { log->push_back(4); });
  pass.EmplaceInTurn(after, [log, &pass, &added] {
    log->push_back(7);
    pass.RunNext(added);
  });
  RunAll(pass);
  EXPECT_EQ(*log, (Log{0, 1, 2, 3, 4, 5, 6, 7}));
  EXPECT_TRUE(added.Empty());
  EXPECT_TRUE(pass.Empty());

  // The one adding them may be the last there is.
  KeepProgramEffect(added, log, 9);
  pass.Emplace([log, &pass, &added] {
    log->push_back(8);
    pass.RunNext(added);
  });
  RunAll(pass);
  EXPECT_EQ(log->back(), 9);
  EXPECT_TRUE(pass.Empty());
  EXPECT_EQ(log.use_count(), 1);
}

// An effect's bytes go back once it has ended, so the next effect of its size
// is made where it lay, whichever effects keep it: what is held follows how
// many are pending at once, never how many times they are due at.
TEST(DeferredEffectsTest, MakesTheNextEffectWhereAnEndedOneLay) {
  auto log = std::make_shared<Log>();
  EffectStorage storage;
  DeferredEffects first(storage);
  DeferredEffects second(storage);
  void* const made = MakeProgramEffect(first, log, 1);
  first.Commit(made);
  RunAll(first);
  void* const again = MakeProgramEffect(second, log, 2);
  second.Commit(again);
  EXPECT_EQ(again, made);
  RunAll(second);
  EXPECT_EQ(*log, (Log{1, 2}));
  EXPECT_EQ(log.use_count(), 1);
}

// A closure of a chosen size and alignment, which checks its bytes as it runs.
template <std::size_t kBytes, std::size_t kAlignment>
class ProgramEffectOf final
    : public ClosureBase<ProgramEffectOf<kBytes, kAlignment>> {
 public:
  ProgramEffectOf(std::shared_ptr<Log> log, int id)
      : log_(std::move(log)), id_(id) {
    values_.fill(static_cast<unsigned char>(id));
  }

  // Logs its id where every byte it was made with still stands.
  void operator()() {
    const bool intact =
        std::ranges::all_of(values_, [this](unsigned char value) {
          return value == static_cast<unsigned char>(id_);
        });
    log_->push_back(intact ? id_ : -1);
  }

 private:
  std::shared_ptr<Log> log_;
  int id_;
  alignas(kAlignment) std::array<unsigned char, kBytes> values_{};
};

template <std::size_t kBytes, std::size_t kAlignment>
void KeepProgramEffectOf(
    DeferredEffects& effects, const std::shared_ptr<Log>& log, int id) {
  using Effect = ProgramEffectOf<kBytes, kAlignment>;
  void* const made = operator new(
      sizeof(Effect), std::align_val_t{alignof(Effect)}, &effects);
  EXPECT_EQ(std::bit_cast<std::uintptr_t>(made) % alignof(Effect), 0U);
  effects.Commit(std::construct_at(static_cast<Effect*>(made), log, id));
}

// An effect of any size and alignment is made at its alignment and keeps its
// bytes to itself while others are pending, in bytes earlier effects gave back
// as in new ones.
TEST(DeferredEffectsTest, KeepsAnEffectOfAnySizeAndAlignment) {
  auto log = std::make_shared<Log>();
  EffectStorage storage;
  DeferredEffects effects(storage);
  constexpr int kRounds = 3;
  constexpr int kEach = 20;
  int id = 0;
  for (int round = 0; round < kRounds; ++round) {
    for (int each = 0; each < kEach; ++each) {
      KeepProgramEffectOf<1, 16>(effects, log, id++);
      KeepProgramEffectOf<40, 64>(effects, log, id++);
      KeepProgramEffectOf<900, 16>(effects, log, id++);
      KeepProgramEffectOf<4000, 16>(effects, log, id++);
      KeepProgramEffectOf<4000, 128>(effects, log, id++);
    }
    RunAll(effects);
  }
  EXPECT_TRUE(std::ranges::equal(*log, std::views::iota(0, id)));
  EXPECT_EQ(log.use_count(), 1);
}

// An effect taken rather than committed is held by whoever takes it, which
// runs it as it chooses and ends it once it ends itself, whether or not it ran.
TEST(DeferredEffectsTest, EndsATakenEffectWithItsHolder) {
  auto log = std::make_shared<Log>();
  EffectStorage storage;
  DeferredEffects effects(storage);
  {
    auto ran = effects.Take(MakeProgramEffect(effects, log, 1));
    ran.Call();
    auto unrun = effects.Take(MakeProgramEffect(effects, log, 2));
    EXPECT_EQ(log.use_count(), 3);
  }
  EXPECT_TRUE(effects.Empty());
  EXPECT_EQ(*log, Log{1});
  EXPECT_EQ(log.use_count(), 1);
}

}  // namespace
