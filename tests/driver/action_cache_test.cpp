#include "lyra/driver/action_cache.hpp"

#include <algorithm>
#include <array>
#include <chrono>
#include <csignal>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <future>
#include <gtest/gtest.h>
#include <ios>
#include <iterator>
#include <memory>
#include <optional>
#include <pwd.h>
#include <string>
#include <string_view>
#include <sys/resource.h>
#include <thread>
#include <unistd.h>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"

namespace {

using lyra::driver::Action;
using lyra::driver::ActionCache;
using lyra::driver::ActionResult;
using lyra::driver::CacheMode;

// Two threads of one build ask for the same action, and the step of the one
// performing it throws. The throw reaches that thread, and the other, which
// was waiting on what the action came to, performs it itself rather than
// waiting on a result nobody is going to produce. The waiting thread is given
// a bounded time to finish, so a regression fails here instead of hanging the
// suite; the short pause before the throw decides only whether the second
// thread is already waiting when it comes, never whether it may finish.
TEST(ActionCache, AStepThatThrowsReleasesWhoeverWaitsOnIt) {
  const auto scratch =
      std::filesystem::path(::testing::TempDir()) / "action_cache_throw";
  std::filesystem::remove_all(scratch);
  // Shared with the second thread, which outlives this test if it never
  // returns.
  const auto cache = std::make_shared<ActionCache>(
      scratch / "store", scratch, CacheMode::kUse);
  const Action action("throw once");

  std::promise<void> claimed;
  std::promise<void> asked;
  std::promise<lyra::diag::Result<ActionResult>> answered;
  auto answer = answered.get_future();
  std::thread second([cache, action,
                      claimed_once = claimed.get_future().share(), &asked,
                      answered = std::move(answered)]() mutable {
    claimed_once.wait();
    asked.set_value();
    answered.set_value(
        cache->Execute(action, [](const std::filesystem::path& output) {
          std::ofstream(output) << "performed by the second thread\n";
          return lyra::diag::Result<void>{};
        }));
  });

  bool thrown = false;
  try {
    const auto answered_first = cache->Execute(
        action, [&](const std::filesystem::path&) -> lyra::diag::Result<void> {
          claimed.set_value();
          asked.get_future().wait();
          std::this_thread::sleep_for(std::chrono::milliseconds(50));
          throw lyra::InternalError("the step failed");
        });
    ADD_FAILURE() << "the thread performing the action was answered ("
                  << answered_first.has_value()
                  << ") rather than reached by its step's throw";
  } catch (const lyra::InternalError&) {
    thrown = true;
  }
  EXPECT_TRUE(thrown);

  if (answer.wait_for(std::chrono::seconds(10)) != std::future_status::ready) {
    second.detach();
    FAIL() << "the thread waiting on the action never returned";
  }
  second.join();
  const auto result = answer.get();
  ASSERT_TRUE(result.has_value()) << result.error().message;
  EXPECT_TRUE(result->performed)
      << "the waiting thread was handed a result nobody produced";
}

// A result is found only while the store still keeps the output it names, and
// never by a build told to take nothing kept; the bytes it names are found by
// their digest alone.
TEST(ActionCache, AKeptResultIsFoundOnlyWhileItsOutputIsKept) {
  const auto scratch =
      std::filesystem::path(::testing::TempDir()) / "action_cache_find";
  std::filesystem::remove_all(scratch);
  ActionCache cache(scratch / "store", scratch, CacheMode::kUse);
  const Action action("keep a record");
  EXPECT_FALSE(cache.Find(action).has_value());

  const auto kept =
      cache.Execute(action, [](const std::filesystem::path& output) {
        std::ofstream(output) << "the record";
        return lyra::diag::Result<void>{};
      });
  ASSERT_TRUE(kept.has_value()) << kept.error().message;

  const std::optional<ActionResult> found = cache.Find(action);
  ASSERT_TRUE(found.has_value());
  EXPECT_FALSE(found->performed);
  EXPECT_EQ(found->digest, kept->digest);
  EXPECT_TRUE(cache.Content(kept->digest).has_value());

  for (const CacheMode taking_nothing :
       {CacheMode::kRebuild, CacheMode::kVerify}) {
    ActionCache building_anew(scratch / "store", scratch, taking_nothing);
    EXPECT_FALSE(building_anew.Find(action).has_value());
  }

  std::filesystem::remove(found->path);
  EXPECT_FALSE(cache.Find(action).has_value());
  EXPECT_FALSE(cache.Content(kept->digest).has_value());
}

// A build verifying what was kept performs every action it asks for, and stops
// where what it makes is other than what was kept for the same action: the
// step read something the action does not name, or made other bytes from the
// same inputs. An action nothing was kept for, or one making what was kept, is
// performed and answered as in any build. One stating that it makes other bytes
// each time is answered with what was kept, so what is made from it is compared
// over the same input.
TEST(ActionCache, AVerifyingBuildStopsWhereAStepMakesOtherThanWasKept) {
  const auto scratch =
      std::filesystem::path(::testing::TempDir()) / "action_cache_verify";
  std::filesystem::remove_all(scratch);
  const auto writing = [](std::string bytes) {
    return [bytes = std::move(bytes)](const std::filesystem::path& output) {
      std::ofstream(output) << bytes;
      return lyra::diag::Result<void>{};
    };
  };
  const Action action("read what the action does not name");
  ActionCache taking(scratch / "store", scratch, CacheMode::kUse);
  ASSERT_TRUE(taking.Execute(action, writing("as first read")).has_value());

  ActionCache verifying(scratch / "store", scratch, CacheMode::kVerify);
  const auto same = verifying.Execute(action, writing("as first read"));
  ASSERT_TRUE(same.has_value()) << same.error().message;
  EXPECT_TRUE(same->performed);
  const auto never_kept =
      verifying.Execute(Action("kept nowhere"), writing("anything"));
  ASSERT_TRUE(never_kept.has_value()) << never_kept.error().message;
  EXPECT_TRUE(never_kept->performed);
  Action varying("write out the tool's own memory");
  varying.DeclareOutputNotReproducible();
  const auto stood = taking.Execute(varying, writing("as it stood"));
  ASSERT_TRUE(stood.has_value()) << stood.error().message;
  const auto taken = verifying.Execute(varying, writing("as it stands now"));
  ASSERT_TRUE(taken.has_value()) << taken.error().message;
  EXPECT_FALSE(taken->performed);
  EXPECT_EQ(taken->digest, stood->digest);

  ActionCache verifying_again(scratch / "store", scratch, CacheMode::kVerify);
  try {
    const auto made =
        verifying_again.Execute(action, writing("as the file reads now"));
    ADD_FAILURE() << "a step making other bytes than were kept was answered ("
                  << made.has_value() << ")";
  } catch (const lyra::InternalError& error) {
    EXPECT_NE(
        std::string(error.what()).find("read what the action does not name"),
        std::string::npos)
        << error.what();
  }
}

// The home the password database records for the user running this test, where
// it records one as an absolute path.
auto RegisteredHome() -> std::optional<std::filesystem::path> {
  std::array<char, 4096> buffer{};
  passwd entry{};
  passwd* found = nullptr;
  if (getpwuid_r(getuid(), &entry, buffer.data(), buffer.size(), &found) != 0 ||
      found == nullptr || found->pw_dir == nullptr) {
    return std::nullopt;
  }
  std::filesystem::path home(found->pw_dir);
  if (!home.is_absolute()) {
    return std::nullopt;
  }
  return home;
}

// The value `name` has in this process's environment, so a test that changes it
// can put it back.
auto EnvironmentValue(const char* name) -> std::optional<std::string> {
  const char* value = std::getenv(name);
  return value == nullptr ? std::nullopt : std::optional<std::string>(value);
}

void Restore(const char* name, const std::optional<std::string>& value) {
  if (value) {
    setenv(name, value->c_str(), 1);
  } else {
    unsetenv(name);
  }
}

// An action running the host's compiler or linker is another action once a
// variable that program reads is set, set otherwise, or set to nothing, which
// GCC tells apart from unset, and the same one whatever else the environment
// holds.
TEST(ActionCache, AHostToolIsNamedWithTheEnvironmentItReads) {
  const auto digest = [] {
    Action action("compile");
    action.InputHostTool("compiler", "/usr/bin/env");
    return action.Digest();
  };
  for (const char* const variable :
       {"CPATH", "C_INCLUDE_PATH", "CPLUS_INCLUDE_PATH", "LIBRARY_PATH",
        "COMPILER_PATH", "GCC_EXEC_PREFIX", "SOURCE_DATE_EPOCH",
        "CCC_OVERRIDE_OPTIONS", "LD_RUN_PATH", "GNUTARGET"}) {
    const std::optional<std::string> before = EnvironmentValue(variable);
    unsetenv(variable);
    const auto unset = digest();
    setenv(variable, "", 1);
    const auto empty = digest();
    setenv(variable, "/one", 1);
    const auto one = digest();
    setenv(variable, "/other", 1);
    const auto other = digest();
    Restore(variable, before);
    EXPECT_NE(unset, empty) << variable;
    EXPECT_NE(empty, one) << variable;
    EXPECT_NE(one, other) << variable;
  }
  const auto before = digest();
  setenv("LYRA_TEST_READ_BY_NO_TOOL", "1", 1);
  const auto after = digest();
  unsetenv("LYRA_TEST_READ_BY_NO_TOOL");
  EXPECT_EQ(before, after);
}

// The store is the user's: under the cache directory the environment names,
// and otherwise under the user's home -- HOME where it is an absolute path, and
// where it is not, the home the password database records for the user, which
// is how LLVM, ccache and Rust find one. A relative path would name a
// different directory from every working directory, so it names none.
TEST(ActionCache, TheStoreIsUnderTheUsersHomeWhereverItIsFound) {
  const std::optional<std::string> cache_home =
      EnvironmentValue("XDG_CACHE_HOME");
  const std::optional<std::string> home = EnvironmentValue("HOME");
  const std::optional<std::filesystem::path> registered = RegisteredHome();
  const std::optional<std::filesystem::path> under_registered =
      registered ? std::optional(*registered / ".cache" / "lyra")
                 : std::nullopt;
  const auto located = [] { return lyra::driver::LocateStore(std::nullopt); };

  setenv("XDG_CACHE_HOME", "/given/cache", 1);
  setenv("HOME", "/given/home", 1);
  const auto from_cache_home = located();
  setenv("XDG_CACHE_HOME", "relative/cache", 1);
  const auto past_a_relative_cache_home = located();
  unsetenv("XDG_CACHE_HOME");
  const auto from_home = located();
  setenv("HOME", "relative/home", 1);
  const auto past_a_relative_home = located();
  unsetenv("HOME");
  const auto with_no_home_stated = located();
  const auto named = lyra::driver::LocateStore("/named/store");
  const auto named_from_here = lyra::driver::LocateStore("named/store");
  Restore("XDG_CACHE_HOME", cache_home);
  Restore("HOME", home);

  EXPECT_EQ(from_cache_home, std::filesystem::path("/given/cache/lyra"));
  EXPECT_EQ(
      past_a_relative_cache_home,
      std::filesystem::path("/given/home/.cache/lyra"));
  EXPECT_EQ(from_home, std::filesystem::path("/given/home/.cache/lyra"));
  EXPECT_EQ(past_a_relative_home, under_registered);
  EXPECT_EQ(with_no_home_stated, under_registered);
  EXPECT_EQ(named, std::filesystem::path("/named/store"));
  EXPECT_EQ(named_from_here, std::filesystem::current_path() / "named/store");
}

// A command that keeps what it builds opens the store first, making it where
// it is missing. A store that cannot be made, or that no cache directory names,
// is refused, and the refusal says how to name one, as a build cache refuses
// to go on without its directory. Clearing a store that is not there makes
// nothing and removes nothing, and clearing one nothing located is refused the
// same way.
TEST(ActionCache, AStoreIsOpenedOrRefused) {
  const auto dir =
      std::filesystem::path(::testing::TempDir()) / "action_cache_open";
  std::filesystem::remove_all(dir);
  std::filesystem::create_directories(dir);
  const auto a_file = dir / "a_file";
  std::ofstream(a_file) << "held\n";

  const auto missing = dir / "made" / "on" / "the" / "way";
  const auto opened = lyra::driver::OpenStore(missing);
  ASSERT_TRUE(opened.has_value()) << opened.error().message;
  EXPECT_EQ(*opened, missing);
  EXPECT_TRUE(std::filesystem::is_directory(missing));

  const auto names_cache_dir = [](const lyra::diag::Diagnostic& refusal) {
    return std::ranges::any_of(refusal.notes, [](const auto& note) {
      return note.message.find("--cache-dir") != std::string::npos;
    });
  };
  const auto under_a_file = a_file / "store";
  const auto unmade = lyra::driver::OpenStore(under_a_file);
  ASSERT_FALSE(unmade.has_value()) << "a store under a regular file was made";
  EXPECT_NE(
      unmade.error().message.find(under_a_file.string()), std::string::npos)
      << unmade.error().message;
  EXPECT_TRUE(names_cache_dir(unmade.error()));

  const auto unnamed = lyra::driver::OpenStore(std::nullopt);
  ASSERT_FALSE(unnamed.has_value()) << "a store no directory names was opened";
  EXPECT_TRUE(names_cache_dir(unnamed.error()));

  const auto never_made = dir / "never" / "made";
  const auto cleared = lyra::driver::ClearStore(never_made);
  ASSERT_TRUE(cleared.has_value()) << cleared.error().message;
  EXPECT_EQ(*cleared, 0U);
  EXPECT_FALSE(std::filesystem::exists(dir / "never"))
      << "clearing a store that is not there made it";
  const auto clearing_unnamed = lyra::driver::ClearStore(std::nullopt);
  ASSERT_FALSE(clearing_unnamed.has_value())
      << "a store nothing located was cleared";
  EXPECT_TRUE(names_cache_dir(clearing_unnamed.error()));
}

// A store that is there but takes no writes -- made once under another owner,
// or restored read-only -- would keep nothing, as a store that cannot be made
// would, so it is refused the same way. No permission stops the superuser, so
// there the case says nothing.
TEST(ActionCache, AStoreItCannotWriteInIsRefused) {
  if (geteuid() == 0) {
    GTEST_SKIP() << "the superuser writes whatever the permissions say";
  }
  const auto store =
      std::filesystem::path(::testing::TempDir()) / "action_cache_read_only";
  std::filesystem::remove_all(store);
  ASSERT_TRUE(lyra::driver::OpenStore(store).has_value());
  const auto set_writable = [&](bool writable) {
    const auto perms = writable ? std::filesystem::perms::owner_all
                                : std::filesystem::perms::owner_read |
                                      std::filesystem::perms::owner_exec;
    for (const auto& entry : std::filesystem::directory_iterator(store)) {
      std::filesystem::permissions(
          entry.path(), perms, std::filesystem::perm_options::replace);
    }
    std::filesystem::permissions(
        store, perms, std::filesystem::perm_options::replace);
  };

  set_writable(false);
  const auto opened = lyra::driver::OpenStore(store);
  set_writable(true);

  ASSERT_FALSE(opened.has_value()) << "a store that takes no writes was opened";
  EXPECT_NE(opened.error().message.find(store.string()), std::string::npos)
      << opened.error().message;
}

// An action whose result the store would not take is answered all the same,
// from where its step wrote it, and says that the store does not hold it, so
// nothing recorded later names a result the next build cannot find.
TEST(ActionCache, AResultTheStoreRefusedIsAnsweredButNotStored) {
  const auto scratch =
      std::filesystem::path(::testing::TempDir()) / "action_cache_refused";
  std::filesystem::remove_all(scratch);
  const auto store = scratch / "store";
  ActionCache cache(store, scratch, CacheMode::kUse);
  const auto writing = [](const std::filesystem::path& output) {
    std::ofstream(output) << "the record";
    return lyra::diag::Result<void>{};
  };
  const auto stored = cache.Execute(Action("stored"), writing);
  ASSERT_TRUE(stored.has_value()) << stored.error().message;
  EXPECT_TRUE(cache.Keeps(*stored));

  // A file where the store keeps its action entries refuses every write
  // there, whoever runs the build, while the bytes themselves are kept.
  std::filesystem::remove_all(store / "ac");
  std::ofstream(store / "ac") << "not a directory";
  const auto refused = cache.Execute(Action("refused"), writing);
  ASSERT_TRUE(refused.has_value()) << refused.error().message;
  EXPECT_FALSE(cache.Keeps(*refused));
  EXPECT_TRUE(std::filesystem::is_regular_file(refused->path));
  EXPECT_FALSE(cache.Find(Action("refused")).has_value());
}

// An output whose bytes in the store are no longer those it was kept under --
// a disk that filled or lost power leaves a file of zeros or a shorter one --
// is a miss, so the step is performed again, and what it makes replaces the
// damaged bytes for every build after. A build as though nothing were kept
// replaces them as well.
TEST(ActionCache, ADamagedOutputIsMadeAgainAndReplaced) {
  constexpr std::string_view kMade = "the bytes the step makes";
  const auto damage = [](const std::filesystem::path& file,
                         std::string_view bytes) {
    std::ofstream(file, std::ios::binary) << bytes;
  };
  const std::string zeros(kMade.size(), '\0');
  std::string one_byte(kMade);
  one_byte.front() = 'T';
  for (const std::string_view damaged :
       {std::string_view(zeros), std::string_view(one_byte), std::string_view(),
        kMade.substr(0, 4)}) {
    for (const CacheMode mode : {CacheMode::kUse, CacheMode::kRebuild}) {
      const auto scratch =
          std::filesystem::path(::testing::TempDir()) / "action_cache_damage";
      std::filesystem::remove_all(scratch);
      const auto step = [&](const std::filesystem::path& output) {
        std::ofstream(output, std::ios::binary) << kMade;
        return lyra::diag::Result<void>{};
      };
      const Action action("make the bytes");
      const auto kept = ActionCache(scratch / "store", scratch, CacheMode::kUse)
                            .Execute(action, step);
      ASSERT_TRUE(kept.has_value()) << kept.error().message;
      damage(kept->path, damaged);

      ActionCache next(scratch / "store", scratch, mode);
      EXPECT_FALSE(next.Find(action).has_value());
      EXPECT_FALSE(next.Content(kept->digest).has_value());
      const auto made = next.Execute(action, step);
      ASSERT_TRUE(made.has_value()) << made.error().message;
      EXPECT_TRUE(made->performed);

      ActionCache after(scratch / "store", scratch, CacheMode::kUse);
      const auto found = after.Find(action);
      ASSERT_TRUE(found.has_value()) << "the damaged bytes were not replaced";
      std::ifstream in(found->path, std::ios::binary);
      const std::string bytes(std::istreambuf_iterator<char>(in), {});
      EXPECT_EQ(bytes, kMade);
    }
  }
}

// A build may read an output long after it was handed it, when it links, so
// what a running build was handed goes on counting as used for as long as the
// build performs actions, however small the store.
TEST(ActionCache, WhatARunningBuildWasHandedStaysInUse) {
  using std::chrono::hours;
  constexpr std::uintmax_t kOverTheStoresSize = std::uintmax_t{12} << 30;
  const auto scratch =
      std::filesystem::path(::testing::TempDir()) / "action_cache_long";
  std::filesystem::remove_all(scratch);
  const auto store = scratch / "store";
  const auto writing = [](std::string bytes) {
    return [bytes = std::move(bytes)](const std::filesystem::path& output) {
      std::ofstream(output) << bytes;
      return lyra::diag::Result<void>{};
    };
  };
  ASSERT_TRUE(ActionCache(store, scratch, CacheMode::kUse)
                  .Execute(Action("kept earlier"), writing("earlier"))
                  .has_value());

  ActionCache build(store, scratch, CacheMode::kUse);
  const auto found = build.Find(Action("kept earlier"));
  ASSERT_TRUE(found.has_value());
  const auto made = build.Execute(Action("made now"), writing("now"));
  ASSERT_TRUE(made.has_value()) << made.error().message;

  // Two hours of that build go by, in which others fill the store.
  const auto two_hours_ago =
      std::filesystem::file_time_type::clock::now() - hours{2};
  const auto filler = store / "cas" / "filler";
  std::ofstream(filler).flush();
  std::filesystem::resize_file(filler, kOverTheStoresSize);
  for (const auto& file :
       {found->path, made->path, filler, store / "trimmed"}) {
    std::filesystem::last_write_time(file, two_hours_ago);
  }
  ASSERT_TRUE(
      build.Execute(Action("made later"), writing("later")).has_value());
  EXPECT_FALSE(std::filesystem::exists(filler)) << "the store was not trimmed";
  EXPECT_TRUE(std::filesystem::exists(found->path));
  EXPECT_TRUE(std::filesystem::exists(made->path));
  std::filesystem::remove_all(scratch);
}

// Checking an output's bytes takes as long as the output is large, and a trim
// that runs meanwhile, for another build or for another thread of this one,
// leaves it: what a build is handed is there.
TEST(ActionCache, AnOutputStaysWhileItsBytesAreChecked) {
  constexpr std::uintmax_t kLarge = std::uintmax_t{256} << 20;
  const auto scratch =
      std::filesystem::path(::testing::TempDir()) / "action_cache_checked";
  std::filesystem::remove_all(scratch);
  const auto store = scratch / "store";
  const auto large = [](const std::filesystem::path& output) {
    std::ofstream(output).flush();
    std::filesystem::resize_file(output, kLarge);
    return lyra::diag::Result<void>{};
  };
  const auto kept = ActionCache(store, scratch, CacheMode::kUse)
                        .Execute(Action("large"), large);
  ASSERT_TRUE(kept.has_value()) << kept.error().message;
  std::filesystem::last_write_time(
      kept->path,
      std::filesystem::file_time_type::clock::now() - std::chrono::hours{2});

  auto asked = std::async(std::launch::async, [&] {
    return ActionCache(store, scratch, CacheMode::kUse).Find(Action("large"));
  });
  // The first trims may come before the output is asked for, and take it: it is
  // then a miss, and nothing was handed over.
  std::this_thread::sleep_for(std::chrono::milliseconds{20});
  while (asked.wait_for(std::chrono::seconds{0}) != std::future_status::ready) {
    ASSERT_TRUE(lyra::driver::LimitStore(store, 1).has_value());
  }
  const auto found = asked.get();
  if (found.has_value()) {
    EXPECT_TRUE(std::filesystem::exists(found->path));
  }
  std::filesystem::remove_all(scratch);
}

// Trims that run at once remove between them what one would: the least recently
// used, down to the limit and no further.
TEST(ActionCache, TrimsAtOnceRemoveWhatOneWould) {
  constexpr std::uintmax_t kEntrySize = 1000;
  constexpr std::size_t kEntries = 2000;
  constexpr std::size_t kThatFit = 1500;
  const auto store =
      std::filesystem::path(::testing::TempDir()) / "action_cache_at_once";
  std::filesystem::remove_all(store);
  std::filesystem::create_directories(store / "cas");
  const auto oldest =
      std::filesystem::file_time_type::clock::now() - std::chrono::hours{24};
  for (std::size_t i = 0; i < kEntries; ++i) {
    const auto entry = store / "cas" / std::to_string(i);
    std::ofstream(entry).flush();
    std::filesystem::resize_file(entry, kEntrySize);
    std::filesystem::last_write_time(entry, oldest + std::chrono::seconds{i});
  }
  {
    std::vector<std::jthread> trims;
    for (int i = 0; i < 8; ++i) {
      trims.emplace_back([&] {
        EXPECT_TRUE(
            lyra::driver::LimitStore(store, kThatFit * kEntrySize).has_value());
      });
    }
  }
  const auto usage = lyra::driver::UsageOf(store);
  ASSERT_TRUE(usage.has_value());
  EXPECT_EQ(usage->size, kThatFit * kEntrySize);
  EXPECT_FALSE(std::filesystem::exists(store / "cas" / "0"));
  std::filesystem::remove_all(store);
}

// A limit the disk has no room to record is refused, and the one set before
// stays, rather than a file cut short standing for it.
TEST(ActionCache, ALimitThatCannotBeWrittenIsRefused) {
  const auto store =
      std::filesystem::path(::testing::TempDir()) / "action_cache_no_room";
  std::filesystem::remove_all(store);
  ASSERT_TRUE(lyra::driver::LimitStore(store, 1000).has_value());

  // A process that may write no byte to a file meets what a full disk answers.
  rlimit before{};
  ASSERT_EQ(getrlimit(RLIMIT_FSIZE, &before), 0);
  const auto signal_before = std::signal(SIGXFSZ, SIG_IGN);
  const rlimit nothing{.rlim_cur = 0, .rlim_max = before.rlim_max};
  setrlimit(RLIMIT_FSIZE, &nothing);
  const auto limited = lyra::driver::LimitStore(store, 2000);
  setrlimit(RLIMIT_FSIZE, &before);
  std::signal(SIGXFSZ, signal_before);

  EXPECT_FALSE(limited.has_value());
  const auto usage = lyra::driver::UsageOf(store);
  ASSERT_TRUE(usage.has_value());
  EXPECT_EQ(usage->limit, 1000U);
  std::filesystem::remove_all(store);
}

// A copy of what is not there, as where the store dropped a program between its
// link and its copy, fails rather than leaving the place it was to go to as it
// was.
TEST(ActionCache, CopyingAnOutputThatIsGoneFails) {
  const auto dir =
      std::filesystem::path(::testing::TempDir()) / "action_cache_copy";
  std::filesystem::remove_all(dir);
  std::filesystem::create_directories(dir);
  EXPECT_FALSE(
      lyra::driver::CopyOut(dir / "gone", dir / "program").has_value());
  EXPECT_TRUE(std::filesystem::is_empty(dir));
}

// Performing an action trims the store unless it was trimmed minutes ago,
// whether or not the store then takes the result. A trim removes the least
// recently used entries until the store is within its size, whichever part of
// the store holds them, and removes nothing from a store within it, however
// long unused. What a build may still be reading, having used it within the
// hour, stays even where that leaves the store over its size.
TEST(ActionCache, ATrimKeepsTheStoreWithinItsSizeAndKeepsWhatIsInUse) {
  using std::chrono::days;
  using std::chrono::hours;
  using std::chrono::minutes;
  constexpr std::uintmax_t kGiB = std::uintmax_t{1} << 30;
  struct Entry {
    std::string path;
    minutes unused;
    std::uintmax_t size;
    bool stays;
  };
  struct Position {
    std::string label;
    std::optional<minutes> trimmed;
    std::vector<Entry> entries;
  };
  const std::vector<Position> positions = {
      {.label = "over its size",
       .trimmed = std::nullopt,
       .entries =
           {{.path = "cas/oldest",
             .unused = hours{5},
             .size = 3 * kGiB,
             .stays = false},
            {.path = "thinlto/older",
             .unused = hours{4},
             .size = 3 * kGiB,
             .stays = false},
            {.path = "observed/build/newer",
             .unused = hours{3},
             .size = 5 * kGiB,
             .stays = true},
            {.path = "cas/newest",
             .unused = minutes{5},
             .size = 4 * kGiB,
             .stays = true}}},
      {.label = "over its size with entries in use",
       .trimmed = minutes{30},
       .entries =
           {{.path = "cas/unused",
             .unused = hours{2},
             .size = kGiB,
             .stays = false},
            {.path = "cas/in_use",
             .unused = minutes{50},
             .size = 6 * kGiB,
             .stays = true},
            {.path = "cas/also_in_use",
             .unused = minutes{5},
             .size = 6 * kGiB,
             .stays = true}}},
      {.label = "within its size",
       .trimmed = std::nullopt,
       .entries =
           {{.path = "cas/long_unused",
             .unused = days{60},
             .size = 1,
             .stays = true},
            {.path = "cas/kept",
             .unused = days{4},
             .size = 9 * kGiB,
             .stays = true}}},
      {.label = "trimmed minutes ago",
       .trimmed = minutes{10},
       .entries =
           {{.path = "cas/unused",
             .unused = days{6},
             .size = 12 * kGiB,
             .stays = true}}},
      // A file where the store keeps its action entries refuses every write
      // there, as a full disk refuses every write.
      {.label = "taking no result",
       .trimmed = std::nullopt,
       .entries = {
           {.path = "ac", .unused = minutes{5}, .size = 0, .stays = true},
           {.path = "cas/unused",
            .unused = hours{2},
            .size = 12 * kGiB,
            .stays = false}}}};
  for (const Position& position : positions) {
    const auto scratch =
        std::filesystem::path(::testing::TempDir()) / "action_cache_trim";
    std::filesystem::remove_all(scratch);
    const auto store = scratch / "store";
    const auto now = std::filesystem::file_time_type::clock::now();
    // Each file is a hole of its size, which takes no room on the disk.
    const auto place = [&](const std::filesystem::path& path,
                           std::uintmax_t size, minutes age) {
      std::filesystem::create_directories(path.parent_path());
      std::ofstream(path).flush();
      std::filesystem::resize_file(path, size);
      std::filesystem::last_write_time(path, now - age);
    };
    for (const Entry& entry : position.entries) {
      place(store / entry.path, entry.size, entry.unused);
    }
    if (position.trimmed) {
      place(store / "trimmed", 0, *position.trimmed);
    }

    ActionCache cache(store, scratch, CacheMode::kUse);
    const auto stored = cache.Execute(
        Action("stored"), [](const std::filesystem::path& output) {
          std::ofstream(output) << "the record";
          return lyra::diag::Result<void>{};
        });
    ASSERT_TRUE(stored.has_value()) << stored.error().message;
    for (const Entry& entry : position.entries) {
      EXPECT_EQ(std::filesystem::exists(store / entry.path), entry.stays)
          << position.label << ": " << entry.path;
    }
    std::filesystem::remove_all(scratch);
  }
}

}  // namespace
