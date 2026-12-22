#include "lyra/driver/action_cache.hpp"

#include <algorithm>
#include <array>
#include <chrono>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <future>
#include <gtest/gtest.h>
#include <memory>
#include <optional>
#include <pwd.h>
#include <string>
#include <thread>
#include <unistd.h>
#include <utility>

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
    const ActionCache building_anew(scratch / "store", scratch, taking_nothing);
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
// performed and answered as in any build.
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

}  // namespace
