// What a run does, asked of the path its target names: what a run reports and
// where, what it writes and leaves behind, what it keeps. Each of these holds
// of every path, so one file of cases is held on each path by a target of its
// own, which names the path.

#include <algorithm>
#include <array>
#include <charconv>
#include <chrono>
#include <csignal>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <format>
#include <fstapi.h>
#include <fstream>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <initializer_list>
#include <ios>
#include <iterator>
#include <map>
#include <memory>
#include <nlohmann/json.hpp>
#include <nlohmann/json_fwd.hpp>
#include <optional>
#include <poll.h>
#include <ranges>
#include <set>
#include <span>
#include <sstream>
#include <string>
#include <string_view>
#include <sys/stat.h>
#include <sys/types.h>
#include <system_error>
#include <thread>
#include <tuple>
#include <unistd.h>
#include <utility>
#include <variant>
#include <vector>

#include "conformance/framework/process.hpp"
#include "conformance/framework/process_matchers.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/ports/port.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/compiles_at_once.hpp"
#include "tests/framework/conformance_run.hpp"
#include "tests/framework/debug_lines.hpp"

namespace {

using conformance::framework::Describe;
using conformance::framework::EndRequest;
using conformance::framework::Exited;
using conformance::framework::ExitedWithCode;
using conformance::framework::FindOnPath;
using conformance::framework::MakeScratchDir;
using conformance::framework::ProcessOutcome;
using conformance::framework::RunChildProcess;
using conformance::framework::RunChildProcessUntilItWrites;
using conformance::framework::RunShellScript;
using conformance::framework::RunUnderAddressLimit;
using conformance::framework::Signalled;
using conformance::framework::StoppedOnCue;
using lyra::test::CachedActions;
using lyra::test::CompilesAtOnce;
using lyra::test::CountOccurrences;
using lyra::test::DesignCacheOf;
using lyra::test::NameIndexesCoveringPart;
using lyra::test::ReadJson;
using lyra::test::ReadWholeFile;
using lyra::test::ResolveDeclaredInput;
using lyra::test::ResolveLyra;
using lyra::test::RunLyraFrom;
using lyra::test::SourceLinesWithCode;
using lyra::test::SourcePathsWithCode;
using lyra::test::WriteFile;
using lyra::test::WriteLibraryChain;
using lyra::test::WriteNotedProject;
using lyra::test::WriteProjectNamingItsFiles;
using lyra::test::WriteTrivialSource;
using testing::AllOf;
using testing::ContainsRegex;
using testing::Each;
using testing::ElementsAre;
using testing::Eq;
using testing::HasSubstr;
using testing::IsEmpty;
using testing::Ne;
using testing::Not;

// The name of the path every case here runs on, which is the backend of that
// name. The target names it, and it is checked against the paths there are, so
// a target naming none, or one misspelled, fails every case rather than
// running each on whichever backend a command naming none builds on.
auto ThePathName() -> const std::string& {
  static const std::optional<lyra::test::ConformancePath> kPath =
      [] -> std::optional<lyra::test::ConformancePath> {
    const char* named = std::getenv("LYRA_PATH_UNDER_TEST");
    if (named == nullptr) return std::nullopt;
    return lyra::test::FindConformancePath(named);
  }();
  static const std::string kNone;
  if (!kPath.has_value()) {
    ADD_FAILURE() << "the target names no path to run on: "
                     "LYRA_PATH_UNDER_TEST is cpp or llvm";
    return kNone;
  }
  return kPath->name;
}

// The rows of a table of a run's statistics, each an object of its values by
// the names of their columns.
auto RowsOf(const nlohmann::json& table) -> std::vector<nlohmann::json> {
  std::vector<nlohmann::json> rows;
  for (const nlohmann::json& row : table.at("rows")) {
    nlohmann::json named = nlohmann::json::object();
    for (std::size_t at = 0; at < row.size(); ++at) {
      named[table.at("columns").at(at).get<std::string>()] = row.at(at);
    }
    rows.push_back(std::move(named));
  }
  return rows;
}

// Each procedure of a run's statistics with what the tables it refers to say
// of it put in: its scope by path, its text, each input by its full name with
// how often it woke the procedure, and why it waited on every input, where it
// did, throughout and again.
auto ProceduresOf(const nlohmann::json& stats) -> nlohmann::json {
  const std::vector<nlohmann::json> scopes = RowsOf(stats.at("scopes"));
  nlohmann::json procedures = nlohmann::json::array();
  for (nlohmann::json& row : RowsOf(stats.at("procedures"))) {
    nlohmann::json procedure = std::move(row);
    const nlohmann::json wait =
        stats.at("waits").at(procedure.at("wait").get<std::size_t>());
    procedure.update(
        stats.at("texts").at(procedure.at("text").get<std::size_t>()));
    const std::string scope =
        procedure.at("scope").is_null()
            ? ""
            : scopes.at(procedure.at("scope").get<std::size_t>())
                  .at("scope")
                  .get<std::string>();
    procedure["scope"] = scope;
    procedure["inputs"] = nlohmann::json::array();
    for (std::size_t at = 0; at < wait.at("inputs").size(); ++at) {
      const nlohmann::json& input = wait.at("inputs").at(at);
      std::string name = input.at("name").get<std::string>();
      if (const nlohmann::json& out = input.at("scopes_out"); !out.is_null()) {
        std::string holding = scope;
        for (auto left = out.get<std::size_t>(); left > 0; --left) {
          holding.erase(holding.rfind('.'));
        }
        name.insert(0, holding + ".");
      }
      procedure["inputs"].push_back(
          {{"name", name},
           {"part", input.at("part")},
           {"woken", procedure.at("woken_through").at(at)}});
    }
    if (wait.contains("waits_on_every_input")) {
      procedure["waits_on_every_input"] = wait.at("waits_on_every_input");
    }
    nlohmann::json again = nlohmann::json::object();
    for (std::size_t at = 0; at < procedure.at("waited_again").size(); ++at) {
      again[stats.at("waited_again_because").at(at).get<std::string>()] =
          procedure.at("waited_again").at(at);
    }
    procedure["waited_again"] = std::move(again);
    procedures.push_back(std::move(procedure));
  }
  return procedures;
}

// A build on the target's path leaves what that path makes of every unit: an
// object on the backend that generates code, C++ text on the one that writes
// source. Every other case here asks for the path by name, and this one is
// what says the name reached a backend of its own.
TEST(LyraRunOnAPath, ABuildIsOnThePathItsTargetNames) {
  const std::string& backend = ThePathName();
  const std::map<std::string, std::set<std::string>> kinds_of = {
      {"llvm", {"object", "static data object"}},
      {"cpp", {"C++ header", "C++ source", "C++ static data source"}}};
  const auto kinds = kinds_of.find(backend);
  ASSERT_NE(kinds, kinds_of.end()) << backend;
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto stats_path = *tmp_or / "stats.json";

  const auto built = RunChildProcess(
      lyra, std::vector<std::string>{
                "build", "--backend", backend, "--top", "Test", "-o",
                (*tmp_or / "program").string(), "--cache-dir",
                (*tmp_or / "cache").string(), "--stats-file",
                stats_path.string(), src.string()});
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;

  const nlohmann::json stats = ReadJson(stats_path);
  ASSERT_FALSE(stats.is_discarded());
  ASSERT_FALSE(stats.at("bodies").empty());
  for (const nlohmann::json& unit : stats.at("bodies")) {
    EXPECT_FALSE(unit.at("artifacts").empty()) << unit.at("name");
    for (const nlohmann::json& artifact : unit.at("artifacts")) {
      EXPECT_TRUE(
          kinds->second.contains(artifact.at("kind").get<std::string>()))
          << unit.at("name") << ": " << artifact.at("kind");
    }
  }
}

// What libfst's reader finds every thing of the FST file `path` holding at
// `time`, none where it cannot read the file. A thing the file holds no value
// of at that time -- no block its writer finished covers it -- is said as
// such, with where the file ends, so a test expecting a value says what the
// file held.
auto FstValuesAt(const std::filesystem::path& path, std::uint64_t time)
    -> std::vector<std::string> {
  fstReaderContext* reader = fstReaderOpen(path.c_str());
  if (reader == nullptr) {
    return {};
  }
  std::vector<std::string> values;
  const fstHandle count = fstReaderGetMaxHandle(reader);
  for (fstHandle handle = 1; handle <= count; ++handle) {
    std::array<char, 128> spelled{};
    const char* value =
        fstReaderGetValueFromHandleAtTime(reader, time, handle, spelled.data());
    values.emplace_back(
        value != nullptr ? std::string(value)
                         : std::format(
                               "no value at {}, the file ending at {}", time,
                               fstReaderGetEndTime(reader)));
  }
  fstReaderClose(reader);
  return values;
}

// The run was asked to end on its cue, and ended by itself rather than having
// to be killed once the time it is given to end had passed.
auto EndedWhenAsked(const ProcessOutcome& outcome) -> bool {
  const auto* stopped = std::get_if<StoppedOnCue>(&outcome.end);
  return stopped != nullptr && stopped->ended.has_value();
}

// The run was asked to end on its cue, and ended by itself as `signal` ends a
// program.
auto EndedBy(const ProcessOutcome& outcome, int signal) -> bool {
  const auto* stopped = std::get_if<StoppedOnCue>(&outcome.end);
  if (stopped == nullptr || !stopped->ended.has_value()) return false;
  const auto* signalled = std::get_if<Signalled>(&*stopped->ended);
  return signalled != nullptr && signalled->signal == signal;
}

using OpenedStream = std::unique_ptr<std::FILE, int (*)(std::FILE*)>;

// Makes a pipe at `path` that has no room left and that nobody reads, for as
// long as what is answered lasts, so the next write to it waits. It is filled
// until it takes no more, since how much a pipe holds is the system's to say:
// one made while its user has many open can hold a page or two (pipe(7)).
auto MakeFullPipe(const std::filesystem::path& path) -> OpenedStream {
  // Opened for reading as well, so that opening it waits for no reader.
  OpenedStream pipe{
      ::mkfifo(path.c_str(), 0600) == 0 ? std::fopen(path.c_str(), "r+e")
                                        : nullptr,
      &std::fclose};
  if (pipe == nullptr) {
    return pipe;
  }
  // It has room for a write as long as a page of it is free, so whole pages
  // leave no part of one.
  const std::string page(
      static_cast<std::size_t>(::sysconf(_SC_PAGESIZE)), '.');
  pollfd room{.fd = ::fileno(pipe.get()), .events = POLLOUT, .revents = 0};
  while (::poll(&room, 1, 0) > 0) {
    if (::write(room.fd, page.data(), page.size()) !=
        static_cast<ssize_t>(page.size())) {
      pipe.reset();
      return pipe;
    }
  }
  return pipe;
}

// The run was asked to end on its cue, and was still running once the time it
// is given to end had passed: its ending waits on something nobody answers.
auto KilledOnceAsked(const ProcessOutcome& outcome) -> bool {
  const auto* stopped = std::get_if<StoppedOnCue>(&outcome.end);
  return stopped != nullptr && !stopped->ended.has_value();
}

// The count each line of `text` holds between `prefix` and `suffix` and nothing
// else, in the order the lines are written, as a trace's lines, a dump's times
// and the times a run says are.
auto CountsIn(
    std::string_view text, std::string_view prefix, std::string_view suffix)
    -> std::vector<std::uint64_t> {
  std::vector<std::uint64_t> counts;
  for (const auto line : std::views::split(text, '\n')) {
    const std::string_view whole(line.begin(), line.end());
    if (whole.size() < prefix.size() + suffix.size() ||
        !whole.starts_with(prefix) || !whole.ends_with(suffix)) {
      continue;
    }
    const std::string_view digits = whole.substr(
        prefix.size(), whole.size() - prefix.size() - suffix.size());
    std::uint64_t count = 0;
    const char* const last = std::to_address(digits.end());
    const auto [end, error] =
        std::from_chars(std::to_address(digits.begin()), last, count);
    if (error == std::errc{} && end == last) {
      counts.push_back(count);
    }
  }
  return counts;
}

// What a library's cells are is decided by its own declaration, whoever uses
// it. A cell it instantiates is its own before anyone else's of that name
// (LRM 33.4.1.5 names the parent cell's library for the same reason), and its
// text is read under its own defines and include directories and no other
// compilation unit's macros (LRM 3.12.1), and its foreign code under the ones
// it states for that code. What crosses to a dependent is what the library
// exports, and what the command line says reaches everything.
TEST(LyraManifest, ALibraryIsReadAsItDeclaresItselfWhoeverUsesIt) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteLibraryChain(*tmp_or);

  const auto run = RunLyraFrom(
      lyra, *tmp_or / "soc", std::format("run --backend {}", backend));
  ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  for (const std::string_view line :
       {"prim fifo: who prim flavour 1 soc macro 0", "soc fifo", "base cell 42",
        "base found flavour 7", "soc found flavour 2", "top: from prim",
        "design answer 5"}) {
    EXPECT_NE(run.stdout_text.find(line), std::string::npos)
        << backend << ": no '" << line << "' in: " << run.stdout_text;
  }

  const auto told = RunLyraFrom(
      lyra, *tmp_or / "soc",
      std::format("run --backend {} -D FLAVOUR=3", backend));
  ASSERT_THAT(told, ExitedWithCode(0)) << told.stderr_text;
  EXPECT_NE(told.stdout_text.find("flavour 3"), std::string::npos)
      << told.stdout_text;

  // The library alone is the same library: nothing above was supplied by the
  // one that used it.
  const auto alone = RunLyraFrom(
      lyra, *tmp_or / "prim",
      std::format("run --backend {} --top fifo", backend));
  ASSERT_THAT(alone, ExitedWithCode(0)) << alone.stderr_text;
  EXPECT_NE(
      alone.stdout_text.find("prim fifo: who prim flavour 1 soc macro 0"),
      std::string::npos)
      << alone.stdout_text;

  const auto reached =
      RunLyraFrom(lyra, *tmp_or / "soc", "check --config reach.toml");
  EXPECT_THAT(reached, ExitedWithCode(Ne(0))) << reached.stdout_text;
  EXPECT_NE(
      reached.stderr_text.find("unknown module 'base_cell'"), std::string::npos)
      << reached.stderr_text;
}

// A configuration the root project writes selects the library list every
// instance below it searches (LRM 33.4.1.5), in place of the order a library
// declares for itself (LRM 33.8), so a dependency's module may instantiate an
// interface only its dependent declares. A virtual interface type written
// beside that instance, in the module or in a class declared there, names the
// cell the same list finds, so the instance is of its type (LRM 25.9),
// whichever library the list puts first.
TEST(LyraManifest, AConfigurationBindsADependencysVirtualInterface) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  constexpr std::string_view kUser =
      "module W;\n"
      "  I i_h ();\n"
      "  virtual I v = i_h;\n"
      "  class C;\n"
      "    virtual I held;\n"
      "  endclass\n"
      "  C c = new;\n"
      "  initial begin\n"
      "    c.held = i_h;\n"
      "    #1 $display(\"v.x=%0d c.x=%0d\", v.x, c.held.x);\n"
      "  end\n"
      "endmodule\n";
  struct Layout {
    std::string_view name;
    bool dependency_declares;
    std::string_view liblist;
    std::string_view printed;
  };
  for (const Layout& layout :
       {Layout{
            .name = "only_the_root_declares_it",
            .dependency_declares = false,
            .liblist = "common top",
            .printed = "v.x=7 c.x=7"},
        Layout{
            .name = "the_dependency_first",
            .dependency_declares = true,
            .liblist = "common top",
            .printed = "v.x=1 c.x=1"},
        Layout{
            .name = "the_root_first",
            .dependency_declares = true,
            .liblist = "top common",
            .printed = "v.x=7 c.x=7"}}) {
    const auto project = *tmp_or / layout.name;
    WriteFile(
        project / "lyra.toml",
        "[library]\n"
        "name = \"top\"\n"
        "files = [\"top.sv\"]\n"
        "\n"
        "[design]\n"
        "top = [\"cfg\"]\n"
        "\n"
        "[dependencies]\n"
        "common = { path = \"common\" }\n");
    WriteFile(
        project / "top.sv", std::format(
                                "interface I;\n"
                                "  int x = 7;\n"
                                "endinterface\n"
                                "module tb;\n"
                                "  W w ();\n"
                                "endmodule\n"
                                "config cfg;\n"
                                "  design top.tb;\n"
                                "  default liblist {};\n"
                                "endconfig\n",
                                layout.liblist));
    WriteFile(
        project / "common" / "lyra.toml",
        "[library]\nname = \"common\"\nfiles = [\"w.sv\"]\n");
    WriteFile(
        project / "common" / "w.sv",
        std::format(
            "{}{}",
            layout.dependency_declares
                ? "interface I;\n  int x = 1;\nendinterface\n"
                : "",
            kUser));
    const auto run =
        RunLyraFrom(lyra, project, std::format("run --backend {}", backend));
    EXPECT_THAT(run, ExitedWithCode(0))
        << layout.name << ", " << backend << ": " << run.stderr_text;
    EXPECT_NE(run.stdout_text.find(layout.printed), std::string::npos)
        << layout.name << ", " << backend << ": " << run.stdout_text;
  }
}

// A package and the compilation unit belong to no instance, so no
// configuration reaches their text (LRM 33.4.1.5), and a cell they name is
// searched for as any other a library names: in the library, then in each it
// declared. So a package means what it means where its library is built alone,
// whatever else the build holds or its configuration lists.
TEST(LyraManifest, APackageNamesTheCellsOfItsOwnLibrary) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  // `common` declares `base`; `other`, which the root also uses, holds an
  // interface of the same name.
  const auto three = *tmp_or / "three";
  WriteFile(
      three / "lyra.toml",
      "[library]\n"
      "name = \"top\"\n"
      "files = [\"top.sv\"]\n"
      "\n"
      "[design]\n"
      "top = [\"tb\"]\n"
      "\n"
      "[dependencies]\n"
      "other = { path = \"other\" }\n"
      "common = { path = \"common\" }\n");
  WriteFile(three / "top.sv", "module tb;\n  W w ();\nendmodule\n");
  WriteFile(
      three / "other" / "lyra.toml",
      "[library]\nname = \"other\"\nfiles = [\"i.sv\"]\n");
  WriteFile(
      three / "other" / "i.sv", "interface I;\n  int x = 3;\nendinterface\n");
  WriteFile(
      three / "base" / "lyra.toml",
      "[library]\nname = \"base\"\nfiles = [\"i.sv\"]\n");
  WriteFile(
      three / "base" / "i.sv", "interface I;\n  int x = 1;\nendinterface\n");
  WriteFile(
      three / "common" / "lyra.toml",
      "[library]\n"
      "name = \"common\"\n"
      "files = [\"p.sv\", \"w.sv\"]\n"
      "\n"
      "[dependencies]\n"
      "base = { path = \"../base\" }\n");
  WriteFile(
      three / "common" / "p.sv",
      "package P;\n"
      "  class K;\n"
      "    virtual I held;\n"
      "  endclass\n"
      "endpackage\n");
  WriteFile(
      three / "common" / "w.sv",
      "class U;\n"
      "  virtual I held;\n"
      "endclass\n"
      "module W;\n"
      "  I i ();\n"
      "  P::K k = new;\n"
      "  U u = new;\n"
      "  initial begin\n"
      "    k.held = i;\n"
      "    u.held = i;\n"
      "    #1 $display(\"package %0d unit %0d\", k.held.x, u.held.x);\n"
      "  end\n"
      "endmodule\n");
  const auto run =
      RunLyraFrom(lyra, three, std::format("run --backend {}", backend));
  ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("package 1 unit 1"), std::string::npos)
      << backend << ": " << run.stdout_text;

  // Only the root declares the interface, and its configuration lists the
  // root for every instance: the package still does not find it.
  const auto listed = *tmp_or / "listed";
  WriteFile(
      listed / "lyra.toml",
      "[library]\n"
      "name = \"top\"\n"
      "files = [\"top.sv\"]\n"
      "\n"
      "[design]\n"
      "top = [\"cfg\"]\n"
      "\n"
      "[dependencies]\n"
      "common = { path = \"common\" }\n");
  WriteFile(
      listed / "top.sv",
      "interface I;\n"
      "  int x = 7;\n"
      "endinterface\n"
      "module tb;\n"
      "  W w ();\n"
      "endmodule\n"
      "config cfg;\n"
      "  design top.tb;\n"
      "  default liblist common top;\n"
      "endconfig\n");
  WriteFile(
      listed / "common" / "lyra.toml",
      "[library]\nname = \"common\"\nfiles = [\"p.sv\", \"w.sv\"]\n");
  WriteFile(
      listed / "common" / "p.sv",
      "package P;\n"
      "  class K;\n"
      "    virtual I held;\n"
      "  endclass\n"
      "endpackage\n");
  WriteFile(
      listed / "common" / "w.sv", "module W;\n  P::K k = new;\nendmodule\n");
  for (const auto& [from, top] :
       {std::pair{listed, ""}, std::pair{listed / "common", " --top W"}}) {
    const auto checked = RunLyraFrom(lyra, from, std::format("check{}", top));
    EXPECT_THAT(checked, ExitedWithCode(Ne(0))) << from.string();
    EXPECT_NE(
        checked.stderr_text.find("unknown interface 'I'"), std::string::npos)
        << from.string() << ": " << checked.stderr_text;
  }
}

// A program holds the work of others -- what the runtime it links is made of,
// and every library its design was built from -- and prints the notice of each
// when run with `+lyra+licenses`, in place of a run: the runtime's first, as
// the runtime Lyra ships states them, then each library's, the files its
// declaration names, a library before what depends on it.
TEST(LyraNotices, AProgramPrintsTheNoticesOfWhatItHolds) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  const auto runtime = lyra::driver::ResolveRuntimeLocation(
      lyra.string(), lyra::driver::RuntimeStatistics::kNotKept);
  ASSERT_TRUE(runtime.has_value()) << runtime.error().message;
  const std::string runtime_notices = ReadWholeFile(runtime->notices);
  ASSERT_FALSE(runtime_notices.empty()) << runtime->notices.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteNotedProject(*tmp_or);

  const auto printed = RunLyraFrom(
      lyra, *tmp_or / "top",
      std::format("run --backend {} -- +lyra+licenses", backend));
  ASSERT_THAT(printed, ExitedWithCode(0))
      << backend << ": " << printed.stderr_text;
  EXPECT_EQ(
      printed.stdout_text,
      std::format(
          "{}\n{}\n{}", runtime_notices, lyra::test::kNotedLibraryNotices,
          lyra::test::kTopLibraryNotices))
      << backend;
}

// A force on a whole unpacked variable or on part of one is forbidden (LRM
// 10.6.2, 6.4) and refused unless the caller asks for it. Asked for, a force
// on part of a variable reaches a member of an unpacked structure and an
// element of a fixed-size unpacked array, and bits within either, since a
// value's type numbers its positions part by part: the rest of the variable
// goes on taking its own writes -- whole, through a member, through a `ref`
// argument -- and what drives it continuously. A port standing for what its
// connection drives, a net one driver decides and a net its drivers resolve
// each go on showing their source wherever no force holds a position, and show
// it again once released. A force on a whole structure, union or array of any
// kind -- named directly, a fixed-size array through an instance, a container
// through a `ref` port -- holds all of it at what its source evaluates to as
// the source changes, and a release leaves it there, or shows again what drives
// it continuously. A member of a union and a part of a value of a dynamic type
// lie at no fixed position, and are refused.
TEST(LyraRun, AForceOnAnUnpackedVariableHoldsWhatItNames) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "aggregate.sv",
      "module Child(input logic [7:0] p, input wire [7:0] n);\n"
      "endmodule\n"
      "\n"
      "module Holder;\n"
      "  int arr [2];\n"
      "endmodule\n"
      "\n"
      "module RefChild(ref int r [$]);\n"
      "endmodule\n"
      "\n"
      "module RefDyn(ref int r []);\n"
      "endmodule\n"
      "\n"
      "module RefAssoc(ref int r [int]);\n"
      "endmodule\n"
      "\n"
      "module Test;\n"
      "  typedef struct { logic we; logic [7:0] next; string name; } field_t;\n"
      "  field_t s;\n"
      "  int a [4];\n"
      "  typedef struct { logic [99:0] big; logic we; } wide_t;\n"
      "  wide_t w;\n"
      "  int r [3:0];\n"
      "  field_t ctrl [4];\n"
      "  logic [7:0] d;\n"
      "  Child c(.p(d), .n(d));\n"
      "  wire [7:0] one;\n"
      "  assign one = d + 8'h01;\n"
      "  logic [7:0] e;\n"
      "  wire [7:0] both;\n"
      "  assign both = d;\n"
      "  assign both = e;\n"
      "  field_t src;\n"
      "  field_t driven;\n"
      "  assign driven = src;\n"
      "  typedef struct { logic we; logic [7:0] next; } pins_t;\n"
      "  wire pins_t snet;\n"
      "  assign snet = '{we: src.we, next: src.next};\n"
      "  pins_t pins;\n"
      "  wire pins_t shown;\n"
      "  assign shown = pins;\n"
      "  int changes = 0;\n"
      "  always @(driven.we) changes++;\n"
      "  typedef union { int i; logic [31:0] v; } word_t;\n"
      "  field_t whole_s, fs;\n"
      "  word_t whole_u, fu;\n"
      "  int whole_f [2], ff [2];\n"
      "  int whole_d [], fd [];\n"
      "  int whole_q [$], fq [$];\n"
      "  int whole_a [int], fa [int];\n"
      "  int ref_q [$];\n"
      "  int ref_d [];\n"
      "  int ref_a [int];\n"
      "  Holder h();\n"
      "  RefChild rc(.r(ref_q));\n"
      "  RefDyn rd(.r(ref_d));\n"
      "  RefAssoc ra(.r(ref_a));\n"
      "  field_t driven_whole;\n"
      "  assign driven_whole = src;\n"
      "  int driven_arr [2], arr_src [2];\n"
      "  assign driven_arr = arr_src;\n"
      "  int lent [4];\n"
      "\n"
      "  function automatic int lent_part(const ref int part);\n"
      "    return part;\n"
      "  endfunction\n"
      "  task automatic poke(ref logic [7:0] n);\n"
      "    n = 8'h77;\n"
      "    n[3:0] = 4'h6;\n"
      "  endtask\n"
      "\n"
      "  initial begin\n"
      "    s = '{we: 0, next: 8'h11, name: \"x\"};\n"
      "    a = '{1, 2, 3, 4};\n"
      "    w = '{big: '0, we: 0};\n"
      "    r = '{1, 2, 3, 4};\n"
      "    foreach (ctrl[i]) ctrl[i] = '{we: 0, next: 8'h22, name: \"y\"};\n"
      "    d = 8'h10;\n"
      "    e = 8'h10;\n"
      "    src = '{we: 0, next: 8'h11, name: \"s\"};\n"
      "    pins = '{we: 0, next: 8'h11};\n"
      "    whole_s = '{we: 0, next: 8'h01, name: \"a\"};\n"
      "    whole_u.i = 1;\n"
      "    whole_f = '{1, 1};\n"
      "    whole_d = '{1};\n"
      "    whole_q = {1};\n"
      "    whole_a = '{0: 1};\n"
      "    h.arr = '{1, 1};\n"
      "    ref_q = {1};\n"
      "    ref_d = '{1};\n"
      "    ref_a = '{0: 1};\n"
      "    arr_src = '{1, 1};\n"
      "    fs = '{we: 1, next: 8'h05, name: \"f\"};\n"
      "    fu.i = 5;\n"
      "    ff = '{5, 5};\n"
      "    fd = '{5, 5};\n"
      "    fq = {5, 5};\n"
      "    fa = '{1: 5};\n"
      "    #1;\n"
      "    force whole_s = fs;\n"
      "    force whole_u = fu;\n"
      "    force whole_f = ff;\n"
      "    force whole_d = fd;\n"
      "    force whole_q = fq;\n"
      "    force whole_a = fa;\n"
      "    force h.arr = ff;\n"
      "    force rc.r = fq;\n"
      "    force rd.r = fd;\n"
      "    force ra.r = fa;\n"
      "    force driven_whole = fs;\n"
      "    force driven_arr = ff;\n"
      "    force s.we = 1'b1;\n"
      "    force w.big[70:60] = '1;\n"
      "    force r[2] = 50;\n"
      "    force a[1:2] = '{40, 42};\n"
      "    force ctrl[1].next[3:0] = 4'hf;\n"
      "    force c.p[3:0] = 4'ha;\n"
      "    force c.n[7:4] = 4'hb;\n"
      "    force one[3:0] = 4'hf;\n"
      "    force both[0] = 1'b1;\n"
      "    force driven.we = 1'b1;\n"
      "    force snet.next = 8'hee;\n"
      "    force shown.we = 1'b1;\n"
      "    #1;\n"
      "    s = '{we: 0, next: 8'h33, name: \"z\"};\n"
      "    a = '{9, 9, 9, 9};\n"
      "    w = '{big: '0, we: 1};\n"
      "    r = '{9, 9, 9, 9};\n"
      "    ctrl[1].next = 8'h00;\n"
      "    poke(s.next);\n"
      "    d = 8'h20;\n"
      "    e = 8'h20;\n"
      "    src = '{we: 0, next: 8'h22, name: \"t\"};\n"
      "    pins = '{we: 0, next: 8'h22};\n"
      "    whole_s = '{we: 0, next: 8'h99, name: \"w\"};\n"
      "    whole_u.i = 9;\n"
      "    whole_f = '{9, 9};\n"
      "    whole_d = '{9};\n"
      "    whole_q = {9};\n"
      "    whole_a = '{9: 9};\n"
      "    h.arr = '{9, 9};\n"
      "    ref_q = {9};\n"
      "    ref_d = '{9};\n"
      "    ref_a = '{9: 9};\n"
      "    arr_src = '{9, 9};\n"
      "    fs.next = 8'h06;\n"
      "    fu.i = 6;\n"
      "    ff[0] = 6;\n"
      "    fd = '{6, 6, 6};\n"
      "    fq.push_back(6);\n"
      "    fa[2] = 6;\n"
      "    #1;\n"
      "    if (whole_s.next !== 8'h06 || whole_s.name != \"f\" || whole_u.i "
      "!== 6)\n"
      "      $fatal(1, \"a forced whole structure or union read %p %p\", "
      "whole_s, whole_u);\n"
      "    if (whole_f[0] !== 6 || whole_f[1] !== 5 || h.arr[0] !== 6)\n"
      "      $fatal(1, \"a forced whole array read %p %p\", whole_f, h.arr);\n"
      "    if (whole_d.size() !== 3 || whole_q.size() !== 3 || "
      "!whole_a.exists(2) ||\n"
      "        whole_a.num() !== 2)\n"
      "      $fatal(1, \"a forced whole container read %p %p %p\", whole_d, "
      "whole_q,\n"
      "             whole_a);\n"
      "    if (ref_q.size() !== 3 || ref_d.size() !== 3 || ref_a.num() !== 2)\n"
      "      $fatal(1, \"a container forced through a ref port read %p %p "
      "%p\",\n"
      "             ref_q, ref_d, ref_a);\n"
      "    if (driven_whole.next !== 8'h06 || driven_arr[0] !== 6)\n"
      "      $fatal(1, \"a forced whole driven variable read %p %p\", "
      "driven_whole,\n"
      "             driven_arr);\n"
      "    if (s.we !== 1'b1 || s.next !== 8'h76 || s.name != \"z\")\n"
      "      $fatal(1, \"a member read %p\", s);\n"
      "    if (a[0] !== 9 || a[1] !== 40 || a[2] !== 42 || a[3] !== 9)\n"
      "      $fatal(1, \"a slice read %p\", a);\n"
      "    if (w.big[70:60] !== '1 || w.big[59] !== 1'b0 || w.big[71] !== 1'b0 "
      "||\n"
      "        w.we !== 1'b1)\n"
      "      $fatal(1, \"bits of a wide member read %h\", w.big);\n"
      "    if (r[2] !== 50 || r[3] !== 9 || r[1] !== 9)\n"
      "      $fatal(1, \"an element of a descending array read %p\", r);\n"
      "    if (ctrl[1].next !== 8'h0f || ctrl[0].next !== 8'h22)\n"
      "      $fatal(1, \"bits of a member of an element read %p\", ctrl);\n"
      "    if (c.p !== 8'h2a || c.n !== 8'hb0)\n"
      "      $fatal(1, \"a port read %h %h\", c.p, c.n);\n"
      "    if (one !== 8'h2f || both !== 8'h21)\n"
      "      $fatal(1, \"a net read %h %h\", one, both);\n"
      "    if (driven.we !== 1'b1 || driven.next !== 8'h22 || driven.name != "
      "\"t\")\n"
      "      $fatal(1, \"a driven variable read %p\", driven);\n"
      "    if (snet.next !== 8'hee || snet.we !== 1'b0)\n"
      "      $fatal(1, \"a net of a structure read %p\", snet);\n"
      "    if (shown.we !== 1'b1 || shown.next !== 8'h22)\n"
      "      $fatal(1, \"a net showing a structure read %p\", shown);\n"
      "    release s.we;\n"
      "    release w.big[70:60];\n"
      "    release r[2];\n"
      "    release a[1:2];\n"
      "    release ctrl[1].next[3:0];\n"
      "    release c.p[3:0];\n"
      "    release c.n[7:4];\n"
      "    release one[3:0];\n"
      "    release both[0];\n"
      "    release driven.we;\n"
      "    release snet.next;\n"
      "    release shown.we;\n"
      "    release whole_s;\n"
      "    release whole_u;\n"
      "    release whole_f;\n"
      "    release whole_d;\n"
      "    release whole_q;\n"
      "    release whole_a;\n"
      "    release h.arr;\n"
      "    release rc.r;\n"
      "    release rd.r;\n"
      "    release ra.r;\n"
      "    release driven_whole;\n"
      "    release driven_arr;\n"
      "    if (c.p !== 8'h2a || c.n !== 8'h20)\n"
      "      $fatal(1, \"a release showed a port's source when it should "
      "not: %h %h\", c.p, c.n);\n"
      "    #1;\n"
      "    if (s.we !== 1'b1 || a[2] !== 42 || ctrl[1].next !== 8'h0f)\n"
      "      $fatal(1, \"a released part did not keep its value: %p %p\", s, "
      "a);\n"
      "    if (c.p !== 8'h20 || c.n !== 8'h20 || one !== 8'h21 || both !== "
      "8'h20)\n"
      "      $fatal(1, \"a release did not show the source: %h %h %h %h\", "
      "c.p, c.n, one, both);\n"
      "    if (driven.we !== 1'b0 || snet.next !== 8'h22 || shown.we !== 1'b0 "
      "||\n"
      "        changes !== 3)\n"
      "      $fatal(1, \"a release did not reestablish: %p %p %0d\", driven, "
      "snet, changes);\n"
      "    if (w.big[70:60] !== '1 || r[2] !== 50)\n"
      "      $fatal(1, \"a released wide or descending part read %h %p\", "
      "w.big, r);\n"
      "    if (whole_s.next !== 8'h06 || whole_u.i !== 6 || whole_f[0] !== 6 "
      "||\n"
      "        h.arr[0] !== 6)\n"
      "      $fatal(1, \"a released whole did not keep its value: %p %p %p "
      "%p\",\n"
      "             whole_s, whole_u, whole_f, h.arr);\n"
      "    if (whole_d.size() !== 3 || whole_q.size() !== 3 || whole_a.num() "
      "!== 2 ||\n"
      "        ref_q.size() !== 3 || ref_d.size() !== 3 || ref_a.num() !== 2)\n"
      "      $fatal(1, \"a released whole container did not keep its "
      "value\");\n"
      "    if (driven_whole.next !== 8'h22 || driven_whole.name != \"t\" ||\n"
      "        driven_arr[0] !== 9)\n"
      "      $fatal(1, \"a release did not reestablish the driver of a whole: "
      "%p %p\",\n"
      "             driven_whole, driven_arr);\n"
      "    a[2] = 5;\n"
      "    whole_q = {};\n"
      "    #1;\n"
      "    if (a[2] !== 5) $fatal(1, \"a write after release read %p\", a);\n"
      "    if (whole_q.size() !== 0)\n"
      "      $fatal(1, \"a write after release read %p\", whole_q);\n"
      "    lent = '{1, 2, 3, 4};\n"
      "    force lent = '{lent_part(lent[3]), 7, 8, 4};\n"
      "    #1;\n"
      "    if (lent[0] !== 4 || lent[1] !== 7)\n"
      "      $fatal(1, \"a force reading a part of its own target gave %p\",\n"
      "             lent);\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  const auto forced = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --compat all --top Test aggregate.sv", backend));
  ASSERT_THAT(forced, ExitedWithCode(0)) << backend << "\n"
                                         << forced.stderr_text;
  EXPECT_NE(forced.stdout_text.find("All checks passed"), std::string::npos)
      << backend << "\n"
      << forced.stdout_text;

  const auto refused = [&](std::string_view declared, std::string_view target,
                           std::string_view message) {
    WriteFile(
        *tmp_or / "refused.sv", std::format(
                                    "module Test;\n"
                                    "  {}\n"
                                    "  initial force {} = 0;\n"
                                    "endmodule\n",
                                    declared, target));
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --compat all --top Test refused.sv", backend));
    EXPECT_THAT(run, ExitedWithCode(Ne(0))) << target;
    EXPECT_NE(run.stderr_text.find(message), std::string::npos)
        << target << "\n"
        << run.stderr_text;
  };
  refused(
      "union tagged { int i; logic [31:0] v; } u;", "u.i",
      "error: a force on a member of a tagged union is not yet supported");
  constexpr std::string_view kDynamic =
      "error: a force on part of a string, a queue, a dynamic array or an "
      "associative array is not yet supported";
  refused("int q[$];", "q[0]", kDynamic);
  refused("int da[];", "da[1]", kDynamic);
  refused("int aa[int];", "aa[3]", kDynamic);
  refused("string s;", "s[0]", kDynamic);

  WriteFile(
      *tmp_or / "whole.sv",
      "module Test;\n"
      "  int q [$], src [$];\n"
      "  initial force q = src;\n"
      "endmodule\n");
  const auto strict = RunLyraFrom(lyra, *tmp_or, "check --top Test whole.sv");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
      << "the default reading accepted it";
  EXPECT_NE(
      strict.stderr_text.find("must be a net, a singular variable"),
      std::string::npos)
      << strict.stderr_text;
}

// A force on part of a variable is forbidden (LRM 10.6.2), and run when the
// caller asks for it, as an extension whose meaning is the rules for forcing a
// whole variable applied to each forced bit: a procedural write leaves
// them as they are while the force is in effect, whatever else of the variable
// it writes, at any width and by either kind of assignment; a release keeps
// their value until the next procedural write, unless a continuous assignment
// drives the variable, which is then shown again; a later force of the whole
// replaces a force of a part, as a release of a part ends only that part of a
// force of the whole; and the bits a force has not yet evaluated show what
// they held, so a wait on them sees no change that did not happen (LRM 4.3).
TEST(LyraRun, AForceOnPartOfAVariableHoldsOnlyThatPart) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "part.sv",
      "module Test;\n"
      "  typedef struct packed { logic [3:0] next; logic we; } ctrl_t;\n"
      "  typedef struct packed { ctrl_t [3:0] ctrl; } hwif_t;\n"
      "  hwif_t h;\n"
      "  logic [3:0] sel = 4'h0;\n"
      "  always_comb begin\n"
      "    h = '0;\n"
      "    h.ctrl[1].next = sel;\n"
      "  end\n"
      "  for (genvar slot = 0; slot < 4; slot++) begin : g\n"
      "    initial if (slot == 2) begin\n"
      "      #1 force h.ctrl[slot].we = 1'b1;\n"
      "      #4 release h.ctrl[slot].we;\n"
      "    end\n"
      "  end\n"
      "\n"
      "  logic [7:0] v = 8'h00;\n"
      "  int seen = 0;\n"
      "  always @(v[3]) seen++;\n"
      "\n"
      "  logic [7:0] c = 8'h00;\n"
      "  int c5 = 0;\n"
      "  always @(c[5]) c5++;\n"
      "\n"
      "  logic [99:0] w = '0;\n"
      "\n"
      "  logic [7:0] source = 8'h00;\n"
      "  logic [7:0] driven;\n"
      "  assign driven = source;\n"
      "\n"
      "  initial begin\n"
      "    #2;\n"
      "    if (h.ctrl[2].we !== 1'b1) $fatal(1, \"forced member read %b\", "
      "h.ctrl[2].we);\n"
      "    sel = 4'h3;\n"
      "    #1;\n"
      "    if (h.ctrl[2].we !== 1'b1 || h.ctrl[1].next !== 4'h3)\n"
      "      $fatal(1, \"a write of the rest disturbed the forced member: "
      "%h\", h);\n"
      "    #3;\n"
      "    if (h.ctrl[2].we !== 1'b1)\n"
      "      $fatal(1, \"the released member did not keep its value: %h\", "
      "h);\n"
      "    sel = 4'h5;\n"
      "    #1;\n"
      "    if (h.ctrl[2].we !== 1'b0 || h.ctrl[1].next !== 4'h5)\n"
      "      $fatal(1, \"the next write did not land on the released member: "
      "%h\", h);\n"
      "\n"
      "    force v[3] = 1'b1;\n"
      "    #1;\n"
      "    if (v !== 8'h08 || seen !== 1) $fatal(1, \"forced bit %h %0d\", v, "
      "seen);\n"
      "    v = 8'hf0;\n"
      "    #1;\n"
      "    if (v !== 8'hf8 || seen !== 1)\n"
      "      $fatal(1, \"a whole write moved the forced bit: %h %0d\", v, "
      "seen);\n"
      "    v[0] = 1'b1;\n"
      "    #1;\n"
      "    if (v !== 8'hf9) $fatal(1, \"a write of another bit read %h\", v);\n"
      "    release v[3];\n"
      "    #1;\n"
      "    if (v !== 8'hf9) $fatal(1, \"a released bit did not keep its value: "
      "%h\", v);\n"
      "    v = 8'h00;\n"
      "    #1;\n"
      "    if (v !== 8'h00 || seen !== 2) $fatal(1, \"write after release %h "
      "%0d\", v, seen);\n"
      "\n"
      "    force v = 8'hff;\n"
      "    release v[0];\n"
      "    v = 8'h00;\n"
      "    #1;\n"
      "    if (v !== 8'hfe) $fatal(1, \"release of part of a whole force read "
      "%h\", v);\n"
      "    release v;\n"
      "    v = 8'h00;\n"
      "    force v[0] = 1'b1;\n"
      "    force v = 8'h0e;\n"
      "    release v;\n"
      "    v = 8'h00;\n"
      "    #1;\n"
      "    if (v !== 8'h00) $fatal(1, \"a whole force did not replace a part: "
      "%h\", v);\n"
      "\n"
      "    force driven[7:4] = 4'ha;\n"
      "    source = 8'hff;\n"
      "    #1;\n"
      "    if (driven !== 8'haf) $fatal(1, \"a driven variable read %h\", "
      "driven);\n"
      "    release driven[7:4];\n"
      "    #1;\n"
      "    if (driven !== 8'hff) $fatal(1, \"a release did not reestablish "
      "%h\", driven);\n"
      "\n"
      "    force v = 8'hff;\n"
      "    release v[3];\n"
      "    v = 8'h00;\n"
      "    #1;\n"
      "    if (v !== 8'hf7) $fatal(1, \"a release inside a forced run read "
      "%h\", v);\n"
      "    release v;\n"
      "    v <= 8'h0f;\n"
      "    force v[7] = 1'b1;\n"
      "    #1;\n"
      "    if (v !== 8'h8f) $fatal(1, \"a nonblocking write read %h\", v);\n"
      "    release v;\n"
      "\n"
      "    c = 8'h20;\n"
      "    #1;\n"
      "    force {c[3], c[5]} = 2'b11;\n"
      "    #1;\n"
      "    if (c !== 8'h28 || c5 !== 1)\n"
      "      $fatal(1, \"a concatenation of two bits read %h after %0d "
      "changes\", c, c5);\n"
      "    release {c[3], c[5]};\n"
      "\n"
      "    force w[70] = 1'b0;\n"
      "    w = '1;\n"
      "    #1;\n"
      "    if (w !== ~(100'b1 << 70)) $fatal(1, \"a wide whole write read "
      "%h\", w);\n"
      "    w[3] = 1'b0;\n"
      "    #1;\n"
      "    if (w !== ~((100'b1 << 70) | 100'b1000))\n"
      "      $fatal(1, \"a wide part write read %h\", w);\n"
      "    release w[70];\n"
      "    w = '0;\n"
      "    #1;\n"
      "    if (w !== '0) $fatal(1, \"a write after a wide release read %h\", "
      "w);\n"
      "\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  const auto strict = RunLyraFrom(lyra, *tmp_or, "check --top Test part.sv");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
      << "the default reading accepted it";

  const auto forced = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --compat all --top Test part.sv", backend));
  ASSERT_THAT(forced, ExitedWithCode(0)) << forced.stderr_text;
  EXPECT_NE(forced.stdout_text.find("All checks passed"), std::string::npos)
      << forced.stdout_text;

  // A target that is no net, variable or select of one is a force the front
  // end builds nothing for even under the reading that takes bits of a
  // variable, so it is refused where it is written rather than run.
  WriteFile(
      *tmp_or / "stream.sv",
      "module Test;\n"
      "  logic [3:0] b, c;\n"
      "  initial begin\n"
      "    force {>>{b, c}} = 8'h5a;\n"
      "  end\n"
      "endmodule\n");
  const auto stream = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --compat all --top Test stream.sv", backend));
  EXPECT_THAT(stream, ExitedWithCode(Ne(0))) << stream.stdout_text;
  EXPECT_NE(
      stream.stderr_text.find(
          "error: this statement has no behaviour to simulate"),
      std::string::npos)
      << stream.stderr_text;
}

// A force from foreign code is a procedural force (LRM 38.34), so under the
// reading that takes a part of a variable it takes one too: a bit, a member of
// a packed structure, an element of an array, a member of an unpacked
// structure and a member of an unpacked union, which every member reads (LRM
// 7.3), each held against the design's own writes as a part the design forced
// is, and each released with the value it holds after. The standard reading
// forbids every one of them (LRM 10.6.2), which is a refusal of what the
// standard forbids and not of something not yet carried out.
TEST(LyraRun, AForeignForceTakesAPartAsTheBuildReadsTheStandard) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "parts.sv",
      "module Test;\n"
      "  import \"DPI-C\" context function int force_parts();\n"
      "  import \"DPI-C\" context function int release_parts();\n"
      "  typedef struct packed { bit [3:0] hi; bit [3:0] lo; } nibbles_t;\n"
      "  typedef struct { int a; int b; } pair_t;\n"
      "  typedef union { int a; int b; } overlay_t;\n"
      "  logic [7:0] v = 8'h00;\n"
      "  nibbles_t ps = 8'h35;\n"
      "  int arr[0:3];\n"
      "  pair_t us;\n"
      "  overlay_t un;\n"
      "  initial begin\n"
      "    #1 if (force_parts() != 0) $fatal(1, \"a part's force failed\");\n"
      "    v = 8'h00;\n"
      "    ps = 8'h00;\n"
      "    arr[2] = 0;\n"
      "    arr[1] = 5;\n"
      "    us = '{1, 0};\n"
      "    un.b = 0;\n"
      "    #1;\n"
      "    if (v !== 8'h08) $fatal(1, \"v reads %h\", v);\n"
      "    if (ps !== 8'hc0) $fatal(1, \"ps reads %h\", ps);\n"
      "    if (arr[2] !== 9 || arr[1] !== 5)\n"
      "      $fatal(1, \"arr reads %0d and %0d\", arr[2], arr[1]);\n"
      "    if (us.a !== 1 || us.b !== 7)\n"
      "      $fatal(1, \"us reads %0d and %0d\", us.a, us.b);\n"
      "    if (un.a !== 4 || un.b !== 4) $fatal(1, \"un reads %0d\", un.b);\n"
      "    if (release_parts() != 0) $fatal(1, \"a part's release failed\");\n"
      "    v = 8'h00;\n"
      "    ps = 8'h00;\n"
      "    #1;\n"
      "    if (v !== 8'h00 || ps !== 8'h00)\n"
      "      $fatal(1, \"a write after the release read %h, %h\", v, ps);\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <stddef.h>\n"
      "#include <sv_vpi_user.h>\n"
      "static int Put(const char* name, PLI_INT32 flags, int value) {\n"
      "  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);\n"
      "  s_vpi_value v = {\n"
      "      .format = vpiIntVal,\n"
      "      .value.integer = flags == vpiReleaseFlag ? -1 : value};\n"
      "  s_vpi_error_info info;\n"
      "  if (h == NULL) return 1;\n"
      "  vpi_put_value(h, &v, NULL, flags);\n"
      "  if (vpi_chk_error(&info) != 0) {\n"
      "    vpi_printf(\"refused: %s\\n\", info.message);\n"
      "    return 1;\n"
      "  }\n"
      "  return flags == vpiReleaseFlag && v.value.integer != value;\n"
      "}\n"
      "int force_parts(void) {\n"
      "  return Put(\"Test.v[3]\", vpiForceFlag, 1) +\n"
      "         Put(\"Test.ps.hi\", vpiForceFlag, 12) +\n"
      "         Put(\"Test.arr[2]\", vpiForceFlag, 9) +\n"
      "         Put(\"Test.us.b\", vpiForceFlag, 7) +\n"
      "         Put(\"Test.un.a\", vpiForceFlag, 4);\n"
      "}\n"
      "int release_parts(void) {\n"
      "  return Put(\"Test.v[3]\", vpiReleaseFlag, 1) +\n"
      "         Put(\"Test.ps.hi\", vpiReleaseFlag, 12) +\n"
      "         Put(\"Test.arr[2]\", vpiReleaseFlag, 9) +\n"
      "         Put(\"Test.us.b\", vpiReleaseFlag, 7) +\n"
      "         Put(\"Test.un.a\", vpiReleaseFlag, 4);\n"
      "}\n");

  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --mir-verify-each --compat all --dpi-link "
          "foreign.c --top Test parts.sv",
          backend));
  EXPECT_THAT(run, ExitedWithCode(0))
      << backend << ": " << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("All checks passed"), std::string::npos)
      << backend << ": " << run.stdout_text;

  const auto strict = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --mir-verify-each --dpi-link foreign.c --top "
          "Test parts.sv",
          backend));
  std::size_t forbidden = 0;
  for (std::size_t at = strict.stdout_text.find("takes no part of a variable");
       at != std::string::npos;
       at = strict.stdout_text.find("takes no part of a variable", at + 1)) {
    ++forbidden;
  }
  EXPECT_EQ(forbidden, 5U) << backend << ": " << strict.stdout_text;
  EXPECT_EQ(strict.stdout_text.find("not yet supported"), std::string::npos)
      << backend << ": " << strict.stdout_text;
}

// The HDL access UVM ships with -- the latest port of each release -- does what
// `uvm_hdl.svh` says of each routine for every form of path: a whole variable
// of every width up to the largest UVM takes, 4-state and 2-state, a bit, a
// part select, plain or indexed, of a vector numbered either way or through
// negative indices, a member, an element and a part of either, with or without
// `$root.`. A read writes every bit it hands back, zero above the path's width
// (LRM 35.5.1.2). A path naming what the design does not have -- bits past the
// end of a vector, a part select whose bounds run against the vector's
// numbering (LRM 11.5.1) -- one that holds no value of bits, or one wider than
// UVM takes, is reported once under the path as given; it changes nothing in
// the design, and a read of it hands back x. Where the VPI says why it found
// nothing -- a net, which it does not yet reach -- the report says so in place
// of a guess that the name is wrong. A scope is a path that exists. A force or
// release of part of a variable is what the build's reading of the standard
// allows (LRM 38.34, 10.6.2): refused and reported under it, taken under the
// tolerant one. Nothing else is printed.
TEST(LyraRun, TheShippedUvmReachesTheDesignAsItDocuments) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  const auto store = lyra::driver::ResolveShippedPortStore(lyra.string());
  ASSERT_TRUE(store.has_value()) << store.error().message;
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "hdl.sv",
      "package uvm_pkg;\n"
      "  `include \"uvm_hdl.svh\"\n"
      "endpackage\n"
      "module Test;\n"
      "  import uvm_pkg::*;\n"
      "  typedef struct packed { logic [6:0] hi; logic [47:0] lo; } pair_t;\n"
      "  logic w1 = 1'b1;\n"
      "  logic [31:0] w32 = 32'hdeadbeef;\n"
      "  logic [32:0] w33 = 33'h1_0000_0002;\n"
      "  logic [63:0] w64 = 64'h0123_4567_89ab_cdef;\n"
      "  logic [99:0] w100 = 100'ha_0000_0000_0000_0000_0000_0003;\n"
      "  logic [1023:0] w1024 = {1'b1, 1022'b0, 1'b1};\n"
      "  logic [1024:0] w1025 = '0;\n"
      "  logic [7:0] fz = 8'b10xz_01xz;\n"
      "  bit [7:0] two = 8'h5a;\n"
      "  logic [0:15] up = 16'h1234;\n"
      "  logic [3:-4] neg = 8'h5c;\n"
      "  pair_t s = '{hi: 7'h55, lo: 48'h1234_5678_9abc};\n"
      "  logic [7:0] mem [0:3] = '{8'h10, 8'h21, 8'h32, 8'h43};\n"
      "  logic [15:0] v = 16'h1234;\n"
      "  wire [7:0] n = 8'h3c;\n"
      "  int failures = 0;\n"
      "  function automatic void did(string what, int got, int want);\n"
      "    if (got !== want) begin\n"
      "      $display(\"FAIL %s answered %0d\", what, got);\n"
      "      failures++;\n"
      "    end\n"
      "  endfunction\n"
      "  function automatic void holds(string what, uvm_hdl_data_t got,\n"
      "                                uvm_hdl_data_t want);\n"
      "    if (got !== want) begin\n"
      "      $display(\"FAIL %s holds %h\", what, got);\n"
      "      failures++;\n"
      "    end\n"
      "  endfunction\n"
      "  function automatic void reads(string path, int ok, uvm_hdl_data_t "
      "want);\n"
      "    uvm_hdl_data_t got = 'x;\n"
      "    did({\"read \", path}, uvm_hdl_read(path, got), ok);\n"
      "    holds({\"read \", path}, got, want);\n"
      "  endfunction\n"
      "  initial begin\n"
      "    uvm_hdl_data_t got;\n"
      "    int tolerant = $test$plusargs(\"tolerant\");\n"
      "    #1;\n"
      "    did(\"check Test.w32\", uvm_hdl_check_path(\"Test.w32\"), 1);\n"
      "    did(\"check Test.w32[15:8]\", "
      "uvm_hdl_check_path(\"Test.w32[15:8]\"), "
      "1);\n"
      "    did(\"check Test.w32[3]\", uvm_hdl_check_path(\"Test.w32[3]\"), "
      "1);\n"
      "    did(\"check Test.s.lo\", uvm_hdl_check_path(\"Test.s.lo\"), 1);\n"
      "    did(\"check $root.Test.w32\", "
      "uvm_hdl_check_path(\"$root.Test.w32\"), "
      "1);\n"
      "    did(\"check Test.s[63:0]\", uvm_hdl_check_path(\"Test.s[63:0]\"), "
      "0);\n"
      "    did(\"check Test.nope\", uvm_hdl_check_path(\"Test.nope\"), 0);\n"
      "    did(\"check Test\", uvm_hdl_check_path(\"Test\"), 1);\n"
      "    reads(\"Test.w1\", 1, 1'b1);\n"
      "    reads(\"Test.w32\", 1, 32'hdeadbeef);\n"
      "    reads(\"Test.w33\", 1, 33'h1_0000_0002);\n"
      "    reads(\"Test.w64\", 1, 64'h0123_4567_89ab_cdef);\n"
      "    reads(\"Test.w100\", 1, 100'ha_0000_0000_0000_0000_0000_0003);\n"
      "    reads(\"Test.w1024\", 1, {1'b1, 1022'b0, 1'b1});\n"
      "    reads(\"Test.fz\", 1, 8'b10xz_01xz);\n"
      "    reads(\"Test.two\", 1, 8'h5a);\n"
      "    reads(\"Test.w32[4]\", 1, 1'b0);\n"
      "    reads(\"Test.w32[15:8]\", 1, 8'hbe);\n"
      "    reads(\"Test.w32[8+:8]\", 1, 8'hbe);\n"
      "    reads(\"Test.w32[15-:8]\", 1, 8'hbe);\n"
      "    reads(\"Test.up[4:11]\", 1, 8'h23);\n"
      "    reads(\"Test.up[4+:8]\", 1, 8'h23);\n"
      "    reads(\"Test.up[11-:8]\", 1, 8'h23);\n"
      "    reads(\"Test.neg[-1:-4]\", 1, 4'hc);\n"
      "    reads(\"Test.neg[-4+:4]\", 1, 4'hc);\n"
      "    reads(\"Test.s.lo\", 1, 48'h1234_5678_9abc);\n"
      "    reads(\"Test.s.lo[7:0]\", 1, 8'hbc);\n"
      "    reads(\"Test.mem[2]\", 1, 8'h32);\n"
      "    reads(\"Test.mem[2][3:0]\", 1, 4'h2);\n"
      "    reads(\"$root.Test.w32\", 1, 32'hdeadbeef);\n"
      "    reads(\"Test.w1025\", 0, 'x);\n"
      "    reads(\"Test.s[63:0]\", 0, 'x);\n"
      "    reads(\"Test.nope\", 0, 'x);\n"
      "    reads(\"Test.w32[8:15]\", 0, 'x);\n"
      "    reads(\"Test\", 0, 'x);\n"
      "    reads(\"Test.n\", 0, 'x);\n"
      "    reads(\"Test.n[3:0]\", 0, 'x);\n"
      "    reads(\"Test.w64\", 1, 64'h0123_4567_89ab_cdef);\n"
      "    did(\"deposit Test.v[3:0]\", uvm_hdl_deposit(\"Test.v[3:0]\", "
      "4'hf), "
      "1);\n"
      "    #1 holds(\"v\", v, 16'h123f);\n"
      "    did(\"deposit Test.v\", uvm_hdl_deposit(\"Test.v\", 16'h5555), 1);\n"
      "    #1 holds(\"v\", v, 16'h5555);\n"
      "    did(\"deposit Test.nope\", uvm_hdl_deposit(\"Test.nope\", 1), 0);\n"
      "    did(\"deposit Test.s[63:0]\", uvm_hdl_deposit(\"Test.s[63:0]\", "
      "'1), "
      "0);\n"
      "    #1 holds(\"s\", s, {7'h55, 48'h1234_5678_9abc});\n"
      "    did(\"deposit Test.w1025\", uvm_hdl_deposit(\"Test.w1025\", 1), "
      "0);\n"
      "    did(\"force Test.v\", uvm_hdl_force(\"Test.v\", 16'hbeef), 1);\n"
      "    v = 16'h0;\n"
      "    #1 holds(\"forced v\", v, 16'hbeef);\n"
      "    got = 'x;\n"
      "    did(\"release_and_read Test.v\", "
      "uvm_hdl_release_and_read(\"Test.v\", "
      "got), 1);\n"
      "    holds(\"released v\", got, 16'hbeef);\n"
      "    did(\"release Test.v\", uvm_hdl_release(\"Test.v\"), 1);\n"
      "    v = 16'h1234;\n"
      "    did(\"force Test.v[3:0]\", uvm_hdl_force(\"Test.v[3:0]\", 4'h0), "
      "tolerant);\n"
      "    v = 16'hffff;\n"
      "    #1 holds(\"v under a part's force\", v, tolerant ? 16'hfff0 : "
      "16'hffff);\n"
      "    got = 'x;\n"
      "    did(\"release_and_read Test.v[3:0]\",\n"
      "        uvm_hdl_release_and_read(\"Test.v[3:0]\", got), tolerant);\n"
      "    holds(\"released part\", got, tolerant ? 4'h0 : 'x);\n"
      "    v = 16'hffff;\n"
      "    #1 holds(\"v after the release\", v, 16'hffff);\n"
      "    $display(\"%0d checks failed\", failures);\n"
      "  end\n"
      "endmodule\n");
  // UVM's own C reports through its class library; this one prints each
  // report whole.
  WriteFile(
      *tmp_or / "report.c",
      "#include <vpi_user.h>\n"
      "void m_uvm_report_dpi(int severity, char* id, char* message,\n"
      "                      int verbosity, char* file, int linenum) {\n"
      "  vpi_printf((PLI_BYTE8*)\"%s %s %s\\n\",\n"
      "             severity == 2 ? \"UVM_ERROR\" : \"UVM_OTHER\", id, "
      "message);\n"
      "}\n");

  const std::string too_wide =
      "uvm_reg : hdl path 'Test.w1025' is 1025 bits, but the maximum size is "
      "1024.  You can increase the maximum via a compile-time flag: "
      "+define+UVM_HDL_MAX_WIDTH=<value>\n";
  const std::string misnamed =
      " Either the name is incorrect, or you may not have PLI/ACC visibility "
      "to that name\n";
  for (const std::string_view release : {"1.2", "2020.3.1"}) {
    const std::vector<std::int64_t> port_versions =
        lyra::ports::PortVersionsIn(*store, "uvm", release);
    ASSERT_FALSE(port_versions.empty()) << release;
    const std::filesystem::path dpi = *store / "uvm" / release /
                                      std::to_string(port_versions.back()) /
                                      "src" / "dpi";
    WriteFile(
        *tmp_or / "lyra.toml",
        std::format(
            "[library]\nname = \"hdl\"\nfiles = [\"hdl.sv\"]\n"
            "incdir = [\"{0}\"]\n"
            "dpi = [\"{0}/uvm_hdl.c\", \"report.c\"]\n"
            "dpi_defines = [\"UVM_HDL_VPI\"]\n"
            "\n[design]\ntop = [\"Test\"]\n",
            dpi.string()));
    for (const bool tolerant : {false, true}) {
      const auto run = RunLyraFrom(
          lyra, *tmp_or,
          std::format(
              "run --backend {}{}", backend,
              tolerant ? " --compat all -- +tolerant" : ""));
      EXPECT_THAT(run, ExitedWithCode(0))
          << "UVM " << release << " " << backend << ": " << run.stderr_text;
      const std::string refused =
          tolerant
              ? ""
              : "UVM_ERROR UVM/DPI/HDL_SET set: unable to force hdl path "
                "(Test.v[3:0])\n a force takes no part of a variable\n"
                "UVM_ERROR UVM/DPI/HDL_SET set: unable to release hdl path "
                "(Test.v[3:0])\n a release takes no part of a variable\n";
      EXPECT_EQ(
          run.stdout_text,
          "UVM_ERROR UVM/DPI/HDL_GET " + too_wide +
              "UVM_ERROR UVM/DPI/HDL_GET get: unable to locate hdl path "
              "(Test.s[63:0])\n" +
              misnamed +
              "UVM_ERROR UVM/DPI/HDL_GET get: unable to locate hdl path "
              "(Test.nope)\n" +
              misnamed +
              "UVM_ERROR UVM/DPI/HDL_GET get: unable to locate hdl path "
              "(Test.w32[8:15])\n" +
              misnamed +
              "UVM_ERROR UVM/DPI/HDL_GET get: unable to read hdl path "
              "(Test)\n It holds no value of bits\n"
              "UVM_ERROR UVM/DPI/HDL_GET get: unable to locate hdl path "
              "(Test.n)\n a handle to a net is not yet supported\n"
              "UVM_ERROR UVM/DPI/HDL_GET get: unable to locate hdl path "
              "(Test.n[3:0])\n a handle to a net is not yet supported\n"
              "UVM_ERROR UVM/DPI/HDL_SET set: unable to locate hdl path "
              "(Test.nope)\n" +
              misnamed +
              "UVM_ERROR UVM/DPI/HDL_SET set: unable to locate hdl path "
              "(Test.s[63:0])\n" +
              misnamed + "UVM_ERROR UVM/DPI/HDL_SET " + too_wide + refused +
              "0 checks failed\n")
          << "UVM " << release << " " << backend
          << (tolerant ? " under --compat all" : "");
    }
  }
}

// What a routine reaching a variable meets is never raised into foreign code.
// A read the design cannot do -- a member of a tagged union other than the one
// its tag names (LRM 7.3.2), here asked for by a string member's size -- is
// that read's error (LRM 38.2), and the run goes on, foreign code writing the
// design after it; listing the entries of an associative array with a
// wildcard index and naming an entry keyed by a class handle are refused as
// not yet supported.
TEST(LyraRun, AForeignRoutineRaisesNothingIntoForeignCode) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "boundary.sv",
      "module Test;\n"
      "  import \"DPI-C\" context function void look();\n"
      "  class Key; endclass\n"
      "  typedef union tagged { int a; string s; } either_t;\n"
      "  either_t either = tagged a 5;\n"
      "  int by_object[Key];\n"
      "  int wild[*];\n"
      "  int counter;\n"
      "  initial begin\n"
      "    static Key key = new;\n"
      "    by_object[key] = 3;\n"
      "    wild[300] = 1;\n"
      "    look();\n"
      "    $display(\"the run went on with %0d\", counter);\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <stddef.h>\n"
      "#include <sv_vpi_user.h>\n"
      "static void Report(void) {\n"
      "  s_vpi_error_info info;\n"
      "  if (vpi_chk_error(&info) != 0) vpi_printf(\"refused: %s\\n\",\n"
      "                                        info.message);\n"
      "}\n"
      "void look(void) {\n"
      "  vpiHandle keyed = vpi_handle_by_name(\"Test.by_object\", NULL);\n"
      "  vpiHandle entries = vpi_iterate(vpiVarSelect, keyed);\n"
      "  vpi_get_str(vpiName, vpi_scan(entries));\n"
      "  Report();\n"
      "  vpiHandle wild = vpi_handle_by_name(\"Test.wild\", NULL);\n"
      "  vpi_iterate(vpiVarSelect, wild);\n"
      "  Report();\n"
      "  vpiHandle text = vpi_handle_by_name(\"Test.either.s\", NULL);\n"
      "  vpi_get(vpiSize, text);\n"
      "  Report();\n"
      "  char letter[] = \"x\";\n"
      "  s_vpi_value word = {.format = vpiStringVal, .value.str = letter};\n"
      "  vpi_put_value(text, &word, NULL, vpiNoDelay);\n"
      "  Report();\n"
      "  s_vpi_value one = {.format = vpiIntVal, .value.integer = 1};\n"
      "  vpi_put_value(vpi_handle_by_name(\"Test.counter\", NULL), &one,\n"
      "                NULL, vpiNoDelay);\n"
      "  Report();\n"
      "}\n");

  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --dpi-link foreign.c --top Test boundary.sv",
          backend));
  const std::string output = run.stdout_text + run.stderr_text;
  EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << output;
  std::size_t refused = 0;
  for (std::size_t at = output.find("not yet supported");
       at != std::string::npos; at = output.find("not yet supported", at + 1)) {
    ++refused;
  }
  EXPECT_EQ(refused, 2U) << backend << ": " << output;
  EXPECT_NE(
      output.find(
          "refused: read of a tagged union member inconsistent "
          "with the current tag"),
      std::string::npos)
      << backend << ": " << output;
  EXPECT_NE(
      output.find(
          "refused: write to a tagged union member inconsistent "
          "with the current tag"),
      std::string::npos)
      << backend << ": " << output;
  EXPECT_NE(output.find("the run went on with 1"), std::string::npos)
      << backend << ": " << output;
  EXPECT_EQ(output.find("internal error"), std::string::npos)
      << backend << ": " << output;
  EXPECT_EQ(output.find("terminate"), std::string::npos)
      << backend << ": " << output;
}

// A part of a variable written from foreign code (LRM 38.34) stands until the
// process writing that part is next triggered, which then writes it again, how
// often so ever its inputs moved before without mattering to it.
TEST(LyraRun, AProcessWritesAgainThePartForeignCodeWrote) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "written.sv",
      "module Test;\n"
      "  import \"DPI-C\" context function void put();\n"
      "  logic clk = 0;\n"
      "  logic [3:0] en = 0, bits;\n"
      "  int items[4];\n"
      "  for (genvar i = 0; i < 4; i++) begin : g\n"
      "    always @(clk or en) bits[i] = clk & en[i];\n"
      "    always @(clk or en) items[i] = clk && en[i] ? 5 : 0;\n"
      "  end\n"
      "  initial begin\n"
      "    repeat (4) begin\n"
      "      repeat (12) #1 clk = ~clk;\n"
      "      #1 put();\n"
      "      #1 if (bits !== 4'b0100 || items[2] !== 9)\n"
      "        $fatal(1, \"put %b, %0d\", bits, items[2]);\n"
      "      clk = ~clk;\n"
      "      #1 if (bits !== 0 || items[2] !== 0)\n"
      "        $fatal(1, \"written again %b, %0d\", bits, items[2]);\n"
      "    end\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <stddef.h>\n"
      "#include <sv_vpi_user.h>\n"
      "static void Put(const char* name, int value) {\n"
      "  s_vpi_value v = {.format = vpiIntVal, .value.integer = value};\n"
      "  vpi_put_value(vpi_handle_by_name((PLI_BYTE8*)name, NULL), &v, NULL,\n"
      "                vpiNoDelay);\n"
      "}\n"
      "void put(void) {\n"
      "  Put(\"Test.bits[2]\", 1);\n"
      "  Put(\"Test.items[2]\", 9);\n"
      "}\n");

  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --dpi-link foreign.c --top Test written.sv",
          backend));
  EXPECT_THAT(run, ExitedWithCode(0))
      << backend << ": " << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("All checks passed"), std::string::npos)
      << backend << ": " << run.stdout_text;
}

// Foreign code calling into the design after the process that called it was
// disabled runs nothing of the design (LRM 35.9): a read through VPI is
// refused as an export's call would be, while a handle made before it is
// still named by the key it reached (LRM 7.8.4), and the disable takes the
// process out of its block as the import returns.
TEST(LyraRun, AForeignReadAfterItsCallerWasDisabledRunsNothing) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "disabled.sv",
      "module Test;\n"
      "  import \"DPI-C\" context task look();\n"
      "  export \"DPI-C\" task stop;\n"
      "  int counter = 5;\n"
      "  int by_byte[byte];\n"
      "  initial by_byte[44] = 1;\n"
      "  task stop;\n"
      "    disable blk;\n"
      "  endtask\n"
      "  initial begin\n"
      "    begin : blk\n"
      "      look();\n"
      "      $display(\"after the call\");\n"
      "    end\n"
      "    $display(\"after the block\");\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <stddef.h>\n"
      "#include <svdpi.h>\n"
      "#include <sv_vpi_user.h>\n"
      "extern int stop(void);\n"
      "int look(void) {\n"
      "  vpiHandle by_byte = vpi_handle_by_name(\"Test.by_byte\", NULL);\n"
      "  vpiHandle cast = vpi_handle_by_index(by_byte, 300);\n"
      "  stop();\n"
      "  vpi_printf(\"named %s\\n\", vpi_get_str(vpiName, cast));\n"
      "  s_vpi_value v = {.format = vpiIntVal, .value.integer = -1};\n"
      "  vpi_get_value(vpi_handle_by_name(\"Test.counter\", NULL), &v);\n"
      "  s_vpi_error_info info;\n"
      "  if (vpi_chk_error(&info) != 0)\n"
      "    vpi_printf(\"refused: %s\\n\", info.message);\n"
      "  else\n"
      "    vpi_printf(\"read %d\\n\", v.value.integer);\n"
      "  svAckDisabledState();\n"
      "  return 1;\n"
      "}\n");

  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --dpi-link foreign.c --top Test disabled.sv",
          backend));
  EXPECT_THAT(run, ExitedWithCode(0))
      << backend << ": " << run.stdout_text << run.stderr_text;
  EXPECT_NE(
      run.stdout_text.find("refused: what called into foreign code has ended"),
      std::string::npos)
      << backend << ": " << run.stdout_text;
  EXPECT_NE(run.stdout_text.find("named by_byte[44]"), std::string::npos)
      << backend << ": " << run.stdout_text;
  EXPECT_EQ(run.stdout_text.find("after the call"), std::string::npos)
      << backend << ": " << run.stdout_text;
  EXPECT_NE(run.stdout_text.find("after the block"), std::string::npos)
      << backend << ": " << run.stdout_text;
}

// A dimension of an open array the formal sizes takes an actual of that many
// elements (LRM 7.6, 35.5.6.1), so an actual whose size the program fixes while
// it runs fails the design at the call where it holds another number.
TEST(LyraRun, AnActualOfAnotherSizeFailsTheOpenArrayCall) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "short.sv",
      "module Test;\n"
      "  import \"DPI-C\" function int count(input int a[3][]);\n"
      "  int rows[][];\n"
      "  initial begin\n"
      "    rows = new[2];\n"
      "    foreach (rows[i]) rows[i] = new[2];\n"
      "    $display(\"%0d\", count(rows));\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <svdpi.h>\n"
      "int count(const svOpenArrayHandle a) { return svSize(a, 1); }\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --dpi-link foreign.c --top Test short.sv",
          backend));
  EXPECT_THAT(run, ExitedWithCode(Ne(0)))
      << backend << ": " << run.stdout_text << run.stderr_text;
  EXPECT_NE(
      run.stderr_text.find(
          "short.sv:7:21: error: an array passed to a DPI-C import holds "
          "another number of elements than its formal declares"),
      std::string::npos)
      << backend << ": " << run.stderr_text;
}

// A narrow integer crosses as the C type its signedness selects (LRM Annex
// H.7.4), and C code reads the whole register it arrives in, so each side has
// to extend it as that type is extended. Optimized foreign code is what relies
// on that: unoptimized code extends again whatever it receives.
TEST(LyraRun, ANarrowIntegerKeepsItsValueInOptimizedForeignCode) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "narrow.sv",
      "module Test;\n"
      "  import \"DPI-C\" function int from_byte(input byte v);\n"
      "  import \"DPI-C\" function int from_ubyte(input byte unsigned v);\n"
      "  import \"DPI-C\" function int from_short(input shortint v);\n"
      "  import \"DPI-C\" function int from_ushort(\n"
      "      input shortint unsigned v);\n"
      "  import \"DPI-C\" context function int from_exports(\n"
      "      input int which, input int v);\n"
      "  export \"DPI-C\" function to_byte;\n"
      "  export \"DPI-C\" function to_ubyte;\n"
      "  export \"DPI-C\" function to_short;\n"
      "  export \"DPI-C\" function to_ushort;\n"
      "  function byte to_byte(input int v);\n"
      "    return byte'(v);\n"
      "  endfunction\n"
      "  function byte unsigned to_ubyte(input int v);\n"
      "    return v[7:0];\n"
      "  endfunction\n"
      "  function shortint to_short(input int v);\n"
      "    return shortint'(v);\n"
      "  endfunction\n"
      "  function shortint unsigned to_ushort(input int v);\n"
      "    return v[15:0];\n"
      "  endfunction\n"
      "  int v = -5;\n"
      "  initial begin\n"
      "    $display(\"in %0d %0d %0d %0d\", from_byte(byte'(v)),\n"
      "             from_ubyte(v[7:0]), from_short(shortint'(v)),\n"
      "             from_ushort(v[15:0]));\n"
      "    $display(\"out %0d %0d %0d %0d\", from_exports(0, v),\n"
      "             from_exports(1, v), from_exports(2, v),\n"
      "             from_exports(3, v));\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "int from_byte(signed char v) { return v; }\n"
      "int from_ubyte(unsigned char v) { return v; }\n"
      "int from_short(short v) { return v; }\n"
      "int from_ushort(unsigned short v) { return v; }\n"
      "signed char to_byte(int v);\n"
      "unsigned char to_ubyte(int v);\n"
      "short to_short(int v);\n"
      "unsigned short to_ushort(int v);\n"
      "int from_exports(int which, int v) {\n"
      "  switch (which) {\n"
      "    case 0: return to_byte(v);\n"
      "    case 1: return to_ubyte(v);\n"
      "    case 2: return to_short(v);\n"
      "    default: return to_ushort(v);\n"
      "  }\n"
      "}\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} -O2 --dpi-link foreign.c --top Test narrow.sv",
          backend));
  ASSERT_THAT(run, ExitedWithCode(0))
      << backend << ": " << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("in -5 251 -5 65531\n"), std::string::npos)
      << backend << ": " << run.stdout_text;
  EXPECT_NE(run.stdout_text.find("out -5 251 -5 65531\n"), std::string::npos)
      << backend << ": " << run.stdout_text;
}

// An imported task returns 1 where a disable ended its execution and 0 where
// none did, whether or not it may call back into the design, and an imported
// function a disable ended calls `svAckDisabledState` before it returns, and
// neither calls an exported subroutine once it is disabled; the simulator
// checks each (LRM 35.9 items b, c and d). An import that breaks one fails the
// design at the call, and nothing after the call runs, within the disabled
// block or past it.
TEST(LyraRun, AnImportThatBreaksTheDisableProtocolFailsAtItsCall) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  struct Breach {
    std::string_view import;
    std::string_view foreign;
    std::string_view report;
  };
  constexpr std::string_view kNotDisabled =
      "an imported task returned 1 while its execution thread was not in the "
      "disabled state";
  for (const Breach& breach :
       {Breach{
            .import = "task act()",
            .foreign = "int act(void) { return 1; }\n",
            .report = kNotDisabled},
        Breach{
            .import = "context task act()",
            .foreign = "int act(void) { return 1; }\n",
            .report = kNotDisabled},
        Breach{
            .import = "context task act()",
            .foreign = "void stop(void);\n"
                       "int act(void) { stop(); return 0; }\n",
            .report = "an imported task returned while its execution thread "
                      "was in the disabled state without returning 1"},
        Breach{
            .import = "context function void act()",
            .foreign = "void stop(void);\n"
                       "void act(void) { stop(); }\n",
            .report =
                "an imported function returned while its execution thread was "
                "in the disabled state without calling "
                "'svAckDisabledState'"},
        Breach{
            .import = "context task act()",
            .foreign = "void stop(void);\n"
                       "int act(void) { stop(); stop(); return 1; }\n",
            .report = "foreign code called an exported subroutine after its "
                      "execution thread entered the disabled state"}}) {
    SCOPED_TRACE(breach.report);
    WriteFile(*tmp_or / "foreign.c", breach.foreign);
    WriteFile(
        *tmp_or / "returns.sv", std::format(
                                    "module Test;\n"
                                    "  import \"DPI-C\" {};\n"
                                    "  export \"DPI-C\" function stop;\n"
                                    "  initial begin\n"
                                    "    begin : blk\n"
                                    "      act();\n"
                                    "      $display(\"after the call\");\n"
                                    "    end\n"
                                    "    $display(\"after the block\");\n"
                                    "  end\n"
                                    "  function void stop();\n"
                                    "    disable blk;\n"
                                    "  endfunction\n"
                                    "endmodule\n",
                                    breach.import));
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --dpi-link foreign.c --top Test returns.sv",
            backend));
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << ": " << run.stdout_text << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(
            std::format("returns.sv:6:7: error: {}", breach.report)),
        std::string::npos)
        << backend << ": " << run.stderr_text;
    EXPECT_EQ(run.stdout_text.find("after the"), std::string::npos)
        << backend << ": " << run.stdout_text;
  }
}

// An imported function may not call an exported task (LRM 35.8), though it was
// itself called under an imported task, whose foreign code may. The call fails
// the design where the function is called, the task does not start, and nothing
// after the call runs.
TEST(LyraRun, AnExportedTaskCalledFromAnImportedFunctionFailsAtItsCall) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "foreign.c",
      "int nap(void);\n"
      "int inner(void);\n"
      "int outer(void) { return inner(); }\n"
      "void act(void) { nap(); }\n");
  for (const std::string_view start : {"act()", "outer()"}) {
    SCOPED_TRACE(start);
    WriteFile(
        *tmp_or / "task.sv",
        std::format(
            "module Test;\n"
            "  import \"DPI-C\" context function void act();\n"
            "  import \"DPI-C\" context task outer();\n"
            "  export \"DPI-C\" task nap;\n"
            "  export \"DPI-C\" task inner;\n"
            "  task nap();\n"
            "    $display(\"in the task\");\n"
            "  endtask\n"
            "  task inner();\n"
            "    act();\n"
            "    $display(\"after the call\");\n"
            "  endtask\n"
            "  initial begin\n"
            "    {};\n"
            "    $display(\"after the call\");\n"
            "  end\n"
            "endmodule\n",
            start));
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --dpi-link foreign.c --top Test task.sv",
            backend));
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << ": " << run.stdout_text << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(
            std::format(
                "task.sv:{}:5: error: foreign code called an exported task "
                "from an imported function",
                start == "act()" ? 14 : 10)),
        std::string::npos)
        << backend << ": " << run.stderr_text;
    EXPECT_EQ(run.stdout_text.find("the"), std::string::npos)
        << backend << ": " << run.stdout_text;
  }
}

// A virtual interface holding null fails the design at any use (LRM 25.9), a
// call of an import its interface declares included, in the scope of which the
// import would run and its defaults would be evaluated.
TEST(LyraRun, AnImportCalledThroughANullVirtualInterfaceFailsAtItsCall) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "foreign.c",
      "int act(void) { return 0; }\n"
      "void take(int v) {}\n");
  for (const std::string_view import :
       {"import \"DPI-C\" context function int act()",
        "import \"DPI-C\" context task act()", "import \"DPI-C\" task act()",
        "import \"DPI-C\" take = function void act(input int v = base)"}) {
    SCOPED_TRACE(import);
    WriteFile(
        *tmp_or / "held.sv", std::format(
                                 "interface Bus;\n"
                                 "  int base;\n"
                                 "  {};\n"
                                 "endinterface\n"
                                 "module Test;\n"
                                 "  virtual Bus held;\n"
                                 "  initial begin\n"
                                 "    held.act();\n"
                                 "    $display(\"after the call\");\n"
                                 "  end\n"
                                 "endmodule\n",
                                 import));
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --dpi-link foreign.c --top Test held.sv",
            backend));
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << ": " << run.stdout_text << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(
            "held.sv:8:5: error: use of a null virtual interface"),
        std::string::npos)
        << backend << ": " << run.stderr_text;
    EXPECT_EQ(run.stdout_text.find("after"), std::string::npos)
        << backend << ": " << run.stdout_text;
  }
}

// A `ref` formal is allowed only in an automatic subroutine (LRM 13.5.2), and
// run when the caller asks for it in a static one. A formal bound by reference
// stands for the actual each call binds and holds no storage of its own, so it
// writes that actual whatever lifetime the subroutine gives its other items, a
// package's task as much as a module's.
TEST(LyraRun, AReferenceFormalOfAStaticSubroutineWritesItsActual) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "ref.sv",
      "package P;\n"
      "  task bump(ref int r);\n"
      "    r = r + 1;\n"
      "  endtask\n"
      "endpackage\n"
      "module Test;\n"
      "  int x = 1;\n"
      "  int y = 10;\n"
      "  task add_two(ref int r);\n"
      "    r = r + 2;\n"
      "  endtask\n"
      "  initial begin\n"
      "    P::bump(x);\n"
      "    P::bump(y);\n"
      "    add_two(x);\n"
      "    if (x !== 4 || y !== 11)\n"
      "      $fatal(1, \"the actuals read %0d and %0d, expected 4 and 11\", x, "
      "y);\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  const auto strict = RunLyraFrom(lyra, *tmp_or, "check --top Test ref.sv");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
      << "the default reading accepted it";

  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --compat all --top Test ref.sv", backend));
  ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("All checks passed"), std::string::npos)
      << backend << ": " << run.stdout_text;
}

// LRM 25.9 forbids a virtual interface of an interface whose code names
// something outside it, and asked, Lyra runs one: the name is resolved from
// where the instance a value holds stands, as a name into that instance would
// be from outside, so one handle reaches a different landing through each
// instance it holds, through the interface's own subroutine, one of an
// interface it holds, one of a generate block in it, one reading the
// interface's own parameter beside the name, a variable's initializer, a
// continuous assignment, what a coverpoint of a stated type samples, and a
// clocking event's qualifier, which holds or not whatever the type of what it
// lands on. A parameterization no instance has is still a type a variable may
// be declared of, which holds nothing but null.
TEST(LyraRun, AVirtualInterfaceNamesOutsideItsInterfaceWhenAsked) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "upward.sv",
      "module Child;\n"
      "  localparam int K = 4;\n"
      "  int calls;\n"
      "  logic en = 1;\n"
      "  function automatic void f(); calls = calls + 1; endfunction\n"
      "endmodule\n"
      "module Other;\n"
      "  localparam int K = 40;\n"
      "  int pad;\n"
      "  int calls;\n"
      "  logic [7:0] en = 8'h2;\n"
      "  function automatic void f(); calls = calls + 10; endfunction\n"
      "endmodule\n"
      "interface Inner;\n"
      "  function automatic void h(); child_inst.f(); endfunction\n"
      "endinterface\n"
      "interface Ifc #(parameter int N = 1);\n"
      "  logic [N-1:0] w;\n"
      "  int k = child_inst.K;\n"
      "  wire [31:0] seen;\n"
      "  assign seen = child_inst.calls;\n"
      "  Inner inr ();\n"
      "  function automatic void g(); child_inst.f(); endfunction\n"
      "  function automatic void gi(); inr.h(); endfunction\n"
      "  if (1) begin : blk\n"
      "    function automatic void b(); child_inst.f(); endfunction\n"
      "  end\n"
      "  function automatic void gb(); blk.b(); endfunction\n"
      "  function automatic int nk(); return N + child_inst.K; endfunction\n"
      "  covergroup cg;\n"
      "    int cp : coverpoint child_inst.calls {\n"
      "      bins few = {[0:9]};\n"
      "      bins many = {[10:99]};\n"
      "    }\n"
      "  endgroup\n"
      "  cg cov = new;\n"
      "  function automatic void sample(); cov.sample(); endfunction\n"
      "  function automatic real covered(); return cov.get_coverage();\n"
      "  endfunction\n"
      "  logic clk = 0;\n"
      "  clocking cb @(posedge clk iff child_inst.en);\n"
      "  endclocking\n"
      "endinterface\n"
      "module Wrap;\n"
      "  Ifc ifc_inst ();\n"
      "endmodule\n"
      "module M;\n"
      "  Child child_inst ();\n"
      "  Wrap wrap_inst ();\n"
      "endmodule\n"
      "module N;\n"
      "  Other child_inst ();\n"
      "  Wrap wrap_inst ();\n"
      "endmodule\n"
      "class C;\n"
      "  virtual Ifc vif;\n"
      "  virtual Ifc #(7) unbuilt;\n"
      "endclass\n"
      "module Test;\n"
      "  M m ();\n"
      "  N n ();\n"
      "  int woke = 0;\n"
      "  initial begin\n"
      "    automatic C c = new;\n"
      "    c.vif = m.wrap_inst.ifc_inst;\n"
      "    c.vif.g();\n"
      "    c.vif.gi();\n"
      "    c.vif.gb();\n"
      "    c.vif = n.wrap_inst.ifc_inst;\n"
      "    c.vif.g();\n"
      "    c.vif.gi();\n"
      "    c.vif.gb();\n"
      "    if (m.child_inst.calls !== 3 || n.child_inst.calls !== 30)\n"
      "      $fatal(1, \"the landings counted %0d and %0d, expected 3 and "
      "30\",\n"
      "             m.child_inst.calls, n.child_inst.calls);\n"
      "    #1;\n"
      "    c.vif = m.wrap_inst.ifc_inst;\n"
      "    if (c.vif.k !== 4 || c.vif.seen !== 3 || c.vif.nk() !== 5)\n"
      "      $fatal(1, \"m's instance read %0d, %0d and %0d, expected 4, 3 "
      "and 5\",\n"
      "             c.vif.k, c.vif.seen, c.vif.nk());\n"
      "    c.vif = n.wrap_inst.ifc_inst;\n"
      "    if (c.vif.k !== 40 || c.vif.seen !== 30 || c.vif.nk() !== 41)\n"
      "      $fatal(1, \"n's instance read %0d, %0d and %0d, expected 40, 30 "
      "and 41\",\n"
      "             c.vif.k, c.vif.seen, c.vif.nk());\n"
      "    c.vif.sample();\n"
      "    n.child_inst.calls = 5;\n"
      "    c.vif.sample();\n"
      "    if (c.vif.covered() != 100.0)\n"
      "      $fatal(1, \"n's instance covered %f, expected 100\", "
      "c.vif.covered());\n"
      "    fork\n"
      "      begin @(c.vif.cb); woke = 1; end\n"
      "    join_none\n"
      "    #1 n.wrap_inst.ifc_inst.clk = 1;\n"
      "    #1 if (woke !== 1)\n"
      "      $fatal(1, \"n's instance did not take its qualifier as true\");\n"
      "    if (c.unbuilt != null)\n"
      "      $fatal(1, \"a type no instance has held something\");\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  const auto strict = RunLyraFrom(lyra, *tmp_or, "check --top Test upward.sv");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
      << "the default reading accepted it";
  EXPECT_NE(
      strict.stderr_text.find("cannot be used in a virtual interface"),
      std::string::npos)
      << strict.stderr_text;

  for (const std::string_view asking :
       {"--allow-virtual-iface-hier-refs", "--compat all"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} {} --top Test upward.sv", backend, asking));
    ASSERT_THAT(run, ExitedWithCode(0))
        << backend << " " << asking << ": " << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("All checks passed"), std::string::npos)
        << backend << " " << asking << ": " << run.stdout_text;
  }
}

// Asked to run a virtual interface of an interface whose code names something
// outside it, Lyra still refuses what the request does not cover: an instance
// of the interface where the name finds nothing is refused where it stands,
// and a name outside the interface in a declaration's type -- a width, or what
// a coverpoint of no stated type samples -- is refused as LRM 25.9 refuses it,
// since only the interface's code is resolved from where the instance stands,
// while its declarations make up the one type every instance held has. A
// clocking event naming outside the interface is not yet supported in any
// instance, and is refused as that in an interface no instance is of too.
TEST(LyraRun, AVirtualInterfaceNamingOutsideItsInterfaceIsRefusedPastCode) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "nothing.sv",
      "module Child;\n"
      "  function automatic void f(); endfunction\n"
      "endmodule\n"
      "interface Ifc;\n"
      "  function automatic void g(); child_inst.f(); endfunction\n"
      "endinterface\n"
      "module M;\n"
      "  Child child_inst ();\n"
      "  Ifc i ();\n"
      "endmodule\n"
      "module Lonely;\n"
      "  Ifc i ();\n"
      "endmodule\n"
      "class C;\n"
      "  virtual Ifc vif;\n"
      "endclass\n"
      "module Test;\n"
      "  M m ();\n"
      "  Lonely l ();\n"
      "  initial begin\n"
      "    automatic C c = new;\n"
      "    c.vif = m.i;\n"
      "    c.vif.g();\n"
      "  end\n"
      "endmodule\n");
  const auto nothing = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --allow-virtual-iface-hier-refs --top Test "
          "nothing.sv",
          backend));
  EXPECT_THAT(nothing, ExitedWithCode(Ne(0))) << nothing.stdout_text;
  EXPECT_NE(
      nothing.stderr_text.find("undeclared identifier 'child_inst'"),
      std::string::npos)
      << nothing.stderr_text;
  EXPECT_NE(nothing.stderr_text.find("Test.l.i"), std::string::npos)
      << nothing.stderr_text;
  EXPECT_EQ(nothing.stderr_text.find("internal error"), std::string::npos)
      << nothing.stderr_text;

  // A width, and a coverpoint whose type is that of what it samples.
  for (const std::string_view member :
       {"  logic [$bits(child_inst.v)-1:0] w;\n",
        "  covergroup cg;\n"
        "    coverpoint child_inst.v;\n"
        "  endgroup\n"}) {
    WriteFile(
        *tmp_or / "declared.sv", std::format(
                                     "module Child;\n"
                                     "  logic [7:0] v;\n"
                                     "endmodule\n"
                                     "interface Ifc;\n"
                                     "{}"
                                     "endinterface\n"
                                     "module M;\n"
                                     "  Child child_inst ();\n"
                                     "  Ifc i ();\n"
                                     "endmodule\n"
                                     "class C;\n"
                                     "  virtual Ifc vif;\n"
                                     "endclass\n"
                                     "module Test;\n"
                                     "  M m ();\n"
                                     "  initial begin\n"
                                     "    automatic C c = new;\n"
                                     "    c.vif = m.i;\n"
                                     "  end\n"
                                     "endmodule\n",
                                     member));
    const auto declared = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --allow-virtual-iface-hier-refs "
            "--allow-hierarchical-const --top Test declared.sv",
            backend));
    EXPECT_THAT(declared, ExitedWithCode(Ne(0)))
        << member << declared.stdout_text;
    EXPECT_NE(
        declared.stderr_text.find("cannot be used in a virtual interface"),
        std::string::npos)
        << member << declared.stderr_text;
  }

  // With no instance of the interface, and with one where the name lands.
  for (const auto& [holder, refusal] :
       {std::pair<std::string_view, std::string_view>{
            "  Child child_inst ();\n",
            "a clocking event reading a name outside the interface declaring "
            "the block is not yet supported"},
        std::pair<std::string_view, std::string_view>{
            "  Child child_inst ();\n  Ifc i ();\n",
            "a clocking event reading 'clk', which the scope declaring the "
            "block does not declare, is not yet supported"}}) {
    WriteFile(
        *tmp_or / "clocked.sv", std::format(
                                    "module Child;\n"
                                    "  logic clk;\n"
                                    "endmodule\n"
                                    "interface Ifc;\n"
                                    "  logic w;\n"
                                    "  clocking cb @(posedge child_inst.clk);\n"
                                    "    input w;\n"
                                    "  endclocking\n"
                                    "endinterface\n"
                                    "class C;\n"
                                    "  virtual Ifc vif;\n"
                                    "endclass\n"
                                    "module Test;\n"
                                    "{}"
                                    "  initial begin\n"
                                    "    automatic C c = new;\n"
                                    "  end\n"
                                    "endmodule\n",
                                    holder));
    const auto clocked = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --allow-virtual-iface-hier-refs --top Test "
            "clocked.sv",
            backend));
    EXPECT_THAT(clocked, ExitedWithCode(Ne(0)))
        << holder << clocked.stdout_text;
    EXPECT_NE(clocked.stderr_text.find(refusal), std::string::npos)
        << holder << clocked.stderr_text;
    EXPECT_EQ(clocked.stderr_text.find("internal error"), std::string::npos)
        << holder << clocked.stderr_text;
  }
}

// An interface instance whose hierarchy something other than its interface and
// parameters changed -- a defparam or a bind reaching inside it (LRM 25.9,
// 23.11), a configuration rule or a library list binding an instance inside it
// (LRM 33.4) -- is elaborated apart from the type of a virtual interface naming
// its interface. The front end refuses it as a value of the type; asked to let
// it through, Lyra refuses it where it is written, since code reaching through
// the handle is compiled for the type and the instance is not built as the
// type is.
TEST(LyraRun, AnInterfaceInstanceChangedInsideIsNoValueOfItsVirtualInterface) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "lib.map",
      "library lib1 lib1_cells.sv;\nlibrary lib2 lib2_cells.sv;\n");
  WriteFile(
      *tmp_or / "lib1_cells.sv",
      "interface Inner;\n  logic data;\nendinterface\n");
  WriteFile(
      *tmp_or / "lib2_cells.sv",
      "interface Inner;\n  logic [1:0] data;\nendinterface\n");
  constexpr std::string_view kParameterized =
      "interface Inner #(parameter int W = 1);\n"
      "  logic [W-1:0] data;\n"
      "endinterface\n";
  struct Change {
    std::string_view name;
    std::string_view inner;
    std::string_view in_test;
    std::string_view config;
    std::string_view line;
    std::string_view front_end;
  };
  for (const Change& change :
       {Change{
            .name = "defparam",
            .inner = kParameterized,
            .in_test = "  defparam changed.n.W = 4;\n",
            .config = "",
            .line = "--top Test",
            .front_end = "the target of a defparam or bind directive"},
        Change{
            .name = "bind",
            .inner = kParameterized,
            .in_test = "  bind Test.changed Extra extra ();\n",
            .config = "",
            .line = "--top Test",
            .front_end = "the target of a defparam or bind directive"},
        Change{
            .name = "rule",
            .inner = kParameterized,
            .in_test = "",
            .config = "  instance Test.changed.n use #(.W(4));\n",
            .line = "--top cfg",
            .front_end = "a config rule changes an instance inside it"},
        Change{
            .name = "liblist",
            .inner = "",
            .in_test = "",
            .config = "  default liblist work lib1 lib2;\n"
                      "  instance Test.changed liblist work lib2 lib1;\n",
            .line = "--libmap lib.map --top cfg",
            .front_end = "a library list binds an instance inside it"}}) {
    WriteFile(
        *tmp_or / "changed.sv",
        std::format(
            "{}"
            "interface Extra;\n"
            "  logic e;\n"
            "endinterface\n"
            "interface Outer;\n"
            "  Inner n ();\n"
            "endinterface\n"
            "module Test;\n"
            "  Outer changed ();\n"
            "  virtual Outer v;\n"
            "{}"
            "  initial v = changed;\n"
            "endmodule\n"
            "config cfg;\n"
            "  design work.Test;\n"
            "{}"
            "endconfig\n",
            change.inner, change.in_test, change.config));
    const auto strict = RunLyraFrom(
        lyra, *tmp_or, std::format("check {} changed.sv", change.line));
    EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
        << change.name << ": the default reading accepted it";
    EXPECT_NE(strict.stderr_text.find(change.front_end), std::string::npos)
        << change.name << ": " << strict.stderr_text;

    const auto tolerant = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --compat all {} changed.sv", backend,
            change.line));
    EXPECT_THAT(tolerant, ExitedWithCode(Ne(0)))
        << change.name << ": " << tolerant.stdout_text;
    EXPECT_NE(
        tolerant.stderr_text.find(
            "as a virtual interface's value, is not yet supported"),
        std::string::npos)
        << change.name << ": " << tolerant.stderr_text;
    const auto assignment_line = std::ranges::count(change.inner, '\n') + 9 +
                                 std::ranges::count(change.in_test, '\n') + 1;
    EXPECT_NE(
        tolerant.stderr_text.find(
            std::format("changed.sv:{}:", assignment_line)),
        std::string::npos)
        << change.name << ": " << tolerant.stderr_text;
    EXPECT_EQ(tolerant.stderr_text.find("internal error"), std::string::npos)
        << change.name << ": " << tolerant.stderr_text;
  }
}

// A parameter is a constant fixed before the run (LRM 6.20), so an optimized
// build may compile a read of one every object of its unit holds alike as that
// value, and leave one its objects hold differently to each object. Every read
// answers what the object was handed whichever the build does: a value, a
// loop's bound, a width, a subroutine's, a local parameter a generate block
// works out from one, a generate scheme's bound and condition, a loop's index
// where it builds one block, a real, a string, an unpacked array, a top's own,
// and a name reaching one from outside. One module's two instances agree on
// some parameters and differ on others, a second module has one instance, and
// a third's two instances differ only in the sign of a zero.
TEST(LyraRun, AParameterReadsWhatItsObjectWasHandedAtEveryLevel) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "handed.sv",
      "module Leaf #(parameter int K = 0, parameter int W = 8,\n"
      "              parameter real R = 1.5, parameter string S = \"w\",\n"
      "              parameter int A [2] = '{3, 4});\n"
      "  localparam int H = W / 2;\n"
      "  typedef logic [W-1:0] word_t;\n"
      "  word_t ones = '1;\n"
      "  function automatic int Count(int upto);\n"
      "    automatic int n = 0;\n"
      "    for (int i = 0; i < upto; i++) n += i;\n"
      "    return n;\n"
      "  endfunction\n"
      "  for (genvar g = 0; g < 2; g++) begin : gen\n"
      "    localparam int L = H + g;\n"
      "    int seen = L;\n"
      "  end\n"
      "  for (genvar j = 0; j < W / 3; j++) begin : by_width\n"
      "    int index = j;\n"
      "  end\n"
      "  for (genvar o = 0; o < 1; o++) begin : once\n"
      "    int seen = o + K;\n"
      "  end\n"
      "  if (W > 4) begin : wide\n"
      "    int flag = 1;\n"
      "  end\n"
      "  initial begin\n"
      "    if (Count(W) != W * (W - 1) / 2 || Count(K) != K * (K - 1) / 2)\n"
      "      $fatal(1, \"%m: counted %0d and %0d\", Count(W), Count(K));\n"
      "    if ($bits(ones) != W || ones != {W{1'b1}} || ones[W-1] !== 1'b1)\n"
      "      $fatal(1, \"%m: %0d ones read as %b\", W, ones);\n"
      "    if (gen[0].seen != H || gen[1].seen != H + 1)\n"
      "      $fatal(1, \"%m: blocks saw %0d and %0d\", gen[0].seen,\n"
      "             gen[1].seen);\n"
      "    if (by_width[1].index != 1 || once[0].seen != K || wide.flag != 1)\n"
      "      $fatal(1, \"%m: built %0d, %0d and %0d\", by_width[1].index,\n"
      "             once[0].seen, wide.flag);\n"
      "    if (R * 2 != 3.0 || S != \"w\" || A[1] != 4)\n"
      "      $fatal(1, \"%m: read %f, %s and %0d\", R, S, A[1]);\n"
      "  end\n"
      "endmodule\n"
      "module Single #(parameter int N = 0);\n"
      "  int total;\n"
      "  initial for (int i = 0; i < N; i++) total += N;\n"
      "endmodule\n"
      "module Zero #(parameter real Z = 0.0, parameter bit NEGATIVE = 0);\n"
      "  initial if ((1.0 / Z < 0) != NEGATIVE)\n"
      "    $fatal(1, \"%m: 1/%f has the wrong sign\", Z);\n"
      "endmodule\n"
      "module Test #(parameter int T = 3);\n"
      "  Leaf #(.K(4), .W(6)) a ();\n"
      "  Leaf #(.K(7), .W(6)) b ();\n"
      "  Single #(.N(5)) only ();\n"
      "  Zero #(.Z(0.0)) plus ();\n"
      "  Zero #(.Z(-0.0), .NEGATIVE(1)) minus ();\n"
      "  initial begin\n"
      "    #1;\n"
      "    if (a.W != 6 || b.K != 7 || a.K != 4 || b.gen[1].L != 4)\n"
      "      $fatal(1, \"read %0d, %0d, %0d and %0d\", a.W, b.K, a.K,\n"
      "             b.gen[1].L);\n"
      "    if (only.total != 25 || a.Count(T) != 3)\n"
      "      $fatal(1, \"read %0d and %0d\", only.total, a.Count(T));\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  for (const std::string_view level : {"", " -O2"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {}{} --top Test handed.sv", backend, level));
    ASSERT_THAT(run, ExitedWithCode(0))
        << backend << level << ": " << run.stdout_text << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("All checks passed"), std::string::npos)
        << backend << level << ": " << run.stdout_text;
  }
}

// The bytes a body keeps for a value are given to another once the value is no
// longer read, which only an optimized program does and only the address
// sanitizer reports, so a value a statement makes and one a variable holds are
// read here after everything that could have taken their bytes early: a wait
// the statement stands inside, a wait only some passes of a short loop reach, a
// task that reads what it was handed, and a call that leaves the block making
// them. The standard leaves open what a function disabling the task that called
// it does (LRM 9.6.2); Lyra leaves that task there.
TEST(LyraRun, ABodyKeepsAValueWhileItIsRead) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "kept.sv",
      "module Test;\n"
      "  int tick;\n"
      "  real level;\n"
      "  string word;\n"
      "  int left;\n"
      "  function automatic string spelled(int i);\n"
      "    return $sformatf(\"a string long enough to own storage %0d\", i);\n"
      "  endfunction\n"
      "  function automatic real scaled(int i, real by, string named,\n"
      "                                 logic [199:0] mask);\n"
      "    if (named != {spelled(i), \"?\"} || mask !== (200'(3) << i))\n"
      "      $fatal(1, \"handed %s and %h\", named, mask);\n"
      "    if (i == 2) disable leaves;\n"
      "    return by * i;\n"
      "  endfunction\n"
      "  task automatic leaves(int i);\n"
      "    real answered;\n"
      "    #1 answered = scaled(i, 2.5, {spelled(i), \"?\"}, 200'(3) << i);\n"
      "    if (answered != 2.5 * i) $fatal(1, \"answered %f\", answered);\n"
      "    left++;\n"
      "  endtask\n"
      "  task automatic takes(real by, shortreal half, logic [199:0] mask,\n"
      "                       string named, output real answered);\n"
      "    if (named != \"named\" || mask !== 200'(3) << 150)\n"
      "      $fatal(1, \"handed %s and %h\", named, mask);\n"
      "    #1 answered = by + half;\n"
      "  endtask\n"
      "  task automatic loops();\n"
      "    for (int i = 0; i < 4; i++) begin\n"
      "      string own = spelled(i);\n"
      "      logic [199:0] one = 200'(1) << (i * 40);\n"
      "      string joined;\n"
      "      if (i[0]) #1;\n"
      "      joined = #1 {own, \"!\"};\n"
      "      if (joined != {spelled(i), \"!\"} || one !== 200'(1) << (i * "
      "40))\n"
      "        $fatal(1, \"pass %0d kept %s and %h\", i, joined, one);\n"
      "    end\n"
      "  endtask\n"
      "  always #1 begin\n"
      "    tick++;\n"
      "    level = tick * 0.5;\n"
      "    word = spelled(tick);\n"
      "  end\n"
      "  initial begin\n"
      "    @(word == {spelled(3), \"\"});\n"
      "    wait (level + 0.25 > 2.5 && word != {spelled(4), \"\"});\n"
      "    if (tick !== 5) $fatal(1, \"went on at tick %0d\", tick);\n"
      "    loops();\n"
      "    takes(1.5, 0.25, 200'(3) << 150, \"named\", level);\n"
      "    if (level != 1.75) $fatal(1, \"answered %f\", level);\n"
      "    for (int i = 0; i < 4; i++) leaves(i);\n"
      "    if (left !== 3) $fatal(1, \"%0d calls ended\", left);\n"
      "    $display(\"All checks passed\");\n"
      "    $finish;\n"
      "  end\n"
      "endmodule\n");
  for (const std::string_view level :
       {"-O2", "-O3", "--sanitize address", "-O2 --sanitize address"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} {} --top Test kept.sv", backend, level));
    ASSERT_THAT(run, ExitedWithCode(0)) << backend << " " << level << ": "
                                        << run.stdout_text << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("All checks passed"), std::string::npos)
        << backend << " " << level << ": " << run.stdout_text;
  }
}

// Data is declared before it is used (LRM 6.5), and the front end still takes a
// package variable whose initializer names, through a subroutine declared
// after it, that subroutine's static. A namespace's every variable is one cell
// before anything of the namespace is evaluated, so the name reaches that
// cell, which holds its type's default until something writes it.
TEST(LyraRun, APackageInitializerNamesALaterSubroutinesStatic) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "ahead.sv",
      "package P;\n"
      "  int ahead = stash.kept + 1;\n"
      "  function automatic void stash(int v);\n"
      "    static int kept;\n"
      "    kept = v;\n"
      "  endfunction\n"
      "endpackage\n"
      "module Test;\n"
      "  initial begin\n"
      "    P::stash(7);\n"
      "    if (P::ahead !== 1 || P::stash.kept !== 7)\n"
      "      $fatal(1, \"read %0d and %0d, expected 1 and 7\", P::ahead,\n"
      "             P::stash.kept);\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test ahead.sv", backend));
  ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("All checks passed"), std::string::npos)
      << backend << ": " << run.stdout_text;
}

// A design element the chosen top does not reach is no part of the design (LRM
// 23.3.1), so a specialization only its classes name runs no static
// initializer, whatever they give it: a class of their own, one the design
// holds, or what a parameter of the element was given.
TEST(LyraRun, AClassOfAnElementOutsideTheDesignSpecializesNothing) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "outside.sv",
      "class Reg #(type T = int, string Name = \"\");\n"
      "  static int added = add();\n"
      "  static function int add();\n"
      "    $display(\"%s\", Name);\n"
      "    return 1;\n"
      "  endfunction\n"
      "  static function int get(); return added; endfunction\n"
      "endclass\n"
      "class Shared; endclass\n"
      "module Test;\n"
      "  class Own;\n"
      "    static function int f(); return Reg#(Own, \"inside\")::get();\n"
      "    endfunction\n"
      "  endclass\n"
      "  initial void'(Own::f());\n"
      "endmodule\n"
      "module other #(parameter type P = int);\n"
      "  class Own;\n"
      "    static function int f();\n"
      "      return Reg#(Own, \"own\")::get() +\n"
      "             Reg#(P, \"parameter\")::get() +\n"
      "             Reg#(Shared, \"shared\")::get();\n"
      "    endfunction\n"
      "  endclass\n"
      "endmodule\n"
      "interface bus;\n"
      "  class Own;\n"
      "    typedef Reg#(Own, \"interface\") registered;\n"
      "    registered r;\n"
      "  endclass\n"
      "endinterface\n"
      "program prog;\n"
      "  class Own;\n"
      "    static function int f(); return Reg#(Own, \"program\")::get();\n"
      "    endfunction\n"
      "  endclass\n"
      "endprogram\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test outside.sv", backend));
  ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  EXPECT_EQ(run.stdout_text, "inside\n") << backend;
}

// A value a bin lists that its coverpoint's type does not hold is told of once
// for each element holding one, where the element is written, whether it is a
// constant, an argument or a queue (LRM 19.5.7), and an element whose every
// value the type holds is told of nowhere.
TEST(LyraRun, AValueNoSampleMatchesIsToldOfWhereItsBinListsIt) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "listed.sv",
      "module Test;\n"
      "  bit [2:0] p;\n"
      "  bit signed [2:0] s;\n"
      "  int listed[$] = '{2, 9};\n"
      "  covergroup cg(int one);\n"
      "    a: coverpoint p {\n"
      "      bins held = {0, [1:7], 2.0};\n"
      "      bins some = {1,\n"
      "                   [6:10],\n"
      "                   -1};\n"
      "      bins given = {one};\n"
      "      bins set[] = listed;\n"
      "      bins unknown = {3'b0x1};\n"
      "      wildcard bins wild = {3'b1x1};\n"
      "      bins step = (1 => 8);\n"
      "    }\n"
      "    b: coverpoint s { bins held = {3'b111, [-4:3]}; }\n"
      "    c: cross a, b {\n"
      "      bins picked = binsof(a) intersect {9};\n"
      "    }\n"
      "  endgroup\n"
      "  cg g = new(8);\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test listed.sv", backend));
  ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  std::string expected;
  const auto bins = [&](std::string_view place, std::string_view name) {
    expected += std::format(
        "listed.sv:{}: warning: bins '{}' of coverpoint 'a' list values that "
        "can never count; they are left out\n"
        "note: in 'Test' at time 0ns\n",
        place, name);
  };
  bins("9:20", "some");
  bins("10:20", "some");
  bins("11:21", "given");
  bins("12:20", "set");
  bins("13:23", "unknown");
  bins("15:25", "step");
  expected +=
      "listed.sv:19:42: warning: 'intersect' lists values that no bin of "
      "coverpoint 'a' holds; they are left out\n"
      "note: in 'Test' at time 0ns\n";
  EXPECT_EQ(run.stderr_text, expected) << backend;
}

// A report a running design makes is placed at the statement that failed (LRM
// 20.10 asks this of a severity task, and a run-time error of the design is
// reported the same way): a null handle reached inside a constructor, after a
// wait or by a copy, and a severity task, each name their own line, and a
// report raised inside the tool's own text -- the library classes of LRM 15 --
// names the design's call that reached it, since the library's lines mean
// nothing to whoever wrote the call. A report the design's code makes names
// the scope that code is written in, a named block here (LRM 20.10), and a
// failure the tool raises names the procedure that was running.
TEST(LyraRun, AReportIsPlacedAtTheStatementThatMadeIt) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  // Each report placed at the statement that made it, however deep in the
  // library it is raised -- a growth of a bounded queue, a write through an
  // index naming no element of a queue held by a variable or by a local, a
  // load that cannot open its file -- or however late, as a `unique` violation
  // reported where the time step's checks mature (LRM 12.4.2.1).
  WriteFile(
      *tmp_or / "placed.sv",
      "class D;\n"
      "  int v;\n"
      "  virtual function int vf();\n"
      "    return v;\n"
      "  endfunction\n"
      "endclass\n"
      "module Test;\n"
      "  typedef enum {A, B} e_t;\n"
      "  semaphore s = new(1);\n"
      "  int q[$:1];\n"
      "  int m[2];\n"
      "  int x = 2;\n"
      "  e_t e;\n"
      "  D d;\n"
      "  initial begin : b\n"
      "    $info(\"first\");\n"
      "    $warning(\"second\");\n"
      "    s.get(-1);\n"
      "    q.push_back(1);\n"
      "    q.push_back(2);\n"
      "    q.push_back(3);\n"
      "    q[5] = 1;\n"
      "    begin automatic int local_q[$]; local_q[-1] = 1; end\n"
      "    $readmemh(\"no_such_file.mem\", m);\n"
      "    unique case (x)\n"
      "      0: ;\n"
      "      1: ;\n"
      "    endcase\n"
      "    assert (x == 0);\n"
      "    $cast(e, 5);\n"
      "    #1;\n"
      "    $display(\"%0d\", d.vf());\n"
      "  end\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test placed.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(Ne(0))) << backend << ": " << run.stderr_text;
  for (const std::string_view placed :
       {"placed.sv:16:5: info: first\nnote: in 'Test.b' at time 0ns",
        "placed.sv:17:5: warning: second\nnote: in 'Test.b' at time 0ns",
        "placed.sv:18:5: error: a 'semaphore' cannot be asked for a negative "
        "number of keys\nnote: in 'Test' at time 0ns",
        "placed.sv:21:5: warning: a bounded queue grew past its declared "
        "bound, and the elements past it were dropped\nnote: in 'Test' at "
        "time 0ns",
        "placed.sv:22:5: warning: a queue was written at an invalid index, "
        "and the write was ignored\nnote: in 'Test' at time 0ns",
        "placed.sv:23:37: warning: a queue was written at an invalid index, "
        "and the write was ignored\nnote: in 'Test' at time 0ns",
        "placed.sv:24:5: error: '$readmemh' cannot open the file "
        "'no_such_file.mem'\nnote: in 'Test' at time 0ns",
        "placed.sv:25:5: warning: 'unique' violation; no case item "
        "matched\nnote: in 'Test' at time 0ns",
        "placed.sv:29:5: error: assertion failed\nnote: in 'Test.b' at time "
        "0ns",
        "placed.sv:30:5: error: the '$cast' assignment is invalid, so the "
        "destination is left unchanged\nnote: in 'Test' at time 0ns",
        "placed.sv:32:21: error: a member reached through a null object "
        "handle\nnote: in 'Test' at time 1ns"}) {
    EXPECT_NE(run.stderr_text.find(placed), std::string::npos)
        << backend << ": no '" << placed << "' in: " << run.stderr_text;
  }

  // A null handle reached inside a constructor names the constructor's line.
  WriteFile(
      *tmp_or / "constructed.sv",
      "class D; int v; endclass\n"
      "class C;\n"
      "  D d;\n"
      "  function new();\n"
      "    d.v = 1;\n"
      "  endfunction\n"
      "endclass\n"
      "module Test;\n"
      "  C c;\n"
      "  initial begin\n"
      "    #2;\n"
      "    c = new;\n"
      "  end\n"
      "endmodule\n");
  const auto constructed = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test constructed.sv", backend));
  EXPECT_THAT(constructed, ExitedWithCode(Ne(0)))
      << backend << ": " << constructed.stderr_text;
  EXPECT_NE(
      constructed.stderr_text.find(
          "constructed.sv:5:5: error: a member reached through a null "
          "object handle\nnote: in 'Test' at time 2ns"),
      std::string::npos)
      << backend << ": " << constructed.stderr_text;

  // A shallow copy reaches the object its handle names (LRM 8.12), so a copy
  // of null names the copy's line.
  WriteFile(
      *tmp_or / "copied.sv",
      "class D; int v; endclass\n"
      "module Test;\n"
      "  D d, e;\n"
      "  initial begin\n"
      "    #3;\n"
      "    e = new d;\n"
      "  end\n"
      "endmodule\n");
  const auto copied = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test copied.sv", backend));
  EXPECT_THAT(copied, ExitedWithCode(Ne(0)))
      << backend << ": " << copied.stderr_text;
  EXPECT_NE(
      copied.stderr_text.find(
          "copied.sv:6:9: error: a member reached through a null object "
          "handle\nnote: in 'Test' at time 3ns"),
      std::string::npos)
      << backend << ": " << copied.stderr_text;
}

// A report is written each time the run makes it, as the standard asks of each:
// a read of an associative array with no such entry (LRM 7.8.6), in a loop,
// from two instances of one module and at each edge of a clock though nothing
// changed between them, and with an index holding x or z at the same read; a
// bounded queue given more than it holds, at each edge (LRM 7.10.5); an invalid
// '$cast' (LRM 6.24.2); a warning the tool's own library text makes; a 'unique'
// violation in each of three time steps (LRM 12.4.2.1); and every call of a
// severity task (LRM 20.10), the '$error' an assertion with no action block
// calls included (LRM 16.3). A run asked to limit repeated warnings writes each
// warning of the tool's as many times as it asked -- one read's two warnings
// are two, one text's two instances one -- says under the last one written that
// it is not shown again, and says at its end how many were not shown; an error
// and a severity task are written every time all the same. A run option given
// what is not a count is said to be ignored.
TEST(LyraRun, AReportIsWrittenEachTimeUnlessARepeatLimitIsAsked) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "repeated.sv",
      "module Leaf;\n"
      "  int seen [string];\n"
      "  int got;\n"
      "  initial repeat (2) got = seen[\"absent\"];\n"
      "endmodule\n"
      "module Test;\n"
      "  typedef enum {A, B} e_t;\n"
      "  int registry [string];\n"
      "  int by_bits [logic [3:0]];\n"
      "  logic [3:0] k;\n"
      "  int found;\n"
      "  int x = 2;\n"
      "  e_t e;\n"
      "  mailbox #(int) box;\n"
      "  Leaf l0 (), l1 ();\n"
      "  initial begin\n"
      "    repeat (5) found = registry[\"missing\"];\n"
      "    found = registry[\"other\"];\n"
      "    for (int i = 0; i < 4; i++) begin\n"
      "      k = i[0] ? 4'bx : 4'd3;\n"
      "      found = by_bits[k];\n"
      "    end\n"
      "    repeat (3) $cast(e, 5);\n"
      "    repeat (3) box = new(-1);\n"
      "    repeat (3) begin\n"
      "      unique case (x)\n"
      "        0: ;\n"
      "        1: ;\n"
      "      endcase\n"
      "      #1;\n"
      "    end\n"
      "    repeat (3) $warning(\"each call\");\n"
      "    repeat (3) assert (x == 0);\n"
      "  end\n"
      "  bit clk;\n"
      "  int from [$], bounded [$:1];\n"
      "  initial begin from = '{1, 2, 3}; repeat (12) #1 clk = ~clk; end\n"
      "  always @(posedge clk) x <= 2 + registry[\"clocked\"];\n"
      "  always @(posedge clk) bounded <= from;\n"
      "endmodule\n");
  const auto run_with = [&](std::string_view run_arguments) {
    return RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --top Test repeated.sv{}", backend,
            run_arguments));
  };
  const std::string missing =
      ": warning: an associative array was read at an index naming no entry";
  const std::string unknown =
      ": warning: an associative array was read at an index holding x or z";
  const std::string dropped =
      ": warning: a bounded queue grew past its declared bound";
  const std::string cast = ": error: the '$cast' assignment is invalid";
  const std::string bound = ": warning: a 'mailbox' bound cannot be negative";
  const std::string violation = ": warning: 'unique' violation";
  const std::string task = ": warning: each call";
  const std::string assertion = ": error: assertion failed";
  const std::string not_shown = "note: this warning is not shown again\n";
  struct Written {
    std::string line;
    std::size_t times;
  };
  const auto expect_written = [&](const ProcessOutcome& run,
                                  std::initializer_list<Written> lines) {
    EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
    for (const auto& [line, times] : lines) {
      EXPECT_EQ(CountOccurrences(run.stderr_text, line), times)
          << backend << ": " << line << " in: " << run.stderr_text;
    }
  };

  const std::initializer_list<Written> every_one = {
      {.line = "repeated.sv:17:24" + missing, .times = 5},
      {.line = "repeated.sv:18:13" + missing, .times = 1},
      {.line = "repeated.sv:21:15" + missing, .times = 2},
      {.line = "repeated.sv:21:15" + unknown, .times = 2},
      {.line = "repeated.sv:23:16" + cast, .times = 3},
      {.line = "repeated.sv:24:22" + bound, .times = 3},
      {.line = "repeated.sv:4:28" + missing, .times = 4},
      {.line = "repeated.sv:26:7" + violation, .times = 3},
      {.line = "repeated.sv:32:16" + task, .times = 3},
      {.line = "repeated.sv:33:16" + assertion, .times = 3},
      {.line = "repeated.sv:38:34" + missing, .times = 6},
      {.line = "repeated.sv:39:25" + dropped, .times = 6},
      {.line = not_shown, .times = 0},
      {.line = " repeated at ", .times = 0}};
  expect_written(run_with(""), every_one);
  expect_written(run_with(" -- +lyra+warning+repeat+limit=0"), every_one);

  const auto unread =
      run_with(" -- +lyra+warning+repeat+limit=few +lyra+randomize+nodes=many");
  expect_written(unread, every_one);
  for (const std::string_view said :
       {"warning: 'few' given to '+lyra+warning+repeat+limit=' is not a "
        "count; it is ignored",
        "warning: 'many' given to '+lyra+randomize+nodes=' is not a count; it "
        "is ignored"}) {
    EXPECT_NE(unread.stderr_text.find(said), std::string::npos)
        << backend << ": " << said << " in: " << unread.stderr_text;
  }

  // Each of the nine warnings is shown once, the note under it.
  const auto limited = run_with(" -- +lyra+warning+repeat+limit=1");
  expect_written(
      limited,
      {{.line = "repeated.sv:17:24" + missing, .times = 1},
       {.line = "repeated.sv:18:13" + missing, .times = 1},
       {.line = "repeated.sv:21:15" + missing, .times = 1},
       {.line = "repeated.sv:21:15" + unknown, .times = 1},
       {.line = "repeated.sv:23:16" + cast, .times = 3},
       {.line = "repeated.sv:24:22" + bound, .times = 1},
       {.line = "repeated.sv:4:28" + missing, .times = 1},
       {.line = "repeated.sv:26:7" + violation, .times = 1},
       {.line = "repeated.sv:32:16" + task, .times = 3},
       {.line = "repeated.sv:33:16" + assertion, .times = 3},
       {.line = "repeated.sv:38:34" + missing, .times = 1},
       {.line = "repeated.sv:39:25" + dropped, .times = 1},
       {.line = not_shown, .times = 9},
       {.line = "note: 23 warnings repeated at 8 places were not shown\n",
        .times = 1}});
  const std::size_t first = limited.stderr_text.find("repeated.sv:17:24");
  ASSERT_NE(first, std::string::npos) << backend << ": " << limited.stderr_text;
  const std::size_t next = limited.stderr_text.find("repeated.sv", first + 1);
  EXPECT_NE(
      limited.stderr_text.substr(first, next - first).find(not_shown),
      std::string::npos)
      << backend << ": " << limited.stderr_text;
}

// The number a design ends its run with selects what the run says of its end
// (LRM 20.2, Table 20-1): nothing, or where and when it ended, or that with
// what the run has cost the processor and the memory it has held.
TEST(LyraRun, ARunSaysOfItsEndWhatTheFinishNumberSelects) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "ending.sv",
      "module Test;\n"
      "  initial begin\n"
      "    #7;\n"
      "    if ($test$plusargs(\"silent\")) $finish(0);\n"
      "    if ($test$plusargs(\"placed\")) $finish(1);\n"
      "    if ($test$plusargs(\"finish\")) $finish(2);\n"
      "    if ($test$plusargs(\"stop\")) $stop(2);\n"
      "    if ($test$plusargs(\"fatal\")) $fatal(2, \"gave up\");\n"
      "  end\n"
      "endmodule\n");
  const auto said_of = [&](std::string_view ending) {
    return RunLyraFrom(
               lyra, *tmp_or,
               std::format(
                   "run --backend {} --top Test ending.sv -- +{}", backend,
                   ending))
        .stderr_text;
  };

  EXPECT_EQ(said_of("silent"), "") << backend;
  EXPECT_EQ(said_of("placed"), "ending.sv:5:35: note: '$finish' at time 7ns\n")
      << backend;
  const std::string cost =
      R"( at time 7ns, [0-9]+\.[0-9]{3}s of processor time, )"
      R"([0-9]+\.[0-9] MiB of peak memory)";
  EXPECT_THAT(
      said_of("finish"),
      ContainsRegex(R"(ending\.sv:6:35: note: '\$finish')" + cost))
      << backend;
  EXPECT_THAT(
      said_of("stop"),
      ContainsRegex(R"(ending\.sv:7:33: note: '\$stop')" + cost))
      << backend;
  // A fatal report ends the run by an implicit call of `$finish` (LRM 20.10).
  EXPECT_THAT(
      said_of("fatal"),
      ContainsRegex(R"(ending\.sv:8:34: note: '\$finish')" + cost))
      << backend;
}

// A time the run says is a count of the unit the design's time precision is
// stated in, with that unit beside it, so the dump window takes it as it is
// written, whatever the precision (LRM 3.14.2.1). A window opening after the
// run has ended is said to have recorded nothing, one that meets a window the
// run reached among them, and nothing is said of one opening at the very end,
// which is recorded, or where no dump was wanted.
TEST(LyraRun, ATimeARunSaysIsOneTheDumpWindowTakes) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  struct Design {
    std::string_view precision;
    std::string_view info_at;
    std::string_view finish_at;
    // The end, as the dump file writes the time.
    std::string_view recorded_at;
  };
  constexpr std::array kDesigns{
      Design{
          .precision = "1ns",
          .info_at = "2000ns",
          .finish_at = "301000ns",
          .recorded_at = "#301000\n"},
      Design{
          .precision = "1ps",
          .info_at = "2000000ps",
          .finish_at = "301000000ps",
          .recorded_at = "#301000000\n"},
      Design{
          .precision = "10ps",
          .info_at = "2000000ps",
          .finish_at = "301000000ps",
          .recorded_at = "#30100000\n"},
      Design{
          .precision = "100ns",
          .info_at = "2000ns",
          .finish_at = "301000ns",
          .recorded_at = "#3010\n"}};
  const auto dump = *tmp_or / "windowed.vcd";
  const auto run = [&](std::string_view plusargs) {
    std::filesystem::remove(dump);
    auto ran = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --top Test said.sv -- +lyra+dump=windowed.vcd {}",
            backend, plusargs));
    EXPECT_THAT(ran, ExitedWithCode(0)) << plusargs << ": " << ran.stderr_text;
    return ran.stderr_text;
  };
  for (const Design& design : kDesigns) {
    WriteFile(
        *tmp_or / "said.sv", std::format(
                                 "module Test;\n"
                                 "  timeunit 1us;\n"
                                 "  timeprecision {};\n"
                                 "  int x;\n"
                                 "  initial begin\n"
                                 "    #2 $info(\"here\");\n"
                                 "    #299 x = 1;\n"
                                 "    $finish;\n"
                                 "  end\n"
                                 "endmodule\n",
                                 design.precision));
    const std::string expected = std::format(
        "said.sv:6:8: info: here\nnote: in 'Test' at time {}\n"
        "said.sv:8:5: note: '$finish' at time {}\n",
        design.info_at, design.finish_at);
    const std::string from_the_end_on =
        std::format("+lyra+dump+window={0}:{0}", design.finish_at);
    EXPECT_EQ(run(from_the_end_on), expected)
        << design.precision << " on " << backend;
    EXPECT_NE(ReadWholeFile(dump).find(design.recorded_at), std::string::npos)
        << design.precision << " on " << backend << ": " << ReadWholeFile(dump);

    const std::string never_opened =
        expected +
        std::format(
            "warning: the run ended before the dump window '302us:400us' "
            "opened\nnote: at time {}\n",
            design.finish_at);
    EXPECT_EQ(run("+lyra+dump+window=302us:400us"), never_opened)
        << design.precision << " on " << backend;
    EXPECT_FALSE(std::filesystem::exists(dump)) << backend;
    EXPECT_EQ(
        run("+lyra+dump+window=1us:500us +lyra+dump+window=302us:400us"),
        never_opened)
        << design.precision << " on " << backend;
    EXPECT_EQ(run("+lyra+dump+none +lyra+dump+window=302us:400us"), expected)
        << design.precision << " on " << backend;
  }
}

// A dump window changes nothing of what the design does: a design with nothing
// left to do ends there, whatever window is open or yet to open, and one its
// initializer ends does not come to the end of time zero. A window lying
// between two times the design does something at is recorded all the same, as
// it holds the values standing there.
TEST(LyraRun, ADumpWindowDoesNotKeepTheSimulationGoing) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "idle.sv",
      "module Test;\n"
      "  byte x = 1;\n"
      "  initial begin\n"
      "    #4 x = 2;\n"
      "    #6 x = 3;\n"
      "  end\n"
      "  final $display(\"ended at %0t\", $time);\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "early.sv",
      "module Test;\n"
      "  function automatic int ends();\n"
      "    $finish(0);\n"
      "    return 0;\n"
      "  endfunction\n"
      "  int x = ends();\n"
      "endmodule\n");
  const auto run = [&](std::string_view design, std::string_view windows) {
    auto ran = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --top Test {} -- +lyra+dump=idle.txt {}", backend,
            design, windows));
    EXPECT_THAT(ran, ExitedWithCode(0)) << windows << ": " << ran.stderr_text;
    return ran;
  };
  const auto not_opened = [](std::string_view window, std::string_view at) {
    return std::format(
        "warning: the run ended before the dump window '{}' opened\n"
        "note: at time {}\n",
        window, at);
  };

  const auto past = run("idle.sv", "+lyra+dump+window=20ns:30ns");
  EXPECT_EQ(past.stdout_text, "ended at 10\n") << backend;
  EXPECT_EQ(past.stderr_text, not_opened("20ns:30ns", "10ns")) << backend;

  // Open as the design ends, after two windows between its times, the second
  // meeting a third.
  const auto within =
      run("idle.sv",
          "+lyra+dump+window=1ns:2ns +lyra+dump+window=5ns:6ns "
          "+lyra+dump+window=6ns:7ns +lyra+dump+window=9ns:50ns");
  EXPECT_EQ(within.stdout_text, "ended at 10\n") << backend;
  EXPECT_EQ(within.stderr_text, "") << backend;
  EXPECT_EQ(
      ReadWholeFile(*tmp_or / "idle.txt"),
      "module Test\n"
      "1ns $dumpvars\n"
      "1ns Test.x = 00000001\n"
      "2ns $dumpoff\n"
      "2ns Test.x = x\n"
      "5ns $dumpon\n"
      "5ns Test.x = 00000010\n"
      "7ns $dumpoff\n"
      "7ns Test.x = x\n"
      "9ns $dumpon\n"
      "9ns Test.x = 00000010\n"
      "10ns Test.x = 00000011\n")
      << backend;

  const auto early = run("early.sv", "+lyra+dump+window=0ns:5ns");
  EXPECT_EQ(early.stderr_text, not_opened("0ns:5ns", "0ns")) << backend;
}

// A plusarg opening with `+lyra+` is the run's own to read, so one it does
// nothing with is said once, as the run starts, and the run goes on: one that
// names no option, one written without the value its option takes or with a
// value its option takes none of, and one whose value means nothing to its
// option. A plusarg the run acts on, and any other, is the design's to read
// (LRM 21.6) and is said nothing of.
TEST(LyraRun, ARunSaysWhichOfItsOwnOptionsItIgnores) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "options.sv",
      "module Test;\n"
      "  initial #5 $display(\"ran to %0t\", $time);\n"
      "endmodule\n");
  const auto run_with = [&](std::string_view plusargs) {
    const auto ran = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --top Test options.sv -- {}", backend, plusargs));
    EXPECT_THAT(ran, ExitedWithCode(0)) << plusargs << ": " << ran.stderr_text;
    EXPECT_EQ(ran.stdout_text, "ran to 5\n") << plusargs;
    return ran.stderr_text;
  };

  const auto expect_one_warning = [&](std::string_view plusarg,
                                      std::string_view said) {
    const std::string text = run_with(plusarg);
    EXPECT_TRUE(text.starts_with(std::format("warning: {}\n", said)))
        << plusarg << " on " << backend << ": " << text;
    EXPECT_EQ(CountOccurrences(text, "warning:"), 1)
        << plusarg << " on " << backend << ": " << text;
    EXPECT_NE(text.find("note: at time 0ns\n"), std::string::npos)
        << plusarg << " on " << backend << ": " << text;
  };

  for (const std::string_view unknown :
       {"+lyra+warnings+repeat+limit=1", "+lyra+dumpfile=a.vcd",
        "+lyra+dump+forced", "+lyra+"}) {
    expect_one_warning(
        unknown,
        std::format("'{}' names no option of the run; it is ignored", unknown));
  }
  for (const std::string_view valueless :
       {"+lyra+dump", "+lyra+dump+scope", "+lyra+dump+window",
        "+lyra+event+limit", "+lyra+optimize", "+lyra+randomize+nodes",
        "+lyra+seed", "+lyra+stats", "+lyra+vpi+compatibility",
        "+lyra+warning+repeat+limit"}) {
    expect_one_warning(
        valueless,
        std::format("'{}' is given no value; it is ignored", valueless));
  }
  for (const std::string_view flag :
       {"+lyra+dump+force", "+lyra+dump+none", "+lyra+licenses",
        "+lyra+randomize+uniform"}) {
    expect_one_warning(
        std::format("{}=1", flag),
        std::format(
            "'{}=1' gives a value to an option that takes none; it is ignored",
            flag));
  }
  for (const std::string_view version : {"", "1800v2024"}) {
    expect_one_warning(
        std::format("+lyra+vpi+compatibility={}", version),
        std::format(
            "'{}' given to '+lyra+vpi+compatibility=' names no version of the "
            "standard; it is ignored",
            version));
  }
  expect_one_warning(
      "+lyra+optimize=",
      "'' given to '+lyra+optimize=' turns no optimization of the run on or "
      "off; it is ignored");
  // Only a program built to count its run has statistics to write.
  expect_one_warning(
      "+lyra+stats=run.json",
      "'+lyra+stats=' is given to a program built without "
      "'--runtime-statistics'; it is ignored");

  EXPECT_EQ(
      run_with(
          "+lyra+dump+none +lyra+dump+force +lyra+event+limit=1000 "
          "+lyra+optimize=none +lyra+optimize=+OrderWakeups "
          "+lyra+randomize+nodes=1000 +lyra+randomize+uniform "
          "+lyra+vpi+compatibility=1364v1995 +lyra+warning+repeat+limit=1 "
          "+lyrawarning +lyra +other+lyra+dump"),
      "");
}

// One number given to a run decides where every random sequence the design does
// not seed itself begins, in every way of drawing (LRM 18.13, 18.14.1, 20.14.1)
// and wherever the draw stands, and the run says the number before anything of
// the design runs. What the design seeds draws what its own seed says (LRM
// 18.13.1, 18.13.3), and the same number given to the run and to `srandom`
// makes two unrelated generators.
TEST(LyraRun, ASeedGivenToTheRunMovesEveryDrawTheDesignDoesNotSeed) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "seeds.sv",
      "package p;\n"
      "  function automatic int told();\n"
      "    $fdisplay(32'h8000_0002, \"the design starts\");\n"
      "    return 0;\n"
      "  endfunction\n"
      "  class Item;\n"
      "    rand int unsigned value;\n"
      "    randc bit [7:0] cycle;\n"
      "    static int unsigned in_class = $urandom;\n"
      "  endclass\n"
      "  int starts = told();\n"
      "  int unsigned in_package = $urandom;\n"
      "  Item made = new;\n"
      "endpackage\n"
      "module Leaf;\n"
      "  int unsigned in_instance = $urandom;\n"
      "  int unsigned in_process;\n"
      "  initial in_process = $urandom;\n"
      "endmodule\n"
      "module Test;\n"
      "  import p::*;\n"
      "  int unsigned in_module = $urandom;\n"
      "  Item made_here = new;\n"
      "  Leaf leaf ();\n"
      "  function automatic void show(string name, int unsigned value);\n"
      "    $display(\"%s %h\", name, value);\n"
      "  endfunction\n"
      "  function automatic void show_object(string name, Item item);\n"
      "    bit [31:0] cycle;\n"
      "    if (!item.randomize()) $fatal(1, \"randomize\");\n"
      "    show(name, item.value);\n"
      "    repeat (4) begin\n"
      "      if (!item.randomize()) $fatal(1, \"randomize\");\n"
      "      cycle = {cycle[23:0], item.cycle};\n"
      "    end\n"
      "    show({name, \"_randc\"}, cycle);\n"
      "  endfunction\n"
      "  initial begin\n"
      "    automatic process me = process::self();\n"
      "    automatic Item item = new;\n"
      "    automatic Item stated = new;\n"
      "    automatic bit [3:0] order[16];\n"
      "    automatic bit [31:0] cases;\n"
      "    automatic int unsigned free;\n"
      "    automatic int legacy = 7;\n"
      "    automatic int same_number;\n"
      "    #1;\n"
      "    show(\"urandom\", $urandom);\n"
      "    show(\"urandom_range\", $urandom_range(32'hffff_fffe));\n"
      "    show(\"random\", $random);\n"
      "    show_object(\"object\", item);\n"
      "    if (!std::randomize(free)) $fatal(1, \"randomize\");\n"
      "    show(\"variable\", free);\n"
      "    foreach (order[i]) order[i] = 4'(i);\n"
      "    order.shuffle();\n"
      "    $display(\"shuffle %p\", order);\n"
      "    repeat (32) randcase\n"
      "      1: cases = {cases[30:0], 1'b0};\n"
      "      1: cases = {cases[30:0], 1'b1};\n"
      "    endcase\n"
      "    show(\"randcase\", cases);\n"
      "    fork show(\"fork\", $urandom); join\n"
      "    show(\"package\", in_package);\n"
      "    show(\"class\", Item::in_class);\n"
      "    show(\"module\", in_module);\n"
      "    show(\"instance\", leaf.in_instance);\n"
      "    show(\"instance_process\", leaf.in_process);\n"
      "    show_object(\"package_object\", made);\n"
      "    show_object(\"module_object\", made_here);\n"
      "    show(\"stated_random\", $random(legacy));\n"
      "    show(\"stated_urandom\", $urandom(7));\n"
      "    show(\"stated_later\", $urandom);\n"
      "    me.srandom(7);\n"
      "    show(\"stated_process\", $urandom);\n"
      "    fork show(\"stated_fork\", $urandom); join\n"
      "    stated.srandom(7);\n"
      "    show_object(\"stated_object\", stated);\n"
      "    if ($value$plusargs(\"same=%d\", same_number)) begin\n"
      "      me.srandom(same_number);\n"
      "      for (int i = 0; i < 4; i++)\n"
      "        fork show($sformatf(\"same_%0d\", i), $urandom); join\n"
      "    end\n"
      "  end\n"
      "  final show(\"final\", $urandom);\n"
      "endmodule\n");
  const auto program = *tmp_or / "seeds";
  const auto built = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --top Test -o {} seeds.sv", backend,
          program.string()));
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;

  // What each draw gave, by its name; `said` is what the run writes to its
  // error stream ahead of the design.
  using Draws = std::map<std::string, std::string>;
  const auto draws_of = [&](const std::vector<std::string>& plusargs,
                            std::string_view said) {
    const auto ran = RunChildProcess(program, plusargs);
    const std::string given =
        std::format("{} on {}", testing::PrintToString(plusargs), backend);
    EXPECT_THAT(ran, ExitedWithCode(0)) << given << ": " << ran.stderr_text;
    EXPECT_EQ(ran.stderr_text, std::format("{}the design starts\n", said))
        << given;
    Draws draws;
    std::istringstream lines(ran.stdout_text);
    for (std::string line; std::getline(lines, line);) {
      const auto name_ends = line.find(' ');
      draws.emplace(line.substr(0, name_ends), line.substr(name_ends + 1));
    }
    EXPECT_GE(draws.size(), 26U) << given << ": " << ran.stdout_text;
    return draws;
  };
  const auto starts_from = [](std::string_view seed) {
    return std::format("note: random values start from seed {}\n", seed);
  };

  const Draws unseeded = draws_of({}, "");
  EXPECT_EQ(draws_of({"+lyra+seed=1"}, starts_from("1")), unseeded) << backend;

  const std::vector<std::string> seeds = {
      "0", "42", "43", "18446744073709551615"};
  std::map<std::string, Draws> given{{"none", unseeded}};
  for (const std::string& seed : seeds) {
    const std::string plusarg = std::format("+lyra+seed={}", seed);
    const Draws draws = draws_of({plusarg}, starts_from(seed));
    EXPECT_EQ(draws_of({plusarg}, starts_from(seed)), draws)
        << seed << " on " << backend;
    given.emplace(seed, draws);
  }
  for (const auto& [name, unseeded_value] : unseeded) {
    std::set<std::string> values;
    for (const auto& [seed, draws] : given) {
      ASSERT_TRUE(draws.contains(name)) << name << " under " << seed;
      values.insert(draws.at(name));
    }
    EXPECT_EQ(values.size(), name.starts_with("stated_") ? 1U : given.size())
        << name << " on " << backend << ": " << testing::PrintToString(values);
  }

  EXPECT_EQ(
      draws_of({"+lyra+seed=42", "+lyra+seed=43"}, starts_from("43")),
      given.at("43"))
      << backend;
  const auto ignored = [](std::string_view value) {
    return std::format(
        "warning: '{}' given to '+lyra+seed=' is not a whole number from 0 to "
        "18446744073709551615; it is ignored\n"
        "note: at time 0ns\n",
        value);
  };
  for (const std::string_view value :
       {"4x", "-1", "", "18446744073709551616"}) {
    EXPECT_EQ(
        draws_of({std::format("+lyra+seed={}", value)}, ignored(value)),
        unseeded)
        << "'" << value << "' on " << backend;
  }
  EXPECT_EQ(
      draws_of(
          {"+lyra+seed=42", "+lyra+seed=4x"},
          ignored("4x") + starts_from("42")),
      given.at("42"))
      << backend;

  std::set<std::string> others;
  std::set<std::string> of_the_same_number;
  for (const auto& [name, value] :
       draws_of({"+lyra+seed=42", "+same=42"}, starts_from("42"))) {
    (name.starts_with("same_") ? of_the_same_number : others).insert(value);
  }
  EXPECT_EQ(of_the_same_number.size(), 4U) << backend;
  for (const std::string& value : of_the_same_number) {
    EXPECT_FALSE(others.contains(value)) << value << " on " << backend;
  }
}

// A dump file that cannot be opened fails the task that asked for it, at the
// end of its time step, and what else that time step asked of the dump finds
// none (LRM 21.7.1.2, 21.7.3.1). One that opens and then cannot be written
// fails that task too, with the system's reason, whether the run finds out
// while it goes on or only as the file is ended, in VCD and in FST.
TEST(LyraRun, ADumpThatCannotBeOpenedOrWrittenFailsTheTaskThatAskedForIt) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "dump_refused.sv",
      "module Test;\n"
      "  initial begin\n"
      "    $dumpfile(\"no_such_dir/x.vcd\");\n"
      "    $dumpvars;\n"
      "    $dumpoff;\n"
      "    $dumpports(Test, \"no_such_dir/x.evcd\");\n"
      "    $dumpportsoff(\"no_such_dir/x.evcd\");\n"
      "  end\n"
      "endmodule\n");
  const auto refused = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test dump_refused.sv", backend));
  EXPECT_THAT(refused, ExitedWithCode(1))
      << backend << ": " << refused.stderr_text;
  for (const std::string_view placed :
       {"dump_refused.sv:4:5: error: the dump file 'no_such_dir/x.vcd' could "
        "not be opened",
        "dump_refused.sv:6:5: error: the dump file 'no_such_dir/x.evcd' "
        "could not be opened"}) {
    EXPECT_NE(refused.stderr_text.find(placed), std::string::npos)
        << backend << ": no '" << placed << "' in: " << refused.stderr_text;
  }

  // Few enough changes that nothing reaches the file before it is ended, and
  // enough that the run is still going when the first write fails.
  for (const int steps : {2, 100000}) {
    WriteFile(
        *tmp_or / "dump_full.sv", std::format(
                                      "module Test;\n"
                                      "  int count;\n"
                                      "  initial begin\n"
                                      "    $dumpfile(\"/dev/full\");\n"
                                      "    $dumpvars;\n"
                                      "    repeat ({}) #1 count = count + 1;\n"
                                      "  end\n"
                                      "endmodule\n",
                                      steps));
    const auto full = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test dump_full.sv", backend));
    EXPECT_THAT(full, ExitedWithCode(1))
        << backend << ", " << steps << " steps: " << full.stderr_text;
    EXPECT_TRUE(full.stderr_text.contains(
        "dump_full.sv:5:5: error: the dump file '/dev/full' could not be "
        "written ("))
        << backend << ", " << steps << " steps: " << full.stderr_text;
  }

  // An FST file is written beside working files of its own, so the system is
  // made to refuse it by a bound on how large a file may grow, past which a
  // write fails rather than ending the program.
  WriteFile(
      *tmp_or / "dump_fst.sv",
      "module Test;\n"
      "  int count;\n"
      "  initial begin\n"
      "    $dumpfile(\"refused.fst\");\n"
      "    $dumpvars;\n"
      "    repeat (2) #1 count = count + 1;\n"
      "  end\n"
      "endmodule\n");
  const auto program = *tmp_or / "fst";
  const auto built = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --top Test -o '{}' dump_fst.sv", backend,
          program.string()));
  ASSERT_THAT(built, ExitedWithCode(0)) << backend << ": " << built.stderr_text;
  const auto limited = RunShellScript(
      R"(cd "$1" && trap '' XFSZ && ulimit -f 0 && exec "$0")",
      std::vector<std::string>{program.string(), tmp_or->string()});
  EXPECT_THAT(limited, ExitedWithCode(1))
      << backend << ": " << limited.stderr_text;
  EXPECT_TRUE(limited.stderr_text.contains(
      "dump_fst.sv:5:5: error: the dump file 'refused.fst' could not be "
      "written ("))
      << backend << ": " << limited.stderr_text;
}

// Output a run wrote and the system refused, where the design was never told
// of it by `$ferror`, is reported as the run ends, and the run fails; a
// design that asked and was answered handles it itself. Standard output is a
// destination like any other, while a report Lyra makes on the error stream
// is no output of the design's.
TEST(LyraRun, OutputLostAndNeverToldOfFailsTheRun) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto writing_to_full = [](std::string_view after) {
    return std::format(
        "module Test;\n"
        "  int fd, code;\n"
        "  string reason;\n"
        "  initial begin\n"
        "    fd = $fopen(\"/dev/full\", \"w\");\n"
        "    $fdisplay(fd, \"a line\");\n"
        "    $fflush(fd);\n"
        "{}"
        "  end\n"
        "endmodule\n",
        after);
  };
  WriteFile(*tmp_or / "lost.sv", writing_to_full(""));
  WriteFile(
      *tmp_or / "asked.sv",
      writing_to_full("    code = $ferror(fd, reason);\n"));
  WriteFile(
      *tmp_or / "printed.sv",
      "module Test;\n"
      "  initial $display(\"a line\");\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "warned.sv",
      "module Test;\n"
      "  initial $warning(\"a report\");\n"
      "endmodule\n");

  const auto lost = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test lost.sv", backend));
  EXPECT_THAT(lost, ExitedWithCode(1)) << backend << ": " << lost.stderr_text;
  EXPECT_TRUE(lost.stderr_text.contains(
      "error: output written to '/dev/full' was lost ("))
      << backend << ": " << lost.stderr_text;
  EXPECT_TRUE(lost.stderr_text.contains(
      "note: ask '$ferror' after writing to handle it in the design"))
      << backend << ": " << lost.stderr_text;

  const auto asked = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test asked.sv", backend));
  EXPECT_THAT(asked, ExitedWithCode(0)) << backend << ": " << asked.stderr_text;
  EXPECT_FALSE(asked.stderr_text.contains("was lost"))
      << backend << ": " << asked.stderr_text;

  const auto program = *tmp_or / "printed";
  const auto built = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --top Test -o '{}' printed.sv", backend,
          program.string()));
  ASSERT_THAT(built, ExitedWithCode(0)) << backend << ": " << built.stderr_text;
  const auto printed = RunShellScript(
      R"(exec "$0" > /dev/full)", std::vector<std::string>{program.string()});
  EXPECT_THAT(printed, ExitedWithCode(1))
      << backend << ": " << printed.stderr_text;
  EXPECT_TRUE(printed.stderr_text.contains(
      "error: output written to standard output was lost ("))
      << backend << ": " << printed.stderr_text;

  const auto reporter = *tmp_or / "warned";
  const auto built_reporter = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --top Test -o '{}' warned.sv", backend,
          reporter.string()));
  ASSERT_THAT(built_reporter, ExitedWithCode(0))
      << backend << ": " << built_reporter.stderr_text;
  const auto warned = RunShellScript(
      R"(exec "$0" 2> /dev/full)", std::vector<std::string>{reporter.string()});
  EXPECT_THAT(warned, ExitedWithCode(0)) << backend;
}

// Work a process deferred runs while no process does, often after that
// process has ended, and its report names the instance of the procedure that
// made it all the same (LRM 20.10): a nonblocking update, delayed or not, one
// a fork or a task made (LRM 10.4.2), a `$strobe` argument, one a variable's
// initializer made before any process runs (LRM 10.5), a dump starting at the
// end of the time step (LRM 21.7), a tick of the property an `expect` waits
// for (LRM 16.17), whichever instance's process the tick's clock moved under,
// and a continuous assignment's delayed propagation (LRM 10.3.3). The coverage
// database, written once the run is over (LRM 19.9), is reported at the
// covergroup whose data it could not keep, in that covergroup's instance.
TEST(LyraRun, DeferredWorkReportsAtTheStatementThatDeferredIt) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto in_an_instance = [](std::string_view body) {
    return std::format(
        "class C;\n"
        "  int v;\n"
        "endclass\n"
        "module Sub;\n"
        "  C nul;\n"
        "  int q[$:1];\n"
        "  int big[$] = {{1, 2, 3}};\n"
        "  int d[];\n"
        "{}"
        "endmodule\n"
        "module Test;\n"
        "  bit clk;\n"
        "  Sub s();\n"
        "  initial #1 clk = 1;\n"
        "endmodule\n",
        body);
  };
  const auto grew = [](int time) {
    return std::format(
        "warning: a bounded queue grew past its declared bound, and the "
        "elements past it were dropped\nnote: in 'Test.s' at time {}ns",
        time);
  };
  const auto null_handle = [](int time) {
    return std::format(
        "error: a member reached through a null object handle\nnote: in "
        "'Test.s' at time {}ns",
        time);
  };
  const auto short_cast = [](int time) {
    return std::format(
        "error: a bit-stream cast's operand does not hold as many bits as its "
        "type\nnote: in 'Test.s' at time {}ns",
        time);
  };
  struct DeferredWork {
    std::string_view file;
    std::string_view body;
    std::string report;
  };
  const std::array<DeferredWork, 14> deferred_work{{
      {.file = "update.sv",
       .body = "  initial q <= big;\n",
       .report = "update.sv:9:11: " + grew(0)},
      {.file = "delayed_update.sv",
       .body = "  initial q <= #2 big;\n",
       .report = "delayed_update.sv:9:11: " + grew(2)},
      {.file = "null_update.sv",
       .body = "  initial nul.v <= 1;\n",
       .report = "null_update.sv:9:11: " + null_handle(0)},
      {.file = "fork_update.sv",
       .body = "  initial begin\n"
               "    fork\n"
               "      q <= big;\n"
               "    join_none\n"
               "  end\n",
       .report = "fork_update.sv:11:7: " + grew(0)},
      {.file = "fork_null_update.sv",
       .body = "  initial begin\n"
               "    fork\n"
               "      nul.v <= 1;\n"
               "    join_none\n"
               "  end\n",
       .report = "fork_null_update.sv:11:7: " + null_handle(0)},
      {.file = "fork_delayed_null_update.sv",
       .body = "  initial begin\n"
               "    fork\n"
               "      nul.v <= #3 1;\n"
               "    join_none\n"
               "  end\n",
       .report = "fork_delayed_null_update.sv:11:7: " + null_handle(3)},
      {.file = "task_update.sv",
       .body = "  task t;\n"
               "    q <= #2 big;\n"
               "  endtask\n"
               "  initial t();\n",
       .report = "task_update.sv:10:5: " + grew(2)},
      {.file = "strobe.sv",
       .body = "  initial begin\n"
               "    d = new[3];\n"
               "    $strobe(\"%0d\", int'({<<{d}}));\n"
               "  end\n",
       .report = "strobe.sv:11:20: " + short_cast(0)},
      {.file = "initializer_strobe.sv",
       .body = "  function automatic int f();\n"
               "    $strobe(\"%0d\", int'({<<{d}}));\n"
               "    return 0;\n"
               "  endfunction\n"
               "  int x = f();\n",
       .report = "initializer_strobe.sv:10:20: " + short_cast(0)},
      {.file = "dumpvars.sv",
       .body = "  initial begin\n"
               "    $dumpfile(\"/no/such/dir/x.vcd\");\n"
               "    $dumpvars;\n"
               "  end\n",
       .report = "dumpvars.sv:11:5: error: the dump file '/no/such/dir/x.vcd' "
                 "could not be opened\nnote: in 'Test.s' at time 0ns"},
      {.file = "dumpports.sv",
       .body = "  initial $dumpports(Test.s, \"/no/such/dir/x.evcd\");\n",
       .report = "dumpports.sv:9:11: error: the dump file "
                 "'/no/such/dir/x.evcd' could not be opened\nnote: in 'Test.s' "
                 "at time 0ns"},
      {.file = "expect.sv",
       .body = "  initial begin\n"
               "    d = new[3];\n"
               "    expect (@(posedge Test.clk) int'({<<{d}}) == 1);\n"
               "  end\n",
       .report = "expect.sv:11:33: " + short_cast(1)},
      {.file = "delayed_assign.sv",
       .body = "  assign #1 q = big;\n",
       .report = "delayed_assign.sv:9:13: " + grew(1)},
      {.file = "coverage_database.sv",
       .body = "  bit on;\n"
               "  covergroup cg;\n"
               "    coverpoint on;\n"
               "  endgroup\n"
               "  cg g = new;\n"
               "  initial $set_coverage_db_name(\"/no/such/dir/x.db\");\n",
       .report = "coverage_database.sv:10:14: warning: cannot write the "
                 "coverage database '/no/such/dir/x.db'\nnote: in 'Test.s' at "
                 "time 1"},
  }};
  for (const DeferredWork& work : deferred_work) {
    WriteFile(*tmp_or / work.file, in_an_instance(work.body));
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test {}", backend, work.file));
    EXPECT_NE(run.stderr_text.find(work.report), std::string::npos)
        << backend << ": no '" << work.report << "' in: " << run.stderr_text;
  }
}

// Each nonblocking assignment schedules an update of its own (LRM 4.6), so one
// whose update is an error of the design (LRM 11.9) is reported at its own
// statement, and those scheduled before and after it in the same procedure
// land all the same.
TEST(LyraRun, AnUpdateThatFailsLeavesTheOnesAroundItLanding) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "around.sv",
      "module Test;\n"
      "  typedef union tagged { int i; string s; } choice_t;\n"
      "  choice_t u = tagged s \"x\";\n"
      "  int first = 0, last = 0;\n"
      "  initial begin\n"
      "    first <= 1;\n"
      "    u.i <= 2;\n"
      "    last <= 3;\n"
      "  end\n"
      "  final $display(\"first=%0d last=%0d\", first, last);\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test around.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(1)) << backend << ": " << run.stderr_text;
  EXPECT_TRUE(run.stderr_text.starts_with(
      "around.sv:7:5: error: write to a tagged union member inconsistent "
      "with the current tag"))
      << backend << ": " << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("first=1 last=3"), std::string::npos)
      << backend << ": " << run.stdout_text;
}

// The process waiting at an event control or for a condition evaluates it (LRM
// 4.5, 9.4.2, 9.4.3), so an evaluation that fails is that process's error and
// none of the write that made the evaluation due, which the statements and the
// updates after it follow all the same. That holds of what is waited on as of
// its qualifier.
TEST(LyraRun, AWaitThatFailsLeavesTheWriteThatReachedItAlone) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  constexpr std::string_view kWrongTag =
      "read of a tagged union member inconsistent with the current tag";
  constexpr std::string_view kWrongSize =
      "a bit-stream cast's operand does not hold as many bits as its type";
  constexpr std::string_view kWrongCount =
      "a fixed-size array is assigned an array holding another number of "
      "elements";
  // Each process waits on a variable of its own, so a run writing one of them
  // reaches one wait. The waits stand on lines of their own, from this one on.
  constexpr int kFirstWaitLine = 12;
  WriteFile(
      *tmp_or / "waits.sv",
      "module Test;\n"
      "  typedef union tagged { void Invalid; int Valid; } u_t;\n"
      "  typedef union tagged packed { bit [7:0] Other, Valid; } p_t;\n"
      "  typedef bit [31:0] word_t;\n"
      "  typedef byte two_t[2];\n"
      "  byte q[$] = '{1, 2, 3};\n"
      "  two_t pair;\n"
      "  u_t u = tagged Invalid;\n"
      "  p_t p = tagged Other 0, a10 = tagged Valid 0, a11 = tagged Valid 0,"
      " a12 = tagged Valid 0;\n"
      "  int a0, a1, a2, a3, a4, a5, a6, a7, a8, a9;\n"
      "  int b, c, d, e, at;\n"
      "  initial @(a0 iff u.Valid == 1);\n"
      "  initial @(a1 iff p.Valid == 1);\n"
      "  initial @(posedge a2[0] iff u.Valid == 1);\n"
      "  always @(a3 iff u.Valid == 1) c = 1;\n"
      "  always_ff @(posedge a4[0] iff u.Valid == 1) d <= 1;\n"
      "  initial e <= @(a5 iff u.Valid == 1) 1;\n"
      "  assert property (@(posedge a6[0] iff u.Valid == 1) 1);\n"
      "  initial @(a7 iff word_t'(q) == 0);\n"
      "  initial @(a8 iff pair == two_t'(q));\n"
      "  initial expect (@(a9 iff u.Valid == 1) 1);\n"
      "  initial expect (@(a10.Valid) 1);\n"
      "  initial expect (@(posedge a11.Valid[0]) 1);\n"
      "  initial wait (a12.Valid == 1);\n"
      "  initial begin\n"
      "    void'($value$plusargs(\"at=%d\", at));\n"
      "    #1;\n"
      "    case (at)\n"
      "      0: begin a0 = 1; b = 2; end\n"
      "      1: begin a1 = 1; b = 2; end\n"
      "      2: begin a2 = 1; b = 2; end\n"
      "      3: begin a3 = 1; b = 2; end\n"
      "      4: begin a4 = 1; b = 2; end\n"
      "      5: begin a5 = 1; b = 2; end\n"
      "      6: begin a6 = 1; b = 2; end\n"
      "      7: begin a7 = 1; b = 2; end\n"
      "      8: begin a8 = 1; b = 2; end\n"
      "      9: begin a9 = 1; a9 = 2; b = 2; end\n"
      "      10: begin a10 = tagged Other 1; b = 2; end\n"
      "      11: begin a11 = tagged Other 1; b = 2; end\n"
      "      12: begin a12 = tagged Other 1; b = 2; end\n"
      "      13: begin a0 <= 1; b <= 2; end\n"
      "      14: begin a1 <= 1; b <= 2; end\n"
      "      15: begin a2 <= 1; b <= 2; end\n"
      "      16: begin a3 <= 1; b <= 2; end\n"
      "      17: begin a4 <= 1; b <= 2; end\n"
      "      18: begin a5 <= 1; b <= 2; end\n"
      "      19: begin a6 <= 1; b <= 2; end\n"
      "      20: begin a7 <= 1; b <= 2; end\n"
      "      21: begin a8 <= 1; b <= 2; end\n"
      "      22: begin a9 <= 1; b <= 2; end\n"
      "      23: begin a10 <= tagged Other 1; b <= 2; end\n"
      "      24: begin a11 <= tagged Other 1; b <= 2; end\n"
      "      25: begin a12 <= tagged Other 1; b <= 2; end\n"
      "    endcase\n"
      "  end\n"
      "  final $display(\"b=%0d\", b);\n"
      "endmodule\n");
  constexpr std::array kReported{kWrongTag,   kWrongTag, kWrongTag, kWrongTag,
                                 kWrongTag,   kWrongTag, kWrongTag, kWrongSize,
                                 kWrongCount, kWrongTag, kWrongTag, kWrongTag,
                                 kWrongTag};
  const int waits = static_cast<int>(kReported.size());
  for (int at = 0; at < 2 * waits; ++at) {
    const int wait = at % waits;
    SCOPED_TRACE(std::format("{} at {}", backend, at));
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --top Test waits.sv -- +at={}", backend, at));
    EXPECT_THAT(run, ExitedWithCode(1)) << run.stderr_text;
    EXPECT_THAT(
        run.stderr_text,
        testing::StartsWith(
            std::format("waits.sv:{}:", kFirstWaitLine + wait)));
    EXPECT_THAT(
        run.stderr_text,
        HasSubstr(std::string(kReported.at(static_cast<std::size_t>(wait)))));
    // Said once, however many writes reach the wait after it.
    const std::string place =
        std::format("waits.sv:{}:", kFirstWaitLine + wait);
    EXPECT_EQ(run.stderr_text.rfind(place), 0U) << run.stderr_text;
    EXPECT_THAT(run.stdout_text, HasSubstr("b=2"));
  }
}

// An expect whose clock fails to evaluate evaluates its property no more, not
// even for a tick heard earlier in the same time step.
TEST(LyraRun, AnExpectWhoseClockFailsEvaluatesNoMore) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "ticked.sv",
      "module Test;\n"
      "  typedef union tagged { void Invalid; int Valid; } u_t;\n"
      "  u_t u = tagged Invalid;\n"
      "  bit a, b;\n"
      "  function automatic bit f();\n"
      "    $display(\"evaluated\");\n"
      "    return 1;\n"
      "  endfunction\n"
      "  initial expect (@(posedge a or posedge b iff u.Valid == 1) f());\n"
      "  initial begin\n"
      "    #1;\n"
      "    a = 1;\n"
      "    b = 1;\n"
      "    $display(\"wrote both\");\n"
      "  end\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test ticked.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(1)) << run.stderr_text;
  EXPECT_THAT(run.stderr_text, testing::StartsWith("ticked.sv:9:"));
  EXPECT_THAT(run.stdout_text, HasSubstr("wrote both"));
  EXPECT_THAT(run.stdout_text, testing::Not(HasSubstr("evaluated")));
}

// Every way a design writes to a bounded queue (LRM 7.10.5), each dropping
// elements and each said once, at the statement that wrote: a conversion the
// source never spells included, reached through a type's own operations or
// not, a declaration's initial value, which no process runs, and a
// property's, which a constructor runs.
TEST(LyraRun, AWriteToABoundedQueueIsReportedOnceWhereItWasWritten) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "bounded.sv",
      "typedef struct { int q[$:1]; } S;\n"
      "typedef int Bounded[$:1];\n"
      "function automatic Bounded made(int source[$]);\n"
      "  return source;\n"
      "endfunction\n"
      "function automatic void taken(input Bounded b);\n"
      "endfunction\n"
      "module Test;\n"
      "  int declared[$:1] = {1, 2, 3};\n"
      "  int big[$] = {1, 2, 3};\n"
      "  int inner[$:1];\n"
      "  int nested[$][$:1];\n"
      "  int free_nested[$][$];\n"
      "  S s;\n"
      "  Bounded each[2];\n"
      "  initial begin\n"
      "    inner = big;\n"
      "    inner = '{1, 2, 3};\n"
      "    inner = {big, 4};\n"
      "    s.q = big;\n"
      "    each[1] = big;\n"
      "    inner = {1, 2};\n"
      "    inner.insert(0, 5);\n"
      "    inner = {1, 2};\n"
      "    inner[2] = 5;\n"
      "    inner = big[0:2];\n"
      "    inner = made(big);\n"
      "    taken(big);\n"
      "    free_nested = '{'{1, 2, 3}};\n"
      "    nested = free_nested;\n"
      "    inner = {1, 2};\n"
      "    inner.push_front(5);\n"
      "    {>>{inner}} = 96'h0;\n"
      "    inner = {1, 2};\n"
      "    {>>{inner with [0:4]}} = 160'h0;\n"
      "    inner = {1, 2};\n"
      "    touched(inner[2]);\n"
      "  end\n"
      "  class Held;\n"
      "    static int source[$:5] = {1, 2, 3, 4};\n"
      "    int kept[$:1] = source;\n"
      "  endclass\n"
      "  Held held;\n"
      "  initial held = new;\n"
      "  function automatic void touched(ref int element);\n"
      "    element = 1;\n"
      "  endfunction\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test bounded.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  const std::string dropped =
      ": warning: a bounded queue grew past its declared bound, and the "
      "elements past it were dropped\n";
  EXPECT_EQ(
      run.stderr_text,
      std::format("bounded.sv:9:23{0}note: in 'Test' at time 0ns\n", dropped) +
          std::format(
              "bounded.sv:17:13{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:18:13{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:19:13{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:20:11{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:21:15{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:23:5{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:25:5{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:26:13{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:4:10{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:28:11{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:30:14{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:32:5{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:33:5{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:35:5{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:37:5{0}note: in 'Test' at time 0ns\n"
              "bounded.sv:41:21{0}note: in 'Test' at time 0ns\n",
              dropped))
      << backend;
}

// A failure found under a type's table names the statement all the same: a
// stream read into a queue of structures, whose elements the library builds
// through the table, drops what a queue in one cannot hold (LRM 7.10.5), and
// a count over a queue of structures reaches a handle it cannot read as bits.
// The table's functions are handed no place.
TEST(LyraRun, AFailureUnderATypesTableNamesTheStatement) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "under_a_table.sv",
      "typedef struct { int q[$:1]; } S;\n"
      "class C;\n"
      "endclass\n"
      "typedef struct { C c; } H;\n"
      "module Test;\n"
      "  S list[$];\n"
      "  H held[$];\n"
      "  int bits[$] = {1, 2, 3};\n"
      "  initial begin\n"
      "    automatic int n;\n"
      "    list = {<<{bits}};\n"
      "    held.push_back('{c: null});\n"
      "    n = $countbits(held, '1);\n"
      "  end\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test under_a_table.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(Ne(0))) << backend << ": " << run.stderr_text;
  EXPECT_EQ(
      run.stderr_text,
      "under_a_table.sv:11:12: warning: a bounded queue grew past its "
      "declared bound, and the elements past it were dropped\n"
      "note: in 'Test' at time 0ns\n"
      "under_a_table.sv:13:9: error: streaming the object a class handle "
      "refers to is not yet supported\n"
      "note: in 'Test' at time 0ns\n")
      << backend;
}

// A write to a queue's slice of another count than the array written fails
// the design there, at the statement a process wrote and at one a function
// wrote alike (LRM 7.6, 7.10.1).
TEST(LyraRun, AQueueSliceOfAnotherCountFailsWhereItWasWritten) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "slice_in_process.sv",
      "module Test;\n"
      "  int q[$] = {1, 2, 3};\n"
      "  int big[$] = {1, 2, 3};\n"
      "  initial q[0:1] = big;\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "slice_in_function.sv",
      "module Test;\n"
      "  int q[$] = {1, 2, 3};\n"
      "  int big[$] = {1, 2, 3};\n"
      "  function automatic void write();\n"
      "    q[0:1] = big;\n"
      "  endfunction\n"
      "  initial write();\n"
      "endmodule\n");
  for (const auto& [file, placed] :
       {std::pair{"slice_in_process.sv", "slice_in_process.sv:4:11"},
        std::pair{"slice_in_function.sv", "slice_in_function.sv:5:5"}}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test {}", backend, file));
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << ": " << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(
            std::format(
                "{}: error: a slice of a queue holding 2 elements cannot be "
                "assigned an array of 3",
                placed)),
        std::string::npos)
        << backend << ": " << run.stderr_text;
  }
}

// Orderings in force that circle are an error of the program (LRM 18.5.9),
// which only the call knows of, since which blocks are on is decided per
// object as the program runs (LRM 18.9); one ordering an element before its
// array's size circles through the size, which is chosen before the elements
// it holds (LRM 18.4, 18.5.11), and says so, as does one circling through a
// variable handed to a function, which is chosen before the other variables
// of the constraint reading what the function returns (LRM 18.5.11) -- a
// guard of that constraint among them. An ordering or a disable naming a
// part at a position the call chooses names no variable until the answer
// places it, a whole array a tolerant reading orders included. Each fails the
// call that has it in force, placed at the call, after calls without it have
// solved.
TEST(LyraRun, AnOrderingOrADisableTheCallCannotCarryOutFailsThatCall) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "circle.sv",
      "class Pair;\n"
      "  rand bit [3:0] a;\n"
      "  rand bit [3:0] b;\n"
      "  constraint one { solve a before b; a < b; }\n"
      "  constraint two { solve b before a; }\n"
      "endclass\n"
      "module Test;\n"
      "  initial begin\n"
      "    static Pair p = new;\n"
      "    p.two.constraint_mode(0);\n"
      "    if (p.randomize() != 1) $fatal(1, \"one block\");\n"
      "    p.two.constraint_mode(1);\n"
      "    void'(p.randomize());\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "element_first.sv",
      "class Sized;\n"
      "  rand bit d[];\n"
      "  constraint c { d.size() inside {[1:2]}; d[0] -> d.size() == 1; }\n"
      "  constraint o { solve d[0] before d.size(); }\n"
      "endclass\n"
      "module Test;\n"
      "  initial begin\n"
      "    static Sized s = new;\n"
      "    s.o.constraint_mode(0);\n"
      "    if (s.randomize() != 1) $fatal(1, \"one block\");\n"
      "    s.o.constraint_mode(1);\n"
      "    void'(s.randomize());\n"
      "  end\n"
      "endmodule\n");
  const auto handed = [](std::string_view one, std::string_view two) {
    return std::format(
        "class Pair;\n"
        "  rand bit [3:0] x;\n"
        "  rand bit [3:0] y;\n"
        "  rand bit m;\n"
        "  function bit [3:0] same(bit [3:0] v); return v; endfunction\n"
        "  constraint one {{ {} }}\n"
        "  constraint two {{ {} }}\n"
        "endclass\n"
        "module Test;\n"
        "  initial begin\n"
        "    static Pair p = new;\n"
        "    p.two.constraint_mode(0);\n"
        "    if (p.randomize() != 1) $fatal(1, \"one block\");\n"
        "    p.two.constraint_mode(1);\n"
        "    void'(p.randomize());\n"
        "  end\n"
        "endmodule\n",
        one, two);
  };
  WriteFile(
      *tmp_or / "argument_circle.sv",
      handed("y <= same(x);", "solve y before x;"));
  WriteFile(
      *tmp_or / "answers_circle.sv", handed("x == same(y);", "y == same(x);"));
  WriteFile(
      *tmp_or / "guard_circle.sv",
      handed("m -> x == same(y);", "solve m before y;"));
  const auto through_argument = [](std::string_view file) {
    return std::format(
        "{}:15:11: error: the orderings in force order a random variable "
        "before itself; a variable handed to a function, or read by any value "
        "the program computes, is chosen before the other variables of the "
        "constraint reading the result",
        file);
  };
  const auto chosen = [](std::string_view item) {
    return std::format(
        "class Item;\n"
        "  rand bit [3:0] x;\n"
        "endclass\n"
        "class Indexed;\n"
        "  rand bit [3:0] v;\n"
        "  rand bit [3:0] lists[4][];\n"
        "  rand Item items[4];\n"
        "  rand bit [1:0] k;\n"
        "  rand bit [7:0] d;\n"
        "  constraint c {{ foreach (lists[i]) lists[i].size() == 1; {} }}\n"
        "  function new();\n"
        "    foreach (items[i]) items[i] = new;\n"
        "  endfunction\n"
        "endclass\n"
        "module Test;\n"
        "  initial begin\n"
        "    static Indexed x = new;\n"
        "    x.k.rand_mode(0);\n"
        "    if (x.randomize() != 1) $fatal(1, \"held\");\n"
        "    x.k.rand_mode(1);\n"
        "    void'(x.randomize());\n"
        "  end\n"
        "endmodule\n",
        item);
  };
  WriteFile(*tmp_or / "ordered.sv", chosen("solve v[k] before d;"));
  WriteFile(*tmp_or / "disabled.sv", chosen("soft d == 1; disable soft v[k];"));
  WriteFile(*tmp_or / "sized.sv", chosen("solve lists[k].size() before d;"));
  WriteFile(*tmp_or / "handle.sv", chosen("solve items[k].x before d;"));
  WriteFile(*tmp_or / "whole.sv", chosen("solve lists[k] before d;"));
  WriteFile(
      *tmp_or / "whole_disabled.sv",
      chosen("soft d == 1; disable soft lists[k];"));
  const auto placed = [](std::string_view file, std::string_view construct) {
    return std::format(
        "{}:21:11: error: '{}' names a part of a random variable at a "
        "position the call chooses",
        file, construct);
  };
  for (const auto& [file, expected] :
       {std::pair<std::string, std::string>{
            "circle.sv",
            "circle.sv:13:11: error: the 'solve ... before' orderings in force "
            "order a random variable before itself"},
        {"element_first.sv",
         "element_first.sv:12:11: error: the 'solve ... before' orderings in "
         "force order an element of an array before the array's size, which "
         "is chosen before the elements it holds"},
        {"argument_circle.sv", through_argument("argument_circle.sv")},
        {"answers_circle.sv", through_argument("answers_circle.sv")},
        {"guard_circle.sv", through_argument("guard_circle.sv")},
        {"ordered.sv", placed("ordered.sv", "solve ... before")},
        {"disabled.sv", placed("disabled.sv", "disable soft")},
        {"sized.sv", placed("sized.sv", "solve ... before")},
        {"handle.sv", placed("handle.sv", "solve ... before")},
        {"whole.sv", placed("whole.sv", "solve ... before")},
        {"whole_disabled.sv", placed("whole_disabled.sv", "disable soft")}}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --compat all --top Test {}", backend, file));
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << ": " << run.stderr_text;
    EXPECT_NE(run.stderr_text.find(expected), std::string::npos)
        << backend << ": " << run.stderr_text;
  }
}

// A call of randomize that stops on a random variable it cannot carry out says
// what in it stopped the call, placed at the call: however the variable is
// declared, however the call reaches it, and on every path. A real variable
// whose mode is off is a state variable to the call (LRM 18.8), which then
// runs.
TEST(LyraRun, ARandomizeThatStopsOnAVariableSaysWhatItMet) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto design = [](std::string_view declared, std::string_view call) {
    return std::format(
        "typedef struct {{ rand bit [3:0] a; rand real x; }} S;\n"
        "typedef real Real;\n"
        "class D;\n"
        "  rand real dr;\n"
        "endclass\n"
        "class C;\n"
        "  rand bit [3:0] a;\n"
        "  {}\n"
        "endclass\n"
        "module Test;\n"
        "  C o;\n"
        "  S ls;\n"
        "  initial begin\n"
        "    o = new;\n"
        "    {}\n"
        "    $display(\"ran\");\n"
        "  end\n"
        "endmodule\n",
        declared, call);
  };
  const std::string call = "void'(o.randomize());";
  const std::string real =
      "15:11: error: randomizing a real value is not yet supported";
  for (const auto& [file, text, expected] :
       {std::tuple<std::string, std::string, std::string>{
            "property.sv", design("rand real r;", call), real},
        {"static.sv", design("static rand real r;", call), real},
        {"shortreal.sv", design("rand shortreal r;", call), real},
        {"realtime.sv", design("rand realtime r;", call), real},
        {"typedef.sv", design("rand Real r;", call), real},
        {"member.sv", design("rand S r;", call), real},
        {"element.sv", design("rand real r[2];", call), real},
        {"dynamic.sv",
         design("rand real r[]; constraint k { r.size() == 2; }", call), real},
        {"elements.sv", design("rand S r[2];", call), real},
        {"nested.sv",
         design("rand D h; function new(); h = new; endfunction", call), real},
        {"listed.sv", design("S s;", "void'(o.randomize(s));"), real},
        {"scope.sv", design("", "void'(std::randomize(ls));"), real},
        {"entry.sv",
         design(
             "typedef struct { int k; } K; rand bit [3:0] m[K]; "
             "function new(); K k; m[k] = 0; endfunction",
             call),
         "15:11: error: randomizing an associative array of this index type "
         "is not yet supported"},
        {"length.sv",
         design(
             "rand bit [3:0] q[]; constraint k { q.size() == 100000000; }",
             call),
         "15:11: error: the constraints allow a random array 100000000 "
         "elements long, past what the run can count"}}) {
    WriteFile(*tmp_or / file, text);
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test {}", backend, file));
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << ": " << file << ": " << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(std::format("{}:{}", file, expected)),
        std::string::npos)
        << backend << ": " << file << ": " << run.stderr_text;
  }

  WriteFile(
      *tmp_or / "held.sv",
      design("rand real r;", "o.r.rand_mode(0); void'(o.randomize());"));
  const auto held = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test held.sv", backend));
  EXPECT_THAT(held, ExitedWithCode(0)) << backend << ": " << held.stderr_text;
  EXPECT_EQ(held.stdout_text, "ran\n") << backend;
}

// Under a tolerant reading, a whole dynamic array or queue of integral values
// named by an ordering orders its size and each element it holds, as the
// nearest allowed text would name them, on either side of `before` (LRM
// 18.5.9). Where kind implies every element of `data` is zero, kind is set
// half the time; under `flag -> pair[0] == 0 && pair[1] == 0` so is flag, and
// so is both over an array whose size nothing constrains, which keeps its
// length (LRM 18.4). With the queue first, tail needs a size of one and a zero
// element, each half the time, and is then set half of that. An element of a
// fixed array that is a queue orders that queue alone, so `lists[1]` is chosen
// with head, which is set in one of three answers. An array whose mode is off
// orders nothing, and a queue past a null handle names nothing. A static
// member reached through an object is ordered as any other name of it.
TEST(LyraRun, AWholeDynamicArrayOrQueueIsOrderedWhenAsked) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "whole.sv",
      "class After;\n"
      "  rand bit kind;\n"
      "  rand bit [1:0] data[];\n"
      "  rand bit flag;\n"
      "  rand bit [1:0] pair[$];\n"
      "  constraint sizes { data.size() inside {[0:3]}; pair.size() == 2; }\n"
      "  constraint rules {\n"
      "    foreach (data[i]) kind -> data[i] == 0;\n"
      "    flag -> (pair[0] == 0 && pair[1] == 0);\n"
      "  }\n"
      "  constraint order { solve kind before data; solve flag before pair; }\n"
      "endclass\n"
      "class Unsized;\n"
      "  rand bit both;\n"
      "  rand bit [1:0] v[];\n"
      "  constraint rule { both -> (v[0] == 0 && v[1] == 0); }\n"
      "  constraint order { solve both before v; }\n"
      "  function new();\n"
      "    v = new[2];\n"
      "  endfunction\n"
      "endclass\n"
      "class Before;\n"
      "  rand bit q[$];\n"
      "  rand bit tail;\n"
      "  constraint sizes { q.size() inside {[1:2]}; }\n"
      "  constraint rule { tail -> (q.size() == 1 && q[0] == 0); }\n"
      "  constraint order { solve q before tail; }\n"
      "endclass\n"
      "class OneOfTwo;\n"
      "  rand bit lists[2][$];\n"
      "  rand bit head;\n"
      "  constraint sizes { foreach (lists[i]) lists[i].size() == 1; }\n"
      "  constraint rule { head -> lists[1][0] == 0; }\n"
      "  constraint order { solve lists[0] before head; }\n"
      "endclass\n"
      "class Holder;\n"
      "  rand bit [3:0] q[$];\n"
      "endclass\n"
      "class ThroughNull;\n"
      "  rand Holder h;\n"
      "  rand bit [3:0] y;\n"
      "  constraint c { solve h.q before y; y < 8; }\n"
      "endclass\n"
      "class Store;\n"
      "  rand static bit [1:0] sq[];\n"
      "endclass\n"
      "class ThroughStatic;\n"
      "  rand Store h;\n"
      "  rand bit k;\n"
      "  constraint c { solve k before h.sq; }\n"
      "  function new();\n"
      "    h = new;\n"
      "  endfunction\n"
      "endclass\n"
      "module Test;\n"
      "  initial begin\n"
      "    static After a = new;\n"
      "    static Unsized u = new;\n"
      "    static Before b = new;\n"
      "    static OneOfTwo o = new;\n"
      "    static After held = new;\n"
      "    static ThroughNull t = new;\n"
      "    static ThroughStatic s = new;\n"
      "    int kinds = 0;\n"
      "    int flags = 0;\n"
      "    int boths = 0;\n"
      "    int tails = 0;\n"
      "    int heads = 0;\n"
      "    for (int n = 0; n < 4000; n++) begin\n"
      "      if (!a.randomize() || !u.randomize() || !b.randomize() ||\n"
      "          !o.randomize())\n"
      "        $fatal(1, \"a call failed\");\n"
      "      foreach (a.data[i])\n"
      "        if (a.kind && a.data[i] != 0) $fatal(1, \"kind with %p\", "
      "a.data);\n"
      "      if (a.flag && (a.pair[0] != 0 || a.pair[1] != 0))\n"
      "        $fatal(1, \"flag with %p\", a.pair);\n"
      "      if (u.v.size() != 2 || (u.both && (u.v[0] != 0 || u.v[1] != 0)))\n"
      "        $fatal(1, \"both with %p\", u.v);\n"
      "      if (b.tail && (b.q.size() != 1 || b.q[0] != 0))\n"
      "        $fatal(1, \"tail with %p\", b.q);\n"
      "      if (o.head && o.lists[1][0] != 0) $fatal(1, \"head with %p\", "
      "o.lists);\n"
      "      kinds += a.kind;\n"
      "      flags += a.flag;\n"
      "      boths += u.both;\n"
      "      tails += b.tail;\n"
      "      heads += o.head;\n"
      "    end\n"
      "    if (kinds < 1850 || kinds > 2150) $fatal(1, \"kind set %0d\", "
      "kinds);\n"
      "    if (flags < 1850 || flags > 2150) $fatal(1, \"flag set %0d\", "
      "flags);\n"
      "    if (boths < 1850 || boths > 2150) $fatal(1, \"both set %0d\", "
      "boths);\n"
      "    if (tails < 420 || tails > 580) $fatal(1, \"tail set %0d\", "
      "tails);\n"
      "    if (heads < 1180 || heads > 1480) $fatal(1, \"head set %0d\", "
      "heads);\n"
      "    held.data.rand_mode(0);\n"
      "    held.data = '{1, 2};\n"
      "    if (!held.randomize() || held.data.size() != 2 || held.data[0] != "
      "1 ||\n"
      "        held.data[1] != 2 || held.kind)\n"
      "      $fatal(1, \"a held array was chosen: %p\", held.data);\n"
      "    if (!t.randomize() || t.y >= 8) $fatal(1, \"through a null "
      "handle\");\n"
      "    if (!s.randomize()) $fatal(1, \"through an object\");\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  const auto ordered = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --compat all --top Test whole.sv", backend));
  ASSERT_THAT(ordered, ExitedWithCode(0)) << backend << "\n"
                                          << ordered.stderr_text;
  EXPECT_NE(ordered.stdout_text.find("All checks passed"), std::string::npos)
      << backend << "\n"
      << ordered.stdout_text;
}

// A read or a write of a tagged union's member the tag does not name is an
// error of the design (LRM 11.9), wherever the union lies: in a variable of
// its own, as a member of an untagged union, where it has no storage apart from
// that union's (LRM 7.3), as a packed value, and as a member of another tagged
// union, whose tag the same access checks first. An assignment operator reaches
// its target as a write does through every step to storage before it reads it,
// so a member one of those steps takes is reported as a write; a member within
// the value that storage holds is read before it is written (LRM 11.4.1), and
// is reported as a read. A nonblocking assignment writes the member when its
// update lands (LRM 10.4.2), so it is checked against the tag the union holds
// then. A stream's range is evaluated just before the member it selects is
// streamed (LRM 11.4.14.4), so a range that changes the tag leaves that access
// inconsistent with it; a stream target writes only the elements its range
// names and leaves the rest of the array unread, so that access is reported
// as a write. A foreach reads the array it walks at each step (LRM 12.7.3), so
// the step after a body that changes the tag reads a member the union no longer
// holds.
TEST(LyraRun, AMemberTheTagDoesNotNameIsReportedAsTheAccessItIs) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "mismatch.sv",
      "module Test;\n"
      "  typedef union tagged { int i; string s; } own_t;\n"
      "  typedef union tagged { logic [3:0] n; logic [5:0] w; } held_t;\n"
      "  typedef union { held_t held; int other; } over_t;\n"
      "  typedef union tagged packed { logic [7:0] a; logic [7:0] b; } "
      "bits_t;\n"
      "  typedef union tagged { bits_t pk; int other; } around_bits_t;\n"
      "  typedef union tagged { over_t ov; int other; } around_over_t;\n"
      "  typedef union tagged { int none; int numbers[$]; int keyed[int]; } "
      "box_t;\n"
      "  typedef union { bits_t pk; struct packed { logic [2:0] pre; bits_t "
      "pk; "
      "} in; bits_t many[2]; } over_bits_t;\n"
      "  over_bits_t q;\n"
      "  own_t u = tagged s \"x\";\n"
      "  over_t o;\n"
      "  bits_t p = tagged b 8'h0;\n"
      "  around_bits_t t = tagged other 0;\n"
      "  around_over_t v = tagged other 0;\n"
      "  box_t b = tagged numbers '{1, 2, 3};\n"
      "  int x;\n"
      "  logic [3:0] n;\n"
      "  logic [7:0] y;\n"
      "  int at;\n"
      "  function automatic int retag(); b = tagged none 0; return 0; "
      "endfunction\n"
      "  initial begin\n"
      "    void'($value$plusargs(\"at=%d\", at));\n"
      "    o.held = tagged w 6'h2a;\n"
      "    q.pk = tagged b 8'h0;\n"
      "    case (at)\n"
      "      1: x = u.i;\n"
      "      2: u.i = 1;\n"
      "      3: u.i += 1;\n"
      "      4: n = o.held.n;\n"
      "      5: o.held.n = 4'h1;\n"
      "      6: o.held.n += 1;\n"
      "      7: y = p.a;\n"
      "      8: p.a = 8'h1;\n"
      "      9: p.a += 1;\n"
      "      10: y = t.pk.a;\n"
      "      11: t.pk.a = 8'h1;\n"
      "      12: t.pk.a += 1;\n"
      "      13: n = v.ov.held.n;\n"
      "      14: v.ov.held.n = 4'h1;\n"
      "      15: v.ov.held.n += 1;\n"
      "      16: begin u = tagged i 0; u.i <= 1; u = tagged s \"y\"; end\n"
      "      17: x = {>> {b.numbers with [retag() +: 1]}};\n"
      "      18: {>> {b.numbers with [retag() +: 1]}} = 32'h5;\n"
      "      19: begin b = tagged keyed '{1: 1, 2: 2}; "
      "foreach (b.keyed[k]) b = tagged none 0; end\n"
      "      20: y = q.pk.a;\n"
      "      21: q.pk.a = 8'h1;\n"
      "      22: q.pk.a += 1;\n"
      "      23: begin q.pk = tagged a 8'h0; q.pk.a <= 8'h1; "
      "q.pk = tagged b 8'h0; end\n"
      "      24: q.pk.a[3:0] = 4'h1;\n"
      "      25: begin q.in.pk = tagged b 8'h0; q.in.pk.a = 8'h1; end\n"
      "      26: begin q.many[1] = tagged b 8'h0; q.many[1].a = 8'h1; end\n"
      "    endcase\n"
      "  end\n"
      "endmodule\n");
  const std::string read =
      "error: read of a tagged union member inconsistent with the current tag";
  const std::string write =
      "error: write to a tagged union member inconsistent with the current "
      "tag";
  // Each access stands on a line of its own, in order, after this one.
  constexpr int kCaseLine = 26;
  for (const auto& [at, reported] :
       {std::pair{1, read},   std::pair{2, write},  std::pair{3, write},
        std::pair{4, read},   std::pair{5, write},  std::pair{6, read},
        std::pair{7, read},   std::pair{8, write},  std::pair{9, read},
        std::pair{10, read},  std::pair{11, write}, std::pair{12, write},
        std::pair{13, read},  std::pair{14, write}, std::pair{15, write},
        std::pair{16, write}, std::pair{17, read},  std::pair{18, write},
        std::pair{19, read},  std::pair{20, read},  std::pair{21, write},
        std::pair{22, read},  std::pair{23, write}, std::pair{24, write},
        std::pair{25, write}, std::pair{26, write}}) {
    const int line = kCaseLine + at;
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --top Test mismatch.sv -- +at={}", backend, at));
    EXPECT_THAT(run, ExitedWithCode(1))
        << backend << " at " << at << ": " << run.stderr_text;
    EXPECT_TRUE(
        run.stderr_text.starts_with(std::format("mismatch.sv:{}:", line)))
        << backend << " at " << at << ": " << run.stderr_text;
    EXPECT_TRUE(run.stderr_text.contains(reported))
        << backend << " at " << at << ": " << run.stderr_text;
  }
}

// A report names the file `__FILE__ names at that place (LRM 20.10, 22.13),
// a path where the design was named by one, and what a `line directive states
// once one has.
TEST(LyraRun, AReportNamesTheFileItsPlaceExpandsTo) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "rtl" / "named.sv",
      "module Test;\n"
      "  initial begin\n"
      "    $display(\"%s\", `__FILE__);\n"
      "    $info(\"here\");\n"
      "`line 40 \"elsewhere.sv\" 0\n"
      "    $display(\"%s\", `__FILE__);\n"
      "    $info(\"there\");\n"
      "  end\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test rtl/named.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  EXPECT_NE(
      run.stdout_text.find("rtl/named.sv\nelsewhere.sv\n"), std::string::npos)
      << backend << ": " << run.stdout_text;
  EXPECT_NE(
      run.stderr_text.find("rtl/named.sv:4:5: info: here"), std::string::npos)
      << backend << ": " << run.stderr_text;
  EXPECT_NE(
      run.stderr_text.find("elsewhere.sv:41:5: info: there"), std::string::npos)
      << backend << ": " << run.stderr_text;
}

// A report names the line its statement is on as this build read the text
// (LRM 20.10), so text put above it moves what every instance prints -- each
// specialization of a module compiled to code of its own, and the method of
// the class it declares.
TEST(LyraRun, AReportFollowsItsStatementWhenTextAboveItMoves) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto source = *tmp_or / "rtl" / "moves.sv";
  const std::string run_it = std::format(
      "run --backend {} --cache-dir '{}' --top Test rtl/moves.sv", backend,
      (*tmp_or / "store").string());
  constexpr std::string_view kDesign =
      "module Checks #(parameter type T = byte);\n"
      "  class Checker;\n"
      "    function void check();\n"
      "      $info(\"checked %0d\", $bits(T));\n"
      "    endfunction\n"
      "  endclass\n"
      "  initial begin\n"
      "    Checker c;\n"
      "    c = new;\n"
      "    c.check();\n"
      "    $info(\"ran %0d\", $bits(T));\n"
      "  end\n"
      "endmodule\n"
      "\n"
      "module Test;\n"
      "  Checks #(.T(byte)) narrow ();\n"
      "  Checks #(.T(int)) wide ();\n"
      "endmodule\n";
  struct Written {
    std::string text;
    int moved_by;
  };
  for (const auto& [text, moved_by] :
       {Written{.text = std::string(kDesign), .moved_by = 0},
        Written{.text = "\n\n\n" + std::string(kDesign), .moved_by = 3}}) {
    WriteFile(source, text);
    const auto run = RunLyraFrom(lyra, *tmp_or, run_it);
    ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
    for (const std::string& report :
         {std::format("rtl/moves.sv:{}:7: info: checked 8", 4 + moved_by),
          std::format("rtl/moves.sv:{}:7: info: checked 32", 4 + moved_by),
          std::format("rtl/moves.sv:{}:5: info: ran 8", 11 + moved_by),
          std::format("rtl/moves.sv:{}:5: info: ran 32", 11 + moved_by)}) {
      EXPECT_NE(run.stderr_text.find(report), std::string::npos)
          << backend << " moved by " << moved_by << ", expected " << report
          << ": " << run.stderr_text;
    }
  }
}

// A program built with `-g` states, of every line of the design's code, where
// that line's code is, so a debugger stops at `file:line`, and a profile or a
// sanitizer's report names the line of an address. Every kind of body has its
// lines -- a procedure, each block of a generate loop, a function, a task, a
// class method, a package's function -- and so has a pattern, apart from the
// statement that matches it; and a line is the one the text says it is: of the
// file an `include read, where a macro was called, and the number a `line gave.
// Each level states them, the optimized at the link too, where a call whose
// callee was copied into it keeps its line as that copy's call, and text moved
// above a statement moves its line in the next build. Code no statement was
// written for names no line the text does not have, and the program carries
// nothing a debugger discards. A program built without `-g` states none.
TEST(LyraBuild, AProgramBuiltForADebuggerNamesTheLineOfItsCode) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "helpers.svh",
      "function automatic void from_header();\n"
      "  $display(\"header\");\n"
      "endfunction\n");
  constexpr std::string_view kDesign =
      "`define SHOW(what) $display(what)\n"
      "package P;\n"
      "  function automatic void from_package();\n"
      "    $display(\"package\");\n"
      "  endfunction\n"
      "endpackage\n"
      "module Test;\n"
      "  class C;\n"
      "    function void method();\n"
      "      $display(\"method\");\n"
      "    endfunction\n"
      "  endclass\n"
      "  function automatic void func();\n"
      "    $display(\"function\");\n"
      "  endfunction\n"
      "  task automatic delayed();\n"
      "    #1 $display(\"task\");\n"
      "  endtask\n"
      "`include \"helpers.svh\"\n"
      "  for (genvar i = 0; i < 2; i++) begin : g\n"
      "    initial $display(\"block %0d\", i);\n"
      "  end\n"
      "  logic clk = 0;\n"
      "  always_ff @(posedge clk) $display(\"always_ff\");\n"
      "  initial begin\n"
      "    C c;\n"
      "    c = new;\n"
      "    c.method();\n"
      "    func();\n"
      "    P::from_package();\n"
      "    from_header();\n"
      "    `SHOW(\"macro\");\n"
      "    delayed();\n"
      "    clk = 1;\n"
      "`line 70 \"elsewhere.sv\" 0\n"
      "    $display(\"elsewhere\");\n"
      "  end\n"
      "  typedef union tagged { int A; int B; } T;\n"
      "  T t = tagged B 5;\n"
      "  initial case (t) matches\n"
      "    tagged A 7:\n"
      "      $display(\"seven\");\n"
      "    tagged B .n:\n"
      "      $display(\"%0d\", n);\n"
      "  endcase\n"
      "endmodule\n";
  // The lines above that hold a statement or a pattern one matches, shifted by
  // `moved_by` where the text moves with what is put above it.
  const auto expected_lines = [](std::uint32_t moved_by) {
    std::set<std::pair<std::string, std::uint32_t>> lines = {
        {"helpers.svh", 2},   {"elsewhere.sv", 70}, {"elsewhere.sv", 75},
        {"elsewhere.sv", 76}, {"elsewhere.sv", 77}, {"elsewhere.sv", 78}};
    for (const std::uint32_t line :
         {4U, 10U, 14U, 17U, 21U, 24U, 28U, 29U, 30U, 31U, 32U, 33U, 34U}) {
      lines.emplace("main.sv", line + moved_by);
    }
    return lines;
  };
  // Code no statement was written for -- what the build adds around the
  // design's own -- states no line of the design's text, so no line is past
  // the end of the file it names: `main.sv` ends where `line renames it, at
  // line 35 before the move, and `elsewhere.sv` at the module's end.
  const auto expect_lines_the_text_has =
      [&](const std::set<std::pair<std::string, std::uint32_t>>& lines,
          std::uint32_t moved_by, std::string_view build_name) {
        const std::map<std::string, std::uint32_t> last_line = {
            {"main.sv", 35 + moved_by},
            {"helpers.svh", 3},
            {"elsewhere.sv", 80}};
        for (const auto& [file, line] : lines) {
          const auto last = last_line.find(file);
          EXPECT_TRUE(last != last_line.end() && line <= last->second)
              << backend << " " << build_name << ": code at " << file << ":"
              << line << ", which the text does not have";
        }
      };
  const auto build = [&](std::string_view options) {
    return RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "build --backend {} -j {} --top Test -o program --cache-dir store "
            "{} main.sv",
            backend, CompilesAtOnce(), options));
  };

  WriteFile(*tmp_or / "main.sv", std::string(kDesign));
  for (const std::string_view level : {"-O0", "-O2", "-O2 --lto"}) {
    const auto built = build(std::format("-g {}", level));
    ASSERT_THAT(built, ExitedWithCode(0))
        << backend << " " << level << ": " << built.stderr_text;
    const auto lines = SourceLinesWithCode(*tmp_or / "program");
    for (const auto& line : expected_lines(0)) {
      EXPECT_TRUE(lines.contains(line))
          << backend << " " << level << ": no code at " << line.first << ":"
          << line.second;
    }
    expect_lines_the_text_has(lines, 0, level);
    EXPECT_THAT(NameIndexesCoveringPart(*tmp_or / "program"), IsEmpty())
        << backend << " " << level
        << ": indexes of names a debugger cannot take whole";
    const auto ran = RunChildProcess(*tmp_or / "program", {});
    EXPECT_THAT(ran, ExitedWithCode(0))
        << backend << " " << level << ": " << ran.stderr_text;
  }

  WriteFile(*tmp_or / "main.sv", "\n\n\n" + std::string(kDesign));
  const auto moved = build("-g");
  ASSERT_THAT(moved, ExitedWithCode(0)) << backend << ": " << moved.stderr_text;
  const auto moved_lines = SourceLinesWithCode(*tmp_or / "program");
  for (const auto& line : expected_lines(3)) {
    EXPECT_TRUE(moved_lines.contains(line))
        << backend << " moved by 3: no code at " << line.first << ":"
        << line.second;
  }
  expect_lines_the_text_has(moved_lines, 3, "moved by 3");

  const auto plain = build("");
  ASSERT_THAT(plain, ExitedWithCode(0)) << backend << ": " << plain.stderr_text;
  EXPECT_TRUE(SourceLinesWithCode(*tmp_or / "program").empty()) << backend;
}

// A program built for a debugger names its sources, the foreign ones among
// them, where the project building it keeps them, though another project of the
// same text, or a build started elsewhere, filled the cache first; and what a
// build keeps is made again to the last byte, wherever the build that makes it
// again keeps its files. Under
// `--lto` that covers every source of the runtime the build compiles too.
TEST(LyraBuild, AProgramBuiltForADebuggerNamesItsOwnProjectsSources) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = std::filesystem::canonical(*tmp_or);
  for (const std::string_view project : {"first", "second"}) {
    WriteFile(
        dir / project / "lyra.toml",
        "[library]\n"
        "name = \"top\"\n"
        "files = [\"design.sv\"]\n"
        "\n"
        "[design]\n"
        "top = [\"Test\"]\n"
        "dpi = [\"c/foreign.c\"]\n");
    WriteFile(
        dir / project / "design.sv",
        "module Test;\n"
        "  import \"DPI-C\" function int foreign_value();\n"
        "  initial $display(\"%0d\", foreign_value());\n"
        "endmodule\n");
    WriteFile(
        dir / project / "c" / "foreign.c",
        "int foreign_value(void) { return 5; }\n");
  }
  std::filesystem::create_directories(dir / "second" / "within");
  for (const auto& [project, started_in, options] :
       {std::tuple{"first", "first", ""},
        std::tuple{"second", "second/within", ""},
        std::tuple{"first", "first", "-O2 --lto"}}) {
    const std::filesystem::path program = dir / "program";
    // Only a program that is run is kept, so running it is what has the last
    // command compare the program as well as the objects.
    for (const auto& [from, command] :
         {std::pair{
              std::string(started_in),
              std::format("build -o '{}'", program.string())},
          std::pair{std::string(started_in), std::string("run")},
          std::pair{std::string(project), std::string("run --verify-cache")}}) {
      const auto done = RunLyraFrom(
          lyra, dir / from,
          std::format(
              "{} --backend {} -g -j {} {} --cache-dir '{}'", command, backend,
              CompilesAtOnce(), options, (dir / "store").string()));
      EXPECT_THAT(done, ExitedWithCode(0))
          << backend << " " << command << " in " << from << " " << options
          << ": " << done.stderr_text;
    }
    EXPECT_THAT(
        SourcePathsWithCode(program, dir),
        ElementsAre(
            dir / project / "c" / "foreign.c", dir / project / "design.sv"))
        << backend << " in " << started_in << " " << options;
  }
}

// Text a bind directive writes is part of the object it binds into, as if
// written there (LRM 23.11), and is placed where the directive wrote it, in
// each object a directive of its own bound into, though both objects run one
// code: a connection whose format fails fails at its own directive, and each
// connection's drive is charged to the connection its own directive writes.
TEST(LyraRun, BoundTextIsPlacedWhereItsDirectiveWroteItInEachObject) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;
  WriteFile(
      dir / "bound.sv",
      "module Checker (input string x);\n"
      "  initial #2 $display(\"%s\", x);\n"
      "endmodule\n"
      "module Target;\n"
      "  string fmt = \"%0d\";\n"
      "  int v = 15;\n"
      "endmodule\n"
      "module Test;\n"
      "  Target a ();\n"
      "  Target b ();\n"
      "  initial #1 if ($test$plusargs(\"fail\")) b.fmt = \"%q\";\n"
      "endmodule\n"
      "bind Test.a Checker c (.x($sformatf(fmt, v)));\n"
      "\n"
      "bind Test.b Checker c (.x($sformatf(fmt, v)));\n");

  const auto failed = RunLyraFrom(
      lyra, dir,
      std::format("run --backend {} --top Test bound.sv -- +fail", backend));
  EXPECT_THAT(failed, ExitedWithCode(1)) << failed.stdout_text;
  EXPECT_NE(
      failed.stderr_text.find(
          "bound.sv:15:27: error: the format string is malformed"),
      std::string::npos)
      << failed.stderr_text;
  EXPECT_NE(failed.stderr_text.find("in 'Test.b'"), std::string::npos)
      << failed.stderr_text;

  const std::filesystem::path file = dir / "bound.json";
  const auto counted = RunLyraFrom(
      lyra, dir,
      std::format(
          "run --backend {} --runtime-statistics --top Test bound.sv -- "
          "+lyra+stats={}",
          backend, file.string()));
  ASSERT_THAT(counted, ExitedWithCode(0))
      << counted.stdout_text << counted.stderr_text;
  const nlohmann::json stats = ReadJson(file);
  ASSERT_TRUE(stats.contains("procedures")) << stats.dump(2);
  std::set<std::tuple<std::string, int, int>> drives;
  for (const nlohmann::json& entry : ProceduresOf(stats)) {
    const std::string scope = entry.value("scope", "");
    if (scope == "Test.a" || scope == "Test.b") {
      drives.emplace(scope, entry.value("line", 0), entry.value("column", 0));
    }
  }
  EXPECT_EQ(
      drives, (std::set<std::tuple<std::string, int, int>>{
                  {"Test.a", 13, 27}, {"Test.b", 15, 27}}))
      << ProceduresOf(stats).dump(2);
}

// An immediate cover statement is one goal in each instance of the scope
// declaring it, as LRM clause 39 gives each assertion one handle per instance,
// a class a module declares among them, and one for the class or the program
// where a package's class method or subroutine declares it, each
// specialization of a parameterized class its own (LRM 16.3). Every goal is
// reported in the order the goals were registered, one never reached as
// evaluated no times, and a deferred cover's evaluation a flush withdraws is
// not counted (LRM 16.4), nor is one a constant function call makes, which
// acts on nothing but its value (LRM 13.4.3). A goal is named by its place and
// the instance holding it, and goals of one holder at one place -- a macro
// writing several, or a class's specializations -- are numbered.
TEST(LyraRun, ACoverGoalIsItsStatementInEachInstance) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "cover.sv",
      "`define TWO(x) cover (x); cover (!(x));\n"
      "`define BOTH `TWO(a) `TWO(b)\n"
      "`define DUP(s) s s\n"
      "package P;\n"
      "  bit p = 1;\n"
      "  function automatic void f();\n"
      "    cover (p);\n"
      "    cover #0 (p);\n"
      "  endfunction\n"
      "  function automatic void never();\n"
      "    cover (p);\n"
      "  endfunction\n"
      "  class K;\n"
      "    function void m();\n"
      "      cover (p);\n"
      "      cover final (p);\n"
      "    endfunction\n"
      "  endclass\n"
      "  class Unused;\n"
      "    function void m();\n"
      "      cover (p);\n"
      "    endfunction\n"
      "  endclass\n"
      "  class S #(int N = 1);\n"
      "    function void m();\n"
      "      cover (p);\n"
      "    endfunction\n"
      "  endclass\n"
      "endpackage\n"
      "module M #(parameter int W = 1);\n"
      "  bit a = 1;\n"
      "  bit b = 0;\n"
      "  class Local;\n"
      "    function void m();\n"
      "      cover (a);\n"
      "    endfunction\n"
      "  endclass\n"
      "  task automatic t();\n"
      "    cover (b);\n"
      "    cover #0 (a);\n"
      "  endtask\n"
      "  initial begin\n"
      "    Local l;\n"
      "    l = new;\n"
      "    `TWO(a)\n"
      "    l.m();\n"
      "    t();\n"
      "  end\n"
      "endmodule\n"
      "module Test;\n"
      "  bit a = 1;\n"
      "  bit b = 0;\n"
      "  bit x = 0;\n"
      "  bit y = 0;\n"
      "  M #(.W(1)) m1();\n"
      "  M #(.W(1)) m2();\n"
      "  M #(.W(9)) m3();\n"
      "  for (genvar i = 0; i < 2; i++) begin : g\n"
      "    initial cover (a);\n"
      "  end\n"
      "  always @(x or y) cover #0 (x == y);\n"
      "  initial begin\n"
      "    P::K k;\n"
      "    P::S #(1) s1;\n"
      "    P::S #(2) s2;\n"
      "    k = new;\n"
      "    s1 = new;\n"
      "    s2 = new;\n"
      "    cover (a); cover (b);\n"
      "    `BOTH\n"
      "    `DUP(cover (a);)\n"
      "    cover #0 (a);\n"
      "    cover final (b);\n"
      "    P::f();\n"
      "    k.m();\n"
      "    s1.m();\n"
      "    s2.m();\n"
      "    if (b) cover (b);\n"
      "    #1 x = 1;\n"
      "    #0 y = 1;\n"
      "  end\n"
      "  N #(.W(2)) n();\n"
      "endmodule\n"
      "module N #(parameter int W = 1);\n"
      "  function int counted(int v);\n"
      "    cover (v > 0);\n"
      "    return v;\n"
      "  endfunction\n"
      "  localparam int Counted = counted(W);\n"
      "  int counted_kept = Counted;\n"
      "endmodule\n");

  std::string expected;
  for (const std::string_view goal :
       {"7:5: cover evaluated 1, succeeded 1",
        "8:5: cover evaluated 1, succeeded 1",
        "11:5: cover evaluated 0, succeeded 0",
        "15:7: cover evaluated 1, succeeded 1",
        "16:7: cover evaluated 1, succeeded 1",
        "21:7: cover evaluated 0, succeeded 0",
        "26:7: cover 1 of 2 evaluated 1, succeeded 1",
        "26:7: cover 2 of 2 evaluated 1, succeeded 1",
        "61:20: cover in 'Test' evaluated 1, succeeded 1",
        "69:5: cover in 'Test' evaluated 1, succeeded 1",
        "69:16: cover in 'Test' evaluated 1, succeeded 0",
        "70:5: cover 1 of 4 in 'Test' evaluated 1, succeeded 1",
        "70:5: cover 2 of 4 in 'Test' evaluated 1, succeeded 0",
        "70:5: cover 3 of 4 in 'Test' evaluated 1, succeeded 0",
        "70:5: cover 4 of 4 in 'Test' evaluated 1, succeeded 1",
        "71:10: cover 1 of 2 in 'Test' evaluated 1, succeeded 1",
        "71:10: cover 2 of 2 in 'Test' evaluated 1, succeeded 1",
        "72:5: cover in 'Test' evaluated 1, succeeded 1",
        "73:5: cover in 'Test' evaluated 1, succeeded 0",
        "78:12: cover in 'Test' evaluated 0, succeeded 0",
        "59:13: cover in 'Test.g[0]' evaluated 1, succeeded 1",
        "59:13: cover in 'Test.g[1]' evaluated 1, succeeded 1"}) {
    expected += std::format("cover.sv:{}\n", goal);
  }
  for (const std::string_view instance : {"m1", "m2", "m3"}) {
    for (const std::string_view goal :
         {"39:5: cover in 'Test.{}' evaluated 1, succeeded 0",
          "40:5: cover in 'Test.{}' evaluated 1, succeeded 1",
          "45:5: cover 1 of 2 in 'Test.{}' evaluated 1, succeeded 1",
          "45:5: cover 2 of 2 in 'Test.{}' evaluated 1, succeeded 0",
          "35:7: cover in 'Test.{}' evaluated 1, succeeded 1"}) {
      expected += std::format(
          "cover.sv:{}\n", std::vformat(goal, std::make_format_args(instance)));
    }
  }
  expected += "cover.sv:86:5: cover in 'Test.n' evaluated 0, succeeded 0\n";

  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test cover.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  EXPECT_EQ(run.stdout_text, expected) << backend;
}

// A bin no sample reached counts zero toward coverage (LRM 19.11.1), and the
// coverage a run computes and the database it writes at its end read it so
// with no warning, since the design did nothing wrong: here every bin of
// `none[]` and all but one of `some[]`.
TEST(LyraRun, BinsNoSampleReachedReportNothing) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "unhit.sv",
      "module Test;\n"
      "  bit [2:0] v;\n"
      "  covergroup cg;\n"
      "    coverpoint v { bins none[] = {[0:3]}; bins some[] = {[4:7]}; }\n"
      "  endgroup\n"
      "  initial begin\n"
      "    static cg g = new;\n"
      "    v = 5; g.sample();\n"
      "    $display(\"%0.1f\", g.get_inst_coverage());\n"
      "  end\n"
      "endmodule\n");

  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test unhit.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  EXPECT_EQ(run.stdout_text, "12.5\n") << backend;
  EXPECT_EQ(run.stderr_text, "") << backend;
}

// $stacktrace displays the call stack only where it is called as a task, which
// is a call standing alone as a statement; the operand of a void cast is the
// function, which returns the text and displays nothing (LRM 20.17.2, 6.24.1).
TEST(LyraRun, StacktraceDisplaysOnlyWhereItIsCalledAsATask) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "trace.sv",
      "module Test;\n"
      "  initial begin\n"
      "    $display(\"before\");\n"
      "    void'($stacktrace);\n"
      "    $display(\"between\");\n"
      "    $stacktrace;\n"
      "    $display(\"after\");\n"
      "  end\n"
      "endmodule\n");

  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test trace.sv", backend));
  ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  EXPECT_TRUE(run.stdout_text.starts_with("before\nbetween\n"))
      << backend << ": " << run.stdout_text;
  EXPECT_FALSE(run.stdout_text.starts_with("before\nbetween\nafter"))
      << backend << ": " << run.stdout_text;
  EXPECT_TRUE(run.stdout_text.ends_with("after\n"))
      << backend << ": " << run.stdout_text;
}

// An observed deferred assertion reached in the Postponed region, here from a
// final deferred assertion's action, has no Observed region left to mature in
// (LRM 16.4.1), and the failure names the statement where it is written.
TEST(LyraRun, AnObservedDeferredAssertionReachedTooLateNamesItself) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "late.sv",
      "module Test;\n"
      "  bit a = 1;\n"
      "  function automatic void act();\n"
      "    assert #0 (!a);\n"
      "  endfunction\n"
      "  initial assert final (a) act();\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test late.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(1)) << backend << ": " << run.stderr_text;
  EXPECT_NE(
      run.stderr_text.find(
          "late.sv:4:5: error: an observed deferred assertion cannot be "
          "reached once"),
      std::string::npos)
      << backend << ": " << run.stderr_text;
}

// A build asked to check no assertions runs the design as it runs with every
// assertion `$assertoff` selects turned off before time zero and never turned
// on again (LRM 20.11): the same program built to check, with a static
// initializer turning them off and locking them before any procedure starts,
// prints what the unchecked build prints and declares what it declares, and
// neither an Unlock nor an On reaches the unchecked build. So an assertion's
// condition is never evaluated, while everything its action declares exists
// and is initialized, wherever the assertion is written, and a name in the
// unit or from another reads it; an `always_comb` still wakes on what its
// assertion reads (LRM 9.2.2.2.1); an expect and a `unique` violation, which
// `$assertoff` does not select, still run. A concurrent assertion that never
// checks costs the run nothing: it counts the work of the same design without
// one.
TEST(LyraRun, ABuildCheckingNoAssertionsRunsAsTheyRunTurnedOff) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto& dir = *tmp_or;

  WriteFile(
      dir / "off.sv",
      "package P;\n"
      "  int effects = 0;\n"
      "  int z = 0;\n"
      "  function automatic bit Bump();\n"
      "    effects = effects + 1;\n"
      "    return 0;\n"
      "  endfunction\n"
      "  function automatic int Seed();\n"
      "    effects = effects + 100;\n"
      "    return 5;\n"
      "  endfunction\n"
      "  function automatic bit ReadsZ();\n"
      "    return z == 0;\n"
      "  endfunction\n"
      "  function automatic int f();\n"
      "    a_in_package: assert (Bump()) else begin : fact\n"
      "      static int in_package = Seed();\n"
      "      in_package = in_package + 1;\n"
      "    end\n"
      "    return 0;\n"
      "  endfunction\n"
      "endpackage\n"
      "class C;\n"
      "  task t();\n"
      "    a_in_method: assert (P::Bump()) else begin\n"
      "      static int in_method;\n"
      "      in_method = in_method + 1;\n"
      "    end\n"
      "  endtask\n"
      "endclass\n"
      "module Leaf;\n"
      "  logic clk = 0;\n"
      "  a: assert property (@(posedge clk) clk) else begin : act\n"
      "    int failures;\n"
      "    failures = failures + 1;\n"
      "  end\n"
      "endmodule\n"
      "module Test;\n"
      "  function automatic int TurnOff();\n"
      "    if ($test$plusargs(\"off\")) begin\n"
      "      $assertoff;\n"
      "      $assertcontrol(1, 15, 7);\n"
      "    end\n"
      "    return 0;\n"
      "  endfunction\n"
      "  int turned_off = TurnOff();\n"
      "  logic clk = 0;\n"
      "  int ticks = 0;\n"
      "  logic x = 0;\n"
      "  int comb_direct = 0;\n"
      "  int comb_through = 0;\n"
      "  int expected = 0;\n"
      "  int covered = 0;\n"
      "  Leaf u ();\n"
      "  task check_in_task();\n"
      "    a_in_task: assert (P::Bump()) else begin : tact\n"
      "      static int in_task;\n"
      "      in_task = in_task + 1;\n"
      "    end\n"
      "  endtask\n"
      "  always_comb begin\n"
      "    comb_direct = comb_direct + 1;\n"
      "    assert (x);\n"
      "  end\n"
      "  always_comb begin\n"
      "    comb_through = comb_through + 1;\n"
      "    assert (P::ReadsZ());\n"
      "  end\n"
      "  initial begin : run\n"
      "    static C c = new;\n"
      "    $dumpfile(\"off.vcd\");\n"
      "    $dumpvars;\n"
      "    c.t();\n"
      "    check_in_task();\n"
      "    void'(P::f());\n"
      "    a_immediate: assert (P::Bump()) else begin : iact\n"
      "      static int in_immediate;\n"
      "      in_immediate = in_immediate + 1;\n"
      "    end\n"
      "    assert #0 (P::Bump());\n"
      "    assert final (P::Bump());\n"
      "    cover (P::Bump()) covered = covered + 1;\n"
      "  end\n"
      "  initial repeat (4) #5 clk = ~clk;\n"
      "  always_ff @(posedge clk) ticks <= ticks + 1;\n"
      "  a_counting: assert property (@(posedge clk) ticks < 0)\n"
      "    else begin : act\n"
      "      int failures;\n"
      "      failures = failures + 1;\n"
      "      $fatal(1, \"an assertion with a block was checked\");\n"
      "    end\n"
      "  cover property (@(posedge clk) 1) covered = covered + 1;\n"
      "  initial begin : p\n"
      "    a_procedural: assert property (@(posedge clk) ticks < 0)\n"
      "      else begin : pact\n"
      "        static int seen;\n"
      "        seen = seen + 1;\n"
      "      end\n"
      "  end\n"
      "  initial expect (@(posedge clk) 1) expected = expected + 1;\n"
      "  initial begin\n"
      "    #1;\n"
      "    unique case (x)\n"
      "      1'b1: ;\n"
      "    endcase\n"
      "    $assertoff(0, a_counting);\n"
      "    $asserton(0, Test.a_counting.act);\n"
      "    $asserton;\n"
      "    disable a_counting.act;\n"
      "    disable p.a_procedural.pact;\n"
      "    if ($test$plusargs(\"unlock\")) begin\n"
      "      $assertcontrol(2, 15, 7);\n"
      "      $asserton;\n"
      "    end\n"
      "    #2 x = 1;\n"
      "    #1 P::z = 1;\n"
      "  end\n"
      "  final $display(\"result: effects=%0d failures=%0d leaf=%0d seen=%0d "
      "immediate=%0d task=%0d comb=%0d,%0d expected=%0d covered=%0d "
      "ticks=%0d\",\n"
      "                 P::effects, a_counting.act.failures, "
      "u.a.act.failures,\n"
      "                 p.a_procedural.pact.seen,\n"
      "                 run.a_immediate.iact.in_immediate,\n"
      "                 check_in_task.a_in_task.tact.in_task, comb_direct,\n"
      "                 comb_through, expected, covered, ticks);\n"
      "endmodule\n");

  // What the design printed, and the scopes and variables its dump declares.
  const auto result_of = [](const ProcessOutcome& run) {
    const auto at = run.stdout_text.find("result: ");
    if (at == std::string::npos) return std::string{};
    return run.stdout_text.substr(at, run.stdout_text.find('\n', at) - at);
  };
  const auto declared_in = [](const std::filesystem::path& vcd) {
    std::ifstream dumped(vcd);
    std::string declared;
    for (std::string line; std::getline(dumped, line);) {
      if (line.starts_with("$scope") || line.starts_with("$var")) {
        declared += line + "\n";
      }
    }
    return declared;
  };

  const auto turned_off = RunLyraFrom(
      lyra, dir,
      std::format("run --backend {} --top Test off.sv -- +off", backend));
  ASSERT_THAT(turned_off, ExitedWithCode(0))
      << backend << ": " << turned_off.stdout_text << turned_off.stderr_text;
  EXPECT_EQ(
      result_of(turned_off),
      "result: effects=100 failures=0 leaf=0 seen=0 immediate=0 task=0 "
      "comb=2,2 expected=1 covered=0 ticks=2")
      << backend << ": " << turned_off.stdout_text;
  const std::string turned_off_declares = declared_in(dir / "off.vcd");

  const auto unchecked = RunLyraFrom(
      lyra, dir,
      std::format(
          "run --backend {} --assertions skip --top Test off.sv -- +unlock",
          backend));
  ASSERT_THAT(unchecked, ExitedWithCode(0))
      << backend << ": " << unchecked.stdout_text << unchecked.stderr_text;
  EXPECT_EQ(result_of(unchecked), result_of(turned_off))
      << backend << ": " << unchecked.stdout_text;
  EXPECT_TRUE(unchecked.stderr_text.contains(
      "off.sv:103:5: warning: 'unique' violation; no case item matched"))
      << backend << ": " << unchecked.stderr_text;
  const std::string unchecked_declares = declared_in(dir / "off.vcd");
  EXPECT_TRUE(unchecked_declares.contains("in_package")) << unchecked_declares;
  EXPECT_EQ(unchecked_declares, turned_off_declares);

  WriteFile(
      dir / "bare.sv",
      "module Test;\n"
      "  logic clk = 0;\n"
      "  int ticks = 0;\n"
      "  initial repeat (8) #1 clk = ~clk;\n"
      "  always_ff @(posedge clk) ticks <= ticks + 1;\n"
      "endmodule\n");
  WriteFile(
      dir / "asserted.sv",
      "module Test;\n"
      "  logic clk = 0;\n"
      "  int ticks = 0;\n"
      "  initial repeat (8) #1 clk = ~clk;\n"
      "  always_ff @(posedge clk) ticks <= ticks + 1;\n"
      "  assert property (@(posedge clk) ticks >= 0);\n"
      "  assert property (@(posedge clk) ticks < 100);\n"
      "  cover property (@(posedge clk) ticks > 1);\n"
      "endmodule\n");
  const auto work_of = [&](std::string_view source, std::string_view policy) {
    const std::filesystem::path stats =
        dir / std::format("{}.{}.json", source, policy);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --assertions {} --top Test "
            "{} -- +lyra+stats={}",
            backend, policy, source, stats.string()));
    EXPECT_THAT(ran, ExitedWithCode(0))
        << backend << ": " << ran.stdout_text << ran.stderr_text;
    return ReadJson(stats)["work"];
  };
  const nlohmann::json bare = work_of("bare.sv", "check");
  EXPECT_EQ(work_of("asserted.sv", "skip"), bare) << bare.dump(2);
  EXPECT_NE(work_of("asserted.sv", "check"), bare) << bare.dump(2);
}

// A type is one of the program wherever its name stands (LRM 8.25), and its
// static properties are initialized before any procedure starts (LRM 10.5). So
// what a build leaves out of the run takes no type with it: a specialization
// named only inside an assertion, or only inside a covergroup, is made in a
// build that leaves those out as it is in one that does not.
TEST(LyraRun, ABuildLeavingPartsOutMakesTheTypesTheyName) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto& dir = *tmp_or;

  WriteFile(
      dir / "named.sv",
      "package P;\n"
      "  int made = 0;\n"
      "  class Box #(type T = int, int id = 0);\n"
      "    static int cell_ = ++made;\n"
      "    static function bit holds(); return 1; endfunction\n"
      "  endclass\n"
      "endpackage\n"
      "module Test;\n"
      "  class Local; endclass\n"
      "  logic clk = 0;\n"
      "  initial begin\n"
      "    assert (P::Box#(Local, 1)::holds());\n"
      "    #1 clk = 1;\n"
      "    #1 $display(\"made %0d\", P::made);\n"
      "  end\n"
      "  assert property (@(posedge clk) P::Box#(Local, 2)::holds());\n"
      "  covergroup cg @(posedge clk);\n"
      "    coverpoint P::Box#(Local, 3)::holds();\n"
      "  endgroup\n"
      "  cg sampled = new;\n"
      "endmodule\n");
  for (const std::string_view options :
       {"", "--assertions skip", "--covergroups skip",
        "--assertions skip --covergroups skip"}) {
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} {} --top Test named.sv", backend, options));
    ASSERT_THAT(ran, ExitedWithCode(0))
        << backend << ": " << ran.stdout_text << ran.stderr_text;
    EXPECT_TRUE(ran.stdout_text.contains("made 3\n"))
        << backend << " " << options << ": " << ran.stdout_text;
  }
}

// A build asked to sample no covergroup runs the design as it runs with every
// covergroup stopped as it is made and never started again (LRM 19.8): the same
// program built to sample, stopping each instance first, prints what the
// unsampled build prints, and no `start` reaches the unsampled build. So
// nothing a sample evaluates is evaluated, however the covergroup is sampled
// and wherever it is declared, while an argument of `sample` still is, a
// query counts the bins there are, and a database read back still counts. What
// differs is the database, which the unsampled build does not write. A
// covergroup never sampled costs the run nothing as it goes on: it counts the
// work of the same design without one.
TEST(LyraRun, ABuildSamplingNoCovergroupRunsAsTheyRunStopped) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto& dir = *tmp_or;

  WriteFile(
      dir / "covered.sv",
      "package P;\n"
      "  int evaluated = 0;\n"
      "  int passed = 0;\n"
      "  function automatic int Seen(int v);\n"
      "    evaluated = evaluated + 1;\n"
      "    return v;\n"
      "  endfunction\n"
      "  function automatic int Pass(int v);\n"
      "    passed = passed + 1;\n"
      "    return v;\n"
      "  endfunction\n"
      "  covergroup Shared with function sample (int v);\n"
      "    cp: coverpoint Seen(v) iff (Seen(1) == 1) {\n"
      "      bins low = {[0:3]} iff (Seen(1) == 1);\n"
      "      bins high[] = {[4:6]};\n"
      "      bins rise = (0 => 1);\n"
      "      illegal_bins never = {7};\n"
      "    }\n"
      "    other: coverpoint v { bins b[2] = {[0:7]}; }\n"
      "    both: cross cp, other iff (Seen(1) == 1) {\n"
      "      bins some = binsof(cp.low) iff (Seen(1) == 1);\n"
      "    }\n"
      "  endgroup\n"
      "endpackage\n"
      "class Base;\n"
      "  int x = 2;\n"
      "  covergroup cg @@(end Work);\n"
      "    cp: coverpoint P::Seen(x) { bins b[] = {[0:3]}; }\n"
      "  endgroup\n"
      "  function new();\n"
      "    cg = new;\n"
      "  endfunction\n"
      "  task Work();\n"
      "    x = x + 1;\n"
      "  endtask\n"
      "endclass\n"
      "class Derived extends Base;\n"
      "  covergroup extends cg;\n"
      "    more: coverpoint P::Seen(x) { bins m[] = {[0:1]}; }\n"
      "  endgroup\n"
      "  function new();\n"
      "    super.new();\n"
      "    cg = new;\n"
      "  endfunction\n"
      "endclass\n"
      "module Test;\n"
      "  logic clk = 0;\n"
      "  logic [1:0] a = 0;\n"
      "  real level = 0.5;\n"
      "  covergroup Clocked(ref logic [1:0] r, input int most)\n"
      "      @(posedge clk);\n"
      "    past: coverpoint P::Seen(int'($past(a, 1, , @(posedge clk))))\n"
      "        { bins b[] = {[0:most]}; }\n"
      "    now: coverpoint r;\n"
      "    amount: coverpoint level { bins some = {[0.0:1.0]}; }\n"
      "  endgroup\n"
      "  covergroup Strobed @(posedge clk);\n"
      "    type_option.strobe = 1;\n"
      "    cp: coverpoint P::Seen(int'(a)) { bins b[] = {[0:3]}; }\n"
      "  endgroup\n"
      "  covergroup Blocks @@(begin steps or end steps);\n"
      "    cp: coverpoint P::Seen(int'(a)) { bins b[] = {[0:3]}; }\n"
      "  endgroup\n"
      "  P::Shared shared;\n"
      "  Clocked clocked;\n"
      "  Strobed strobed;\n"
      "  Blocks blocks;\n"
      "  Base base;\n"
      "  Derived derived;\n"
      "  int hit, total;\n"
      "  real one, whole;\n"
      "  initial begin\n"
      "    shared = new;\n"
      "    clocked = new(a, 3);\n"
      "    strobed = new;\n"
      "    blocks = new;\n"
      "    base = new;\n"
      "    derived = new;\n"
      "    if ($test$plusargs(\"stop\")) begin\n"
      "      shared.stop();\n"
      "      clocked.stop();\n"
      "      strobed.stop();\n"
      "      blocks.stop();\n"
      "      base.cg.stop();\n"
      "      derived.cg.stop();\n"
      "    end\n"
      "    if ($test$plusargs(\"start\")) begin\n"
      "      shared.start();\n"
      "      shared.cp.start();\n"
      "      clocked.start();\n"
      "      strobed.start();\n"
      "      blocks.start();\n"
      "      base.cg.start();\n"
      "      derived.cg.start();\n"
      "    end\n"
      "    for (int i = 0; i < 4; i++) shared.sample(P::Pass(i));\n"
      "    shared.sample(P::Pass(7));\n"
      "    begin : steps\n"
      "      repeat (4) begin\n"
      "        #1 clk = 1;\n"
      "        a = a + 1;\n"
      "        #1 clk = 0;\n"
      "      end\n"
      "    end\n"
      "    base.Work();\n"
      "    derived.Work();\n"
      "    #1;\n"
      "    one = shared.get_inst_coverage(hit, total);\n"
      "    whole = P::Shared::get_coverage();\n"
      "    $display(\"result: shared %0.1f %0.1f %0d/%0d\", one, whole, hit,\n"
      "             total);\n"
      "    one = shared.cp.get_inst_coverage(hit, total);\n"
      "    $display(\"result: point %0.1f %0d/%0d\", one, hit, total);\n"
      "    one = shared.both.get_inst_coverage(hit, total);\n"
      "    $display(\"result: cross %0.1f %0d/%0d\", one, hit, total);\n"
      "    one = clocked.get_inst_coverage(hit, total);\n"
      "    $display(\"result: clocked %0.1f %0d/%0d\", one, hit, total);\n"
      "    one = strobed.get_inst_coverage(hit, total);\n"
      "    $display(\"result: strobed %0.1f %0d/%0d\", one, hit, total);\n"
      "    one = blocks.get_inst_coverage(hit, total);\n"
      "    $display(\"result: blocks %0.1f %0d/%0d\", one, hit, total);\n"
      "    one = base.cg.get_inst_coverage(hit, total);\n"
      "    $display(\"result: base %0.1f %0d/%0d\", one, hit, total);\n"
      "    one = derived.cg.get_inst_coverage(hit, total);\n"
      "    $display(\"result: derived %0.1f %0d/%0d\", one, hit, total);\n"
      "    $display(\"result: evaluated %0d passed %0d overall %0.1f\",\n"
      "             P::evaluated, P::passed, $get_coverage());\n"
      "    if ($test$plusargs(\"load\")) begin\n"
      "      $load_coverage_db(\"kept.xml\");\n"
      "      $display(\"result: loaded %0.1f\", P::Shared::get_coverage());\n"
      "    end\n"
      "  end\n"
      "endmodule\n");

  const auto result_of = [](const ProcessOutcome& run) {
    std::string results;
    std::istringstream lines(run.stdout_text);
    for (std::string line; std::getline(lines, line);) {
      if (line.starts_with("result: ")) results += line + "\n";
    }
    return results;
  };
  const std::filesystem::path database = dir / "coverage.xml";
  const auto run = [&](std::string_view options, std::string_view plusargs) {
    std::filesystem::remove(database);
    auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} {} --top Test covered.sv -- {}", backend, options,
            plusargs));
    EXPECT_THAT(ran, ExitedWithCode(0))
        << backend << ": " << ran.stdout_text << ran.stderr_text;
    return ran;
  };

  const auto sampled = run("", "");
  EXPECT_TRUE(sampled.stderr_text.contains("illegal bin 'never'"))
      << backend << ": " << sampled.stdout_text << sampled.stderr_text;
  ASSERT_TRUE(std::filesystem::exists(database)) << backend;
  std::filesystem::copy_file(database, dir / "kept.xml");

  const auto stopped = run("--covergroups sample", "+stop +load");
  EXPECT_TRUE(result_of(stopped).contains("result: evaluated 0 passed 5 "))
      << backend << ": " << stopped.stdout_text;
  EXPECT_FALSE(result_of(stopped).contains("result: loaded 0.0"))
      << backend << ": " << stopped.stdout_text;
  EXPECT_NE(result_of(sampled), result_of(stopped));
  EXPECT_TRUE(std::filesystem::exists(database)) << backend;

  const auto unsampled = run("--covergroups skip", "+start +load");
  EXPECT_EQ(result_of(unsampled), result_of(stopped)) << backend;
  EXPECT_FALSE(unsampled.stderr_text.contains("illegal bin"))
      << backend << ": " << unsampled.stderr_text;
  EXPECT_FALSE(std::filesystem::exists(database)) << backend;

  // The project's file says the same of every build of it, and the command
  // line replaces it.
  WriteFile(
      dir / "lyra.toml",
      "[design]\ntop = [\"Test\"]\nfiles = [\"covered.sv\"]\n"
      "[compile]\ncovergroups = \"skip\"\n");
  const auto declared =
      RunLyraFrom(lyra, dir, std::format("run --backend {} -- +load", backend));
  ASSERT_THAT(declared, ExitedWithCode(0))
      << backend << ": " << declared.stdout_text << declared.stderr_text;
  EXPECT_EQ(result_of(declared), result_of(stopped)) << backend;
  EXPECT_FALSE(std::filesystem::exists(database)) << backend;
  const auto replaced = RunLyraFrom(
      lyra, dir, std::format("run --backend {} --covergroups sample", backend));
  ASSERT_THAT(replaced, ExitedWithCode(0))
      << backend << ": " << replaced.stdout_text << replaced.stderr_text;
  EXPECT_EQ(result_of(replaced), result_of(sampled)) << backend;
  EXPECT_TRUE(std::filesystem::exists(database)) << backend;
  std::filesystem::remove(dir / "lyra.toml");

  constexpr std::string_view kClocked =
      "  logic clk = 0;\n"
      "  int ticks = 0;\n"
      "  initial repeat (8) #1 clk = ~clk;\n"
      "  always_ff @(posedge clk) begin : count\n"
      "    ticks <= ticks + 1;\n"
      "  end\n";
  WriteFile(
      dir / "bare.sv", std::format("module Test;\n{}endmodule\n", kClocked));
  WriteFile(
      dir / "stepped.sv", std::format(
                              "module Test;\n{}"
                              "  covergroup cg @@(begin count or end count);\n"
                              "    coverpoint ticks;\n"
                              "  endgroup\n"
                              "  cg c = new;\n"
                              "endmodule\n",
                              kClocked));
  WriteFile(
      dir / "watched.sv",
      std::format(
          "module Test;\n{}"
          "  covergroup cg @(posedge clk);\n"
          "    coverpoint $past(ticks, 1, , @(posedge clk));\n"
          "  endgroup\n"
          "  cg c = new;\n"
          "endmodule\n",
          kClocked));
  const auto work_of = [&](std::string_view source, std::string_view policy) {
    const std::filesystem::path stats =
        dir / std::format("{}.{}.json", source, policy);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --covergroups {} --top Test "
            "{} -- +lyra+stats={}",
            backend, policy, source, stats.string()));
    EXPECT_THAT(ran, ExitedWithCode(0))
        << backend << ": " << ran.stdout_text << ran.stderr_text;
    return ReadJson(stats)["work"];
  };
  const nlohmann::json bare = work_of("bare.sv", "sample");
  for (const std::string_view sampled_by : {"watched.sv", "stepped.sv"}) {
    EXPECT_EQ(work_of(sampled_by, "skip"), bare) << sampled_by;
    EXPECT_NE(work_of(sampled_by, "sample"), bare) << sampled_by;
  }
}

// A task an interface leaves to a connected module has no body of its own, so
// a failure of what the tool writes for it -- no module defining an `extern
// forkjoin` task that is called (LRM 25.7.4) -- names the call, from another
// unit than the interface's.
TEST(LyraRun, AnExternTaskWithNoDefinitionNamesTheCall) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "extern.sv",
      "interface Bus;\n"
      "  extern forkjoin task Ping();\n"
      "endinterface\n"
      "module Top;\n"
      "  Bus bus ();\n"
      "  initial bus.Ping();\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Top extern.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  EXPECT_EQ(
      run.stderr_text,
      "extern.sv:6:11: error: no connected module defines the task 'Ping'\n"
      "note: in 'Top' at time 0ns\n")
      << backend;
}

// A DPI-C import whose foreign code the build was not given leaves its C name
// undefined at the link, however many calls name it, and a program optimized
// whole is linked to the same names. The build reports each such name once,
// with how foreign code is given, and, where one is an import of the package
// `uvm_pkg`, with the UVM Lyra ships, which carries that code.
TEST(LyraRun, AForeignNameNothingDefinesIsNamedOnce) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "own.sv",
      "module Test;\n"
      "  import \"DPI-C\" function int c_sub(int a, int b);\n"
      "  import \"DPI-C\" function int c_add(int a, int b);\n"
      "  initial begin\n"
      "    $display(\"%0d\", c_add(1, 2) + c_add(3, 4));\n"
      "    $display(\"%0d\", c_sub(5, 1) + c_sub(7, 2));\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "uvm.sv",
      "package uvm_pkg;\n"
      "  import \"DPI-C\" function int uvm_hdl_check_path(string path);\n"
      "endpackage\n"
      "module Test;\n"
      "  import \"DPI-C\" function int c_add(int a, int b);\n"
      "  initial\n"
      "    $display(\"%0d\", uvm_pkg::uvm_hdl_check_path(\"x\") + c_add(1, "
      "2));\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "uvm.c",
      "int uvm_hdl_check_path(const char* path) { return path != 0; }\n");
  WriteFile(
      *tmp_or / "helped.c",
      "int c_helper(int a);\n"
      "int c_add(int a, int b) { return c_helper(a) + b; }\n"
      "int c_sub(int a, int b) { return a - b; }\n");
  WriteFile(*tmp_or / "again.c", "int c_sub(int a, int b) { return b - a; }\n");

  const std::string given =
      "note: where a name is the C name of a DPI-C import, give its C code "
      "with '--dpi-link', or under 'dpi' in 'lyra.toml'\n";
  const std::string shipped =
      "note: take the UVM Lyra ships, which carries this C code, by naming "
      "'uvm' and its release under '[dependencies]' in 'lyra.toml'\n";
  const std::string counted = "1 error generated.\n";
  const std::string own_names =
      "error: nothing the program is linked with defines 'c_add' or 'c_sub'\n";
  // The foreign code's own helper is a name nothing defines as much as an
  // import is.
  const std::array<std::pair<std::string, std::string>, 4> positions = {
      {{"own.sv", own_names + given + counted},
       {"uvm.sv",
        "error: nothing the program is linked with defines 'c_add' or "
        "'uvm_hdl_check_path'\n" +
            given + shipped + counted},
       {"--dpi-link uvm.c uvm.sv",
        "error: nothing the program is linked with defines 'c_add'\n" + given +
            counted},
       {"--dpi-link helped.c own.sv",
        "error: nothing the program is linked with defines 'c_helper'\n" +
            given + counted}}};
  for (const auto& [args, said] : positions) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} -j {} --top Test {}", backend, CompilesAtOnce(),
            args));
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << " " << args << ": " << run.stdout_text;
    EXPECT_EQ(run.stderr_text, said) << backend << " " << args;
  }

  // A program optimized whole is linked to the same names. What else the
  // host's optimizer says at that link is its own, so only the names are
  // held.
  const auto whole = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} -j {} --top Test -O2 --lto own.sv", backend,
          CompilesAtOnce()));
  EXPECT_THAT(whole, ExitedWithCode(Ne(0))) << backend << whole.stdout_text;
  EXPECT_TRUE(whole.stderr_text.starts_with(own_names + given))
      << backend << ": " << whole.stderr_text;

  // What else the linker said of the same link is shown beside the names.
  const auto twice = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --top Test --dpi-link helped.c --dpi-link again.c "
          "own.sv",
          backend));
  EXPECT_THAT(twice, ExitedWithCode(Ne(0))) << backend << twice.stdout_text;
  EXPECT_TRUE(twice.stderr_text.starts_with(
      "error: nothing the program is linked with defines 'c_helper'\n"))
      << backend << ": " << twice.stderr_text;
  EXPECT_NE(twice.stderr_text.find("c_sub"), std::string::npos)
      << backend << ": " << twice.stderr_text;
}

// A built program is dumped as the run's own options ask, with no build
// between: a file, the part of the design under a path, stretches of time,
// and nothing at all. The design's own `$dumpvars` in time step 0 takes the
// dump over, choosing what it records and writing to its own `$dumpfile`, and
// `force` hands it back to the options.
TEST(LyraRun, TheRunsOptionsChooseWhatIsDumped) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  const auto quiet = dir / "quiet.sv";
  std::ofstream(quiet) << "module Test;\n"
                       << "  logic [3:0] a = 4'h1;\n"
                       << "  logic [3:0] b = 4'h2;\n"
                       << "  initial begin\n"
                       << "    #10 a = 4'h3;\n"
                       << "    #10 a = 4'h4;\n"
                       << "    #10 a = 4'h5;\n"
                       << "  end\n"
                       << "  initial begin : \\esc.blk\n"
                       << "    static logic [3:0] e = 4'h6;\n"
                       << "  end\n"
                       << "  logic [3:0] \\\\slash = 4'hc;\n"
                       << "endmodule\n";
  // A variable of a package is named by the dump as a whole variable too,
  // which no instance holds: the package is a scope of its own beside the
  // tops, and each subroutine of it holding a static variable is a scope in
  // it. A variable declared outside every design element is one the
  // compilation unit's scope keeps, recorded the same way under `$unit`.
  const auto owning = dir / "owning.sv";
  std::ofstream(owning) << "logic [3:0] u = 4'h7;\n"
                        << "package p;\n"
                        << "  logic [3:0] v = 4'h9;\n"
                        << "  function automatic void touch();\n"
                        << "    static logic [1:0] s = 2'b10;\n"
                        << "  endfunction\n"
                        << "  task automatic tick();\n"
                        << "    static logic t = 1'b1;\n"
                        << "  endtask\n"
                        << "endpackage\n"
                        << "module Test;\n"
                        << "  logic [3:0] a = 4'h1;\n"
                        << "  logic [3:0] b = 4'h2;\n"
                        << "  logic [3:0] c = 4'h4;\n"
                        << "  logic [3:0] d = 4'h8;\n"
                        << "  initial begin\n"
                        << "    $dumpfile(\"" << (dir / "own.txt").string()
                        << "\");\n"
                        << "    $dumpvars(0, a);\n"
                        << "    $dumpvars(0, p::v);\n"
                        << "    #10 a = 4'h3;\n"
                        << "  end\n"
                        << "endmodule\n";

  // `$dumpvars` naming nothing is the whole design, whatever another call in
  // the same step names (LRM 21.7.1.2).
  const auto whole_and_one = dir / "whole_and_one.sv";
  std::ofstream(whole_and_one)
      << "module Test;\n"
      << "  logic [3:0] a = 4'h1;\n"
      << "  logic [3:0] b = 4'h2;\n"
      << "  initial begin\n"
      << "    $dumpfile(\"" << (dir / "whole_and_one.txt").string() << "\");\n"
      << "    $dumpvars;\n"
      << "    $dumpvars(0, a);\n"
      << "  end\n"
      << "endmodule\n";

  // What a block the source gave no name declares, and a named block inside
  // it, is recorded under the named scopes around it, which add no part for
  // that block, as `%m` prints it; no name given to the dump option reaches
  // either (LRM 9.3.4). An assertion's action is such a block too, and a name
  // reaches what a named one declares.
  const auto blocks = dir / "blocks.sv";
  std::ofstream(blocks)
      << "module Test;\n"
      << "  logic clk = 0;\n"
      << "  initial begin : nb\n"
      << "    begin\n"
      << "      static logic [3:0] un = 4'h5;\n"
      << "      begin : deep\n"
      << "        static logic [3:0] dv = 4'h6;\n"
      << "      end\n"
      << "    end\n"
      << "  end\n"
      << "  lbl: assert property (@(posedge clk) 1) else begin\n"
      << "    static logic [3:0] au = 4'h7;\n"
      << "  end\n"
      << "  named: assert property (@(posedge clk) 1) else\n"
      << "    begin : act\n"
      << "      static logic [3:0] an = 4'h8;\n"
      << "    end\n"
      << "endmodule\n";

  const auto run = [&](const std::filesystem::path& source,
                       const std::vector<std::string>& options) {
    std::vector<std::string> args = {
        "run",
        "--backend",
        backend,
        "--top",
        "Test",
        "--cache-dir",
        (dir / "cache").string(),
        source.string(),
        "--"};
    args.insert(args.end(), options.begin(), options.end());
    return RunChildProcess(lyra, args);
  };
  const auto has = [](const std::string& text, std::string_view line) {
    return text.contains(line);
  };

  {
    const auto file = dir / "whole.txt";
    const auto ran = run(quiet, {"+lyra+dump=" + file.string()});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(file);
    EXPECT_TRUE(has(text, "0ns Test.a = 0001")) << text;
    EXPECT_TRUE(has(text, "0ns Test.b = 0010")) << text;
    EXPECT_TRUE(has(text, "30ns Test.a = 0101")) << text;
  }
  {
    const auto file = dir / "scoped.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(), "+lyra+dump+scope=Test.b"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(file);
    EXPECT_TRUE(has(text, "0ns Test.b = 0010")) << text;
    EXPECT_FALSE(has(text, "Test.a")) << text;
  }
  {
    // A path is read as a hierarchical name is written (LRM 23.6), so a
    // block's escaped name takes its terminating space, and a path written
    // without it, or one naming nothing at all, names nothing and is ignored.
    const auto file = dir / "escaped.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(),
                    "+lyra+dump+scope=Test.\\esc.blk .e",
                    "+lyra+dump+scope=", "+lyra+dump+scope=Test.esc.blk.e"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(file);
    EXPECT_TRUE(has(text, "= 0110")) << text;
    EXPECT_FALSE(has(text, "Test.a")) << text;
    EXPECT_TRUE(has(ran.stderr_text, "the dump scope '' names no instance"))
        << ran.stderr_text;
    EXPECT_TRUE(
        has(ran.stderr_text, "the dump scope 'Test.esc.blk.e' names no"))
        << ran.stderr_text;
  }
  {
    // An escaped identifier may itself begin with a backslash, which is a part
    // of it (LRM 5.6.1), so a path writes two and one written with one names
    // nothing; and a path may begin at the root of the design (LRM 23.6).
    const auto file = dir / "slash.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(),
                    "+lyra+dump+scope=$root.Test.\\\\slash ",
                    "+lyra+dump+scope=Test.\\slash "});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(file);
    EXPECT_TRUE(has(text, "= 1100")) << text;
    EXPECT_FALSE(has(text, "Test.a")) << text;
    EXPECT_TRUE(has(ran.stderr_text, "the dump scope 'Test.\\slash ' names no"))
        << ran.stderr_text;
    EXPECT_FALSE(has(ran.stderr_text, "the dump scope '$root.Test."))
        << ran.stderr_text;
  }
  {
    // A path that is ignored selects nothing, so options that all are
    // ignored record nothing at all rather than the whole design.
    const auto file = dir / "nothing.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(), "+lyra+dump+scope="});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(file);
    EXPECT_FALSE(has(text, "Test.a")) << text;
    EXPECT_FALSE(has(text, "Test.b")) << text;
  }
  {
    const auto file = dir / "blocks.txt";
    const auto ran = run(blocks, {"+lyra+dump=" + file.string()});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(file);
    EXPECT_TRUE(has(text, "0ns Test.nb.un = 0101")) << text;
    EXPECT_TRUE(has(text, "0ns Test.nb.deep.dv = 0110")) << text;
    EXPECT_TRUE(has(text, "0ns Test.lbl.au = 0111")) << text;
    EXPECT_TRUE(has(text, "0ns Test.named.act.an = 1000")) << text;
  }
  {
    const auto file = dir / "blocks_action.txt";
    const auto ran = run(
        blocks,
        {"+lyra+dump=" + file.string(), "+lyra+dump+scope=Test.named.act.an"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(file);
    EXPECT_TRUE(has(text, "0ns Test.named.act.an = 1000")) << text;
    EXPECT_FALSE(has(text, "Test.nb.")) << text;
  }
  {
    const auto file = dir / "blocks_named.txt";
    const auto ran =
        run(blocks,
            {"+lyra+dump=" + file.string(), "+lyra+dump+scope=Test.nb.deep.dv",
             "+lyra+dump+scope=Test.nb.un"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    EXPECT_FALSE(has(ReadWholeFile(file), "Test.nb.")) << ReadWholeFile(file);
    EXPECT_TRUE(
        has(ran.stderr_text, "the dump scope 'Test.nb.deep.dv' names no"))
        << ran.stderr_text;
    EXPECT_TRUE(has(ran.stderr_text, "the dump scope 'Test.nb.un' names no"))
        << ran.stderr_text;
  }
  {
    const auto ran = run(whole_and_one, {});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(dir / "whole_and_one.txt");
    EXPECT_TRUE(has(text, "0ns Test.a = 0001")) << text;
    EXPECT_TRUE(has(text, "0ns Test.b = 0010")) << text;
  }
  {
    // Windows that overlap, nest and meet are one stretch: the dump is on
    // from 5ns up to 25ns, and what changes at its end is not recorded.
    const auto file = dir / "windowed.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(), "+lyra+dump+window=5ns:15ns",
                    "+lyra+dump+window=6ns:8ns", "+lyra+dump+window=12ns:18ns",
                    "+lyra+dump+window=18ns:25ns"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(file);
    EXPECT_TRUE(has(text, "5ns $dumpvars")) << text;
    EXPECT_FALSE(has(text, "15ns $dumpoff")) << text;
    EXPECT_TRUE(has(text, "10ns Test.a = 0011")) << text;
    EXPECT_TRUE(has(text, "20ns Test.a = 0100")) << text;
    EXPECT_TRUE(has(text, "25ns $dumpoff")) << text;
    EXPECT_FALSE(has(text, "30ns Test.a")) << text;
  }
  {
    const auto file = dir / "none.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(), "+lyra+dump+none"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    EXPECT_FALSE(std::filesystem::exists(file));
  }
  {
    std::filesystem::remove(dir / "own.txt");
    const auto file = dir / "taken.txt";
    const auto ran = run(owning, {"+lyra+dump=" + file.string()});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    EXPECT_FALSE(std::filesystem::exists(file));
    const std::string text = ReadWholeFile(dir / "own.txt");
    EXPECT_TRUE(has(text, "10ns Test.a = 0011")) << text;
    EXPECT_TRUE(has(text, "0ns p::v = 1001")) << text;
    EXPECT_FALSE(has(text, "Test.d")) << text;
    EXPECT_FALSE(has(text, "p::touch.s")) << text;
  }
  {
    std::filesystem::remove(dir / "own.txt");
    const auto file = dir / "forced.txt";
    const auto ran =
        run(owning, {"+lyra+dump=" + file.string(), "+lyra+dump+force"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    EXPECT_FALSE(std::filesystem::exists(dir / "own.txt"));
    const std::string text = ReadWholeFile(file);
    EXPECT_TRUE(has(text, "10ns Test.a = 0011")) << text;
    EXPECT_TRUE(has(text, "0ns p::v = 1001")) << text;
    EXPECT_TRUE(has(text, "0ns p::touch.s = 10")) << text;
    EXPECT_TRUE(has(text, "0ns p::tick.t = 1")) << text;
    EXPECT_TRUE(has(text, "package $unit\n")) << text;
    EXPECT_TRUE(has(text, "0ns $unit::u = 0111")) << text;
  }
  {
    // A path naming a package's variable is read after the package's name
    // and `::` (LRM 26.3).
    const auto file = dir / "kept.txt";
    const auto ran =
        run(owning, {"+lyra+dump=" + file.string(), "+lyra+dump+force",
                     "+lyra+dump+scope=p::touch.s"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(file);
    EXPECT_TRUE(has(text, "0ns p::touch.s = 10")) << text;
    EXPECT_FALSE(has(text, "p::v")) << text;
    EXPECT_FALSE(has(text, "Test.a")) << text;
  }
  {
    // A path naming a package and nothing in it is read as a name handed to
    // the design is (LRM 23.6), and selects the package whole.
    const auto file = dir / "package.txt";
    const auto ran =
        run(owning, {"+lyra+dump=" + file.string(), "+lyra+dump+force",
                     "+lyra+dump+scope=p"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = ReadWholeFile(file);
    EXPECT_TRUE(has(text, "0ns p::v = 1001")) << text;
    EXPECT_TRUE(has(text, "0ns p::touch.s = 10")) << text;
    EXPECT_TRUE(has(text, "0ns p::tick.t = 1")) << text;
    EXPECT_FALSE(has(text, "Test.a")) << text;
    EXPECT_FALSE(has(text, "$unit::u")) << text;
    EXPECT_FALSE(has(ran.stderr_text, "names no")) << ran.stderr_text;
  }
}

// Processes that rest on the same inputs run as one, so a change of an input
// makes one execution for all of them; those resting on parts of their own run
// each for its own part, however many there are. Once somebody else decides a
// value one of them writes, each runs by itself, on that object alone.
TEST(LyraRun, ProcessesOfTheSameInputsRunAsOne) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  const auto executions = [&](const std::string& name,
                              const std::string& source,
                              std::string_view passes) {
    WriteFile(dir / (name + ".sv"), source);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --mir-enable-passes={} "
            "--top Test {}.sv -- +lyra+stats={}.json",
            backend, passes, name, (dir / name).string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(dir / (name + ".json"))["work"].value(
        "Active executions run", -1);
  };

  const auto chained = [&](int changes, std::string_view first,
                           std::string_view passes) {
    return executions(
        std::format("chained{}", changes),
        std::format(
            "module Work;\n"
            "  logic a = 0, x, y, z;\n"
            "  assign x = ~a;\n"
            "  assign y = x ^ a;\n"
            "  always_comb z = x & y;\n"
            "endmodule\n"
            "module Test;\n"
            "  Work one();\n"
            "  Work two();\n"
            "  initial begin\n"
            "    #1 {}\n"
            "    repeat ({}) begin\n"
            "      #1 one.a = ~one.a;\n"
            "      two.a = ~two.a;\n"
            "    end\n"
            "    #1 if (!two.y || two.z !== ~two.a) $fatal(1);\n"
            "  end\n"
            "endmodule\n",
            first, changes),
        passes);
  };
  const auto for_ten_changes = [&](std::string_view first,
                                   std::string_view passes) {
    return chained(20, first, passes) - chained(10, first, passes);
  };
  // The procedure making the change runs for each too.
  EXPECT_EQ(for_ten_changes(";", "+MergeProcesses"), 10 * (1 + 1 + 1));
  EXPECT_EQ(for_ten_changes(";", "-MergeProcesses"), 10 * (1 + 3 + 3));
  // A `force` the design writes has what it may reach run by itself in every
  // object of the module declaring its target.
  EXPECT_EQ(
      for_ten_changes("force one.z = 1;", "+MergeProcesses"), 10 * (1 + 3 + 3));
  const nlohmann::json forced = ReadJson(dir / "chained20.json")["work"];
  EXPECT_EQ(forced.value("reactions running several processes", -1), 2);
  EXPECT_EQ(
      forced.value(
          "joined processes run apart, a statement may take over what they "
          "write",
          -1),
      2);

  // The second is never asked what its result rests on, and leaves the clock
  // with the first, which is.
  executions(
      "left",
      "module Test;\n"
      "  logic clk = 0, en = 0, x, y;\n"
      "  assign x = clk & en;\n"
      "  always_comb y = ~x;\n"
      "  initial begin\n"
      "    repeat (200) #1 clk = ~clk;\n"
      "    #1 if (y !== 1) $fatal(1);\n"
      "  end\n"
      "endmodule\n",
      "+MergeProcesses");
  const nlohmann::json left = ReadJson(dir / "left.json");
  std::multiset<int> lines;
  for (const nlohmann::json& procedure : ProceduresOf(left)) {
    const int line = procedure.value("line", 0);
    if (line != 3 && line != 4) {
      continue;
    }
    lines.insert(line);
    EXPECT_EQ(procedure.value("asked", 0) > 0, line == 3) << procedure.dump(2);
    EXPECT_GT(procedure.value("stopped_waiting", 0), 0) << procedure.dump(2);
    EXPECT_FALSE(procedure.contains("waits_on_every_input"))
        << procedure.dump(2);
  }
  EXPECT_EQ(lines, (std::multiset<int>{3, 4})) << left.dump(2);

  const auto procedure_at = [&](const std::string& name, int line) {
    const nlohmann::json stated = ReadJson(dir / (name + ".json"));
    for (const nlohmann::json& procedure : ProceduresOf(stated)) {
      if (procedure.value("line", 0) == line) {
        return procedure;
      }
    }
    ADD_FAILURE() << name << " has no procedure at line " << line << "\n"
                  << stated.dump(2);
    return nlohmann::json::object();
  };

  // One that left the clock with the others has not waited on every input
  // throughout, whatever it does once it runs by itself.
  executions(
      "parted_late",
      "module Test;\n"
      "  logic clk = 0, en = 0, x, y;\n"
      "  assign x = clk & en;\n"
      "  always_comb y = ~x;\n"
      "  covergroup Seen @(y); coverpoint x; endgroup\n"
      "  Seen seen;\n"
      "  initial begin\n"
      "    repeat (200) #1 clk = ~clk;\n"
      "    seen = new;\n"
      "    repeat (200) #1 clk = ~clk;\n"
      "    #1 if (y !== 1) $fatal(1);\n"
      "  end\n"
      "endmodule\n",
      "+MergeProcesses");
  const nlohmann::json parted = procedure_at("parted_late", 4);
  EXPECT_GT(parted.value("stopped_waiting", 0), 0) << parted.dump(2);
  EXPECT_FALSE(parted.contains("waits_on_every_input")) << parted.dump(2);

  // While `b` is 0 the first rests on it alone, so its answer stands however
  // often `a` changes, and the second is asked each time.
  executions(
      "answer_stands",
      "module Test;\n"
      "  logic a = 0, b = 0, x, w;\n"
      "  assign x = a & b;\n"
      "  assign w = a | b;\n"
      "  initial begin\n"
      "    repeat (400) #1 a = ~a;\n"
      "    #1 if (x !== 0 || w !== a) $fatal(1);\n"
      "  end\n"
      "endmodule\n",
      "+MergeProcesses");
  EXPECT_EQ(procedure_at("answer_stands", 3).value("asked", 0), 1);
  EXPECT_GT(procedure_at("answer_stands", 4).value("asked", 0), 1);

  // The scope lists what a `force` reaches whatever its type is. Such a target
  // is one the front end takes only where asked to (LRM 10.6.2).
  const std::string held_beside_a_handle =
      "module Test;\n"
      "  covergroup Seen; endgroup\n"
      "  typedef struct { Seen c; logic v; } held_t;\n"
      "  held_t h;\n"
      "  logic a = 0, y;\n"
      "  assign h.v = a;\n"
      "  always_comb y = h.v ^ a;\n"
      "  initial begin\n"
      "    #1 force h.v = 1;\n"
      "    #1 if (y !== 1) $fatal(1);\n"
      "  end\n"
      "endmodule\n";
  WriteFile(dir / "beside_a_handle.sv", held_beside_a_handle);
  const auto beside_a_handle = RunLyraFrom(
      lyra, dir,
      std::format(
          "run --backend {} --compat all --top Test beside_a_handle.sv",
          backend));
  EXPECT_THAT(beside_a_handle, ExitedWithCode(0))
      << beside_a_handle.stdout_text << beside_a_handle.stderr_text;

  // Foreign code that calls the VPI takes apart the processes writing what it
  // writes, in that object alone, and none by being linked or by reading.
  WriteFile(
      dir / "foreign.c",
      "#include <stddef.h>\n"
      "#include <vpi_user.h>\n"
      "int read_it(const char* name) {\n"
      "  s_vpi_value v = {.format = vpiIntVal};\n"
      "  vpi_get_value(vpi_handle_by_name((PLI_BYTE8*)name, NULL), &v);\n"
      "  return v.value.integer;\n"
      "}\n"
      "void write_it(const char* name, int number) {\n"
      "  s_vpi_value v = {.format = vpiIntVal, .value.integer = number};\n"
      "  vpi_put_value(vpi_handle_by_name((PLI_BYTE8*)name, NULL), &v, NULL,\n"
      "                vpiNoDelay);\n"
      "}\n");
  const auto with_foreign_code = [&](const std::string& name,
                                     std::string_view then,
                                     std::string_view passes) {
    WriteFile(
        dir / (name + ".sv"),
        std::format(
            "module Work;\n"
            "  logic a = 0, x, y;\n"
            "  assign x = ~a;\n"
            "  assign y = x ^ a;\n"
            "endmodule\n"
            "module Test;\n"
            "  import \"DPI-C\" context function int read_it(string name);\n"
            "  import \"DPI-C\" context function void write_it(\n"
            "      string name, int number);\n"
            "  Work one();\n"
            "  Work two();\n"
            "  initial begin\n"
            "    #1 if (read_it(\"Test.one.y\") !== 1) $fatal(1);\n"
            "    {}\n"
            "  end\n"
            "endmodule\n",
            then));
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --mir-enable-passes={} "
            "--dpi-link foreign.c --top Test {}.sv -- +lyra+stats={}.json",
            backend, passes, name, (dir / name).string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const nlohmann::json work = ReadJson(dir / (name + ".json"))["work"];
    return std::pair(
        work.value("reactions running several processes", -1),
        work.value(
            "joined processes run apart, foreign code decides what they write",
            -1));
  };
  EXPECT_EQ(
      with_foreign_code("foreign_reads", ";", "+MergeProcesses"),
      std::pair(2, 0));
  EXPECT_EQ(
      with_foreign_code("foreign_reads", ";", "-MergeProcesses"),
      std::pair(0, 0));
  EXPECT_EQ(
      with_foreign_code(
          "foreign_writes",
          "write_it(\"Test.one.x\", 0); #1 if (one.y !== 0) $fatal(1);",
          "+MergeProcesses"),
      std::pair(2, 1));

  const auto elements = [&](int count, int writes) {
    std::string assigns;
    for (int at = 0; at < count; ++at) {
      assigns += std::format("  assign x[{0}] = v[{0}] ^ k;\n", at);
    }
    return executions(
        std::format("elements{}_{}", count, writes),
        std::format(
            "module Test;\n"
            "  logic [7:0] v [{0}], x [{0}];\n"
            "  logic [7:0] k = 5;\n"
            "{1}"
            "  initial begin\n"
            "    foreach (v[i]) v[i] = 0;\n"
            "    #1;\n"
            "    for (int i = 1; i <= {2}; i++) #1 v[2] = 8'(i);\n"
            "    #1 if (x[2] !== (8'd{2} ^ 8'd5)) $fatal(1);\n"
            "  end\n"
            "endmodule\n",
            count, assigns, writes),
        "+MergeProcesses");
  };
  EXPECT_EQ(elements(4, 20) - elements(4, 10), 10 * (1 + 1));
  EXPECT_EQ(elements(16, 20) - elements(16, 10), 10 * (1 + 1));

  // Two objects of one class, whose processes two directives write, each at a
  // place of its own (LRM 23.11).
  executions(
      "bound",
      "module Host;\n"
      "  logic a = 0, b = 0;\n"
      "  initial repeat (4) begin #1 a = ~a; #1 b = ~b; end\n"
      "endmodule\n"
      "module Check(input logic p, q);\n"
      "endmodule\n"
      "module Test; Host one(); Host two(); endmodule\n"
      "bind Host : Test.one Check check(.p(a & b), .q(a | b));\n"
      "bind Host : Test.two Check check(.p(a & b),\n"
      "                                 .q(a | b));\n",
      "+MergeProcesses");
  std::vector<std::pair<std::string, int>> written;
  const nlohmann::json bound = ReadJson(dir / "bound.json");
  for (const nlohmann::json& procedure : ProceduresOf(bound)) {
    if (procedure["construct"] == "port connection") {
      written.emplace_back(procedure["scope"], procedure["line"]);
    }
  }
  EXPECT_THAT(
      written, testing::UnorderedElementsAre(
                   std::pair("Test.one", 8), std::pair("Test.one", 8),
                   std::pair("Test.two", 9), std::pair("Test.two", 10)));
}

// A program built with the runtime that counts its scheduling work says how
// many times it did each kind, so where a run's cost goes is read off one run.
// The counts are the runtime's, so a program of any path writes the counts one
// of the path Lyra ships writes; a program built without asking carries none of
// the counting.
TEST(LyraRun, TheRunCountsItsSchedulingWorkWhenAsked) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  // `d` reads `a`, and `c`, which an assignment written after it computes from
  // `a`. It reads `zero` too, so the two rest on inputs of their own and run
  // apart. The first evaluations, at time zero, run in the order written, so
  // `d` runs once before `c` has a value and once after. A nonblocking write, a
  // `#0`, a program's procedure and an event put work in other regions.
  WriteFile(
      dir / "work.sv",
      "program prog;\n"
      "  initial #10 $display(\"reactive\");\n"
      "endprogram\n"
      "module Test;\n"
      "  logic [3:0] a = 0, zero = 0;\n"
      "  wire [3:0] c, d;\n"
      "  assign d = a + c + zero;\n"
      "  assign c = a + 1;\n"
      "  logic [3:0] q;\n"
      "  event e;\n"
      "  always @(d) q <= d;\n"
      "  always @(e) #0 q = 0;\n"
      "  prog p();\n"
      "  initial begin\n"
      "    #1 a = 1;\n"
      "    #1 -> e;\n"
      "    #1 a = 2;\n"
      "  end\n"
      "endmodule\n");
  // Nineteen waits on bits of one variable, and ten writes of one nibble: a
  // write reaches the waits whose bits it moved -- the nibble's own, one on
  // bits holding it and one on bits overlapping it -- and no other, so the
  // waits on the other nibbles and on the edge of a bit it never moves are
  // never visited.
  WriteFile(
      dir / "bits.sv",
      "module Test;\n"
      "  logic [63:0] wide = 0;\n"
      "  int runs [19];\n"
      "  for (genvar i = 0; i < 16; i++) begin : per_nibble\n"
      "    always @(wide[i*4 +: 4]) runs[i]++;\n"
      "  end\n"
      "  always @(wide[15:0]) runs[16]++;\n"
      "  always @(wide[11:6]) runs[17]++;\n"
      "  always @(posedge wide[0]) runs[18]++;\n"
      "  initial repeat (10) #1 wide[8 +: 4] = wide[8 +: 4] + 1;\n"
      "endmodule\n");
  // Waits on bits of one element of a packed array that its own range leaves
  // out, and ten writes of the next element: a select outside the element
  // names nothing of it, and a part-select partly outside names only the bits
  // inside (LRM 7.4.5, 11.5.1), so no write reaches either wait.
  WriteFile(
      dir / "outside.sv",
      "module Test;\n"
      "  logic [3:0][7:0] bus = 0;\n"
      "  int runs [2];\n"
      "  always @(bus[1][8]) runs[0]++;\n"
      "  always @(bus[1][6 +: 4]) runs[1]++;\n"
      "  initial repeat (10) #1 bus[2][0] = ~bus[2][0];\n"
      "endmodule\n");
  // Each assignment reads only the one before it.
  WriteFile(
      dir / "chain.sv",
      "module Test;\n"
      "  logic [3:0] a = 0;\n"
      "  wire [3:0] b, c, d;\n"
      "  assign b = a + 1;\n"
      "  assign c = b + 1;\n"
      "  assign d = c + 1;\n"
      "  initial begin\n"
      "    #1 a = 1;\n"
      "    #1 a = 2;\n"
      "  end\n"
      "endmodule\n");
  // `d` reads `a` and, through two assignments, `a` again, and is written
  // first. A change of `a` reaches it at once and two reactions later, so it
  // runs after every process writing what it reads, and a change of `a` runs
  // it once, after `c` has settled; it is the one process ranked, and each
  // change runs it by its rank once. The first evaluations, at time zero, are
  // what build each reaction's wait, so they run in the order written, and
  // every run again the run counts is one of theirs.
  WriteFile(
      dir / "ordered.sv",
      "module Test;\n"
      "  logic [3:0] a = 0;\n"
      "  wire [3:0] b, c, d;\n"
      "  assign d = a + c;\n"
      "  assign c = b + 1;\n"
      "  assign b = a + 1;\n"
      "  initial begin\n"
      "    #1 a = 1;\n"
      "    #1 a = 2;\n"
      "  end\n"
      "endmodule\n");
  // `d` reads only `y`, which an initial procedure writes and then, through
  // its write of `x`, a reaction writes again. The procedure is no reaction,
  // and still states what it writes, so `y` is known to change at the start
  // of the pass and again one reaction later: `d` is ranked after the
  // reaction, waits for it, and runs once for the change. With nothing
  // stated it runs as soon as `y` changes, and again once the reaction writes
  // it.
  WriteFile(
      dir / "activations.sv",
      "module Test;\n"
      "  logic [3:0] x = 0, y = 0;\n"
      "  wire [3:0] d;\n"
      "  assign d = y + 1;\n"
      "  always @(x) y = x + 1;\n"
      "  initial begin\n"
      "    #1 y = 5;\n"
      "    x = 1;\n"
      "  end\n"
      "endmodule\n");
  // `d` reads what the initial procedure writes at the start of a pass and
  // what two reactions write one reaction into it, so the change of `go` runs
  // it by its rank once. Both reactions are then killed, and once they have
  // ended only the initial procedure writes what `d` reads, so it is no longer
  // ranked and the procedure's later write runs nothing by rank.
  WriteFile(
      dir / "ended.sv",
      "module Test;\n"
      "  logic [3:0] x = 0, y = 0, go = 0;\n"
      "  wire [3:0] d;\n"
      "  process px, py;\n"
      "  assign d = x + y;\n"
      "  always @(go) begin\n"
      "    px = process::self();\n"
      "    x = go;\n"
      "  end\n"
      "  always @(go) begin\n"
      "    py = process::self();\n"
      "    y = go;\n"
      "  end\n"
      "  initial begin\n"
      "    #1 go = 1;\n"
      "    #1 px.kill();\n"
      "    py.kill();\n"
      "    #1 {x, y} = 2;\n"
      "  end\n"
      "endmodule\n");
  // Readers of two values one computed from the other: one in a generate
  // block, one in another module reading them through its input ports, one
  // there reading the changed value itself as well, one reading what a child
  // drives out through its output port beside a value of its own, and a chain
  // through the blocks of a generate loop. None runs again for a change, so
  // the runs again a run counts are those of time zero, whatever the number of
  // changes after it.
  const auto readers = [](int changes) {
    return std::format(
        "module Xor2 (input [3:0] x, y, output [3:0] z);\n"
        "  assign z = x ^ y;\n"
        "endmodule\n"
        "module Test;\n"
        "  logic [3:0] a = 0;\n"
        "  wire [3:0] b, c, e, f, h, k;\n"
        "  wire [3:0] w [4];\n"
        "  assign b = a + 1;\n"
        "  assign c = b + 1;\n"
        "  if (1) begin : g\n"
        "    assign e = b ^ c;\n"
        "  end\n"
        "  Xor2 u (.x(b), .y(c), .z(f));\n"
        "  Xor2 s (.x(a), .y(c), .z(h));\n"
        "  assign k = f ^ b;\n"
        "  assign w[0] = a;\n"
        "  for (genvar i = 0; i < 3; i++) begin : up\n"
        "    assign w[i + 1] = w[i] + 1;\n"
        "  end\n"
        "  initial repeat ({}) #1 a = a + 1;\n"
        "endmodule\n",
        changes);
  };
  WriteFile(dir / "readers1.sv", readers(1));
  WriteFile(dir / "readers3.sv", readers(3));
  // A variable a continuous assignment gives the whole of an object, and an
  // input port declared as a variable connected to it, with nothing reading
  // either. Given `n`, a net one continuous assignment alone writes, each shows
  // `n` where it lies, so a change runs nothing more than the design without
  // them does, however often it changes, and whatever runs outside the active
  // region set -- a program here. Given `a`, which a procedure writes, an
  // update gives one of them `a`'s value at each change (LRM 4.9.1), and every
  // other shows that one, since each would be given the same value at the same
  // point; so a change runs one update, however many connections `a` has.
  const auto shown = [](int changes, std::string_view beside) {
    return std::format(
        "module Sink (input var logic [3:0] i);\n"
        "endmodule\n"
        "module NetSink (input wire [3:0] w);\n"
        "endmodule\n"
        "program Prog;\n"
        "  initial #10 $display(\"reactive\");\n"
        "endprogram\n"
        "module Test;\n"
        "  logic [3:0] a = 0;\n"
        "  wire [3:0] n;\n"
        "  assign n = a | 4'd0;\n"
        "{}"
        "  initial repeat ({}) #1 a = a + 1;\n"
        "endmodule\n",
        beside, changes);
  };
  const std::array<std::pair<std::string_view, std::string_view>, 6> beside{{
      {"none", ""},
      {"none_programmed", "  Prog p ();\n"},
      {"net",
       "  logic [3:0] b;\n"
       "  assign b = n;\n"
       "  Sink s (.i(n));\n"},
      {"net_programmed",
       "  logic [3:0] b;\n"
       "  assign b = n;\n"
       "  Sink s (.i(n));\n"
       "  Prog p ();\n"},
      {"written",
       "  logic [3:0] b;\n"
       "  assign b = a;\n"
       "  Sink s (.i(a));\n"},
      {"fanned",
       "  logic [3:0] b, c;\n"
       "  assign b = a;\n"
       "  assign c = a;\n"
       "  Sink s (.i(a));\n"
       "  Sink t (.i(a));\n"
       "  NetSink u (.w(a));\n"
       "  NetSink v (.w(a));\n"},
  }};
  for (const auto& [name, text] : beside) {
    WriteFile(dir / std::format("shown_{}1.sv", name), shown(1, text));
    WriteFile(dir / std::format("shown_{}3.sv", name), shown(3, text));
  }
  // One net joined to the port of each of N instances, and nothing driving it.
  // Before any driver gives, every name already shows what the joined net
  // resolves to, so joining resolves nothing, however many names it joins.
  const auto joined = [](int ports) {
    return std::format(
        "module Pad (inout wire [31:0] w);\n"
        "endmodule\n"
        "module Test;\n"
        "  wire [31:0] bus;\n"
        "  for (genvar i = 0; i < {}; i++) begin : g\n"
        "    Pad p (.w(bus));\n"
        "  end\n"
        "endmodule\n",
        ports);
  };
  WriteFile(dir / "joined8.sv", joined(8));
  WriteFile(dir / "joined16.sv", joined(16));
  // A bus each part of which one assignment drives and the input port of one
  // of N instances reads, and a second bus one assignment drives whole while
  // each of its halves is joined to a port of its own. Each position has one
  // driver, so a change of that driver is what each name shows and nothing
  // resolves, however many parts and names there are.
  const auto parted = [](int parts) {
    return std::format(
        "module Leaf (input wire [7:0] d);\n"
        "endmodule\n"
        "module Test;\n"
        "  logic [7:0] src [{0}];\n"
        "  wire [{0}*8-1:0] bus;\n"
        "  for (genvar i = 0; i < {0}; i++) begin : g\n"
        "    assign bus[i*8 +: 8] = src[i];\n"
        "    Leaf l (.d(bus[i*8 +: 8]));\n"
        "  end\n"
        "  logic [15:0] whole = 0;\n"
        "  wire [15:0] halves;\n"
        "  assign halves = whole;\n"
        "  Leaf lo (.d(halves[7:0]));\n"
        "  Leaf hi (.d(halves[15:8]));\n"
        "  initial repeat (4) begin\n"
        "    #1 foreach (src[i]) src[i] = src[i] + 8'(i + 1);\n"
        "    whole = whole + 16'h0101;\n"
        "  end\n"
        "endmodule\n",
        parts);
  };
  WriteFile(dir / "parted8.sv", parted(8));
  WriteFile(dir / "parted16.sv", parted(16));
  // Moving the Inactive region's events into Active begins an execution of
  // Active, which runs the work they place there too (LRM 4.5): `p` and `q`
  // are moved together and run in the order they were placed, so `p` waits
  // on `e` before `q` triggers it, and `p` runs again in that one execution.
  // `r` is resumed by a second `#0` in the next move, an execution of its own,
  // so it is never run again.
  WriteFile(
      dir / "moved.sv",
      "module Test;\n"
      "  event e;\n"
      "  initial begin : p\n"
      "    #1;\n"
      "    #0;\n"
      "    @(e);\n"
      "  end\n"
      "  initial begin : q\n"
      "    #1;\n"
      "    #0;\n"
      "    -> e;\n"
      "  end\n"
      "  initial begin : r\n"
      "    #2;\n"
      "    #0;\n"
      "    #0;\n"
      "  end\n"
      "endmodule\n");
  // `a` changes 100 times once the force of it has ended, and each is told.
  WriteFile(
      dir / "forced.sv",
      "module Test;\n"
      "  logic a = 0, b;\n"
      "  always_comb b = ~a;\n"
      "  initial begin\n"
      "    #1 force a = 1;\n"
      "    #1 release a;\n"
      "    repeat (100) #1 a = ~a;\n"
      "  end\n"
      "endmodule\n");
  // A change of a clock is an event only for the waits on the edge it is (LRM
  // 9.4.2), so it reaches those and no other: `a` has waits on both of its
  // edges, `b` only on its rise.
  WriteFile(
      dir / "clocked.sv",
      "module Test;\n"
      "  logic a = 0;\n"
      "  logic b = 0;\n"
      "  int q [8];\n"
      "  int r [4];\n"
      "  int falls = 0;\n"
      "  for (genvar i = 0; i < 8; i++) begin : on_a\n"
      "    always @(posedge a) q[i] <= q[i] + i;\n"
      "  end\n"
      "  always @(negedge a) falls <= falls + 1;\n"
      "  for (genvar i = 0; i < 4; i++) begin : on_b\n"
      "    always @(posedge b) r[i] <= r[i] + i;\n"
      "  end\n"
      "  initial repeat (20) #1 {a, b} = ~{a, b};\n"
      "endmodule\n");

  const auto run_on = [&](std::string_view path, std::string_view source,
                          const std::string& stats,
                          std::string_view build = "--runtime-statistics",
                          std::string_view plusargs = "") {
    return RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} {} --top Test {} -- +lyra+stats={} {}", path,
            build, source, stats, plusargs));
  };
  const auto run = [&](std::string_view source, const std::string& stats,
                       std::string_view build = "--runtime-statistics",
                       std::string_view plusargs = "") {
    return run_on(backend, source, stats, build, plusargs);
  };

  const std::filesystem::path file = dir / "work.json";
  const auto ran = run("work.sv", file.string());
  ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  const nlohmann::json stats = ReadJson(file);
  ASSERT_TRUE(stats.contains("work")) << stats.dump(2);
  const nlohmann::json& work = stats["work"];
  // Time zero, the three steps of the initial procedure, and the program's
  // step, whose end ends the run (LRM 24.3).
  EXPECT_EQ(work.value("time slots", 0), 5) << work.dump(2);
  EXPECT_GE(work.value("Active executions run again", 0), 1) << work.dump(2);
  EXPECT_GE(work.value("NBA deferred effects run", 0), 1) << work.dump(2);
  EXPECT_GE(work.value("Inactive executions run", 0), 1) << work.dump(2);
  EXPECT_GE(work.value("Reactive executions run", 0), 1) << work.dump(2);
  EXPECT_GE(work.value("changes told", 0), 1) << work.dump(2);
  EXPECT_GE(work.value("executions woken", 0), 1) << work.dump(2);
  const std::filesystem::path shipped_file = dir / "work_shipped.json";
  const auto shipped = run_on("llvm", "work.sv", shipped_file.string());
  ASSERT_THAT(shipped, ExitedWithCode(0))
      << shipped.stdout_text << shipped.stderr_text;
  EXPECT_EQ(work, ReadJson(shipped_file)["work"]);

  // The order processes run in shows only where each runs by itself.
  constexpr std::string_view kEachByItself =
      "--runtime-statistics --mir-enable-passes=-MergeProcesses";
  const std::filesystem::path chain_file = dir / "chain.json";
  const auto chained = run("chain.sv", chain_file.string(), kEachByItself);
  ASSERT_THAT(chained, ExitedWithCode(0))
      << chained.stdout_text << chained.stderr_text;
  const nlohmann::json chain = ReadJson(chain_file);
  ASSERT_TRUE(chain.contains("work")) << chain.dump(2);
  EXPECT_EQ(chain["work"].value("Active executions run again", -1), 0)
      << chain.dump(2);

  const std::filesystem::path forced_file = dir / "forced.json";
  const auto forced = run("forced.sv", forced_file.string());
  ASSERT_THAT(forced, ExitedWithCode(0))
      << forced.stdout_text << forced.stderr_text;
  const nlohmann::json forced_stats = ReadJson(forced_file);
  EXPECT_GE(forced_stats["work"].value("changes told", 0), 100)
      << forced_stats.dump(2);

  const std::filesystem::path ordered_file = dir / "ordered.json";
  const auto ordered = run("ordered.sv", ordered_file.string(), kEachByItself);
  ASSERT_THAT(ordered, ExitedWithCode(0))
      << ordered.stdout_text << ordered.stderr_text;
  const nlohmann::json ordered_stats = ReadJson(ordered_file);
  const nlohmann::json& ordered_work = ordered_stats["work"];
  EXPECT_EQ(ordered_work.value("Active executions run again", -1), 3)
      << ordered_work.dump(2);
  EXPECT_EQ(ordered_work.value("reactions ranked", -1), 1)
      << ordered_work.dump(2);
  EXPECT_EQ(ordered_work.value("Active executions run by rank", -1), 2)
      << ordered_work.dump(2);

  // The same program run taking each woken reaction in the order it was
  // queued, or built with no process stating what it writes, ranks nothing, so
  // `d` runs before `c` has settled and runs again for each change. Built with
  // no reaction split from its process, every process is an activation, which
  // the run never ranks.
  for (const auto& [name, build, plusargs] :
       {std::tuple{"queued", kEachByItself, "+lyra+optimize=-OrderWakeups"},
        std::tuple{
            "unhinted",
            std::string_view("--runtime-statistics --process-hints=none"), ""},
        std::tuple{
            "unsplit",
            std::string_view(
                "--runtime-statistics --mir-enable-passes=-SplitReactions"),
            ""}}) {
    SCOPED_TRACE(name);
    const std::filesystem::path unordered_file =
        dir / std::format("{}.json", name);
    const auto unordered =
        run("ordered.sv", unordered_file.string(), build, plusargs);
    ASSERT_THAT(unordered, ExitedWithCode(0))
        << unordered.stdout_text << unordered.stderr_text;
    const nlohmann::json unordered_stats = ReadJson(unordered_file);
    const nlohmann::json& unordered_work = unordered_stats["work"];
    EXPECT_EQ(unordered_work.value("reactions ranked", -1), 0)
        << unordered_work.dump(2);
    EXPECT_EQ(unordered_work.value("Active executions run by rank", -1), 0)
        << unordered_work.dump(2);
    EXPECT_GT(
        unordered_work.value("Active executions run again", -1),
        ordered_work.value("Active executions run again", -1))
        << unordered_work.dump(2);
  }

  // A reaction reading what a process that is no reaction writes, and what a
  // reaction writes again after it, is ranked after the reaction; with nothing
  // stated it is not, and runs once for each.
  const auto activations = [&](std::string_view name, std::string_view build) {
    const std::filesystem::path stats_file =
        dir / std::format("activations_{}.json", name);
    const auto ran = run("activations.sv", stats_file.string(), build);
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(stats_file)["work"];
  };
  const nlohmann::json hinted = activations("hinted", "--runtime-statistics");
  EXPECT_EQ(hinted.value("reactions ranked", -1), 1) << hinted.dump(2);
  EXPECT_EQ(hinted.value("Active executions run by rank", -1), 1)
      << hinted.dump(2);
  const nlohmann::json unhinted =
      activations("unhinted", "--runtime-statistics --process-hints=-Writes");
  EXPECT_EQ(unhinted.value("reactions ranked", -1), 0) << unhinted.dump(2);
  EXPECT_GT(
      unhinted.value("Active executions run again", -1),
      hinted.value("Active executions run again", -1))
      << unhinted.dump(2);

  const std::filesystem::path ended_file = dir / "ended.json";
  const auto ended = run("ended.sv", ended_file.string());
  ASSERT_THAT(ended, ExitedWithCode(0))
      << ended.stdout_text << ended.stderr_text;
  const nlohmann::json ended_stats = ReadJson(ended_file);
  const nlohmann::json& ended_work = ended_stats["work"];
  EXPECT_EQ(ended_work.value("reactions ranked", -1), 0) << ended_work.dump(2);
  EXPECT_EQ(ended_work.value("Active executions run by rank", -1), 1)
      << ended_work.dump(2);

  const auto count_of = [&](std::string_view source, const char* count) {
    const std::filesystem::path stats_file =
        dir / std::filesystem::path(source).replace_extension(".json");
    const auto ran = run(source, stats_file.string());
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(stats_file)["work"].value(count, -1);
  };
  EXPECT_EQ(
      count_of("readers1.sv", "Active executions run again"),
      count_of("readers3.sv", "Active executions run again"));
  const auto ran_for = [&](std::string_view name, int changes) {
    return count_of(
        std::format("shown_{}{}.sv", name, changes), "Active executions run");
  };
  for (const int changes : {1, 3}) {
    EXPECT_EQ(ran_for("net", changes), ran_for("none", changes)) << changes;
    EXPECT_EQ(
        ran_for("net_programmed", changes), ran_for("none_programmed", changes))
        << changes;
  }
  for (const std::string_view written : {"written", "fanned"}) {
    EXPECT_EQ(
        ran_for(written, 3) - ran_for(written, 1),
        ran_for("none", 3) - ran_for("none", 1) + 2)
        << written;
  }
  EXPECT_EQ(count_of("joined8.sv", "net names folded"), 0);
  EXPECT_EQ(count_of("joined16.sv", "net names folded"), 0);
  EXPECT_EQ(count_of("parted8.sv", "net names folded"), 0);
  EXPECT_EQ(count_of("parted16.sv", "net names folded"), 0);

  const std::filesystem::path moved_file = dir / "moved.json";
  const auto moved = run("moved.sv", moved_file.string());
  ASSERT_THAT(moved, ExitedWithCode(0))
      << moved.stdout_text << moved.stderr_text;
  const nlohmann::json moved_stats = ReadJson(moved_file);
  const nlohmann::json& moved_work = moved_stats["work"];
  EXPECT_EQ(moved_work.value("Inactive executions run", -1), 4)
      << moved_work.dump(2);
  EXPECT_EQ(moved_work.value("Inactive executions run again", -1), 0)
      << moved_work.dump(2);
  EXPECT_EQ(moved_work.value("Active executions run again", -1), 1)
      << moved_work.dump(2);

  // Ten rises of each clock and ten falls of `a`: each reaches one wait for all
  // the processes on that edge, or, where each process waits by itself, one for
  // each of them.
  for (const auto& [name, plusargs, waits] :
       {std::tuple{"together", "", 30},
        std::tuple{"alone", "+lyra+optimize=-SkipIdleProcesses", 130}}) {
    SCOPED_TRACE(name);
    const std::filesystem::path clocked_file =
        dir / std::format("clocked_{}.json", name);
    const auto clocked = run(
        "clocked.sv", clocked_file.string(), "--runtime-statistics", plusargs);
    ASSERT_THAT(clocked, ExitedWithCode(0))
        << clocked.stdout_text << clocked.stderr_text;
    const nlohmann::json clocked_stats = ReadJson(clocked_file);
    const nlohmann::json& clocked_work = clocked_stats["work"];
    EXPECT_EQ(clocked_work.value("executions woken", -1), waits)
        << clocked_work.dump(2);
    EXPECT_EQ(clocked_work.value("memberships reached", -1), waits)
        << clocked_work.dump(2);
  }

  // Each register runs at the first edge and at the next, its own update having
  // changed it in between, and at none after, however many there are.
  const auto register_runs = [&](std::string_view name, int edges,
                                 std::string_view plusargs) {
    WriteFile(
        dir / std::format("idle{}.sv", edges),
        std::format(
            "module Test;\n"
            "  logic clk = 0;\n"
            "  int d = 3;\n"
            "  int q [8];\n"
            "  for (genvar i = 0; i < 8; i++) begin : g\n"
            "    int r;\n"
            "    always @(posedge clk) r <= d + i;\n"
            "    assign q[i] = r;\n"
            "  end\n"
            "  initial begin\n"
            "    repeat ({}) begin #1 clk = 1; #1 clk = 0; end\n"
            "    foreach (q[i]) if (q[i] != i + 3) $fatal(1);\n"
            "  end\n"
            "endmodule\n",
            edges));
    const std::filesystem::path stats_file =
        dir / std::format("idle{}_{}.json", edges, name);
    const auto ran =
        run(std::format("idle{}.sv", edges), stats_file.string(),
            "--runtime-statistics", plusargs);
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(stats_file)["work"].value("clocked processes run", -1);
  };
  EXPECT_EQ(register_runs("on", 10, ""), 8 * 2);
  EXPECT_EQ(register_runs("on", 30, ""), 8 * 2);
  EXPECT_EQ(register_runs("off", 30, "+lyra+optimize=-SkipIdleProcesses"), 0);

  // A register whose input changes at each of the first edges runs at each of
  // them, and at no more than twice as many, nor more than eight past the last,
  // however many edges follow.
  const auto runs_after_changes = [&](int changes, int edges) {
    const std::string source = std::format("busy{}_{}.sv", changes, edges);
    WriteFile(
        dir / source, std::format(
                          "module Test;\n"
                          "  logic clk = 0;\n"
                          "  int d = 0;\n"
                          "  int q;\n"
                          "  always @(posedge clk) q <= d;\n"
                          "  initial begin\n"
                          "    for (int i = 1; i <= {}; i++) begin\n"
                          "      if (i <= {}) d = i;\n"
                          "      #1 clk = 1; #1 clk = 0;\n"
                          "      if (q != d) $fatal(1);\n"
                          "    end\n"
                          "  end\n"
                          "endmodule\n",
                          edges, changes));
    return count_of(source, "clocked processes run");
  };
  for (const int changes : {2, 5, 20}) {
    SCOPED_TRACE(changes);
    const int runs = runs_after_changes(changes, 40);
    EXPECT_GE(runs, changes);
    EXPECT_LE(runs, std::min(2 * changes, changes + 8));
    EXPECT_EQ(runs, runs_after_changes(changes, 80));
  }

  // An error ends the run, so no process of that edge runs after the one that
  // raised it.
  WriteFile(
      dir / "raising.sv",
      "module Test;\n"
      "  logic clk = 0;\n"
      "  int d[], a[4], b[4];\n"
      "  always @(posedge clk) a <= d;\n"
      "  always @(posedge clk) b <= d;\n"
      "  initial #1 clk = 1;\n"
      "endmodule\n");
  for (const std::string_view plusargs :
       {"", "+lyra+optimize=-SkipIdleProcesses"}) {
    SCOPED_TRACE(plusargs);
    const auto raising =
        run("raising.sv", (dir / "raising.json").string(),
            "--runtime-statistics", plusargs);
    EXPECT_THAT(raising, ExitedWithCode(1));
    EXPECT_EQ(CountOccurrences(raising.stderr_text, "error: "), 1)
        << raising.stderr_text;
  }

  // Registers that hold what they have, each saying so in another way, all run
  // as often: at the first edge, and at the one before which what they use
  // changes, however many edges lie between.
  constexpr std::array<std::string_view, 17> kForms{
      "if (en) q <= d;",
      "if (en) q <= d; else q <= q;",
      "if (en) begin if (sel) q <= d; else q <= e; end",
      "q <= en ? d : q;",
      "q <= en ? (sel ? d : e) : q;",
      "case ({en, sel}) 2'b11: q <= d; 2'b10: q <= e; default: ; endcase",
      "casez ({en, sel}) 2'b0?: q <= q; default: q <= d; endcase",
      "begin automatic logic [7:0] next = q; if (en) next = d; q <= next; end",
      "if (en && sel) q <= d;",
      "q <= pick(en, d, q);",
      "q <= ({8{en}} & d) | (~{8{en}} & q);",
      "q <= (~{8{en}} | d) & ({8{en}} | q);",
      "for (int i = 0; i < 8; i++) if (en) q[i] <= d[i];",
      "for (int i = 0; i < 8; i++) begin if (!en) break; q[i] <= d[i]; end",
      "for (int i = 0; i < 8; i++) begin if (!en) continue; q[i] <= d[i]; end",
      "begin automatic logic [7:0] sum = d + e; if (en) q <= sum - e; end",
      "q <= mem[at];"};
  std::string registers;
  for (std::size_t form = 0; form < kForms.size(); ++form) {
    registers += std::format(
        "  if (1) begin : form{}\n"
        "    logic [7:0] q = 5;\n"
        "    always @(posedge clk) {}\n"
        "    always @(negedge clk) if (q !== (en ? d : 5)) $fatal(1);\n"
        "  end\n",
        form, kForms.at(form));
  }
  const auto runs_while_holding = [&](int edges) {
    const std::string source = std::format("hold{}.sv", edges);
    WriteFile(
        dir / source, std::format(
                          "module Test;\n"
                          "  logic clk = 0, en = 0, sel = 1;\n"
                          "  logic [7:0] d = 9, e = 7;\n"
                          "  logic [1:0] at = 1;\n"
                          "  logic [7:0] mem [4] = '{{5, 5, 9, 5}};\n"
                          "  function automatic logic [7:0] pick(\n"
                          "      input logic take, input logic [7:0] a, b);\n"
                          "    if (take) return a;\n"
                          "    return b;\n"
                          "  endfunction\n"
                          "{}"
                          "  initial begin\n"
                          "    repeat ({}) begin #1 clk = 1; #1 clk = 0; end\n"
                          "    #1 en = 1; at = 2;\n"
                          "    #1 clk = 1; #1 clk = 0;\n"
                          "  end\n"
                          "endmodule\n",
                          registers, edges));
    return count_of(source, "clocked processes run");
  };
  constexpr int kRunTwiceEach = 2 * static_cast<int>(kForms.size());
  EXPECT_EQ(runs_while_holding(20), kRunTwiceEach);
  EXPECT_EQ(runs_while_holding(60), kRunTwiceEach);

  // What a hundred more cycles of a clock add to the run once a design of so
  // many clock gates has settled. A gate that is shut gives 0 however its clock
  // moves, so a cycle costs as much with any number of them. One that is open
  // changes its output each time, so it runs each time. A gate's latch and the
  // assignment giving its output rest on one clock and one enable, so they run
  // as one, though each needs the clock at the value the other does not: where
  // every process waits for all it reads, a gate runs once each time. What
  // gates drive
  // may be a variable each or positions of one net or of one variable, and an
  // open gate beside shut ones changes positions none of those writes.
  constexpr std::string_view kVariableEach = "logic gated[N]";
  constexpr std::string_view kOneNet = "wire [N-1:0] gated";
  constexpr std::string_view kOneVariable = "logic [N-1:0] gated";
  const auto added_by_cycles = [&](std::string_view gated, int gates, int open,
                                   std::string_view hints) {
    const auto work_over = [&](int cycles) {
      const std::string name =
          std::format("gates{}_{}_{}", gates, open, cycles);
      WriteFile(
          dir / (name + ".sv"),
          std::format(
              "module Test;\n"
              "  localparam N = {};\n"
              "  logic clk = 0;\n"
              "  logic en[N];\n"
              "  initial foreach (en[i]) en[i] = i < {};\n"
              "  {};\n"
              "  for (genvar i = 0; i < N; i++) begin : g\n"
              "    logic held;\n"
              "    always_latch if (!clk) held = en[i];\n"
              "    assign gated[i] = clk & held;\n"
              "  end\n"
              "  initial begin\n"
              "    repeat ({}) begin #1 clk = 1; #1 clk = 0; end\n"
              "    #1 clk = 1;\n"
              "    #1 foreach (gated[i]) if (gated[i] !== en[i]) $fatal(1);\n"
              "  end\n"
              "endmodule\n",
              gates, open, gated, cycles));
      const std::filesystem::path stats_file = dir / (name + ".json");
      const auto ran =
          run(name + ".sv", stats_file.string(),
              std::format("--runtime-statistics {}", hints), "");
      EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
      return ReadJson(stats_file)["work"];
    };
    const nlohmann::json fewer = work_over(300);
    const nlohmann::json more = work_over(400);
    std::map<std::string, int> added;
    for (const std::string kind :
         {"Active executions run", "memberships reached", "executions woken"}) {
      added[kind] = more.value(kind, 0) - fewer.value(kind, 0);
    }
    return added;
  };
  constexpr std::string_view kWaitForEveryInput = "--process-hints=-Demanded";
  // Two hundred changes of the clock, each made by the process driving it.
  const std::map<std::string, int> one_open =
      added_by_cycles(kOneVariable, 40, 1, "");
  EXPECT_EQ(one_open, added_by_cycles(kOneVariable, 160, 1, ""));
  EXPECT_EQ(one_open.at("Active executions run"), 200 * (1 + 1));
  for (const std::string_view gated : {kVariableEach, kOneNet}) {
    const std::map<std::string, int> shut = added_by_cycles(gated, 40, 0, "");
    EXPECT_EQ(shut, added_by_cycles(gated, 160, 0, "")) << gated;
    EXPECT_EQ(shut.at("Active executions run"), 200) << gated;
    EXPECT_EQ(
        added_by_cycles(gated, 40, 0, kWaitForEveryInput)
            .at("Active executions run"),
        200 * (1 + 40))
        << gated;
    EXPECT_EQ(
        added_by_cycles(gated, 40, 40, "").at("Active executions run"),
        200 * (1 + 40))
        << gated;
  }

  // The same of a clock a clocking block drives, which changes once the active
  // region is empty (LRM 14.16).
  const auto added_by_driven_cycles = [&](int gates, std::string_view hints) {
    const auto runs_over = [&](int changes) {
      const std::string name = std::format("driven{}_{}", gates, changes);
      WriteFile(
          dir / (name + ".sv"),
          std::format(
              "module Test;\n"
              "  localparam N = {0};\n"
              "  logic tick = 0, clk = 0;\n"
              "  logic en[N], gated[N];\n"
              "  clocking cb @(tick); output clk; endclocking\n"
              "  initial foreach (en[i]) en[i] = 0;\n"
              "  for (genvar i = 0; i < N; i++) begin : g\n"
              "    assign gated[i] = clk & en[i];\n"
              "  end\n"
              "  initial repeat ({1} + 2) #1 tick = ~tick;\n"
              "  initial begin\n"
              "    repeat ({1}) @(cb) cb.clk <= ~clk;\n"
              "    #1 foreach (gated[i]) if (gated[i] !== 0) $fatal(1);\n"
              "  end\n"
              "endmodule\n",
              gates, changes));
      const std::filesystem::path stats_file = dir / (name + ".json");
      const auto ran =
          run(name + ".sv", stats_file.string(),
              std::format("--runtime-statistics {}", hints), "");
      EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
      return ReadJson(stats_file)["work"].value("Active executions run", -1);
    };
    return runs_over(400) - runs_over(200);
  };
  EXPECT_EQ(added_by_driven_cycles(40, ""), added_by_driven_cycles(160, ""));
  EXPECT_EQ(
      added_by_driven_cycles(40, kWaitForEveryInput) -
          added_by_driven_cycles(40, ""),
      200 * 40);

  // A shut gate that gives several parts of the variable settles once however
  // many it gives, when the open one first changes the variable, so the whole
  // run costs what it does with one part each.
  const auto runs_giving_parts = [&](int parts) {
    const std::string name = std::format("parts{}", parts);
    std::string gives;
    for (int part = 0; part < parts; ++part) {
      gives += std::format("      gated[8 * i + {}] = clk & en[i];\n", part);
    }
    WriteFile(
        dir / (name + ".sv"),
        std::format(
            "module Test;\n"
            "  logic clk = 0;\n"
            "  logic en[40];\n"
            "  logic [320:0] gated;\n"
            "  initial foreach (en[i]) en[i] = 0;\n"
            "  for (genvar i = 0; i < 40; i++) begin : g\n"
            "    always @(clk or en[i]) begin\n"
            "{}"
            "    end\n"
            "  end\n"
            "  always @(clk) gated[320] = clk;\n"
            "  initial repeat (200) #1 clk = ~clk;\n"
            "endmodule\n",
            gives));
    const std::filesystem::path stats_file = dir / (name + ".json");
    const auto ran = run(name + ".sv", stats_file.string());
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(stats_file)["work"].value("Active executions run", -1);
  };
  EXPECT_EQ(runs_giving_parts(8), runs_giving_parts(1));

  // The same of gates shut by what is settled for good as the design is built,
  // a genvar, a parameter, a local parameter or a bound of a part one of them
  // places, whether it says which bit enables a gate or shuts the gate by
  // itself.
  const auto runs_of_settled_gates = [&](int cycles) {
    const std::string name = std::format("settled{}", cycles);
    WriteFile(
        dir / (name + ".sv"),
        std::format(
            "module Gate #(parameter int AT = 0, parameter bit OPEN = 0)(\n"
            "    input logic clk, input logic [7:0] en,\n"
            "    output logic picked, shut);\n"
            "  localparam int NEXT = AT + 1;\n"
            "  assign picked = clk & en[AT] & en[NEXT];\n"
            "  assign shut = clk & OPEN;\n"
            "endmodule\n"
            "module Test;\n"
            "  logic clk = 0;\n"
            "  logic [7:0] en = 0;\n"
            "  logic picked[4], shut[4], by_genvar[4], masked[4], "
            "branched[4], bounded[4], named[4];\n"
            "  localparam bit OFF = 0;\n"
            "  for (genvar i = 0; i < 4; i++) begin : g\n"
            "    Gate #(.AT(i), .OPEN(i > 4)) gate(clk, en, picked[i], "
            "shut[i]);\n"
            "    assign by_genvar[i] = clk & en[i];\n"
            "    assign masked[i] = clk && i > 4;\n"
            "    always_comb if (i > 4) branched[i] = clk;\n"
            "      else branched[i] = 0;\n"
            "    assign bounded[i] = clk && $low(en[i +: 2]) > 4;\n"
            "    assign named[i] = clk & OFF;\n"
            "  end\n"
            "  initial begin\n"
            "    repeat ({}) begin #1 clk = 1; #1 clk = 0; end\n"
            "    #1 clk = 1;\n"
            "    #1 foreach (picked[i]) if ({{picked[i], shut[i], "
            "by_genvar[i],\n"
            "        masked[i], branched[i], bounded[i], named[i]}} !== 0) "
            "$fatal(1);\n"
            "  end\n"
            "endmodule\n",
            cycles));
    const std::filesystem::path stats_file = dir / (name + ".json");
    const auto ran = run(name + ".sv", stats_file.string());
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(stats_file)["work"].value("Active executions run", -1);
  };
  // Two hundred changes of the clock, each made by the process driving it and
  // handed to the ports of every gate by one more.
  EXPECT_EQ(runs_of_settled_gates(400) - runs_of_settled_gates(300), 2 * 200);

  // Three waits reached by each of the ten writes.
  const std::filesystem::path bits_file = dir / "bits.json";
  const auto bits = run("bits.sv", bits_file.string());
  ASSERT_THAT(bits, ExitedWithCode(0)) << bits.stdout_text << bits.stderr_text;
  const nlohmann::json bits_stats = ReadJson(bits_file);
  const nlohmann::json& bits_work = bits_stats["work"];
  EXPECT_EQ(bits_work.value("memberships reached", -1), 30)
      << bits_work.dump(2);
  EXPECT_EQ(bits_work.value("executions woken", -1), 30) << bits_work.dump(2);

  const std::filesystem::path outside_file = dir / "outside.json";
  const auto outside = run("outside.sv", outside_file.string());
  ASSERT_THAT(outside, ExitedWithCode(0))
      << outside.stdout_text << outside.stderr_text;
  const nlohmann::json outside_stats = ReadJson(outside_file);
  EXPECT_EQ(outside_stats["work"].value("memberships reached", -1), 0)
      << outside_stats.dump(2);

  // A file the run cannot write is the tool's failure, and fails the run.
  const auto refused = run("chain.sv", "/dev/full");
  EXPECT_THAT(refused, ExitedWithCode(1)) << refused.stderr_text;
  EXPECT_TRUE(refused.stderr_text.contains(
      "the run's statistics could not be written to '/dev/full'"))
      << refused.stderr_text;

  const std::filesystem::path plain_file = dir / "plain.json";
  const auto plain = run("chain.sv", plain_file.string(), "");
  ASSERT_THAT(plain, ExitedWithCode(0))
      << plain.stdout_text << plain.stderr_text;
  EXPECT_FALSE(std::filesystem::exists(plain_file));

  // The library built for the sanitizer counts nothing.
  const auto both =
      run("chain.sv", plain_file.string(),
          "--runtime-statistics --sanitize address");
  EXPECT_THAT(both, ExitedWithCode(1)) << both.stderr_text;
  EXPECT_TRUE(both.stderr_text.contains(
      "'--runtime-statistics' and '--sanitize' cannot be given together"))
      << both.stderr_text;
}

// The stops of one loop at the same event are stops at one wait, so what an
// event costs does not follow how many of them the loop has. Stops at events
// that differ, in the variable, the part, the edge or what a qualifier reads,
// wait apart.
TEST(LyraRun, StopsOfALoopAtOneEventCostWhatOneStopDoes) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  // The waits forty changes of the clock and its bits reach.
  const auto visits = [&](std::string_view stem, std::string_view body) {
    WriteFile(
        dir / std::format("{}.sv", stem),
        std::format(
            "module Test;\n"
            "  logic clk = 0, en = 1;\n"
            "  logic [3:0] bits = 0;\n"
            "  int n = 0;\n"
            "  initial forever begin {} end\n"
            "  initial begin\n"
            "    repeat (40) begin #1 clk = ~clk; bits = ~bits; end\n"
            "    #1 $finish;\n"
            "  end\n"
            "endmodule\n",
            body));
    const std::filesystem::path stats_file = dir / std::format("{}.json", stem);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --top Test {}.sv -- "
            "+lyra+stats={}",
            backend, stem, stats_file.string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(stats_file)["work"].value("memberships reached", -1);
  };

  struct Event {
    std::string_view name;
    std::string_view stop;
  };
  constexpr std::array kShared{
      Event{.name = "edge", .stop = "@(posedge clk)"},
      Event{.name = "change", .stop = "@(clk)"},
      Event{.name = "slice", .stop = "@(bits[2:1])"},
      Event{.name = "bit_edge", .stop = "@(negedge bits[3])"},
      Event{.name = "list", .stop = "@(posedge clk or bits[0])"},
  };
  for (const Event& event : kShared) {
    SCOPED_TRACE(event.name);
    const int once =
        visits(std::format("{}_1", event.name), std::format("{};", event.stop));
    EXPECT_GT(once, 0);
    EXPECT_EQ(
        visits(
            std::format("{}_3", event.name),
            std::format("{0}; n++; if (n > 5) {0}; n++; {0};", event.stop)),
        once);
  }
  // The order a list names its events in means nothing.
  EXPECT_EQ(
      visits(
          "reordered",
          "@(posedge clk or bits[0]); n++; @(bits[0] or posedge clk);"),
      visits("in_order", "@(posedge clk or bits[0]);"));

  struct Pair {
    std::string_view name;
    std::string_view first;
    std::string_view second;
  };
  constexpr std::array kApart{
      Pair{
          .name = "edges",
          .first = "@(posedge clk)",
          .second = "@(negedge clk)"},
      Pair{.name = "parts", .first = "@(bits[0])", .second = "@(bits[1])"},
      Pair{
          .name = "qualified",
          .first = "@(posedge clk)",
          .second = "@(posedge clk iff en)"},
      Pair{.name = "variables", .first = "@(clk)", .second = "@(bits)"},
  };
  for (const Pair& pair : kApart) {
    SCOPED_TRACE(pair.name);
    const int first = visits(
        std::format("{}_first", pair.name), std::format("{};", pair.first));
    const int second = visits(
        std::format("{}_second", pair.name), std::format("{};", pair.second));
    EXPECT_EQ(
        visits(
            std::format("{}_both", pair.name),
            std::format("{}; n++; {};", pair.first, pair.second)),
        first + second);
  }
}

// An occurrence that reaches a wait of a process stopped at another of its
// waits is counted, for the run and for the procedure that built the wait.
TEST(LyraRun, AWaitReachedWhileItsProcessIsStoppedElsewhereIsCounted) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  // The process on line 3 waits for the enable through ten changes of the
  // clock, is woken by the enable and by the next change of the clock, and
  // waits for the enable again through the last five. Those on the lines after
  // it wait for the clock alone, or for it and then an end that never comes, so
  // that one is reached by all but the first change while it waits elsewhere.
  WriteFile(
      dir / "elsewhere.sv",
      "module Test;\n"
      "  logic clk = 0, en = 0, never = 0; int n [3];\n"
      "  initial forever begin @(en); @(clk); n[0]++; end\n"
      "  always @(clk) n[1]++;\n"
      "  initial forever begin @(clk); @(never); n[2]++; end\n"
      "  initial begin\n"
      "    repeat (10) #1 clk = ~clk;\n"
      "    #1 en = 1;\n"
      "    repeat (6) #1 clk = ~clk;\n"
      "    #1 if (n[0] != 1 || n[1] != 16 || n[2] != 0) $fatal(1);\n"
      "  end\n"
      "endmodule\n");
  const std::filesystem::path stats_file = dir / "elsewhere.json";
  const auto ran = RunLyraFrom(
      lyra, dir,
      std::format(
          "run --backend {} --runtime-statistics --top Test elsewhere.sv -- "
          "+lyra+stats={}",
          backend, stats_file.string()));
  ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  const nlohmann::json stats = ReadJson(stats_file);
  std::map<int, int> by_line;
  for (const nlohmann::json& entry : ProceduresOf(stats)) {
    by_line[entry.value("line", 0)] =
        entry.value("reached_while_not_waiting", -1);
  }
  EXPECT_EQ(by_line[3], 15) << stats.dump(2);
  EXPECT_EQ(by_line[4], 0) << stats.dump(2);
  EXPECT_EQ(by_line[5], 15) << stats.dump(2);
  EXPECT_EQ(
      stats["work"].value("memberships reached while not waiting", -1), 30)
      << stats["work"].dump(2);
}

// A change of an object connected to N others is carried by one value written,
// which all of them are read through, whatever N is. One of them that a force
// holds or a covergroup watches has a value of its own, written beside it, and
// where that value changes, one more is written for whatever it is connected to
// in turn. That is the cost whichever of them it is, and nothing is left of it
// once the force has ended and the object has changed a few times more (LRM
// 4.9.1, 10.6.2, 19.3). An object its one continuous assignment alone writes is
// read where it lies, and so needs none, but while something else acts on it.
TEST(LyraRun, ANameActedOnCostsItselfAndNotTheNamesConnectedBesideIt) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  struct Acted {
    std::string_view name;
    std::string_view connected = "a";
    std::string_view declared = "var logic";
    std::string_view act{};
    int per_change = 0;
  };
  constexpr std::string_view kNet = "wire logic";
  constexpr std::string_view kForcedAndReleased =
      "#1 force g[0].s.i = 1; #2 release g[0].s.i;";
  // `a` changes at every even time, and what acts on a name does so at an odd
  // one, before the changes that are counted. `n` is a net one continuous
  // assignment alone writes.
  const std::array acts{
      Acted{.name = "never", .per_change = 1},
      Acted{.name = "never_net", .declared = kNet, .per_change = 1},
      Acted{.name = "never_shown", .connected = "n", .per_change = 0},
      Acted{.name = "first", .act = "#1 force g[0].s.i = 1;", .per_change = 2},
      Acted{.name = "last", .act = "#1 force g[N-1].s.i = 1;", .per_change = 2},
      Acted{
          .name = "first_net",
          .declared = kNet,
          .act = "#1 force g[0].s.i = 1;",
          .per_change = 2},
      Acted{
          .name = "below", .act = "#1 force g[0].s.d.i = 1;", .per_change = 2},
      Acted{
          .name = "part_net",
          .declared = kNet,
          .act = "#1 force g[0].s.i[0] = 1;",
          .per_change = 2},
      Acted{
          .name = "source_net",
          .connected = "n",
          .act = "#1 force n[3] = 1;",
          .per_change = 1},
      Acted{.name = "released", .act = kForcedAndReleased, .per_change = 1},
      Acted{
          .name = "released_net",
          .declared = kNet,
          .act = kForcedAndReleased,
          .per_change = 1},
      Acted{
          .name = "released_source_net",
          .connected = "n",
          .declared = kNet,
          .act = "#1 force n = 1; #2 release n;",
          .per_change = 0},
      Acted{.name = "watched", .act = "watching = new;", .per_change = 3},
      Acted{.name = "each_released", .per_change = 1},
  };
  const auto text = [](const Acted& acted, int names) {
    const std::string_view each =
        acted.name == "each_released"
            ? "    initial begin #1 force s.i = 1; #2 release s.i; end\n"
            : "";
    return std::format(
        "module Deep (input {1} [3:0] i);\n"
        "endmodule\n"
        "module Sink (input {1} [3:0] i);\n"
        "  Deep d (.i(i));\n"
        "endmodule\n"
        "module Test;\n"
        "  parameter int N = {0};\n"
        "  logic [3:0] a = 0;\n"
        "  wire [3:0] n;\n"
        "  int changes;\n"
        "  assign n = a | 4'd0;\n"
        "  for (genvar k = 0; k < N; k++) begin : g\n"
        "    Sink s (.i({2}));\n"
        "{4}"
        "  end\n"
        "  covergroup watch @(g[0].s.i);\n"
        "    coverpoint g[0].s.i;\n"
        "  endgroup\n"
        "  watch watching;\n"
        "  initial begin {3} end\n"
        "  initial begin\n"
        "    if (!$value$plusargs(\"changes=%d\", changes)) changes = 1;\n"
        "    repeat (changes) #2 a = a + 1;\n"
        "  end\n"
        "endmodule\n",
        names, acted.declared, acted.connected, acted.act, each);
  };
  for (const Acted& acted : acts) {
    for (const int names : {4, 32}) {
      SCOPED_TRACE(std::format("{} of {}", acted.name, names));
      const std::string source = std::format("{}{}.sv", acted.name, names);
      WriteFile(dir / source, text(acted, names));
      const auto written = [&](int changes) {
        const std::filesystem::path stats_file =
            dir / std::format("{}{}_{}.json", acted.name, names, changes);
        const auto ran = RunLyraFrom(
            lyra, dir,
            std::format(
                "run --backend {} --runtime-statistics --top Test {} -- "
                "+lyra+stats={} +changes={}",
                backend, source, stats_file.string(), changes));
        EXPECT_THAT(ran, ExitedWithCode(0))
            << ran.stdout_text << ran.stderr_text;
        return ReadJson(stats_file)["work"].value(
            "connected values written", -1);
      };
      EXPECT_EQ(written(20) - written(10), 10 * acted.per_change);
    }
  }
}

// Where a name is kept is no part of the order the run takes its processes in,
// so forcing each of N names in a time slot of its own, and releasing it,
// leaves the order as it was found once: finding it follows the design, and
// finding it again for each name would follow the design times the names.
TEST(LyraRun, ANameActedOnLeavesTheOrderOfTheProcessesAsItWas) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  WriteFile(
      dir / "order.sv",
      "module Sink (input wire logic [3:0] i, output var logic [3:0] o);\n"
      "  assign o = i + 1;\n"
      "endmodule\n"
      "module Test;\n"
      "  logic [3:0] a = 0;\n"
      "  logic [3:0] o [16];\n"
      "  for (genvar k = 0; k < 16; k++) begin : g\n"
      "    Sink s (.i(a), .o(o[k]));\n"
      "    initial if ($test$plusargs(\"act\")) begin\n"
      "      #(4 * k + 1) force s.i = 1;\n"
      "      #2 release s.i;\n"
      "    end\n"
      "  end\n"
      "  initial begin\n"
      "    repeat (100) #2 a = a + 1;\n"
      "    $display(\"%0d %0d\", o[0], o[15]);\n"
      "  end\n"
      "endmodule\n");
  const auto visits = [&](std::string_view name, std::string_view act) {
    const std::filesystem::path stats_file = dir / std::format("{}.json", name);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --top Test order.sv -- "
            "+lyra+stats={} {}",
            backend, stats_file.string(), act));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(stats_file)["work"].value("ranking visits", -1);
  };
  const int unacted = visits("unacted", "");
  EXPECT_GT(unacted, 0);
  EXPECT_EQ(visits("acted", "+act"), unacted);
}

// A counting run also says which procedure each run, each wake, and the run's
// time and memory went to, named by the instance it belongs to, what the
// source writes it as and the place it is written, and what building each
// instance took. Two instances of one procedure are two procedures (LRM 9.2),
// so each has its own entry.
// What a procedure forks is its own work, and what it writes wakes is the
// woken one's run, so every entry is a procedure the source writes. An action
// an assertion's attempt decides runs as the procedure that decided it, which
// keeps its own name; one the end of the run decides is a procedure of its own.
TEST(LyraRun, TheRunChargesItsTimeAndMemoryToEachProcedureWhenAsked) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  WriteFile(
      dir / "procedures.sv",
      "module Leaf (input logic clk, output logic q);\n"
      "  initial q = 0;\n"
      "  always @(posedge clk) q <= ~q;\n"
      "endmodule\n"
      "module Test;\n"
      "  logic clk = 0;\n"
      "  bit q0, q1;\n"
      "  wire both;\n"
      "  assign both = q0 & q1;\n"
      "  Leaf a (.clk(clk), .q(q0));\n"
      "  Leaf b (.clk(clk), .q(q1));\n"
      "  int kept [$];\n"
      "  initial repeat ($test$plusargs(\"long\") ? 16 : 8) #1 clk = ~clk;\n"
      "  initial begin\n"
      "    for (int i = 0; i < 1000; i++) kept.push_back(i);\n"
      "    fork #1; #2; join\n"
      "  end\n"
      "  final $display(\"%0d\", kept.size());\n"
      "  int rises = 0;\n"
      "  always @(posedge clk) begin\n"
      "    rises++;\n"
      "    assert property (rises > 9) else begin #2; end\n"
      "  end\n"
      "  assert property (@(posedge clk)\n"
      "    rises == 1 |-> strong(##[1:20] rises == 99)) else rises = 0;\n"
      "  logic c, l, f, s; bit t;\n"
      "  always_comb c = clk;\n"
      "  always_latch if (clk) l = c;\n"
      "  always_ff @(posedge clk) f <= c;\n"
      "  wire w = c & l;\n"
      "  and gate_cl (gated, c, l);\n"
      "  or (either, c, l);\n"
      "  clocking cb @(posedge clk); input c; endclocking\n"
      "  check_c: assert property (@(posedge clk) c |-> c);\n"
      "  cover property (@(posedge clk) c);\n"
      "  held: assume property (@(posedge clk) c || !c);\n"
      "  always @(posedge clk) inner: assert property (c || !c);\n"
      "  always @(posedge clk) s <= $rose(c, @(posedge clk));\n"
      "  always @(posedge clk) begin : alone assert property (c || !c); end\n"
      "  always @(posedge clk) begin : shared t <= c;"
      " assert property (t || !t); end\n"
      "  logic [3:0] bus;\n"
      "  Pass p (.i(c), .o1(bus[1:0]), .o2(bus[3:2]));\n"
      "  Pulled pu (.i()); Scratch sc (.clk(clk), .sum());\n"
      "endmodule\n"
      "module Pass (input logic i, output logic [1:0] o1, o2);\n"
      "  assign o1 = {i, i};\n"
      "  assign o2 = {i, ~i};\n"
      "endmodule\n"
      "`unconnected_drive pull1\n"
      "module Pulled (input logic i);\n"
      "  logic seen_i;\n"
      "  always @(i) seen_i = i;\n"
      "endmodule\n"
      "`nounconnected_drive\n"
      "module Scratch (input logic clk, output int sum);\n"
      "  int seed = 3;\n"
      "  always @(posedge clk) begin\n"
      "    automatic int all [] = new [1000];\n"
      "    sum <= all[2] + seed;\n"
      "  end\n"
      "endmodule\n");

  const std::filesystem::path file = dir / "procedures.json";
  const auto ran = RunLyraFrom(
      lyra, dir,
      std::format(
          "run --backend {} --runtime-statistics --top Test procedures.sv -- "
          "+lyra+stats={}",
          backend, file.string()));
  ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  const nlohmann::json stats = ReadJson(file);
  ASSERT_TRUE(stats.contains("procedures")) << stats.dump(2);
  const nlohmann::json procedures = ProceduresOf(stats);

  const auto entries_at = [&](std::string_view scope, int line) {
    std::vector<nlohmann::json> found;
    for (const nlohmann::json& entry : procedures) {
      if (entry.value("scope", "") == scope && entry.value("line", 0) == line &&
          entry.value("file", "").ends_with("procedures.sv")) {
        found.push_back(entry);
      }
    }
    return found;
  };
  const auto entry_at = [&](std::string_view scope, int line) {
    const std::vector<nlohmann::json> found = entries_at(scope, line);
    EXPECT_EQ(found.size(), 1U) << scope << ":" << line << "\n"
                                << procedures.dump(2);
    return found.empty() ? nlohmann::json::object() : found.front();
  };

  // Each instance's clocked procedure is woken by each of the four rises of
  // `clk`, and runs at each of them.
  for (const std::string_view instance : {"Test.a", "Test.b"}) {
    SCOPED_TRACE(instance);
    const nlohmann::json clocked = entry_at(instance, 3);
    EXPECT_EQ(clocked.value("woken", -1), 4) << clocked.dump(2);
    EXPECT_GE(clocked.value("runs", -1), 4) << clocked.dump(2);
    EXPECT_TRUE(clocked.contains("busy_ns")) << clocked.dump(2);
    EXPECT_EQ(entry_at(instance, 2).value("runs", -1), 1);
  }
  EXPECT_GE(entry_at("Test", 9).value("runs", -1), 1);
  EXPECT_GE(entry_at("Test", 13).value("runs", -1), 9);
  // The procedure that fills the queue allocated at least the queue's
  // elements, and its fork's threads are its own runs.
  const nlohmann::json filling = entry_at("Test", 14);
  EXPECT_GE(filling.value("bytes_allocated", -1), 4000) << filling.dump(2);
  EXPECT_GE(filling.value("runs", -1), 3) << filling.dump(2);
  // One that waits for the clock with others is charged for its own runs, each
  // of which allocates a thousand elements, though one turn of the clock runs
  // them all.
  const nlohmann::json scratch = entry_at("Test.sc", 57);
  EXPECT_GE(scratch.value("runs", -1), 1) << scratch.dump(2);
  EXPECT_GE(scratch.value("bytes_allocated", -1), 4000) << scratch.dump(2);
  EXPECT_EQ(entry_at("Test", 18).value("runs", -1), 1);
  // The drive across each instance's output port, which converts what the
  // port holds to the connected variable's type, is a continuous assignment
  // the instantiation creates (LRM 4.9.6, 23.3.3), written where the
  // connection is.
  EXPECT_GE(entry_at("Test", 10).value("runs", -1), 1);
  EXPECT_GE(entry_at("Test", 11).value("runs", -1), 1);
  // The clocked procedure's assertion fails at each rise, and the action that
  // waits runs as that procedure, still named where it is written. Every
  // assertion of the scope under a rise of `clk`, and every sampled value
  // function, is evaluated by one execution, woken once at each of the four
  // (LRM 16.5), written where the first of them takes its clock from.
  std::multiset<std::string> at_rise;
  for (const nlohmann::json& entry : entries_at("Test", 20)) {
    at_rise.insert(entry.value("construct", ""));
    if (entry.value("construct", "") == "clocking event") {
      EXPECT_EQ(entry.value("woken", -1), 4) << entry.dump(2);
    } else {
      EXPECT_GE(entry.value("runs", -1), 8) << entry.dump(2);
    }
  }
  EXPECT_EQ(
      at_rise,
      (std::multiset<std::string>{"always procedure", "clocking event"}))
      << procedures.dump(2);
  // The one attempt still in flight at the end fails then, a strong sequence
  // holding only where it matched (LRM 16.12.2), and its action is a
  // procedure the end of the run made.
  EXPECT_GE(entry_at("Test", 24).value("runs", -1), 1);
  // Each entry says what the source writes its procedure as, in the
  // standard's words, and the name the source gives it, none where it gives
  // none: a procedure has none (LRM 9.2), a gate is named by its instance
  // (LRM 28.3) and a clocking block by its identifier (LRM 14.3). What the
  // tool runs for a construct -- the action the end of the run decides, what a
  // clocking event evaluates -- is described as that construct, and so is a
  // drive the instantiation creates: a port connection, and what an
  // unconnected input is pulled to (LRM 22.9).
  using Described = std::tuple<std::string, int, std::string, std::string>;
  std::multiset<Described> described;
  for (const nlohmann::json& entry : procedures) {
    described.emplace(
        entry.value("scope", ""), entry.value("line", 0),
        entry.value("construct", ""), entry.value("name", ""));
  }
  EXPECT_EQ(
      described, (std::multiset<Described>{
                     {"Test.a", 2, "initial procedure", ""},
                     {"Test.a", 3, "always procedure", ""},
                     {"Test.b", 2, "initial procedure", ""},
                     {"Test.b", 3, "always procedure", ""},
                     {"Test", 9, "continuous assignment", ""},
                     {"Test", 10, "port connection", ""},
                     {"Test", 11, "port connection", ""},
                     {"Test", 13, "initial procedure", ""},
                     {"Test", 14, "initial procedure", ""},
                     {"Test", 18, "final procedure", ""},
                     {"Test", 20, "always procedure", ""},
                     {"Test", 20, "clocking event", ""},
                     {"Test", 24, "assert property", ""},
                     {"Test", 27, "always_comb procedure", ""},
                     {"Test", 28, "always_latch procedure", ""},
                     {"Test", 29, "always_ff procedure", ""},
                     {"Test", 30, "continuous assignment", ""},
                     {"Test", 31, "and gate", "gate_cl"},
                     {"Test", 32, "or gate", ""},
                     {"Test", 33, "clocking block", "cb"},
                     {"Test", 37, "always procedure", ""},
                     {"Test", 38, "always procedure", ""},
                     {"Test", 39, "always procedure", ""},
                     {"Test", 40, "always procedure", ""},
                     {"Test", 42, "port connection", ""},
                     {"Test", 42, "port connection", ""},
                     {"Test", 43, "unconnected_drive", ""},
                     {"Test.p", 46, "continuous assignment", ""},
                     {"Test.p", 47, "continuous assignment", ""},
                     {"Test.pu", 52, "always procedure", ""},
                     {"Test.sc", 57, "always procedure", ""}}))
      << procedures.dump(2);

  // A port connection's procedure is placed at the connection the source
  // writes, so two of one instance are told apart.
  const auto columns_at = [&](std::string_view scope, int line) {
    std::multiset<int> columns;
    for (const nlohmann::json& entry : entries_at(scope, line)) {
      columns.insert(entry.value("column", 0));
    }
    return columns;
  };
  EXPECT_EQ(columns_at("Test", 10), (std::multiset<int>{25}))
      << procedures.dump(2);
  EXPECT_EQ(columns_at("Test", 11), (std::multiset<int>{25}))
      << procedures.dump(2);
  EXPECT_EQ(columns_at("Test", 42), (std::multiset<int>{22, 37}))
      << procedures.dump(2);

  ASSERT_TRUE(stats.contains("scopes")) << stats.dump(2);
  std::set<std::string> scopes;
  for (const nlohmann::json& entry : RowsOf(stats["scopes"])) {
    EXPECT_TRUE(entry.contains("bytes_allocated")) << entry.dump(2);
    EXPECT_TRUE(entry.contains("busy_ns")) << entry.dump(2);
    scopes.insert(entry.value("scope", ""));
  }
  EXPECT_TRUE(scopes.contains("Test.a")) << stats["scopes"].dump(2);
  EXPECT_TRUE(scopes.contains("Test.b")) << stats["scopes"].dump(2);
  EXPECT_TRUE(scopes.contains("Test")) << stats["scopes"].dump(2);
  EXPECT_TRUE(scopes.contains("$root")) << stats["scopes"].dump(2);
  ASSERT_TRUE(stats.contains("run")) << stats.dump(2);
  EXPECT_TRUE(stats["run"].contains("busy_ns")) << stats.dump(2);
  EXPECT_TRUE(stats["run"].contains("bytes_allocated")) << stats.dump(2);

  // Run twice as long, the run keeps as many records of its procedures: the
  // action each rise's failed assertion starts, and the nonblocking updates
  // each rise makes, refer to a record rather than make one.
  const std::filesystem::path longer_file = dir / "procedures_longer.json";
  const auto longer = RunLyraFrom(
      lyra, dir,
      std::format(
          "run --backend {} --runtime-statistics --top Test procedures.sv -- "
          "+lyra+stats={} +long",
          backend, longer_file.string()));
  ASSERT_THAT(longer, ExitedWithCode(0))
      << longer.stdout_text << longer.stderr_text;
  const nlohmann::json longer_stats = ReadJson(longer_file);
  ASSERT_TRUE(longer_stats.contains("work")) << longer_stats.dump(2);
  const std::int64_t kept_records = stats["work"].value("procedures kept", -1);
  EXPECT_GT(kept_records, 0) << stats["work"].dump(2);
  EXPECT_EQ(longer_stats["work"].value("procedures kept", -1), kept_records)
      << longer_stats["work"].dump(2);
  EXPECT_GT(
      longer_stats["work"].value("NBA deferred effects run", 0),
      stats["work"].value("NBA deferred effects run", 0))
      << longer_stats["work"].dump(2);
}

// What the source writes is in a run's statistics once, however many instances
// run it: twice the instances have the same texts and the same waits, and each
// procedure and scope of theirs is a row of numbers, and a path for the scope.
// A name of the procedure's own instance is stated from there, in a generate
// block of it too, and one the instance reaches elsewhere -- up the design, or
// in a package -- in full. What runs to evaluate assertions or the history of a
// sampled value is marked, a deferred assertion standing by itself included,
// and what the source writes that waits for one itself is not.
TEST(LyraRun, TheRunStatesWhatTheSourceWritesOnceForEveryInstance) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  WriteFile(
      dir / "instances.sv",
      "package Shared; logic on = 1; endpackage\n"
      "module Leaf (input logic c, k);\n"
      "  logic y, z, up, both; int seen = 0;\n"
      "  assign y = c & Shared::on;\n"
      "  assign z = c | Shared::on;\n"
      "  always_comb up = Test.en & c;\n"
      "  assign both = k & c;\n"
      "  cover property (@(posedge c) up) seen++;\n"
      "  always @(posedge c) begin fork #1; join_none end\n"
      "  initial expect (@(posedge c) z) else $fatal(1);\n"
      "  always @(negedge c) if ($past(y, 1, 1, @(posedge c))) seen--;\n"
      "  for (genvar j = 0; j < 2; j++) begin : b\n"
      "    logic o; assign o = c | y;\n"
      "    logic p; always_comb p = o & Test.en;\n"
      "  end\n"
      "  late: assert #0 (c | y | !c);\n"
      "  assume final (up | !up);\n"
      "endmodule\n"
      "module Test #(int N = 1);\n"
      "  logic clk = 0, en = 1;\n"
      "  logic [N-1:0] k = '0;\n"
      "  for (genvar i = 0; i < N; i++) begin : g\n"
      "    Leaf u (.c(clk), .k(k[i]));\n"
      "  end\n"
      "  initial repeat (16) begin #2 k = ~k; #2 clk = ~clk; end\n"
      "endmodule\n");
  const auto run_with = [&](int instances) {
    const std::filesystem::path file =
        dir / std::format("instances{}.json", instances);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --top Test -GN={} "
            "instances.sv -- +lyra+stats={}",
            backend, instances, file.string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(file);
  };
  constexpr int kFew = 4;
  const nlohmann::json few = run_with(kFew);
  const nlohmann::json many = run_with(2 * kFew);
  EXPECT_EQ(few.at("texts"), many.at("texts"));
  EXPECT_EQ(few.at("waits"), many.at("waits"));

  const auto count_of = [](const nlohmann::json& stats, const char* table) {
    return stats.at(table).at("rows").size();
  };
  // Of each instance, the generate block holding it, itself and the two blocks
  // it holds.
  EXPECT_EQ(count_of(many, "scopes") - count_of(few, "scopes"), 4U * kFew);
  std::vector<nlohmann::json> of_one_instance;
  for (const nlohmann::json& procedure : ProceduresOf(few)) {
    if (procedure.at("scope").get<std::string>().starts_with("Test.g[0]")) {
      of_one_instance.push_back(procedure);
    }
  }
  EXPECT_EQ(
      count_of(many, "procedures") - count_of(few, "procedures"),
      kFew * of_one_instance.size());
  for (const nlohmann::json* stats : {&few, &many}) {
    for (const char* table : {"texts", "waits"}) {
      const nlohmann::json& stated = stats->at(table);
      EXPECT_EQ(
          std::set<nlohmann::json>(stated.begin(), stated.end()).size(),
          stated.size())
          << stated.dump(2);
    }
    for (const nlohmann::json& row : stats->at("procedures").at("rows")) {
      // An empty list flattens to a null.
      for (const nlohmann::json& value : row.flatten()) {
        EXPECT_TRUE(value.is_number() || value.is_null()) << row.dump();
      }
    }
  }

  using Waited = std::vector<std::tuple<std::string, bool>>;
  std::map<int, Waited> waited;
  std::multiset<std::tuple<int, std::string, bool>> for_assertions;
  for (const nlohmann::json& procedure : of_one_instance) {
    const int line = procedure.at("line").get<int>();
    for_assertions.emplace(
        line, procedure.at("construct").get<std::string>(),
        procedure.at("for_assertions").get<bool>());
    for (const nlohmann::json& input : procedure.at("inputs")) {
      waited[line].emplace_back(
          input.at("name").get<std::string>(), input.at("part").get<bool>());
    }
  }
  const std::string own = "Test.g[0].u.";
  const auto expect_waits = [&](int line, const Waited& on) {
    EXPECT_THAT(waited[line], testing::UnorderedElementsAreArray(on))
        << "line " << line << "\n"
        << nlohmann::json(of_one_instance).dump(2);
  };
  // The two of the same inputs run as one, and each says what it waits on.
  expect_waits(4, {{own + "c", false}, {"Shared::on", false}});
  expect_waits(5, {{own + "c", false}, {"Shared::on", false}});
  expect_waits(6, {{own + "c", false}, {"Test.en", false}});
  expect_waits(7, {{own + "c", false}, {own + "k", false}});
  expect_waits(
      13, {{own + "c", false},
           {own + "y", false},
           {own + "c", false},
           {own + "y", false}});
  expect_waits(
      14, {{own + "b[0].o", false},
           {"Test.en", false},
           {own + "b[1].o", false},
           {"Test.en", false}});
  // The connection of each instance waits on a bit of its own.
  expect_waits(23, {{"Test.k", true}});
  EXPECT_EQ(
      for_assertions, (std::multiset<std::tuple<int, std::string, bool>>{
                          {4, "continuous assignment", false},
                          {5, "continuous assignment", false},
                          {6, "always_comb procedure", false},
                          {7, "continuous assignment", false},
                          {8, "clocking event", true},
                          {9, "always procedure", false},
                          {10, "initial procedure", false},
                          {11, "always procedure", false},
                          {11, "clocking event", true},
                          {13, "continuous assignment", false},
                          {13, "continuous assignment", false},
                          {14, "always_comb procedure", false},
                          {14, "always_comb procedure", false},
                          {16, "assert #0", true},
                          {17, "assume final", true},
                          {23, "port connection", false}}))
      << nlohmann::json(of_one_instance).dump(2);
}

// A counting run says of each procedure why it waits on every input throughout,
// where it does: what of its text keeps the run from asking which inputs its
// result rests on. One that is asked says none, and one written any of these
// ways says its own. Each reason is the first one met.
TEST(LyraRun, TheRunSaysWhyAProcedureWaitsOnEveryInput) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  constexpr std::string_view kAsked;
  constexpr std::string_view kLater =
      "it assigns after it has run, by a nonblocking assignment or a delay";
  constexpr std::string_view kCalls = "it calls a function";
  constexpr std::string_view kDoesMore =
      "a run of it may do more than assign variables";
  constexpr std::string_view kOccurrence =
      "each occurrence it waits for runs it, as an edge or an event does";
  constexpr std::string_view kNoList =
      "it does not run its text once for each change of one list of inputs";
  constexpr std::string_view kNamed =
      "it holds a named block, which a 'disable' may end";
  constexpr std::string_view kForm =
      "it holds a form whose inputs are not yet told apart";
  const std::vector<std::pair<std::string_view, std::string_view>> written{
      {"assign o[0] = clk & en;", kAsked},
      {"and g1 (o[1], clk, en);", kForm},
      {"always_comb o[2] = clk & en;", kAsked},
      {"always_latch if (!clk) o[3] = en;", kAsked},
      {"always @(clk or en) o[4] = clk & en;", kAsked},
      {"always_comb for (int i = 0; i < 4; i++) many[i] = clk & ens[i];",
       "it holds a loop"},
      {"assign o[5] = both(clk, en);", kCalls},
      {"always_comb o[6] = both(clk, en);", kCalls},
      {"always_comb if (clk & en) $display(\"open\");", kDoesMore},
      {"always_comb unique case (clk) 0: o[7] = en; 1: o[7] = 0; endcase",
       kDoesMore},
      {"always @(clk or en) o[8] <= clk & en;", kLater},
      {"assign #1 o[9] = clk & en;", kLater},
      {"always_comb begin : named o[10] = clk & en; end", kNamed},
      {"always_comb begin o[11] = clk; o[11] &= en; end", kForm},
      {"assign o[12] = ~clk;", "every input of it counts at any value"},
      {"always_comb o[13] = ens[0] & ens[1];",
       "it waits on parts of variables alone"},
      {"always @(posedge clk) o[14] <= en;", kOccurrence},
      {"always @(clk iff en) o[15] = clk;", kOccurrence},
      {"always begin @(clk); #1; end", kNoList},
      {"always #5 beat = ~beat;", kNoList},
      {"always @(clk ^ en) o[15] = clk;", kOccurrence},
      {"initial o[16] = 0;", kNoList},
      {"final o[17] = 0;", kNoList},
  };
  std::string source =
      "program P (input logic clk, en, output logic y); assign y = clk & en;"
      " endprogram\n"
      "module Test;\n"
      "  logic clk = 0, en = 0, beat = 0, y;\n"
      "  logic [3:0] ens = 0, many; logic o [18];\n"
      "  function automatic logic both(logic a, logic b); return a & b;"
      " endfunction\n"
      "  initial begin repeat (200) #2 clk = ~clk; $finish; end\n"
      "  P p (clk, en, y);\n";
  constexpr int kProgramLine = 1;
  constexpr int kFirstLine = 8;
  for (const auto& [text, why] : written) {
    source += std::format("  {}\n", text);
  }
  WriteFile(dir / "why.sv", source + "endmodule\n");

  const auto procedures = [&](std::string_view name, std::string_view options) {
    const std::filesystem::path file = dir / std::format("{}.json", name);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics {} --top Test why.sv -- "
            "+lyra+stats={}",
            backend, options, file.string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    std::map<int, nlohmann::json> by_line;
    for (const nlohmann::json& entry : ProceduresOf(ReadJson(file))) {
      by_line[entry.value("line", 0)] = entry;
    }
    return by_line;
  };
  for (const std::string_view options : {"", "--coalesce-comb-updates"}) {
    std::map<int, nlohmann::json> by_line = procedures("why", options);
    for (std::size_t i = 0; i < written.size(); ++i) {
      const auto& [text, why] = written[i];
      SCOPED_TRACE(std::format("{} [{}]", text, options));
      const nlohmann::json& entry = by_line[kFirstLine + static_cast<int>(i)];
      ASSERT_TRUE(entry.is_object());
      EXPECT_EQ(entry.value("waits_on_every_input", ""), why);
      EXPECT_EQ(entry.value("asked", 0) > 0, why == kAsked) << entry.dump(2);
    }
    EXPECT_EQ(
        by_line[kProgramLine].value("waits_on_every_input", ""),
        "it runs in the reactive regions, as what a program holds does")
        << by_line[kProgramLine].dump(2);
  }
  std::map<int, nlohmann::json> unhinted =
      procedures("unhinted", "--process-hints=-Demanded");
  EXPECT_EQ(
      unhinted[kFirstLine].value("waits_on_every_input", ""),
      "the program was built to state nothing of it")
      << unhinted[kFirstLine].dump(2);
}

// A counting run says which input each wake of a procedure came through, how
// many of its runs told no change and scheduled nothing, how often it was asked
// what its result rests on and stopped waiting on some input, and what had it
// wait on every one again.
TEST(LyraRun, TheRunSaysWhatRanAProcedureAndWhatHadItWaitAgain) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  WriteFile(
      dir / "again.sv",
      "module Leaf (input logic c, input logic e, output logic y);\n"
      "  assign y = c & e;\n"
      "endmodule\n"
      "module Test;\n"
      "  logic clk = 0, en = 0, sel = 0, die = 0, r = 0, off = 0;\n"
      "  logic [7:0] x = 1, bus = 0, n = 0;\n"
      "  logic shut, chosen, beside, q = 0, parity, d = 0, held = 0;\n"
      "  logic [1:0] shared;\n"
      "  wire tied;\n"
      "  Leaf opened (.c(clk), .e(en), .y(tied));\n"
      "  assign shared[0] = clk & off;\n"
      "  assign shared[1] = clk;\n"
      "  assign chosen = sel ? clk ^ off : 1'b0;\n"
      "  assign beside = (x != 0) | r;\n"
      "  always @(die) if (die) begin automatic process p = process::self();"
      " p.kill(); end\n"
      "  assign shut = clk & off;\n"
      "  always_ff @(posedge clk) q <= ~q;\n"
      "  always @(posedge clk) n <= 7;\n"
      "  assign parity = bus[0] ^ bus[1];\n"
      "  always @(shut or shared) ;\n"
      "  always @(posedge clk) #0 if ($time % 24 == 1) d = ~d;\n"
      "  always_ff @(posedge clk) held <= d;\n"
      "  initial begin\n"
      "    repeat (100) #1 clk = ~clk;\n"
      "    #1 en = 1; repeat (4) #1 clk = ~clk; #1 en = 0;\n"
      "    repeat (100) #1 clk = ~clk;\n"
      "    #1 sel = 1; #1 sel = 0;\n"
      "    repeat (100) #1 clk = ~clk;\n"
      "    #1 die = 1;\n"
      "    repeat (20) begin #1 r = ~r; repeat (20) #1 clk = ~clk; end\n"
      "    repeat (100) #1 x = x % 100 + 1;\n"
      "    repeat (10) #1 bus[0] = ~bus[0];\n"
      "    repeat (30) #1 bus[1] = ~bus[1];\n"
      "  end\n"
      "endmodule\n");
  const std::filesystem::path file = dir / "again.json";
  const auto ran = RunLyraFrom(
      lyra, dir,
      std::format(
          "run --backend {} --runtime-statistics --top Test again.sv -- "
          "+lyra+stats={}",
          backend, file.string()));
  ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  const nlohmann::json stats = ReadJson(file);
  std::map<int, nlohmann::json> by_line;
  for (const nlohmann::json& entry : ProceduresOf(stats)) {
    by_line[entry.value("line", 0)] = entry;
  }
  const auto woken_by = [&](int line) {
    std::vector<std::pair<std::string, int>> inputs;
    for (const nlohmann::json& input : by_line[line]["inputs"]) {
      inputs.emplace_back(input.value("name", ""), input.value("woken", -1));
    }
    return inputs;
  };
  const auto times_again = [&](int line, std::string_view why) {
    return by_line[line]["waited_again"].value(std::string{why}, 0);
  };

  // Each input is named by the declaration the text reads, a port by its own
  // name, and every wake came through one.
  const std::vector<std::pair<std::string, int>> shut = woken_by(16);
  ASSERT_EQ(shut.size(), 2U) << by_line[16].dump(2);
  EXPECT_EQ(shut[0].first, "Test.clk");
  EXPECT_EQ(shut[1], (std::pair<std::string, int>{"Test.off", 0}));
  EXPECT_LT(shut[0].second, 20) << by_line[16].dump(2);
  EXPECT_EQ(shut[0].second, by_line[16].value("woken", -1));
  const std::vector<std::pair<std::string, int>> opened = woken_by(2);
  ASSERT_EQ(opened.size(), 2U) << by_line[2].dump(2);
  EXPECT_EQ(opened[0].first, "Test.opened.c");
  EXPECT_EQ(opened[1].first, "Test.opened.e");
  EXPECT_EQ(opened[0].second + opened[1].second, by_line[2].value("woken", -1));

  // A wait on a part names the variable, and tells its wakes from those of the
  // wait on another part.
  EXPECT_EQ(
      woken_by(19), (std::vector<std::pair<std::string, int>>{
                        {"Test.bus", 10}, {"Test.bus", 30}}))
      << by_line[19].dump(2);
  for (const auto& [line, is_a_part] :
       std::map<int, bool>{{2, false}, {16, false}, {19, true}}) {
    for (const nlohmann::json& input : by_line[line]["inputs"]) {
      EXPECT_EQ(input.value("part", !is_a_part), is_a_part)
          << by_line[line].dump(2);
    }
  }

  // A process waiting for a clock with others is woken by the clock. What it
  // schedules is something done, whether or not it changes what it lands in.
  for (const int line : {17, 18}) {
    const std::vector<std::pair<std::string, int>> clocked = woken_by(line);
    ASSERT_EQ(clocked.size(), 1U) << by_line[line].dump(2);
    EXPECT_EQ(clocked[0].first, "Test.clk");
    EXPECT_GT(clocked[0].second, 0);
    EXPECT_EQ(clocked[0].second, by_line[line].value("woken", -1));
  }
  EXPECT_EQ(woken_by(17)[0].second, 352);
  EXPECT_EQ(by_line[17].value("told_nothing", -1), 1) << by_line[17].dump(2);

  // Every run of the shut gate after its first found the output as it was; of
  // the one that follows the clock, none did.
  EXPECT_EQ(
      by_line[16].value("told_nothing", -1), by_line[16].value("runs", -1) - 1)
      << by_line[16].dump(2);
  EXPECT_EQ(by_line[12].value("told_nothing", -1), 0) << by_line[12].dump(2);
  // A change of what nothing waits on is told to nobody. What a register left
  // out at a clock does when the change has it run late is the register's.
  for (const int line : {19, 21}) {
    EXPECT_EQ(
        by_line[line].value("told_nothing", -1), by_line[line].value("runs", 0))
        << by_line[line].dump(2);
  }

  EXPECT_GT(times_again(2, "a run of it made a change"), 0)
      << by_line[2].dump(2);
  EXPECT_GT(times_again(11, "another process wrote what it gives"), 0)
      << by_line[11].dump(2);
  EXPECT_GT(times_again(13, "its result came to rest on every input"), 0)
      << by_line[13].dump(2);
  EXPECT_GT(
      times_again(
          14, "the inputs it still waited on ran it for nothing too often"),
      0)
      << by_line[14].dump(2);
  EXPECT_GT(
      times_again(16, "the run looked over what every process waits on"), 0)
      << by_line[16].dump(2);

  // Each time it waited on every one again followed a time it had stopped. One
  // by itself is asked each time it stops; the two resting on the same inputs
  // stop together, and the answer of one that still stands is not asked again.
  const std::set<int> stop_together = {11, 16};
  for (const auto& [line, entry] : by_line) {
    int again = 0;
    for (const auto& [why, times] : entry["waited_again"].items()) {
      again += times.get<int>();
    }
    const int stopped = entry.value("stopped_waiting", -1);
    EXPECT_TRUE(again == stopped || again + 1 == stopped) << entry.dump(2);
    EXPECT_LE(
        stop_together.contains(line) ? 1 : stopped, entry.value("asked", -1))
        << entry.dump(2);
  }
}

// A counting run says what each `randomize()` the source writes took: how many
// calls it made and how many found no answer, what they used, how many times
// they stated their constraints and how many bits those left open, and what the
// solver did for them. A call made by another call's hook is its own, and so
// is the work it takes.
TEST(LyraRun, TheRunSaysWhatEachRandomizeCallTookWhenAsked) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  WriteFile(
      dir / "calls.sv",
      "module Test;\n"
      "  class Ranged;\n"
      "    rand bit [7:0] a;\n"
      "    rand bit [3:0] b;\n"
      "    constraint c { a < 100; a[7:4] * b == 45; }\n"
      "  endclass\n"
      "  class Weighed;\n"
      "    rand bit [2:0] a, b;\n"
      "    constraint c { a dist {0 := 1, [1:7] :/ 3}; a < b;"
      " b dist {[1:3] := 1, [4:7] := 2}; soft a > 5; }\n"
      "  endclass\n"
      "  class Sized;\n"
      "    rand bit [7:0] q [];\n"
      "    constraint c { q.size() == 4; foreach (q[i]) q[i] > 7; }\n"
      "  endclass\n"
      "  class Outer;\n"
      "    rand bit [4:0] a;\n"
      "    Ranged inner = new;\n"
      "    function void post_randomize();\n"
      "      void'(inner.randomize());\n"
      "    endfunction\n"
      "  endclass\n"
      "  function automatic int twice(int x); return x * 2; endfunction\n"
      "  initial begin\n"
      "    automatic Ranged ranged = new;\n"
      "    automatic Weighed weighed = new;\n"
      "    automatic Sized sized = new;\n"
      "    automatic Outer outer = new;\n"
      "    automatic bit [5:0] free;\n"
      "    automatic bit [1:0][3:0] halves;\n"
      "    automatic bit [7:0] q [];\n"
      "    void'(ranged.randomize());\n"
      "    repeat (3) void'(ranged.randomize());\n"
      "    repeat (2) void'(ranged.randomize() with { a > 200; });\n"
      "    void'(weighed.randomize());\n"
      "    void'(sized.randomize());\n"
      "    repeat (5) void'(outer.randomize());\n"
      "    void'(std::randomize(free));\n"
      "    void'(std::randomize(halves[0], q) with {\n"
      "      q.size() == twice(int'(halves[0]));\n"
      "      foreach (q[i]) q[i] < 9;\n"
      "      halves[0] == 8;\n"
      "    });\n"
      "    begin\n"
      "      automatic bit [7:0] a, b, c;\n"
      "      void'(std::randomize(c, a, b) with { c < 5; c > 9; a < b; });\n"
      "    end\n"
      "    ranged.a.rand_mode(0);\n"
      "    if (ranged.a.rand_mode() != 0) $fatal(1, \"mode\");\n"
      "  end\n"
      "  class Decided;\n"
      "    rand bit [1:0] a, b;\n"
      "    constraint c { a dist {1 := 1, 2 := 1};"
      " b dist {1 := 1, 2 := 1, 3 := 1}; a != b; }\n"
      "  endclass\n"
      "  initial begin\n"
      "    automatic Decided decided = new;\n"
      "    decided.srandom(1); void'(decided.randomize());\n"
      "    decided.srandom(2); void'(decided.randomize());\n"
      "    decided.srandom(2); void'(decided.randomize());\n"
      "  end\n"
      "endmodule\n");

  const std::filesystem::path file = dir / "calls.json";
  const auto ran = RunLyraFrom(
      lyra, dir,
      std::format(
          "run --backend {} --runtime-statistics --top Test calls.sv -- "
          "+lyra+stats={}",
          backend, file.string()));
  ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  const nlohmann::json stats = ReadJson(file);
  ASSERT_TRUE(stats.contains("randomize_calls")) << stats.dump(2);
  const nlohmann::json& calls = stats["randomize_calls"];
  // A `rand_mode()` names a random variable and draws nothing (LRM 18.8), so it
  // is no call of these.
  EXPECT_EQ(calls.size(), 13U) << calls.dump(2);

  struct Expected {
    int line;
    int calls;
    int failed;
    int bits;
  };
  for (const Expected& expected : std::to_array<Expected>(
           {{.line = 19, .calls = 5, .failed = 0, .bits = 60},
            {.line = 31, .calls = 1, .failed = 0, .bits = 12},
            {.line = 32, .calls = 3, .failed = 0, .bits = 36},
            {.line = 33, .calls = 2, .failed = 2, .bits = 24},
            {.line = 34, .calls = 1, .failed = 0, .bits = 6},
            {.line = 35, .calls = 1, .failed = 0, .bits = 32},
            {.line = 36, .calls = 5, .failed = 0, .bits = 25},
            {.line = 37, .calls = 1, .failed = 0, .bits = 6},
            // Sixteen elements of eight bits, once the bits and the size they
            // follow from are held.
            {.line = 38, .calls = 1, .failed = 0, .bits = 128},
            {.line = 45, .calls = 1, .failed = 1, .bits = 24},
            {.line = 56, .calls = 1, .failed = 0, .bits = 4},
            {.line = 57, .calls = 1, .failed = 0, .bits = 4},
            {.line = 58, .calls = 1, .failed = 0, .bits = 4}})) {
    SCOPED_TRACE(expected.line);
    const auto at = std::ranges::find_if(calls, [&](const auto& entry) {
      return entry.value("line", 0) == expected.line;
    });
    ASSERT_NE(at, calls.end()) << calls.dump(2);
    EXPECT_TRUE(at->value("file", "").ends_with("calls.sv")) << at->dump(2);
    EXPECT_GT(at->value("column", 0), 0) << at->dump(2);
    EXPECT_EQ(at->value("calls", -1), expected.calls) << at->dump(2);
    EXPECT_EQ(at->value("failed", -1), expected.failed) << at->dump(2);
    EXPECT_EQ(at->value("most_bits_open", -1), expected.bits) << at->dump(2);
    EXPECT_GT(at->value("bytes_allocated", -1), 0) << at->dump(2);
    EXPECT_TRUE(at->contains("busy_ns")) << at->dump(2);
    // A call states its constraints once, and again only where what it chose
    // has to be known before the rest is stated: a size (LRM 18.5.7.1), or
    // what a function is handed (LRM 18.5.11).
    const int stated = at->value("statements", -1);
    if (expected.line == 35 || expected.line == 38) {
      EXPECT_GT(stated, expected.calls) << at->dump(2);
    } else {
      EXPECT_EQ(stated, expected.calls) << at->dump(2);
    }
    // Values picked freely hardly ever meet this class's constraint, so the
    // first call on it builds the diagram its answers are drawn from, and the
    // ones after it, asking the same, draw from that.
    if (expected.line == 31) {
      EXPECT_GT(at->value("diagrams_built", -1), 0) << at->dump(2);
    } else if (expected.line == 32 || expected.line == 19) {
      EXPECT_EQ(at->value("diagrams_built", -1), 0) << at->dump(2);
    }
    // The class ties its two values together, so each call draws them at once.
    if (expected.line == 31 || expected.line == 32) {
      const nlohmann::json drawn = at->value("drawn", nlohmann::json::array());
      ASSERT_EQ(drawn.size(), 1U) << at->dump(2);
      EXPECT_EQ(drawn[0]["widths"], (nlohmann::json{{"4", 1}, {"8", 1}}));
      EXPECT_EQ(drawn[0]["operations"].value("multiply", 0), 1);
      EXPECT_EQ(drawn[0]["operations"].value("less with a constant", 0), 1);
      EXPECT_EQ(drawn[0]["draws"], expected.calls);
      EXPECT_EQ(drawn[0]["uneven"], 0);
      // What the first call found is kept for the ones after it.
      EXPECT_EQ(drawn[0].value("most_finding", 0) > 0, expected.line == 31);
      EXPECT_GT(drawn[0].value("drawing", 0), 0);
    }
    // One value has none it can take, so the two beside it are never drawn,
    // though what they could be was worked out: no want of work.
    if (expected.line == 45) {
      const nlohmann::json drawn = at->value("drawn", nlohmann::json::array());
      const auto pair = std::ranges::find_if(drawn, [](const auto& kind) {
        return kind["widths"] == nlohmann::json{{"8", 2}};
      });
      ASSERT_NE(pair, drawn.end()) << at->dump(2);
      EXPECT_EQ((*pair)["draws"], 0);
      EXPECT_GT(pair->value("most_finding", 0), 0);
    }
    // Which soft constraints are kept, and which items of a distribution can
    // still be had, a few numbers tried settle here, so no solver is asked.
    if (expected.line == 34) {
      EXPECT_EQ(at->value("sat_solvers_built", -1), 0) << at->dump(2);
      EXPECT_EQ(at->value("sat_questions", -1), 0) << at->dump(2);
    }
    // What finding took is counted where it was done, so a call that asks what
    // an earlier one did adds none. Which soft constraints are kept and which
    // items of a distribution can be picked draw no values, so they are work of
    // the call beside what its draws needed, whether or not the constraints
    // were asked about in an earlier call that picked others.
    std::int64_t for_draws = 0;
    for (const nlohmann::json& drawn : at->at("drawn")) {
      for_draws += drawn.value("most_finding", 0);
    }
    const std::int64_t finding = at->value("finding", -1);
    if (expected.line == 31) {
      EXPECT_GT(finding, 0) << at->dump(2);
    } else if (
        expected.line == 32 || expected.line == 19 || expected.line == 58) {
      EXPECT_EQ(finding, 0) << at->dump(2);
    } else if (expected.line == 34 || expected.line == 57) {
      EXPECT_GT(finding, for_draws) << at->dump(2);
    }
  }
}

// A call that has done all the work it may stops the run and names what raises
// the limit. It never returns, since 0 would say that no solution exists (LRM
// 18.6.3): the two values here are the factors of the number, in either order.
TEST(LyraRun, ACallPastItsWorkStopsAndNeverSaysNoSolution) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "factors.sv",
      "class Factors;\n"
      "  rand bit [31:0] a, b;\n"
      "  constraint c {\n"
      "    64'(a) * 64'(b) == 64'd2654435761 * 64'd2147483647;\n"
      "  }\n"
      "endclass\n"
      "module Test;\n"
      "  initial begin\n"
      "    automatic Factors f = new;\n"
      "    $display(\"returned %0d\", f.randomize());\n"
      "  end\n"
      "endmodule\n");
  const auto ran = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --no-color --runtime-statistics --top Test "
          "factors.sv -- +lyra+stats=stats.json",
          backend));
  EXPECT_THAT(ran, ExitedWithCode(1)) << ran.stdout_text << ran.stderr_text;
  // What it was asked for is still told, with no draw made of it.
  const nlohmann::json stats = ReadJson(*tmp_or / "stats.json");
  ASSERT_EQ(stats["randomize_calls"].size(), 1U) << stats.dump(2);
  const nlohmann::json& drawn = stats["randomize_calls"][0]["drawn"];
  ASSERT_EQ(drawn.size(), 1U) << stats.dump(2);
  EXPECT_EQ(drawn[0]["widths"], (nlohmann::json{{"32", 2}}));
  EXPECT_EQ(drawn[0]["draws"], 0);
  EXPECT_EQ(drawn[0]["most_finding"], 0);
  EXPECT_NE(
      ran.stderr_text.find(
          "factors.sv:10:30: error: 'randomize' needs more work to solve its "
          "constraints than '+lyra+randomize+nodes="),
      std::string::npos)
      << ran.stderr_text;
  EXPECT_EQ(ran.stdout_text.find("returned"), std::string::npos)
      << ran.stdout_text;
}

// Where the solutions are too many to choose among alike, a call gives values
// that meet every constraint and says so once for its place in the source. A
// run that asks for nothing but an equal chance stops there instead.
TEST(LyraRun, ACallThatCannotChooseAlikeSaysSoOnce) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "square.sv",
      "class Square;\n"
      "  rand bit [2:0] cell_[6][6];\n"
      "  constraint c {\n"
      "    foreach (cell_[i, j]) cell_[i][j] < 6;\n"
      "    foreach (cell_[i, j])\n"
      "      foreach (cell_[k, l])\n"
      "        (i * 6 + j < k * 6 + l && (i == k || j == l)) ->\n"
      "            cell_[i][j] != cell_[k][l];\n"
      "  }\n"
      "endclass\n"
      "module Test;\n"
      "  initial begin\n"
      "    automatic Square s = new;\n"
      "    repeat (2) begin\n"
      "      if (!s.randomize()) $fatal(1, \"no solution\");\n"
      "      for (int i = 0; i < 6; i++) begin\n"
      "        automatic bit [7:0] row = 0, column = 0;\n"
      "        for (int j = 0; j < 6; j++) begin\n"
      "          row[s.cell_[i][j]] = 1;\n"
      "          column[s.cell_[j][i]] = 1;\n"
      "        end\n"
      "        if (row != 8'h3f || column != 8'h3f) $fatal(1, \"broken\");\n"
      "      end\n"
      "      $display(\"met\");\n"
      "    end\n"
      "  end\n"
      "endmodule\n");
  const auto run_with = [&](std::string_view options) {
    return RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --no-color --runtime-statistics --top Test "
            "square.sv -- {}",
            backend, options));
  };
  const auto ran = run_with("+lyra+stats=stats.json");
  EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  EXPECT_EQ(CountOccurrences(ran.stdout_text, "met\n"), 2U) << ran.stdout_text;
  EXPECT_EQ(
      CountOccurrences(
          ran.stderr_text,
          "square.sv:15:12: warning: 'randomize' cannot give every solution of "
          "its constraints an equal chance"),
      1U)
      << ran.stderr_text;
  const nlohmann::json stats = ReadJson(*tmp_or / "stats.json");
  ASSERT_EQ(stats["randomize_calls"].size(), 1U) << stats.dump(2);
  std::uint64_t uneven = 0;
  for (const nlohmann::json& kind : stats["randomize_calls"][0]["drawn"]) {
    uneven += kind.value("uneven", std::uint64_t{0});
  }
  EXPECT_EQ(uneven, 2U) << stats.dump(2);
  const auto stopped = run_with("+lyra+randomize+uniform");
  EXPECT_THAT(stopped, ExitedWithCode(1))
      << stopped.stdout_text << stopped.stderr_text;
  EXPECT_NE(
      stopped.stderr_text.find(
          "square.sv:15:12: error: 'randomize' cannot give every solution of "
          "its constraints an equal chance"),
      std::string::npos)
      << stopped.stderr_text;
  EXPECT_EQ(stopped.stdout_text.find("met"), std::string::npos)
      << stopped.stdout_text;
}

// Values that need only differ from each other are counted by which of them are
// equal, so no diagram is tried, which would have to tell apart every set of
// numbers already taken.
TEST(LyraRun, ValuesThatOnlyDifferBuildNoDiagram) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;
  WriteFile(
      dir / "differ.sv",
      "class Names;\n"
      "  rand bit [4:0] name[6];\n"
      "  constraint c {\n"
      "    unique {name};\n"
      "    name[0] inside {[8:15]};\n"
      "    foreach (name[i]) !(name[i] inside {0, 2, 3});\n"
      "  }\n"
      "endclass\n"
      "module Test;\n"
      "  initial begin\n"
      "    automatic Names n = new;\n"
      "    if (!n.randomize()) $fatal(1, \"none\");\n"
      "  end\n"
      "endmodule\n");
  const std::filesystem::path file = dir / "differ.json";
  const auto ran = RunLyraFrom(
      lyra, dir,
      std::format(
          "run --backend {} --runtime-statistics --top Test differ.sv -- "
          "+lyra+stats={}",
          backend, file.string()));
  ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  const nlohmann::json stats = ReadJson(file);
  const nlohmann::json& calls = stats["randomize_calls"];
  ASSERT_EQ(calls.size(), 1U) << stats.dump(2);
  EXPECT_EQ(calls.front().value("diagrams_built", -1), 0) << calls.dump(2);
}

// A call whose variables fall into groups nothing ties together costs their
// sum, so four times the groups take four times the memory, and what is worked
// out for one group is not laid out over all of them: its answer, and how long
// each array of it may be.
TEST(LyraRun, ACallOfManyGroupsCostsTheirSum) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;
  const auto allocated_for = [&](std::string_view members) -> std::int64_t {
    WriteFile(
        dir / "groups.sv",
        std::format(
            "class Groups;\n"
            "{}"
            "endclass\n"
            "module Test;\n"
            "  initial begin\n"
            "    automatic Groups g = new;\n"
            "    if (!g.randomize()) $fatal(1, \"no answer\");\n"
            "  end\n"
            "endmodule\n",
            members));
    const std::filesystem::path file = dir / "groups.json";
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --top Test groups.sv -- "
            "+lyra+stats={}",
            backend, file.string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const nlohmann::json stats = ReadJson(file);
    return stats["randomize_calls"][0].value(
        "bytes_allocated", std::int64_t{-1});
  };
  const auto pairs = [](int groups) {
    return std::format(
        "  rand bit [7:0] a[{0}], b[{0}];\n"
        "  constraint c {{ foreach (a[i]) b[i] == a[i] + 8'd1; }}\n",
        groups);
  };
  const auto sized = [](int groups) {
    return std::format(
        "  rand bit [7:0] q[{}][];\n"
        "  constraint c {{\n"
        "    foreach (q[i]) {{ q[i].size() inside {{[1:4]}}; q[i][0] == 1; }}\n"
        "  }}\n",
        groups);
  };
  const std::int64_t few_pairs = allocated_for(pairs(500));
  const std::int64_t few_sized = allocated_for(sized(50));
  ASSERT_GT(few_pairs, 0);
  ASSERT_GT(few_sized, 0);
  // A table that doubles as it fills may stand at either side of a doubling.
  EXPECT_LT(allocated_for(pairs(2000)), 5 * few_pairs);
  EXPECT_LT(allocated_for(sized(200)), 5 * few_sized);
}

// Each tick of a clocking event wakes a scope once for everything it evaluates
// under it (LRM 16.5, 16.9.3), whatever that is and however many there are: an
// assertion settled at its tick, one waiting for later ticks, one a procedure
// queues, and a sampled value function's history. Another edge of the same
// signal is another event.
TEST(LyraRun, ATickWakesAScopeOnceForAllItEvaluatesUnderTheClockingEvent) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  const auto wakes_of = [&](std::string_view name, std::string_view checks) {
    WriteFile(
        dir / std::format("{}.sv", name),
        std::format(
            "module Test;\n"
            "  logic clk = 0, a = 0, b = 0;\n"
            "  int seen = 0;\n"
            "  initial repeat (16) #1 clk = ~clk;\n"
            "  always @(negedge clk) {{a, b}} <= {{b, ~a}};\n"
            "{}"
            "endmodule\n",
            checks));
    const std::filesystem::path file = dir / std::format("{}.json", name);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --top Test {}.sv -- "
            "+lyra+stats={}",
            backend, name, file.string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    std::int64_t wakes = 0;
    const nlohmann::json stats = ReadJson(file);
    for (const nlohmann::json& entry : ProceduresOf(stats)) {
      wakes += entry.value("woken", std::int64_t{0});
    }
    return wakes;
  };

  constexpr std::int64_t kTicks = 8;
  const std::int64_t bare = wakes_of("bare", "");
  EXPECT_EQ(
      wakes_of(
          "one", "  assert property (@(posedge clk) a |-> a) else seen++;\n"),
      bare + kTicks);
  EXPECT_EQ(
      wakes_of(
          "all",
          "  assert property (@(posedge clk) a |-> a) else seen++;\n"
          "  assert property (@(posedge clk) a |-> ##[1:3] 1) else seen++;\n"
          "  assert property (@(posedge clk) a ##1 1 |-> 1) else seen++;\n"
          "  assert property (@(posedge clk) $rose(a) |-> $past(b, 1) == $past("
          "b));\n"
          "  cover property (@(posedge clk) a ##1 b);\n"),
      bare + kTicks);
  // The procedure queueing one is woken by its own event control.
  EXPECT_EQ(
      wakes_of(
          "queued",
          "  assert property (@(posedge clk) a |-> a) else seen++;\n"
          "  always @(posedge clk) assert property (a |-> ##1 1);\n"),
      bare + (2 * kTicks));
  EXPECT_EQ(
      wakes_of(
          "edges",
          "  assert property (@(posedge clk) a |-> a) else seen++;\n"
          "  assert property (@(negedge clk) a |-> a) else seen++;\n"
          "  assert property (@(negedge clk) $stable(b) || 1);\n"),
      bare + (2 * kTicks));
}

// An attempt of a concurrent assertion that has ended leaves its storage to the
// next one, so once the first attempts have ended a run twice as long
// allocates no more for an assertion, whether its attempts end at the tick
// they begin, span a tick, or are disabled, whether or not two of its
// sequences must end together (LRM 16.9.6), whether it keeps local variables
// within a tick or across ticks (LRM 16.10), and whether it is queued by a
// procedure (LRM 16.14.6), local variables included. An outcome with no
// statement runs nothing in the Reactive region (LRM 16.14.1), so these run
// none.
TEST(LyraRun, AConcurrentAssertionAllocatesNothingMoreOnceItsAttemptsEnded) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  WriteFile(
      dir / "attempts.sv",
      "module Test;\n"
      "  logic clk = 0;\n"
      "  logic rst = 0;\n"
      "  logic a = 1, b = 1;\n"
      "  initial repeat ($test$plusargs(\"long\") ? 512 : 256) #1 clk = "
      "~clk;\n"
      "  initial begin #5 rst = 1; #4 rst = 0; end\n"
      "  assert property (@(posedge clk) disable iff (rst) a |-> b);\n"
      "  assert property (@(posedge clk) disable iff (rst) a |=> b);\n"
      "  cover property (@(posedge clk) a ##1 b);\n"
      "  assert property (@(posedge clk) ((a ##1 b) intersect (a ##1 b)) |-> "
      "b);\n"
      "  int d = 0; always @(posedge clk) d <= d + 1;\n"
      "  property now; int x; (a, x = d) |-> x == d; endproperty\n"
      "  assert property (@(posedge clk) now);\n"
      "  property later; int x; (a, x = d) |-> ##2 x < d; endproperty\n"
      "  assert property (@(posedge clk) later);\n"
      "  always @(posedge clk) assert property (a |-> b);\n"
      "  always @(posedge clk) assert property (now);\n"
      "  always @(posedge clk) assert property (later);\n"
      "endmodule\n");

  const auto run_for = [&](std::string_view name, std::string_view plusargs) {
    const std::filesystem::path file = dir / std::format("{}.json", name);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --top Test attempts.sv -- "
            "+lyra+stats={} {}",
            backend, file.string(), plusargs));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(file);
  };
  const nlohmann::json shorter = run_for("shorter", "");
  const nlohmann::json longer = run_for("longer", "+long");

  // What everything the run charges allocated, by the construct and where it is
  // written: the procedures, what the clocking event evaluates of every
  // assertion, and the watchers of what a disable condition reads.
  const auto allocated = [](const nlohmann::json& stats) {
    std::map<std::string, std::int64_t> bytes;
    for (const nlohmann::json& entry : ProceduresOf(stats)) {
      bytes[std::format(
          "{}:{} {}", entry.value("line", 0), entry.value("column", 0),
          entry.value("construct", ""))] +=
          entry.value("bytes_allocated", std::int64_t{0});
    }
    return bytes;
  };
  const std::map<std::string, std::int64_t> in_shorter = allocated(shorter);
  EXPECT_EQ(
      std::ranges::count_if(
          in_shorter,
          [](const auto& row) {
            return row.first.ends_with("clocking event");
          }),
      1)
      << ProceduresOf(shorter).dump(2);
  EXPECT_EQ(allocated(longer), in_shorter) << ProceduresOf(longer).dump(2);
  for (const nlohmann::json* stats : {&shorter, &longer}) {
    EXPECT_EQ((*stats)["work"].value("Reactive passes", -1), 0)
        << (*stats)["work"].dump(2);
  }
}

// Each position of a net is resolved and updated on its own (LRM 6.6.7), so a
// change of one of them costs the names of that one, however many there are
// beside it: a port of 64 bits, each passed to a net of its own, writes and
// folds as many names for a change as one of 8. Nothing is allocated for it, so
// a longer run allocates no more for what drives a net, whether the nets its
// positions are joined to have one position each or more than a word, and
// whether one driver decides them or two resolve.
TEST(LyraRun, AChangeOfOneBitOfANetCostsThatBit) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  const auto passed_on = [](int nets, int bits, bool two_drivers) {
    return std::format(
        "module Leaf (input logic [{1}-1:0] a, output logic y);\n"
        "  assign y = ^a;\n"
        "endmodule\n"
        "module Child (input logic [{0}*{1}-1:0] v);\n"
        "  logic [{0}-1:0] y;\n"
        "  for (genvar i = 0; i < {0}; i++) begin : g\n"
        "    Leaf u (.a(v[i*{1} +: {1}]), .y(y[i]));\n"
        "  end\n"
        "endmodule\n"
        "module Test;\n"
        "  logic [1:0][{0}*{1}-1:0] rows = '0;\n"
        "  {2}\n"
        "  int changes = 0;\n"
        "  initial begin\n"
        "    void'($value$plusargs(\"changes=%d\", changes));\n"
        "    for (int i = 0; i < changes; i++)\n"
        "      #1 rows[0][i % ({0}*{1})] = !rows[0][i % ({0}*{1})];\n"
        "  end\n"
        "endmodule\n",
        nets, bits,
        two_drivers ? "wire [$bits(rows[0])-1:0] w;\n"
                      "  assign w = rows[0];\n"
                      "  assign w = 'z;\n"
                      "  Child c (.v(w));"
                    : "Child c (.v(rows[0]));");
  };
  const auto run_for = [&](std::string_view name, int changes) {
    const std::filesystem::path file =
        dir / std::format("{}_{}.json", name, changes);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --top Test {}.sv -- "
            "+lyra+stats={} +changes={}",
            backend, name, file.string(), changes));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(file);
  };
  // What a run of 24 changes counts beyond one of 8.
  const auto count_beyond = [](const nlohmann::json& longer,
                               const nlohmann::json& shorter,
                               const char* count) {
    return longer["work"].value(count, std::int64_t{-1}) -
           shorter["work"].value(count, std::int64_t{-1});
  };
  const auto allocated_driving = [](const nlohmann::json& stats) {
    std::int64_t bytes = 0;
    for (const nlohmann::json& entry : ProceduresOf(stats)) {
      const std::string construct = entry.value("construct", "");
      if (construct == "port connection" ||
          construct == "continuous assignment") {
        bytes += entry.value("bytes_allocated", std::int64_t{0});
      }
    }
    return bytes;
  };

  for (const bool two_drivers : {false, true}) {
    SCOPED_TRACE(two_drivers ? "two drivers" : "one driver");
    std::map<int, std::pair<std::int64_t, std::int64_t>> names_of_changes;
    for (const auto& [nets, bits] :
         {std::pair{8, 1}, std::pair{64, 1}, std::pair{4, 100}}) {
      SCOPED_TRACE(std::format("{} nets of {} bits", nets, bits));
      const std::string name =
          std::format("passed{}x{}_{}", nets, bits, two_drivers ? 2 : 1);
      WriteFile(dir / (name + ".sv"), passed_on(nets, bits, two_drivers));
      const nlohmann::json shorter = run_for(name, 8);
      const nlohmann::json longer = run_for(name, 24);
      EXPECT_EQ(allocated_driving(longer), allocated_driving(shorter))
          << ProceduresOf(longer).dump(2);
      const std::int64_t written =
          count_beyond(longer, shorter, "net names written");
      EXPECT_GE(written, 16) << longer["work"].dump(2);
      names_of_changes[nets] = {
          written, count_beyond(longer, shorter, "net names folded")};
    }
    EXPECT_EQ(names_of_changes[64], names_of_changes[8]);
    EXPECT_EQ(names_of_changes[4], names_of_changes[8]);
  }
}

// Entering a named block, or a block nested in one, allocates nothing, so a
// run twice as long allocates no more for a procedure that does nothing else.
// So it is whatever kind of body the block stands in, and however it is left:
// at its end, by a jump out of it, or by a disable of it written inside it (LRM
// 9.6.2).
TEST(LyraRun, EnteringANamedBlockAllocatesNothing) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  WriteFile(
      dir / "named.sv",
      "module Test;\n"
      "  logic clk = 0;\n"
      "  int x = 0, y = 0, z = 0, jumped = 0, left = 0;\n"
      "  function automatic int next(int from);\n"
      "    begin : body return from + 1; end\n"
      "  endfunction\n"
      "  initial repeat ($test$plusargs(\"long\") ? 64 : 32) #1 clk = ~clk;\n"
      "  always @(posedge clk) begin : named x <= x + 1; end\n"
      "  always @(posedge clk) begin : outer\n"
      "    begin : inner y <= next(y); end\n"
      "  end\n"
      "  initial forever begin : waiting @(posedge clk) z++; end\n"
      "  always @(posedge clk)\n"
      "    repeat (2) begin : pass jumped++; continue; end\n"
      "  always @(posedge clk) begin : own left++; disable own; end\n"
      "endmodule\n");

  const auto allocated_by_line = [&](std::string_view name,
                                     std::string_view plusargs) {
    const std::filesystem::path file = dir / std::format("{}.json", name);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics --top Test named.sv -- "
            "+lyra+stats={} {}",
            backend, file.string(), plusargs));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    std::map<int, std::int64_t> bytes;
    for (const nlohmann::json& entry : ProceduresOf(ReadJson(file))) {
      bytes[entry.value("line", 0)] +=
          entry.value("bytes_allocated", std::int64_t{0});
    }
    return bytes;
  };
  const std::map<int, std::int64_t> in_shorter =
      allocated_by_line("shorter", "");
  // The six procedures, each on a line of its own.
  EXPECT_GE(in_shorter.size(), 6U);
  EXPECT_EQ(allocated_by_line("longer", "+long"), in_shorter);
}

// A reaction is ranked only where one pass can run it twice: one change
// reaches what it waits on along two ways arriving at different times, or
// through a loop. A ranked reaction waits in the list of its rank each time it
// is woken, which no other reaction pays.
TEST(LyraRun, OnlyAReactionOnePassCanRunTwiceIsRanked) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  // Flops reset apart from their clock, the clock and the reset each written
  // by a procedure of its own: a change of either reaches a flop at the start
  // of the pass, so none runs twice and none is ranked.
  WriteFile(
      dir / "flops.sv",
      "module Test;\n"
      "  logic clk = 0, rst_n = 0;\n"
      "  logic [3:0] q [4];\n"
      "  for (genvar i = 0; i < 4; i++) begin : ff\n"
      "    always @(posedge clk or negedge rst_n)\n"
      "      if (!rst_n) q[i] <= 0;\n"
      "      else q[i] <= q[i] + 4'(i);\n"
      "  end\n"
      "  initial #3 rst_n = 1;\n"
      "  initial repeat (20) #1 clk = ~clk;\n"
      "endmodule\n");
  // `d` reads two values each one reaction from a procedure of its own, so
  // both arrive one reaction into the pass and `d` runs once.
  WriteFile(
      dir / "even.sv",
      "module Test;\n"
      "  logic [3:0] x = 0, y = 0;\n"
      "  wire [3:0] a, b, d;\n"
      "  assign a = x + 1;\n"
      "  assign b = y + 1;\n"
      "  assign d = a ^ b;\n"
      "  initial repeat (10) #1 x = x + 1;\n"
      "  initial repeat (10) #1 y = y + 2;\n"
      "endmodule\n");
  // `out` reads `in` and the end of a chain computed from it, so a change of
  // `in` reaches it at once and three reactions later: it is ranked, and runs
  // by its rank once each change. `tail` reads `out` alone, whose writes arrive
  // once, so it is not. `n` waits on a rise of `clk` and of a value an
  // assignment computes from it, so each rise reaches it twice, one reaction
  // apart.
  WriteFile(
      dir / "uneven.sv",
      "module Test;\n"
      "  logic [3:0] in = 0;\n"
      "  wire [3:0] s1, s2, s3, out, tail;\n"
      "  assign s1 = in + 1;\n"
      "  assign s2 = s1 + 1;\n"
      "  assign s3 = s2 + 1;\n"
      "  assign out = s3 ^ in;\n"
      "  assign tail = out + 1;\n"
      "  logic clk = 0, en = 1;\n"
      "  wire dclk;\n"
      "  assign dclk = clk & en;\n"
      "  int n = 0;\n"
      "  always @(posedge clk or posedge dclk) n = n + 1;\n"
      "  initial repeat (10) #1 in = in + 1;\n"
      "  initial repeat (20) #1 clk = ~clk;\n"
      "endmodule\n");
  // `o1` and `o2` each read `in` and what a reaction computes from it, so both
  // are ranked, at one rank. A pass takes them one at a time and runs what
  // each wakes before it takes the other, so `x`, reading both, is reached
  // twice and is ranked after them.
  WriteFile(
      dir / "peers.sv",
      "module Test;\n"
      "  logic [3:0] in = 0;\n"
      "  wire [3:0] s, o1, o2, x;\n"
      "  assign s = in + 1;\n"
      "  assign o1 = s ^ in;\n"
      "  assign o2 = s & in;\n"
      "  assign x = o1 | o2;\n"
      "  initial repeat (10) #1 in = in + 1;\n"
      "endmodule\n");

  // The order processes run in shows only where each runs by itself.
  const auto work_of = [&](std::string_view source) {
    const std::filesystem::path stats =
        dir / std::filesystem::path(source).replace_extension(".json");
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} --runtime-statistics "
            "--mir-enable-passes=-MergeProcesses --top Test {} -- "
            "+lyra+stats={}",
            backend, source, stats.string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    return ReadJson(stats)["work"];
  };

  for (const std::string_view source : {"flops.sv", "even.sv"}) {
    SCOPED_TRACE(source);
    const nlohmann::json work = work_of(source);
    EXPECT_EQ(work.value("reactions ranked", -1), 0) << work.dump(2);
    EXPECT_EQ(work.value("Active executions run by rank", -1), 0)
        << work.dump(2);
  }
  const nlohmann::json uneven = work_of("uneven.sv");
  EXPECT_EQ(uneven.value("reactions ranked", -1), 2) << uneven.dump(2);
  EXPECT_EQ(uneven.value("Active executions run by rank", -1), 20)
      << uneven.dump(2);
  const nlohmann::json peers = work_of("peers.sv");
  EXPECT_EQ(peers.value("reactions ranked", -1), 3) << peers.dump(2);
}

// Each reaction here reads `in` and the reaction before it, so each is ranked
// one above the last, through more ranks than a machine word has bits. A change
// of `in` wakes every one of them at once, and each runs once, in the order of
// the chain.
TEST(LyraRun, AChainOfManyRanksRunsEachReactionOnceForAChange) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;
  WriteFile(
      dir / "chain.sv",
      "module Test;\n"
      "  int in = 0;\n"
      "  int s [150];\n"
      "  int runs [150] = '{default: 0};\n"
      "  always_comb s[0] = in;\n"
      "  for (genvar i = 1; i < 150; i++) begin : link\n"
      "    always @(in or s[i-1]) begin\n"
      "      s[i] = s[i-1] + in;\n"
      "      runs[i]++;\n"
      "    end\n"
      "  end\n"
      "  initial begin\n"
      "    #1 in = 1;\n"
      "    #1 runs = '{default: 0};\n"
      "    in = 3;\n"
      "    #1 in = 2;\n"
      "    #1 foreach (runs[i]) begin\n"
      "      if (s[i] != 2 * (i + 1)) $fatal(1, \"s[%0d] = %0d\", i, s[i]);\n"
      "      if (i > 0 && runs[i] != 2)\n"
      "        $fatal(1, \"runs[%0d] = %0d\", i, runs[i]);\n"
      "    end\n"
      "    $display(\"done\");\n"
      "  end\n"
      "endmodule\n");
  const auto ran = RunLyraFrom(
      lyra, dir,
      std::format("run --backend {} --top Test chain.sv", ThePathName()));
  EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  EXPECT_THAT(ran.stdout_text, HasSubstr("done"));
}

// A process waits on each element of an array, each bit of a vector and each
// bit of a net, over more positions than are looked at together. A write of one
// position runs the process waiting on it and no other, and a write of a run of
// them runs each waiting on one that moved, once.
TEST(LyraRun, AWriteRunsTheProcessesWaitingOnEachPositionItMoved) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;
  WriteFile(
      dir / "positions.sv",
      "module Test;\n"
      "  int elems [130] = '{default: 0};\n"
      "  logic [129:0] bits = '0, drive = '0;\n"
      "  wire [129:0] net;\n"
      "  int elem_runs [130], bit_runs [130], net_runs [130];\n"
      "  int pair_runs [129];\n"
      "  for (genvar i = 0; i < 130; i++) begin : at\n"
      "    assign net[i] = drive[i];\n"
      "    always @(elems[i]) elem_runs[i]++;\n"
      "    always @(bits[i]) bit_runs[i]++;\n"
      "    always @(net[i]) net_runs[i]++;\n"
      "  end\n"
      "  for (genvar i = 0; i < 129; i++) begin : over\n"
      "    always @(bits[i+1:i]) pair_runs[i]++;\n"
      "  end\n"
      "  function automatic void clear();\n"
      "    elem_runs = '{default: 0};\n"
      "    bit_runs = '{default: 0};\n"
      "    net_runs = '{default: 0};\n"
      "    pair_runs = '{default: 0};\n"
      "  endfunction\n"
      "  // Every process on a position from `lo` through `hi` ran once, and "
      "no\n"
      "  // other did.\n"
      "  function automatic void check(int lo, int hi);\n"
      "    foreach (elem_runs[i]) begin\n"
      "      int want = int'(i >= lo && i <= hi);\n"
      "      if (elem_runs[i] != want || bit_runs[i] != want ||\n"
      "          net_runs[i] != want)\n"
      "        $fatal(1, \"%0d of %0d:%0d ran %0d, %0d and %0d times\", i, "
      "lo,\n"
      "               hi, elem_runs[i], bit_runs[i], net_runs[i]);\n"
      "    end\n"
      "    foreach (pair_runs[i])\n"
      "      if (pair_runs[i] != int'(i + 1 >= lo && i <= hi))\n"
      "        $fatal(1, \"the pair at %0d of %0d:%0d ran %0d times\", i, lo,\n"
      "               hi, pair_runs[i]);\n"
      "  endfunction\n"
      "  initial begin\n"
      "    for (int i = 0; i < 130; i++) begin\n"
      "      #1 clear();\n"
      "      elems[i] = 1;\n"
      "      bits[i] = 1;\n"
      "      drive[i] = 1;\n"
      "      #1 check(i, i);\n"
      "    end\n"
      "    #1 clear();\n"
      "    elems[29:99] = '{71{2}};\n"
      "    bits[99:29] = '0;\n"
      "    drive[99:29] = '0;\n"
      "    #1 check(29, 99);\n"
      "    #1 clear();\n"
      "    elems[31:32] = '{3, 3};\n"
      "    bits[32:31] = '1;\n"
      "    drive[32:31] = '1;\n"
      "    #1 check(31, 32);\n"
      "    $display(\"done\");\n"
      "  end\n"
      "endmodule\n");
  const auto ran = RunLyraFrom(
      lyra, dir,
      std::format("run --backend {} --top Test positions.sv", ThePathName()));
  EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  EXPECT_THAT(ran.stdout_text, HasSubstr("done"));
}

// Each reader here waits on storage an initial procedure writes at the start
// of a pass and a reaction writes again one reaction later, so it is ranked
// after the reaction and runs once for the change -- which takes the
// procedure stating its write, however it reaches that storage: by the
// storage's own name, by a hierarchical name upward or downward, through a
// `ref` port, a package or a class scope, by a part a constant or a genvar
// selects, and through a call of a function of its own scope, an enclosing
// one, a package, a class, a child instance, an interface through a port, a
// definition a connected module gives an `extern` function, a default's
// function, and one calling itself. Built with no process stating what it
// writes, every reader runs twice.
TEST(LyraRun, AProcessStatesWhatItWritesHoweverItReachesIt) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  WriteFile(
      dir / "reach.sv",
      "package P;\n"
      "  int v2 = 0, v3 = 0;\n"
      "  function automatic void put3(int v);\n"
      "    v3 = v;\n"
      "  endfunction\n"
      "  class C;\n"
      "    static int s4 = 0, s5 = 0;\n"
      "    static function void put5(int v);\n"
      "      s5 = v;\n"
      "    endfunction\n"
      "  endclass\n"
      "endpackage\n"
      "interface Bus;\n"
      "  int x11 = 0, v11 = 0;\n"
      "  function automatic void put11(int v);\n"
      "    v11 = v;\n"
      "  endfunction\n"
      "  extern function void put12(int v);\n"
      "  modport provider(export put12);\n"
      "endinterface\n"
      "module Dev (Bus.provider b);\n"
      "  int v12 = 0;\n"
      "  function void b.put12(int v);\n"
      "    v12 = v;\n"
      "  endfunction\n"
      "endmodule\n"
      "module User (Bus b);\n"
      "  initial #1 begin\n"
      "    b.put11(5);\n"
      "    b.x11 = 1;\n"
      "  end\n"
      "endmodule\n"
      "module Child;\n"
      "  int v10 = 0;\n"
      "  function automatic void put10(int v);\n"
      "    v10 = v;\n"
      "  endfunction\n"
      "endmodule\n"
      "module Up;\n"
      "  initial #1 begin\n"
      "    Test.y9 = 5;\n"
      "    Test.x[9] = 1;\n"
      "  end\n"
      "endmodule\n"
      "module Refw (ref int rr, ref int rx);\n"
      "  initial #1 begin\n"
      "    rr = 5;\n"
      "    rx = 1;\n"
      "  end\n"
      "endmodule\n"
      "module Test;\n"
      "  localparam int K = 23;\n"
      "  int n [K];\n"
      "  int x [K];\n"
      "  class M;\n"
      "    static int s6 = 0, s22 = 0;\n"
      "    static function void put6(int v);\n"
      "      s6 = v;\n"
      "    endfunction\n"
      "  endclass\n"
      "  Bus bus ();\n"
      "  Dev dev (bus.provider);\n"
      "  User user (bus);\n"
      "  Child child ();\n"
      "  Up up ();\n"
      "  int y0 = 0, y1 = 0, y8 = 0, y9 = 0, y13 = 0, y14 = 0, y19 = 0;\n"
      "  int arr16 [3];\n"
      "  int ya17 [3];\n"
      "  struct { int a [2]; } s20;\n"
      "  logic [15:0] w21 = 0;\n"
      "  int j = 0;\n"
      "  function automatic void put1(int v);\n"
      "    y1 = v;\n"
      "  endfunction\n"
      "  function automatic void put8(int v);\n"
      "    y8 = v;\n"
      "  endfunction\n"
      "  function automatic int bump13();\n"
      "    y13 = 5;\n"
      "    return 0;\n"
      "  endfunction\n"
      "  function automatic void takes13(int a = bump13());\n"
      "  endfunction\n"
      "  function automatic void rec14(int k, int v);\n"
      "    if (k <= 0) y14 = v;\n"
      "    else rec14(k - 1, v);\n"
      "  endfunction\n"
      "  function void put15(int v);\n"
      "    static int st = 0;\n"
      "    st = v;\n"
      "  endfunction\n"
      "  if (1) begin : g\n"
      "    int v7 = 0;\n"
      "  end\n"
      "  int x19 = 0;\n"
      "  Refw rw (.rr(y19), .rx(x19));\n"
      "  initial #1 begin y0 = 5; x[0] = 1; end\n"
      "  initial #1 begin put1(5); x[1] = 1; end\n"
      "  initial #1 begin P::v2 = 5; x[2] = 1; end\n"
      "  initial #1 begin P::put3(5); x[3] = 1; end\n"
      "  initial #1 begin P::C::s4 = 5; x[4] = 1; end\n"
      "  initial #1 begin P::C::put5(5); x[5] = 1; end\n"
      "  initial #1 begin M::put6(5); x[6] = 1; end\n"
      "  initial #1 begin g.v7 = 5; x[7] = 1; end\n"
      "  if (1) begin : b8\n"
      "    initial #1 begin put8(5); x[8] = 1; end\n"
      "  end\n"
      "  initial #1 begin child.put10(5); x[10] = 1; end\n"
      "  initial #1 begin bus.put12(5); x[12] = 1; end\n"
      "  initial #1 begin takes13(); x[13] = 1; end\n"
      "  initial #1 begin rec14(3, 5); x[14] = 1; end\n"
      "  initial #1 begin put15(5); x[15] = 1; end\n"
      "  initial #1 begin arr16[1] = 5; x[16] = 1; end\n"
      "  for (genvar i = 0; i < 2; i++) begin : l17\n"
      "    initial #1 begin ya17[i + 1] = 5; x[17 + i] = 1; end\n"
      "    always @(x[17 + i]) ya17[i + 1] = x[17 + i] + 1;\n"
      "  end\n"
      "  initial #1 begin s20.a[1] = 5; x[20] = 1; end\n"
      "  initial #1 begin w21[j +: 4] = 5; x[21] = 1; end\n"
      "  initial #1 begin M::s22 = 5; x[22] = 1; end\n"
      "  always @(x[0]) y0 = x[0] + 1;\n"
      "  always @(x[1]) y1 = x[1] + 1;\n"
      "  always @(x[2]) P::v2 = x[2] + 1;\n"
      "  always @(x[3]) P::v3 = x[3] + 1;\n"
      "  always @(x[4]) P::C::s4 = x[4] + 1;\n"
      "  always @(x[5]) P::C::s5 = x[5] + 1;\n"
      "  always @(x[6]) M::s6 = x[6] + 1;\n"
      "  always @(x[7]) g.v7 = x[7] + 1;\n"
      "  always @(x[8]) y8 = x[8] + 1;\n"
      "  always @(x[9]) y9 = x[9] + 1;\n"
      "  always @(x[10]) child.v10 = x[10] + 1;\n"
      "  always @(bus.x11) bus.v11 = bus.x11 + 1;\n"
      "  always @(x[12]) dev.v12 = x[12] + 1;\n"
      "  always @(x[13]) y13 = x[13] + 1;\n"
      "  always @(x[14]) y14 = x[14] + 1;\n"
      "  always @(x[15]) put15.st = x[15] + 1;\n"
      "  always @(x[16]) arr16[1] = x[16] + 1;\n"
      "  always @(x19) y19 = x19 + 1;\n"
      "  always @(x[20]) s20.a[1] = x[20] + 1;\n"
      "  always @(x[21]) w21[3:0] = x[21] + 1;\n"
      "  always @(x[22]) M::s22 = x[22] + 1;\n"
      "  always @(y0) n[0]++;\n"
      "  always @(y1) n[1]++;\n"
      "  always @(P::v2) n[2]++;\n"
      "  always @(P::v3) n[3]++;\n"
      "  always @(P::C::s4) n[4]++;\n"
      "  always @(P::C::s5) n[5]++;\n"
      "  always @(M::s6) n[6]++;\n"
      "  always @(g.v7) n[7]++;\n"
      "  always @(y8) n[8]++;\n"
      "  always @(y9) n[9]++;\n"
      "  always @(child.v10) n[10]++;\n"
      "  always @(bus.v11) n[11]++;\n"
      "  always @(dev.v12) n[12]++;\n"
      "  always @(y13) n[13]++;\n"
      "  always @(y14) n[14]++;\n"
      "  always @(put15.st) n[15]++;\n"
      "  always @(arr16[1]) n[16]++;\n"
      "  always @(ya17[1]) n[17]++;\n"
      "  always @(ya17[2]) n[18]++;\n"
      "  always @(y19) n[19]++;\n"
      "  always @(s20.a[1]) n[20]++;\n"
      "  always @(w21) n[21]++;\n"
      "  always @(M::s22) n[22]++;\n"
      "  initial #3 begin\n"
      "    $write(\"runs\");\n"
      "    foreach (n[k]) $write(\" %0d\", n[k]);\n"
      "    $write(\"\\n\");\n"
      "  end\n"
      "endmodule\n");

  constexpr int kReaders = 23;
  const auto each_ran = [](int times) {
    std::string line = "runs";
    for (int k = 0; k < kReaders; ++k) {
      line += std::format(" {}", times);
    }
    return line + "\n";
  };
  for (const auto& [build, times] :
       {std::pair{"", 1}, std::pair{"--process-hints=none", 2}}) {
    SCOPED_TRACE(build);
    const auto ran = RunLyraFrom(
        lyra, dir,
        std::format("run --backend {} {} --top Test reach.sv", backend, build));
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    EXPECT_EQ(ran.stdout_text, each_ran(times));
  }
}

// Ranking the reactions costs what the design states: the writes, the waits
// they reach and the waits there. Each design here takes N steps of writers
// and readers of one piece of storage -- an array net written and read
// element by element, a bus written bit by bit and read whole, a variable
// array -- and is run at N, at half again and at twice N, where the second
// step adds no more ranking visits than the first.
TEST(LyraRun, RankingTheReactionsFollowsWhatTheDesignStates) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  const std::array<std::pair<std::string_view, std::string_view>, 3> designs{{
      {"array_net",
       "  logic [3:0] a [N];\n"
       "  wire [3:0] w [N];\n"
       "  wire [3:0] r [N];\n"
       "  for (genvar i = 0; i < N; i++) begin : link\n"
       "    assign w[i] = a[i];\n"
       "    assign r[i] = w[i] + 1;\n"
       "  end\n"
       "  initial #1 a[0] = 1;\n"},
      {"bus",
       "  logic [N-1:0] a = 0;\n"
       "  wire [N-1:0] bus;\n"
       "  wire [N-1:0] r;\n"
       "  for (genvar i = 0; i < N; i++) begin : link\n"
       "    assign bus[i] = a[i];\n"
       "    assign r[i] = ^bus;\n"
       "  end\n"
       "  initial #1 a[0] = 1;\n"},
      {"variable_array",
       "  logic [3:0] a [N];\n"
       "  logic [3:0] v [N];\n"
       "  wire [3:0] r [N];\n"
       "  for (genvar i = 0; i < N; i++) begin : link\n"
       "    always @(a[i]) v[i] = a[i];\n"
       "    assign r[i] = v[i] + 1;\n"
       "  end\n"
       "  initial #1 a[0] = 1;\n"},
  }};
  constexpr std::array<int, 3> kSizes = {32, 48, 64};
  for (const auto& [name, body] : designs) {
    SCOPED_TRACE(name);
    std::array<std::int64_t, 3> visits{};
    for (std::size_t at = 0; at < kSizes.size(); ++at) {
      const std::string stem = std::format("{}_{}", name, kSizes.at(at));
      WriteFile(
          dir / (stem + ".sv"),
          std::format(
              "module Test;\n  localparam int N = {};\n{}endmodule\n",
              kSizes.at(at), body));
      const std::filesystem::path stats = dir / (stem + ".json");
      const auto ran = RunLyraFrom(
          lyra, dir,
          std::format(
              "run --backend {} --runtime-statistics --top Test {}.sv -- "
              "+lyra+stats={}",
              backend, stem, stats.string()));
      ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
      visits.at(at) = ReadJson(stats)["work"].value("ranking visits", -1);
    }
    EXPECT_LT(visits[0], visits[1]);
    EXPECT_LE(visits[2] - visits[1], visits[1] - visits[0])
        << visits[0] << " -> " << visits[1] << " -> " << visits[2]
        << " at N = 32, 48, 64";
  }
}

// A chain of continuous assignments, each reading the one before it, settles
// in the time slot its first operand changes in, however long it is: the
// Active region runs until nothing is left in it (LRM 4.5), and a process
// woken while it runs is part of that execution of the region.
TEST(LyraRun, AChainOfContinuousAssignmentsSettlesInOneTimeSlot) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteFile(
      src,
      "module Test;\n"
      "  localparam int N = 30000;\n"
      "  int w[0:N];\n"
      "  for (genvar i = 1; i <= N; i++) begin : link\n"
      "    assign w[i] = w[i-1] + 1;\n"
      "  end\n"
      "  initial begin\n"
      "    #1 w[0] = 5;\n"
      "    #0 if (w[N] !== 5 + N) $fatal(1, \"w[N] was %0d\", w[N]);\n"
      "    $display(\"settled at %0t\", $time);\n"
      "  end\n"
      "endmodule\n");

  const auto ran = RunChildProcess(
      lyra, std::vector<std::string>{
                "run", "--backend", backend, "--cache-dir",
                (*tmp_or / "cache").string(), "--top", "Test", src.string()});
  ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  EXPECT_TRUE(ran.stdout_text.contains("settled at 1")) << ran.stdout_text;
}

// A time slot runs all the work it holds (LRM 4.5), however many times that
// runs a process or goes through a region, and what it ran before changes
// nothing of the order it runs the rest in.
TEST(LyraRun, ATimeSlotFinishesHoweverMuchWorkItHolds) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "test.sv",
      "module Handshake #(int Rounds, bit Yields);\n"
      "  mailbox #(int) req = new, rsp = new;\n"
      "  initial begin\n"
      "    #10;\n"
      "    fork\n"
      "      for (int i = 0; i < Rounds; i++) begin\n"
      "        int got;\n"
      "        if (Yields) #0;\n"
      "        req.put(i);\n"
      "        rsp.get(got);\n"
      "      end\n"
      "      for (int i = 0; i < Rounds; i++) begin\n"
      "        int item;\n"
      "        req.get(item);\n"
      "        if (Yields) #0;\n"
      "        rsp.put(item + 1);\n"
      "      end\n"
      "    join\n"
      "    #1 $display(\"%0d rounds done\", Rounds);\n"
      "  end\n"
      "endmodule\n"
      "module Watched #(int Rounds);\n"
      "  bit a, b;\n"
      "  int left, seen;\n"
      "  always @(a) b = a;\n"
      "  always @(b) if (left > 0) begin left--; a = ~b; end\n"
      "  always @(left) seen++;\n"
      "  initial begin\n"
      "    #1 left = Rounds;\n"
      "    a = ~a;\n"
      "    #1 $display(\"%0d changes seen %0d times\", Rounds, seen);\n"
      "  end\n"
      "endmodule\n"
      "module Test;\n"
      "  Handshake #(5000, 1) yielding ();\n"
      "  Handshake #(200000, 0) waiting ();\n"
      "  Watched #(1000) few ();\n"
      "  Watched #(600000) many ();\n"
      "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --top Test test.sv", backend));
  ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  for (const std::string_view line :
       {"5000 rounds done\n", "200000 rounds done\n",
        "1000 changes seen 1 times\n", "600000 changes seen 1 times\n"}) {
    EXPECT_THAT(run.stdout_text, HasSubstr(line)) << backend;
  }
}

// How many events one time slot may hold before the tool gives it up is the
// run's to say, and whatever keeps a slot going is counted: processes waking
// each other, a clock's edges, the updates they schedule, threads that each
// start the next, and foreign code alone.
TEST(LyraRun, TheEventLimitStopsATimeSlotThatGoesOn) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "test.sv",
      "module Finite;\n"
      "  bit a, b;\n"
      "  int left = 5000;\n"
      "  always @(a) b = a;\n"
      "  always @(b) if (left > 0) begin left--; a = ~b; end\n"
      "  initial begin\n"
      "    #1 a = 1;\n"
      "    #1 $display(\"left %0d\", left);\n"
      "  end\n"
      "endmodule\n"
      "module Clocked;\n"
      "  bit clk;\n"
      "  int d;\n"
      "  int r [100];\n"
      "  for (genvar i = 0; i < 100; i++)\n"
      "    always @(posedge clk) r[i] <= d;\n"
      "  initial begin\n"
      "    #1 repeat (400) #0 begin d++; clk = ~clk; end\n"
      "    #1 $display(\"clocked\");\n"
      "  end\n"
      "endmodule\n"
      "module Updates;\n"
      "  int r [100];\n"
      "  initial begin\n"
      "    #1 repeat (20000) #0 for (int i = 0; i < 100; i++) r[i] <= i;\n"
      "    #1 $display(\"updated\");\n"
      "  end\n"
      "endmodule\n"
      "module Neighbours;\n"
      "  int r [10];\n"
      "  initial begin\n"
      "    #1 repeat (20000) #0 begin\n"
      "      r[0] <= 0; r[1] <= 1; r[2] <= 2; r[3] <= 3; r[4] <= 4;\n"
      "      r[5] <= 5; r[6] <= 6; r[7] <= 7; r[8] <= 8; r[9] <= 9;\n"
      "    end\n"
      "    #1 $display(\"updated\");\n"
      "  end\n"
      "endmodule\n"
      "module Burst;\n"
      "  int r [100];\n"
      "  initial begin\n"
      "    #1 for (int i = 0; i < 300000; i++) r[i % 100] <= i;\n"
      "    repeat (50) #0;\n"
      "    #1 $display(\"last %0d\", r[99]);\n"
      "  end\n"
      "endmodule\n"
      "module Chain;\n"
      "  task automatic step();\n"
      "    fork\n"
      "      begin\n"
      "        #0;\n"
      "        step();\n"
      "      end\n"
      "    join_none\n"
      "  endtask\n"
      "  initial step();\n"
      "endmodule\n"
      "module Foreign;\n"
      "  import \"DPI-C\" context function void go_on();\n"
      "  initial #1 go_on();\n"
      "  final $display(\"final ran\");\n"
      "endmodule\n"
      "module AfterEnd;\n"
      "  import \"DPI-C\" context function void go_on_for(int count);\n"
      "  import \"DPI-C\" function int called();\n"
      "  initial begin\n"
      "    #1 go_on_for(30000);\n"
      "    $finish;\n"
      "  end\n"
      "  final $display(\"called %0d\", called());\n"
      "endmodule\n"
      "module Ending;\n"
      "  int x;\n"
      "  initial begin\n"
      "    #1 repeat (50) #0;\n"
      "    x <= 1;\n"
      "    $finish;\n"
      "  end\n"
      "  final $display(\"x %0d\", x);\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <sv_vpi_user.h>\n"
      "static int left = -1;\n"
      "static int calls = 0;\n"
      "static PLI_INT32 Again(p_cb_data data) {\n"
      "  if (data) ++calls;\n"
      "  if (left == 0) return 0;\n"
      "  if (left > 0) --left;\n"
      "  s_vpi_time none = {.type = vpiSimTime};\n"
      "  s_cb_data next = {.reason = cbReadWriteSynch, .cb_rtn = Again,\n"
      "                    .time = &none};\n"
      "  vpi_register_cb(&next);\n"
      "  return 0;\n"
      "}\n"
      "void go_on(void) { Again(0); }\n"
      "void go_on_for(int count) { left = count; Again(0); }\n"
      "int called(void) { return calls; }\n");
  const auto run = [&](std::string_view top, std::string_view arguments) {
    return RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --no-color --dpi-link foreign.c --top {} "
            "test.sv -- {}",
            backend, top, arguments));
  };
  const auto expect_stopped = [&](const ProcessOutcome& ran,
                                  std::string_view limit) {
    EXPECT_THAT(ran, ExitedWithCode(1)) << backend << ": " << ran.stdout_text;
    EXPECT_THAT(
        ran.stderr_text,
        HasSubstr(
            std::format(
                "error: the time step has not ended after {}\n", limit)))
        << backend;
    EXPECT_THAT(
        ran.stderr_text,
        HasSubstr(
            "note: if this time step would end, raise the limit with "
            "'+lyra+event+limit=<count>'; 0 removes it\n"))
        << backend;
  };
  const auto expect_finished = [&](const ProcessOutcome& ran) {
    EXPECT_THAT(ran, ExitedWithCode(0)) << backend << ": " << ran.stderr_text;
    EXPECT_THAT(ran.stdout_text, HasSubstr("left 0\n")) << backend;
  };

  // The slot runs a process some 10,000 times. The last option given decides,
  // and one that gives no count is ignored.
  const auto short_of_it = run("Finite", "+lyra+event+limit=1000");
  expect_stopped(short_of_it, "1000 events");
  EXPECT_THAT(
      short_of_it.stderr_text,
      AllOf(
          HasSubstr("test.sv:4:3: note: this process in 'Finite' ran "),
          ContainsRegex(" times in the last [0-9]+ process runs\n")))
      << backend;
  expect_stopped(
      run("Finite", "+lyra+event+limit=0 +lyra+event+limit=1"), "1 event");
  expect_finished(run("Finite", "+lyra+event+limit=11000"));
  expect_finished(run("Finite", "+lyra+event+limit=0"));
  expect_finished(
      run("Finite", "+lyra+event+limit=1000 +lyra+event+limit=11000"));
  const auto unread =
      run("Finite", "+lyra+event+limit=1000 +lyra+event+limit=few");
  expect_stopped(unread, "1000 events");
  EXPECT_THAT(
      unread.stderr_text,
      HasSubstr(
          "warning: 'few' given to '+lyra+event+limit=' is not a count; "
          "it is ignored\n"))
      << backend;

  // Two hundred edges, each running a hundred processes whose input has
  // changed.
  expect_stopped(run("Clocked", "+lyra+event+limit=15000"), "15000 events");
  EXPECT_THAT(
      run("Clocked", "+lyra+event+limit=60000").stdout_text,
      HasSubstr("clocked\n"))
      << backend;

  // Twenty thousand runs of a process, each scheduling a hundred updates.
  expect_stopped(run("Updates", "+lyra+event+limit=100000"), "100000 events");
  // As many runs, each scheduling ten updates by neighbouring statements: every
  // update is an event, however many are performed at once.
  expect_stopped(
      run("Neighbours", "+lyra+event+limit=100000"), "100000 events");
  EXPECT_THAT(
      run("Neighbours", "+lyra+event+limit=300000").stdout_text,
      HasSubstr("updated\n"))
      << backend;
  // One run scheduling more updates than the limit is still finite.
  EXPECT_THAT(
      run("Burst", "+lyra+event+limit=100000").stdout_text,
      HasSubstr("last 299999\n"))
      << backend;

  // Wherever the limit falls about the statement that ends the run, the slot
  // finishes or says that it did not.
  for (int limit = 40; limit <= 110; ++limit) {
    const auto ending =
        run("Ending", std::format("+lyra+event+limit={}", limit));
    if (ending.stdout_text.contains("x 1\n")) {
      EXPECT_THAT(ending, ExitedWithCode(0)) << backend << " at " << limit;
    } else {
      expect_stopped(ending, std::format("{} events", limit));
    }
  }

  // What foreign code placed in the slot still runs once the design has ended.
  const auto after_end = run("AfterEnd", "+lyra+event+limit=0");
  EXPECT_THAT(after_end, ExitedWithCode(0)) << backend;
  EXPECT_THAT(after_end.stdout_text, HasSubstr("called 30000\n")) << backend;

  // No thread of the chain runs twice.
  expect_stopped(run("Chain", "+lyra+event+limit=1000"), "1000 events");

  const auto foreign = run("Foreign", "+lyra+event+limit=1000");
  expect_stopped(foreign, "1000 events");
  EXPECT_EQ(foreign.stdout_text.find("final ran"), std::string::npos)
      << backend << ": " << foreign.stdout_text;
}

// Neighbouring nonblocking assignments that only read are performed by one
// effect, since each effect costs the run alike whatever it does, until what
// it keeps grows large; what may do more than read, or stands between them,
// ends the run of them.
TEST(LyraRun, NeighbouringUpdatesShareAnEffect) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  constexpr int kMany = 300;
  std::string many;
  for (int i = 0; i < kMany; ++i) {
    many += std::format("    r[{}] <= d[{}];\n", i, i);
  }
  WriteFile(
      *tmp_or / "test.sv",
      std::format(
          "module Few;\n"
          "  int a, b, c, d;\n"
          "  initial begin a <= d; b <= d + 1; c[7:0] <= 3; end\n"
          "endmodule\n"
          "module Parted;\n"
          "  int a, b, c, d;\n"
          "  function automatic int asked(int x); return x; endfunction\n"
          "  initial begin\n"
          "    a <= d; d = 1; b <= d; c <= asked(d); a <= d; b <= #0 d;\n"
          "  end\n"
          "endmodule\n"
          "module Wide;\n"
          "  logic [99999:0] a, b, d;\n"
          "  initial begin a <= d; b <= ~d; end\n"
          "endmodule\n"
          "module Large;\n"
          "  logic [1983:0] a, b, c, d;\n"
          "  initial begin a <= c; b <= d; end\n"
          "endmodule\n"
          "module Many;\n"
          "  int r [{0}], d [{0}];\n"
          "  initial begin\n"
          "{1}"
          "  end\n"
          "endmodule\n",
          kMany, many));
  const auto effects = [&](std::string_view top) -> int {
    const std::filesystem::path file = *tmp_or / std::format("{}.json", top);
    const auto ran = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --runtime-statistics --top {} test.sv -- "
            "+lyra+stats={}",
            backend, top, file.string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << backend << ": " << ran.stderr_text;
    if (!std::filesystem::exists(file)) return -1;
    return ReadJson(file)["work"].value("NBA deferred effects run", -1);
  };
  EXPECT_EQ(effects("Few"), 1) << backend;
  EXPECT_EQ(effects("Parted"), 5) << backend;
  EXPECT_EQ(effects("Wide"), 1) << backend;
  EXPECT_EQ(effects("Large"), 2) << backend;
  const int of_many = effects("Many");
  EXPECT_GT(of_many, 1) << backend;
  EXPECT_LT(of_many, kMany / 10) << backend;
}

// Neighbouring writes of parts of one variable tell what waits on it once,
// whatever way they are written, except where telling it once could be told
// apart from telling it of each: a bit written twice, a value reading an
// earlier write, an element the writes before it choose, a wait asking
// something of each value, a variable that was once overridden, or parts too
// far apart for one write to be cheaper.
TEST(LyraRun, NeighbouringWritesOfPartsTellOnce) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto module_of = [](std::string_view name, std::string_view waits,
                            std::string_view writes) {
    return std::format(
        "module {};\n"
        "  logic [255:0] q = 0;\n"
        "  logic [15:0] m [2] = '{{default: 0}}, copied [2];\n"
        "  logic [15:0] d = 16'h1234;\n"
        "  int seen = 0;\n"
        "  {}\n"
        "  initial begin #1; {} end\n"
        "endmodule\n",
        name, waits, writes);
  };
  constexpr std::string_view kWhole = "always @(q) seen++;";
  WriteFile(
      *tmp_or / "test.sv",
      module_of(
          "Scheduled", kWhole, "q[7:0] <= 1; q[15:8] <= 2; q[40:20] <= 3;") +
          module_of(
              "Blocking", kWhole,
              "q[7:0] = {d[3:0], d[7:4]}; q[15:8] = d[0] ? 3 : 4; "
              "q[16] = d[2] && d[4];") +
          module_of(
              "ByPart", "always @(q[15:8]) seen++;",
              "q[7:0] = 1; q[15:8] = 2; q[23:16] = 3;") +
          module_of(
              "Element", "always_comb copied = m;",
              "m[d[0]][7:0] = 1; m[d[0]][15:8] = 2;") +
          module_of("ElementIdle", "always_comb copied = m;", "") +
          module_of(
              "Counting", kWhole,
              "q[7:0]++; q[15:8] = q[15:8] + 2; q[23:16] = q[39:32] + 1;") +
          module_of("Released", kWhole, "force q = 5; release q;") +
          module_of(
              "WrittenAfter", kWhole,
              "force q = 5; release q; q[7:0] = 1; q[15:8] = 2;") +
          module_of(
              "Chosen", "always_comb copied = m;",
              "m[m[0][0]][7:0] = 1; m[m[0][0]][15:8] = 2;") +
          module_of("Idle", kWhole, "") +
          module_of("Again", kWhole, "q[7:0] = 1; q[7:0] = 0; q[15:8] = 2;") +
          module_of("Reading", kWhole, "q[7:0] = 1; q[15:8] = q[7:0];") +
          module_of("Asking", "always @(^q) seen++;", "q[0] = 1; q[1] = 1;") +
          module_of("Apart", kWhole, "q[0] = 1; q[255] = 1;"));
  const auto told = [&](std::string_view top) -> int {
    const std::filesystem::path file = *tmp_or / std::format("{}.json", top);
    const auto ran = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --runtime-statistics --top {} test.sv -- "
            "+lyra+stats={}",
            backend, top, file.string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << backend << ": " << ran.stderr_text;
    if (!std::filesystem::exists(file)) return -1;
    return ReadJson(file)["work"].value("changes told", -1);
  };
  // What the start of the run tells is told whatever is written after it.
  const int idle = told("Idle");
  EXPECT_EQ(told("Scheduled") - idle, 1) << backend;
  EXPECT_EQ(told("Blocking") - idle, 1) << backend;
  EXPECT_EQ(told("ByPart") - idle, 1) << backend;
  EXPECT_EQ(told("Counting") - idle, 1) << backend;
  EXPECT_EQ(told("WrittenAfter") - told("Released"), 2) << backend;
  EXPECT_EQ(told("Again") - idle, 2) << backend;
  EXPECT_EQ(told("Reading") - idle, 2) << backend;
  EXPECT_EQ(told("Asking") - idle, 2) << backend;
  EXPECT_EQ(told("Apart") - idle, 2) << backend;
  const int element_idle = told("ElementIdle");
  EXPECT_EQ(told("Element") - element_idle, 1) << backend;
  EXPECT_EQ(told("Chosen") - element_idle, 2) << backend;
}

// An iteration of the time queues returns the current one while the slot
// holds an event ahead of its read-only synchronization (LRM 37.81), wherever
// the slot keeps it.
TEST(LyraRun, ATimeSlotStillQueuesWhatItHasYetToRun) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  // One change of `a` reaches `d` at once and through `c`, so `d` runs only
  // once nothing else of the pass is left to run; the process asking is woken
  // by `c`, so it asks after everything else of the pass has run and while `d`
  // has still to.
  WriteFile(
      *tmp_or / "ordered.sv",
      "module Test;\n"
      "  import \"DPI-C\" context function int current_time_is_queued();\n"
      "  logic a = 0;\n"
      "  logic c, d;\n"
      "  int found = -1;\n"
      "  always @* d = c ^ a;\n"
      "  assign c = ~a;\n"
      "  always @(c) found = current_time_is_queued();\n"
      "  initial begin\n"
      "    #1 a = 1;\n"
      "    #1 $display(\"found %0d\", found);\n"
      "  end\n"
      "endmodule\n");
  // Two processes wake each other in one time slot. In the last rounds each
  // one, having woken the other, has a third process ask while the other still
  // has to run, which leaves out the final wake of the one that ends.
  WriteFile(
      *tmp_or / "waking.sv",
      "module Test;\n"
      "  import \"DPI-C\" context function int current_time_is_queued();\n"
      "  localparam int Rounds = 8;\n"
      "  event to_a, to_b, asked_by_a, asked_by_b;\n"
      "  int rounds, asked, missed;\n"
      "  initial forever begin\n"
      "    @(to_a);\n"
      "    -> to_b;\n"
      "    if (rounds > Rounds - 4 && rounds < Rounds) -> asked_by_a;\n"
      "  end\n"
      "  initial begin\n"
      "    #1;\n"
      "    repeat (Rounds) begin\n"
      "      rounds++;\n"
      "      -> to_a;\n"
      "      if (rounds > Rounds - 4) -> asked_by_b;\n"
      "      @(to_b);\n"
      "    end\n"
      "  end\n"
      "  initial forever begin\n"
      "    @(asked_by_a);\n"
      "    asked++;\n"
      "    if (current_time_is_queued() != 1) missed++;\n"
      "  end\n"
      "  initial forever begin\n"
      "    @(asked_by_b);\n"
      "    asked++;\n"
      "    if (current_time_is_queued() != 1) missed++;\n"
      "  end\n"
      "  final $display(\"asked %0d, missed %0d\", asked, missed);\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <stddef.h>\n"
      "#include <sv_vpi_user.h>\n"
      "int current_time_is_queued(void) {\n"
      "  s_vpi_time now = {.type = vpiSimTime};\n"
      "  vpi_get_time(NULL, &now);\n"
      "  int found = 0;\n"
      "  vpiHandle queues = vpi_iterate(vpiTimeQueue, NULL);\n"
      "  for (vpiHandle queue = queues == NULL ? NULL : vpi_scan(queues);\n"
      "       queue != NULL; queue = vpi_scan(queues)) {\n"
      "    s_vpi_time at = {.type = vpiSimTime};\n"
      "    vpi_get_time(queue, &at);\n"
      "    if (at.high == now.high && at.low == now.low) found = 1;\n"
      "  }\n"
      "  return found;\n"
      "}\n");

  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --dpi-link foreign.c --top Test waking.sv",
          backend));
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stdout_text << run.stderr_text;
  EXPECT_TRUE(run.stdout_text.contains("asked 7, missed 0"))
      << backend << ": " << run.stdout_text;

  const auto ordered = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "run --backend {} --dpi-link foreign.c --top Test ordered.sv",
          backend));
  ASSERT_THAT(ordered, ExitedWithCode(0))
      << ordered.stdout_text << ordered.stderr_text;
  EXPECT_TRUE(ordered.stdout_text.contains("found 1"))
      << backend << ": " << ordered.stdout_text;
}

// The event control of a nonblocking assignment is executed by the statement
// (LRM 9.4.5), so a run-time error evaluating it -- reaching a member through
// a null object handle (LRM 8.4) -- is that statement's: the procedure stops
// there, as it does for any error it raises, and the run ends the way $fatal
// ends it, final procedures included (LRM 9.2.3, 20.10).
TEST(LyraRun, AnErrorInANonblockingEventControlStopsTheProcedure) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "class C;\n"
                     << "  int x;\n"
                     << "endclass\n"
                     << "module Test;\n"
                     << "  C h;\n"
                     << "  int a;\n"
                     << "  initial begin\n"
                     << "    a <= @(h.x) 1;\n"
                     << "    $display(\"continued past the statement\");\n"
                     << "  end\n"
                     << "  final $display(\"reached the end\");\n"
                     << "endmodule\n";

  const std::vector<std::string> args = {"run",   "--backend", backend,
                                         "--top", "Test",      src.string()};
  const auto run = RunChildProcess(lyra, args);
  EXPECT_THAT(run, ExitedWithCode(Ne(0)))
      << backend << ": " << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stderr_text.find("null object handle"), std::string::npos)
      << backend << ": " << run.stderr_text;
  EXPECT_EQ(
      run.stdout_text.find("continued past the statement"), std::string::npos)
      << backend << ": " << run.stdout_text;
  EXPECT_NE(run.stdout_text.find("reached the end"), std::string::npos)
      << backend << ": " << run.stdout_text;
}

// What a simulation owes at its end -- the final procedures (LRM 9.2.3), the
// coverage database a covergroup asks for (LRM 19.9) and the callback foreign
// code placed for the end (LRM 38.36.3) -- is done when the simulation ends as
// the language defines an end, a run-time error of the design ending it as
// `$fatal` does among them. A run the tool cannot carry on, because a time
// slot meets the limit on its events or because the design asks for more than
// another limit of the tool allows, reaches no such end, and does none of it,
// even where that happens inside a final procedure.
TEST(LyraRun, ARunTheToolCannotCarryOnDoesNothingTheEndOwes) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <stddef.h>\n"
      "#include <sv_vpi_user.h>\n"
      "static PLI_INT32 Ended(p_cb_data data) {\n"
      "  if (data->reason == cbEndOfSimulation) vpi_printf(\"called "
      "back\\n\");\n"
      "  return 0;\n"
      "}\n"
      "int place(void) {\n"
      "  s_cb_data data = {.reason = cbEndOfSimulation, .cb_rtn = Ended};\n"
      "  return vpi_register_cb(&data) == NULL ? 1 : 0;\n"
      "}\n");

  // A covergroup sampled and an end-of-simulation callback placed at time 0,
  // `body`, and a final procedure saying it ran, run from a directory of their
  // own.
  const auto run = [&](std::string_view name, std::string_view body) {
    const auto dir = *tmp_or / name;
    WriteFile(
        dir / "test.sv",
        std::format(
            "class Draw;\n"
            "  rand bit elements[];\n"
            "  constraint c {{ elements.size() == 2_000_000; }}\n"
            "endclass\n"
            "class Holder;\n"
            "  int x;\n"
            "endclass\n"
            "module Test;\n"
            "  import \"DPI-C\" context function int place();\n"
            "  covergroup cg with function sample (bit v);\n"
            "    p: coverpoint v;\n"
            "  endgroup\n"
            "  cg g = new;\n"
            "  initial begin\n"
            "    if (place() != 0) $fatal(1, \"placing the callback "
            "failed\");\n"
            "    g.sample(1);\n"
            "  end\n"
            "{}"
            "  final $display(\"final ran\");\n"
            "endmodule\n",
            body));
    return std::pair{
        RunLyraFrom(
            lyra, dir,
            std::format(
                "run --backend {} --no-color --dpi-link ../foreign.c --top "
                "Test test.sv",
                backend)),
        dir};
  };

  // What a stopped run must not have done whatever order its final procedures
  // run in, which LRM 9.2.3 leaves to the tool; the outcome is returned for
  // what holds only where the run stopped before any final procedure.
  const auto stopped = [&](std::string_view name, std::string_view body,
                           std::string_view error) {
    auto [outcome, dir] = run(name, body);
    EXPECT_THAT(outcome, ExitedWithCode(1))
        << backend << " " << name << ": " << outcome.stderr_text;
    EXPECT_NE(outcome.stderr_text.find(error), std::string::npos)
        << backend << " " << name << ": " << outcome.stderr_text;
    EXPECT_EQ(outcome.stdout_text.find("called back"), std::string::npos)
        << backend << " " << name << ": " << outcome.stdout_text;
    EXPECT_FALSE(std::filesystem::exists(dir / "coverage.xml"))
        << backend << " " << name;
    return outcome;
  };
  const auto unsettled = stopped(
      "unsettled",
      "  logic a, b;\n"
      "  always_comb begin a = 0; a = !b; end\n"
      "  always_comb begin b = 0; b = a; end\n",
      "error: the time step has not ended after 10000000 events");
  EXPECT_EQ(unsettled.stdout_text.find("final ran"), std::string::npos)
      << backend << ": " << unsettled.stdout_text;
  // Each of the pair is woken by what the other writes, which the report
  // names, at the writer, whatever backend built the program.
  for (const std::string_view link :
       {"test.sv:20:3: note: it is woken by 'Test.b', which the process in "
        "'Test' writes",
        "test.sv:19:3: note: it is woken by 'Test.a', which the process in "
        "'Test' writes"}) {
    EXPECT_NE(unsettled.stderr_text.find(link), std::string::npos)
        << backend << ": " << unsettled.stderr_text;
  }
  constexpr std::string_view kPastTheLimit =
      "error: the constraints allow a random array 2000000 elements long, past "
      "what the run can count";
  const auto past_the_limit = stopped(
      "past-a-limit",
      "  initial begin\n"
      "    static Draw d = new;\n"
      "    void'(d.randomize());\n"
      "  end\n",
      kPastTheLimit);
  EXPECT_EQ(past_the_limit.stdout_text.find("final ran"), std::string::npos)
      << backend << ": " << past_the_limit.stdout_text;
  stopped(
      "past-a-limit-in-a-final",
      "  final begin\n"
      "    static Draw d = new;\n"
      "    void'(d.randomize());\n"
      "  end\n",
      kPastTheLimit);

  const auto [failed, dir] =
      run("the-designs-error",
          "  initial begin\n"
          "    static Holder h;\n"
          "    #1 h.x = 1;\n"
          "  end\n");
  EXPECT_THAT(failed, ExitedWithCode(1))
      << backend << ": " << failed.stderr_text;
  EXPECT_NE(failed.stderr_text.find("null object handle"), std::string::npos)
      << backend << ": " << failed.stderr_text;
  EXPECT_NE(failed.stdout_text.find("final ran"), std::string::npos)
      << backend << ": " << failed.stdout_text;
  EXPECT_NE(failed.stdout_text.find("called back"), std::string::npos)
      << backend << ": " << failed.stdout_text;
  EXPECT_TRUE(std::filesystem::exists(dir / "coverage.xml")) << backend;
}

// An input port written with no port kind, of a type no net type resolves, is
// a net with no resolution function, which one driver gives whole; a second
// driver -- here an assignment inside the module, which coerces the port to
// inout -- is the design's error (LRM 6.6.7), reported where that driver is
// written.
TEST(LyraRun, ASecondDriverOfANetNoNetTypeResolvesIsTheDesignsError) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  // A value the library holds whole, one the library declares, and one laid
  // out by a type the design declares, each driven by its connection and by an
  // assignment inside the child.
  struct Design {
    std::string name;
    std::string text;
    // Where the second driver is written.
    std::string site;
  };
  const std::vector<Design> designs = {
      {.name = "real.sv",
       .text = "module Leaf (input real level);\n"
               "  assign level = 1.5;\n"
               "endmodule\n"
               "module Test;\n"
               "  real r = 2.5;\n"
               "  Leaf u (.level(r));\n"
               "endmodule\n",
       .site = "real.sv:2:10"},
      {.name = "string.sv",
       .text = "module Leaf (input string name);\n"
               "  assign name = \"inner\";\n"
               "endmodule\n"
               "module Test;\n"
               "  string s = \"outer\";\n"
               "  Leaf u (.name(s));\n"
               "endmodule\n",
       .site = "string.sv:2:10"},
      {.name = "record.sv",
       .text = "typedef struct { string label; int weight; } labelled_t;\n"
               "module Leaf (input labelled_t item);\n"
               "  assign item = '{label: \"inner\", weight: 1};\n"
               "endmodule\n"
               "module Test;\n"
               "  labelled_t l = '{label: \"outer\", weight: 2};\n"
               "  Leaf u (.item(l));\n"
               "endmodule\n",
       .site = "record.sv:3:10"},
  };
  for (const Design& design : designs) {
    const auto src = *tmp_or / design.name;
    std::ofstream(src) << design.text;
    const std::vector<std::string> args = {"run",        "--backend", backend,
                                           "--no-color", "--top",     "Test",
                                           src.string()};
    const auto run = RunChildProcess(lyra, args);
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << run.stdout_text << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(
            design.site +
            ": error: a net whose data type no net type resolves"),
        std::string::npos)
        << backend << run.stderr_text;
    EXPECT_EQ(run.stderr_text.find("internal error"), std::string::npos)
        << backend << run.stderr_text;
  }
}

// A strength is a scalar's (LRM 21.2.1.4), so a net of an unpacked array has
// none in a format string the program computes, as in one the front end reads.
TEST(LyraRun, ANetOfAnUnpackedArrayHasNoStrengthToPrint) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "array.sv";
  std::ofstream(src) << "module Test;\n"
                        "  wire logic [1:0] a [2];\n"
                        "  string f = \"%v\";\n"
                        "  initial $display(\"%s\", $sformatf(f, a));\n"
                        "endmodule\n";
  const std::vector<std::string> args = {
      "run", "--backend", backend, "--no-color", "--top", "Test", src.string()};
  const auto run = RunChildProcess(lyra, args);
  EXPECT_THAT(run, ExitedWithCode(Ne(0))) << backend << run.stdout_text;
  EXPECT_NE(
      run.stderr_text.find(
          "array.sv:4:26: error: an aggregate is printed only "
          "by the assignment pattern conversion\n"),
      std::string::npos)
      << backend << run.stderr_text;
}

// The lines of `stderr_text` that report an error, each without its source
// excerpt.
auto ErrorLines(std::string_view stderr_text) -> std::vector<std::string_view> {
  std::vector<std::string_view> lines;
  for (const auto line : std::views::split(stderr_text, '\n')) {
    const std::string_view text(line.begin(), line.end());
    if (text.contains(": error: ") || text.starts_with("error: ")) {
      lines.push_back(text);
    }
  }
  return lines;
}

// How many of `lines` hold `text`.
auto Holding(std::span<const std::string_view> lines, std::string_view text)
    -> std::size_t {
  return static_cast<std::size_t>(std::ranges::count_if(
      lines, [&](std::string_view line) { return line.contains(text); }));
}

// A run reports every construct it does not yet carry out, in every unit, so
// fixing them takes one run rather than one for each: a refusal ends only the
// declaration, subroutine, process, class member or connection it is in, and
// the unit's other members are still lowered. A unit whose lowering stops at a
// later step reports what that step refused, a text lowered several times is
// reported once, and how many units are lowered at once changes nothing of what
// is reported.
TEST(LyraRun, ARunReportsEveryRefusalOfEveryUnit) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "every.sv";
  std::ofstream(src) << "package Pkg;\n"
                        "  class Q;\n"
                        "    int v;\n"
                        "  endclass\n"
                        "  Q q0 = new;\n"
                        "  int q1 = $reset_count;\n"
                        "  function automatic void pf();\n"
                        "    Q x;\n"
                        "    x = new;\n"
                        "    x.v = $reset_count;\n"
                        "  endfunction\n"
                        "endpackage\n"
                        "class P;\n"
                        "  int v;\n"
                        "  P w0 = new;\n"
                        "  int w1 = $reset_count;\n"
                        "  function void count();\n"
                        "    P x;\n"
                        "    x = new;\n"
                        "    x.v = $reset_count;\n"
                        "  endfunction\n"
                        "endclass\n"
                        "module Leaf(input int i);\n"
                        "endmodule\n"
                        "module Forced;\n"
                        "  int q[$];\n"
                        "  initial force q[0] = 0;\n"
                        "  initial force q[1] = 0;\n"
                        "endmodule\n"
                        "module Test;\n"
                        "  reg a = 1, b = 0;\n"
                        "  wire o;\n"
                        "  int s = $countdrivers(o);\n"
                        "  wire [31:0] cw;\n"
                        "  assign cw = $countdrivers(o);\n"
                        "  nmos g1(o, a, b);\n"
                        "  Leaf leaf(.i($countdrivers(o)));\n"
                        "  Forced forced();\n"
                        "  function void f();\n"
                        "    P x;\n"
                        "    x = new;\n"
                        "    x.v = $reset_count;\n"
                        "  endfunction\n"
                        "  task t();\n"
                        "    P x;\n"
                        "    x = new;\n"
                        "    x.v = $reset_count;\n"
                        "  endtask\n"
                        "  initial begin\n"
                        "    P x;\n"
                        "    x = new;\n"
                        "    x.v = $reset_count;\n"
                        "  end\n"
                        "  always @(a) begin\n"
                        "    P x;\n"
                        "    x = new;\n"
                        "    x.v = $reset_count;\n"
                        "  end\n"
                        "  if (1) begin : g\n"
                        "    initial begin\n"
                        "      P x;\n"
                        "      x = new;\n"
                        "      x.v = $reset_count;\n"
                        "    end\n"
                        "  end\n"
                        "  covergroup cg;\n"
                        "    coverpoint $countdrivers(o);\n"
                        "  endgroup\n"
                        "  More more();\n"
                        "  Joined joined();\n"
                        "  Sampled sampled();\n"
                        "endmodule\n"
                        "module More;\n"
                        "  wire o;\n"
                        "  for (genvar k = 0; k < 4; k++) begin : l\n"
                        "    initial begin\n"
                        "      P x;\n"
                        "      x = new;\n"
                        "      x.v = $reset_count;\n"
                        "    end\n"
                        "  end\n"
                        "  Leaf a(.i($countdrivers(o)));\n"
                        "  Leaf b(.i($countdrivers(o)));\n"
                        "endmodule\n"
                        "module Bound(ref int r);\n"
                        "endmodule\n"
                        "module Narrow(inout wire [3:0] p);\n"
                        "endmodule\n"
                        "module Joined;\n"
                        "  int e[2];\n"
                        "  wire [7:0] n1, n2;\n"
                        "  Bound r1(.r(e[0]));\n"
                        "  Bound r2(.r(e[1]));\n"
                        "  Narrow p1(.p(n1));\n"
                        "  Narrow p2(.p(n2));\n"
                        "endmodule\n"
                        "package Shown;\n"
                        "  class D; int v; endclass\n"
                        "  class C; D w;\n"
                        "    int n;\n"
                        "    function string m1();\n"
                        "      return string'({>>{w}});\n"
                        "    endfunction\n"
                        "    function string m2();\n"
                        "      return string'({>>{w}});\n"
                        "    endfunction\n"
                        "  endclass\n"
                        "endpackage\n"
                        "module Sampled;\n"
                        "  logic clk, x, y;\n"
                        "  Shown::D w;\n"
                        "  initial y = string'({>>{w}}) == \"\";\n"
                        "  if (1) begin : s\n"
                        "    always @(posedge clk) begin\n"
                        "      y = $past(x, 1, 1, @(posedge (string'({>>{w}}) "
                        "== \"\")));\n"
                        "      x = $past(y, 1, 1, @(posedge (string'({>>{w}}) "
                        "== \"\")));\n"
                        "    end\n"
                        "  end\n"
                        "endmodule\n";
  // A force on an element of a queue, a 'ref' port connected to an element, an
  // inout port joined to a wider net and streaming the object a handle refers
  // to are refused once their unit is lowered past what its source says, while
  // every other refusal here is met on the way. A block a loop builds
  // four times is one text, refused once. The clock a sampled value function
  // keeps its history by is lowered only for that history, which is a process
  // of its own: each is reached where the scope around it refused a body, and
  // where another history of the same procedure was refused. The two forces,
  // legal only as the vendors read them, are each warned of twice besides.
  constexpr std::array kRefusedLines = {
      6,  10, 16, 20, 27, 28, 33, 35, 36, 37,  42,  47,  52,  57,
      63, 67, 79, 82, 83, 92, 93, 94, 95, 102, 105, 112, 115, 116};
  // What is compared between the two widths is the errors in their order; a
  // line saying how far the build has got is printed only once it has run a
  // while, which the machine decides.
  std::optional<std::vector<std::string>> first_report;
  for (const std::string_view width : {"1", "4"}) {
    const auto run = RunChildProcess(
        lyra,
        std::vector<std::string>{
            "build", "--backend", backend, "--no-color", "--compat", "all",
            "--error-limit", "0", "-j", std::string{width}, "-o",
            (*tmp_or / "program").string(), "--top", "Test", src.string()});
    EXPECT_THAT(run, ExitedWithCode(1)) << backend << " -j " << width << "\n"
                                        << run.stderr_text;
    const std::vector<std::string_view> errors = ErrorLines(run.stderr_text);
    for (const int line : kRefusedLines) {
      EXPECT_EQ(Holding(errors, std::format("every.sv:{}:", line)), 1U)
          << backend << " -j " << width << ", line " << line << "\n"
          << run.stderr_text;
    }
    EXPECT_EQ(errors.size(), kRefusedLines.size())
        << backend << " -j " << width << "\n"
        << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(
            std::format(
                "\n4 warnings and {} errors generated.\n",
                kRefusedLines.size())),
        std::string::npos)
        << backend << " -j " << width << "\n"
        << run.stderr_text;
    std::vector<std::string> report(errors.begin(), errors.end());
    if (first_report.has_value()) {
      EXPECT_EQ(report, *first_report) << backend;
    } else {
      first_report = std::move(report);
    }
  }
}

// A run shows as many errors as '--error-limit' asks, twenty when it is not
// given and every one when it is zero, as the front end does for its own; past
// the limit it says it stopped, and the count it ends with is of what it
// showed.
TEST(LyraRun, ARunShowsAsManyRefusalsAsTheErrorLimitAsks) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  constexpr std::size_t kRefusals = 25;
  const auto src = *tmp_or / "many.sv";
  {
    std::ofstream out(src);
    out << "class P;\n"
           "  int v;\n"
           "endclass\n"
           "module Test;\n";
    for (std::size_t i = 0; i < kRefusals; ++i) {
      out << "  initial begin\n"
             "    P x;\n"
             "    x = new;\n"
             "    x.v = $reset_count;\n"
             "  end\n";
    }
    out << "endmodule\n";
  }
  constexpr std::string_view kStopped =
      "fatal error: too many errors emitted, stopping now [--error-limit=]\n";
  for (const auto& [limit, shown] :
       {std::pair<std::optional<std::string_view>, std::size_t>{
            std::nullopt, 20},
        {"3", 3},
        {"25", kRefusals},
        {"0", kRefusals}}) {
    std::vector<std::string> args = {
        "build",      "--backend", backend,
        "--no-color", "-o",        (*tmp_or / "program").string(),
        "--top",      "Test",      src.string()};
    if (limit.has_value()) {
      args.emplace_back("--error-limit");
      args.emplace_back(*limit);
    }
    const auto run = RunChildProcess(lyra, args);
    const std::string asked{limit.value_or("none")};
    EXPECT_THAT(run, ExitedWithCode(1))
        << backend << ", limit " << asked << "\n"
        << run.stderr_text;
    const bool past = shown < kRefusals;
    EXPECT_EQ(
        Holding(
            ErrorLines(run.stderr_text),
            "error: the system subroutine '$reset_count' is not yet supported"),
        shown)
        << backend << ", limit " << asked << "\n"
        << run.stderr_text;
    EXPECT_EQ(run.stderr_text.contains(kStopped), past)
        << backend << ", limit " << asked << "\n"
        << run.stderr_text;
    EXPECT_TRUE(
        run.stderr_text.ends_with(std::format("{} errors generated.\n", shown)))
        << backend << ", limit " << asked << "\n"
        << run.stderr_text;
  }
}

// A procedure that never stops to wait cannot be told from one that is only
// taking long, so nothing ends such a run but whoever is waiting on it. What
// that reader is owed when they do is where the run was, and everything the
// design had written before it -- to standard output, which a harness reads
// through a pipe, and to the files it opened. The program is ended the way a
// harness ends a child it has given up on, once it says on its error stream
// where it has got to, so what it says is what such a harness reports.
TEST(LyraRun, ARunStoppedFromOutsideSaysWhichProcedureWasRunning) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Test;\n"
      << "  bit toggled, gate;\n"
      << "  int trace, channel;\n"
      << "  initial begin\n"
      << "    #7;\n"
      << "    trace = $fopen(\"trace.txt\", \"w\");\n"
      << "    channel = $fopen(\"channel.txt\");\n"
      << "    $fdisplay(trace, \"traced at %0t\", $time);\n"
      << "    $fdisplay(channel, \"channelled at %0t\", $time);\n"
      << "    $display(\"reached time %0t\", $time);\n"
      << "    $fdisplay(32'h8000_0002, \"ready at %0t\", $time);\n"
      << "    forever begin\n"
      << "      if (gate) #1;\n"
      << "      toggled = ~toggled;\n"
      << "    end\n"
      << "  end\n"
      << "endmodule\n";
  const auto program = *tmp_or / "program";
  const auto built = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --top Test -o '{}' test.sv", backend,
          program.string()));
  ASSERT_THAT(built, ExitedWithCode(0)) << backend << ": " << built.stderr_text;

  const auto run =
      RunChildProcessUntilItWrites(program, {}, "ready at 7\n", *tmp_or);
  EXPECT_TRUE(EndedBy(run, SIGTERM))
      << backend << ": " << Describe(run.end) << "\n"
      << run.stderr_text;
  EXPECT_TRUE(run.stderr_text.contains(
      "test.sv:4:3: note: interrupted\nnote: in 'Test' at time 7ns\n"))
      << backend << ": " << run.stderr_text;
  EXPECT_EQ(run.stdout_text, "reached time 7\n")
      << backend << ": " << run.stdout_text;
  EXPECT_EQ(ReadWholeFile(*tmp_or / "trace.txt"), "traced at 7\n") << backend;
  EXPECT_EQ(ReadWholeFile(*tmp_or / "channel.txt"), "channelled at 7\n")
      << backend;
}

// A stop ends the run at the time it says, though the design, whose time moves
// on, goes on running until the process ends: what it wrote and what it
// recorded end at that time, and nothing it does later reaches a file.
TEST(LyraRun, ARunStoppedFromOutsideWritesNothingPastTheTimeItSays) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  int count, trace;\n"
                     << "  initial begin\n"
                     << "    $dumpfile(\"trace.vcd\");\n"
                     << "    $dumpvars;\n"
                     << "    trace = $fopen(\"trace.txt\", \"w\");\n"
                     << "    #3 $fdisplay(trace, \"%0t\", $time);\n"
                     << "    $fdisplay(32'h8000_0002, \"ready\");\n"
                     << "    forever begin\n"
                     << "      #1 count = count + 1;\n"
                     << "      $fdisplay(trace, \"%0t\", $time);\n"
                     << "    end\n"
                     << "  end\n"
                     << "endmodule\n";
  const auto program = *tmp_or / "program";
  const auto built = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --top Test -o '{}' test.sv", backend,
          program.string()));
  ASSERT_THAT(built, ExitedWithCode(0)) << backend << ": " << built.stderr_text;

  // The cue follows the trace's first line, so wherever the stop lands the
  // trace has a line to compare with the time the run says.
  const auto run =
      RunChildProcessUntilItWrites(program, {}, "ready\n", *tmp_or);
  EXPECT_TRUE(EndedBy(run, SIGTERM))
      << backend << ": " << Describe(run.end) << "\n"
      << run.stderr_text;
  // The stop names the procedure running when it lands, and the time alone
  // where it lands between two of them.
  std::vector<std::uint64_t> said =
      CountsIn(run.stderr_text, "note: in 'Test' at time ", "ns");
  std::ranges::copy(
      CountsIn(run.stderr_text, "note: at time ", "ns"),
      std::back_inserter(said));
  ASSERT_EQ(said.size(), 1U) << backend << ": " << run.stderr_text;
  const std::uint64_t stopped_at = said.front();
  const std::vector<std::uint64_t> traced =
      CountsIn(ReadWholeFile(*tmp_or / "trace.txt"), "", "");
  ASSERT_FALSE(traced.empty()) << backend;
  EXPECT_LE(traced.back(), stopped_at) << backend;
  const std::string dump = ReadWholeFile(*tmp_or / "trace.vcd");
  const std::vector<std::uint64_t> dumped = CountsIn(dump, "#", "");
  ASSERT_FALSE(dumped.empty()) << backend << ": " << dump;
  EXPECT_EQ(dumped.back(), stopped_at) << backend << ": " << dump;
}

// A run that ends without reaching its end -- stopped from outside, by a
// fault, or by a refused request for memory -- leaves every dump holding each
// time step it recorded and ending as its format ends a file, so a viewer opens
// what the run did up to where it was. The step the run never left is not
// recorded: it was not finished. Where a dump's writing cannot go on, the run
// still ends by itself and names that dump.
//
// A stop is taken wherever the design was and whichever thread it reaches:
// computing, waiting on a command it ran, running a final procedure, or
// waiting on a file nobody reads, sent to the process or to a dump's own
// writer.
TEST(LyraRun, ARunThatEndsUnfinishedLeavesEveryDumpFinished) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  // A line of a file nobody reads.
  constexpr std::string_view kSixtyThreeBytes =
      "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789a";
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Leaf(input logic [31:0] d);\n"
      << "endmodule\n"
      << "module Test;\n"
      << "  import \"DPI-C\" function void crash_holding_the_stream_list();\n"
      << "  import \"DPI-C\" function void end_by_exit();\n"
      << "  import \"DPI-C\" context function void end_by_finish_then_exit();\n"
      << "  import \"DPI-C\" function void end_elsewhere_by_exit();\n"
      << "  import \"DPI-C\" function void end_elsewhere_by_fault();\n"
      << "  import \"DPI-C\" function void end_elsewhere_holding_signals();\n"
      << "  import \"DPI-C\" function void end_elsewhere_soon();\n"
      << "  import \"DPI-C\" function int urge();\n"
      << "  int count, reached, unread, kept;\n"
      << "  int huge[];\n"
      << "  bit gate, filling;\n"
      << "  string past_room;\n"
      << "  logic [7:0] memory [2];\n"
      << "  Leaf leaf(.d(count));\n"
      << "  for (genvar i = 0; i < 256; i++) begin : filler\n"
      << "    logic [119:0] bits = {60{2'b01}};\n"
      << "    always @(count) if (filling) bits = ~bits;\n"
      << "  end\n"
      << "  function automatic int deeper(int n);\n"
      << "    return deeper(n + 1) + 1;\n"
      << "  endfunction\n"
      << "  initial begin\n"
      << "    $dumpfile(\"trace.vcd\");\n"
      << "    $dumpvars;\n"
      << "    $dumpports(Test.leaf, \"ports.evcd\");\n"
      << "    filling = $test$plusargs(\"fill\");\n"
      << "    kept = $fopen(\"kept.txt\", \"w\");\n"
      << "    repeat (6) begin\n"
      << "      #1 count = count + 1;\n"
      << "      $fdisplay(kept, \"count %0d\", count);\n"
      << "    end\n"
      << "    #1;\n"
      << "    if ($test$plusargs(\"exit\")) end_by_exit();\n"
      << "    if ($test$plusargs(\"finish_then_exit\")) "
         "end_by_finish_then_exit();\n"
      << "    if ($test$plusargs(\"elsewhere_exit\")) "
         "end_elsewhere_by_exit();\n"
      << "    if ($test$plusargs(\"elsewhere_fault\")) "
         "end_elsewhere_by_fault();\n"
      << "    if ($test$plusargs(\"elsewhere_signals_held\")) "
         "end_elsewhere_holding_signals();\n"
      << "    if ($test$plusargs(\"elsewhere_running\")) begin\n"
      << "      $display(\"the foreign handler ran %0d times\", urge());\n"
      << "      end_elsewhere_soon();\n"
      << "      forever #1 count = count + 1;\n"
      << "    end\n"
      << "    if ($test$plusargs(\"elsewhere\")) begin\n"
      << "      $fdisplay(kept, \"past letting go\");\n"
      << "      $fclose(kept);\n"
      << "    end\n"
      << "    if ($test$plusargs(\"recurse\")) reached = deeper(0);\n"
      << "    if ($test$plusargs(\"held_lock\")) "
         "crash_holding_the_stream_list();\n"
      << "    if ($test$plusargs(\"refused\")) huge = new[64'd1 << 30];\n"
      << "    if ($test$plusargs(\"unread\")) begin\n"
      << "      unread = $fopen(\"unread\", \"r+\");\n"
      << "      $fwrite(unread, \"" << kSixtyThreeBytes << "\\n\");\n"
      << "      if ($test$plusargs(\"large\"))\n"
      << "        repeat (1100) past_room = {past_room, \"" << kSixtyThreeBytes
      << "\\n\"};\n"
      << "    end\n"
      << "    if ($test$plusargs(\"final\")) $finish;\n"
      << "    if ($test$plusargs(\"command\")) begin\n"
      << "      if ($system({\"trap '' TERM; echo 'ready at 7' >&2; \",\n"
      << "                   \"exec sleep 10 >/dev/null 2>&1\"}) != 0) begin\n"
      << "        $fdisplay(32'h8000_0002, \"the command was stopped\");\n"
      << "        $finish;\n"
      << "      end\n"
      << "    end else\n"
      << "      $fdisplay(32'h8000_0002, \"ready at %0t\", $time);\n"
      << "    if ($test$plusargs(\"unread\")) begin\n"
      << "      if ($test$plusargs(\"large\")) $fwrite(unread, past_room);\n"
      << "      else if (!$test$plusargs(\"held\")) $fclose(unread);\n"
      << "      void'($system(\"echo past the cut > command.txt\"));\n"
      << "      $writememh(\"memory.txt\", memory);\n"
      << "    end\n"
      << "    if ($test$plusargs(\"finish\")) $finish;\n"
      << "    if ($test$plusargs(\"fault_once_stopped\")) reached = "
         "deeper(0);\n"
      << "    forever begin\n"
      << "      if (gate) #1;\n"
      << "      count = count + 1;\n"
      << "    end\n"
      << "  end\n"
      << "  final if ($test$plusargs(\"final\")) begin\n"
      << "    $fdisplay(32'h8000_0002, \"ready at %0t\", $time);\n"
      << "    while (!gate) count = count + 1;\n"
      << "  end\n"
      << "endmodule\n";
  // What every ending leaves: the step at time 6 recorded, and the file ended
  // at time 7, where the run was.
  const auto expect_finished = [&](std::string_view how) {
    const std::string trace = ReadWholeFile(*tmp_or / "trace.vcd");
    EXPECT_TRUE(trace.contains("$enddefinitions $end\n")) << how << trace;
    const std::size_t step = trace.find("#6\n");
    ASSERT_NE(step, std::string::npos) << how << trace;
    EXPECT_NE(trace.find("b110 ", step), std::string::npos) << how << trace;
    EXPECT_TRUE(trace.ends_with("#7\n")) << how << trace;
    const std::string ports = ReadWholeFile(*tmp_or / "ports.evcd");
    EXPECT_TRUE(ports.contains("#6\n")) << how << ports;
    EXPECT_TRUE(ports.ends_with("$vcdclose #7 $end\n")) << how << ports;
  };
  // What the design wrote to a file it never closed reaches the file.
  const auto expect_kept = [&](std::string_view how) {
    EXPECT_EQ(
        ReadWholeFile(*tmp_or / "kept.txt"),
        "count 1\ncount 2\ncount 3\ncount 4\ncount 5\ncount 6\n")
        << how;
  };
  // Foreign code that faults while the C library holds the lock over its list
  // of streams, which a dump's writer takes to close its file, and has another
  // thread abort while that crash ends the run; foreign code that ends the
  // process by C's `exit`; and foreign code that starts a thread of its own to
  // exit or fault, and waits until what the design wrote is in its file.
  std::ofstream(*tmp_or / "foreign.c")
      << "#define _GNU_SOURCE\n"
      << "#include <pthread.h>\n"
      << "#include <signal.h>\n"
      << "#include <stdio.h>\n"
      << "#include <stdlib.h>\n"
      << "#include <sys/stat.h>\n"
      << "#include <sys/types.h>\n"
      << "#include <time.h>\n"
      << "#include <unistd.h>\n"
      << "#include \"vpi_user.h\"\n"
      << "static ssize_t Fault(void* cookie, const char* bytes, size_t size) "
         "{\n"
      << "  *(volatile char*)cookie = bytes[0];\n"
      << "  return (ssize_t)size;\n"
      << "}\n"
      << "static void* AbortLater(void* unused) {\n"
      << "  sleep(1);\n"
      << "  abort();\n"
      << "  return unused;\n"
      << "}\n"
      << "void crash_holding_the_stream_list(void) {\n"
      << "  pthread_t later;\n"
      << "  pthread_create(&later, NULL, AbortLater, NULL);\n"
      << "  cookie_io_functions_t functions = {.write = Fault};\n"
      << "  FILE* stream = fopencookie(NULL, \"w\", functions);\n"
      << "  fputs(\"x\", stream);\n"
      << "  fflush(NULL);\n"
      << "}\n"
      << "void end_by_exit(void) { exit(3); }\n"
      << "void end_by_finish_then_exit(void) {\n"
      << "  vpi_control(vpiFinish, 1);\n"
      << "  exit(3);\n"
      << "}\n"
      << "static void* ExitHere(void* unused) {\n"
      << "  exit(3);\n"
      << "  return unused;\n"
      << "}\n"
      << "static void* FaultHere(void* unused) {\n"
      << "  *(volatile int*)unused = 0;\n"
      << "  return unused;\n"
      << "}\n"
      << "static void AwaitWhatTheDesignWrote(void) {\n"
      << "  struct timespec wait = {0, 10 * 1000 * 1000};\n"
      << "  struct stat seen;\n"
      << "  for (int i = 0; i < 3000; ++i) {\n"
      << "    if (stat(\"kept.txt\", &seen) == 0 && seen.st_size > 0) return;\n"
      << "    nanosleep(&wait, NULL);\n"
      << "  }\n"
      << "}\n"
      << "static void EndElsewhere(void* (*end)(void*)) {\n"
      << "  pthread_t elsewhere;\n"
      << "  pthread_create(&elsewhere, NULL, end, NULL);\n"
      << "}\n"
      << "void end_elsewhere_by_exit(void) {\n"
      << "  EndElsewhere(ExitHere);\n"
      << "  AwaitWhatTheDesignWrote();\n"
      << "}\n"
      << "void end_elsewhere_by_fault(void) {\n"
      << "  EndElsewhere(FaultHere);\n"
      << "  AwaitWhatTheDesignWrote();\n"
      << "}\n"
      << "void end_elsewhere_holding_signals(void) {\n"
      << "  sigset_t every;\n"
      << "  sigfillset(&every);\n"
      << "  pthread_sigmask(SIG_BLOCK, &every, NULL);\n"
      << "  EndElsewhere(ExitHere);\n"
      << "  while (1) pause();\n"
      << "}\n"
      << "static void* ExitSoon(void* unused) {\n"
      << "  struct timespec wait = {0, 50 * 1000 * 1000};\n"
      << "  nanosleep(&wait, NULL);\n"
      << "  exit(3);\n"
      << "  return unused;\n"
      << "}\n"
      << "void end_elsewhere_soon(void) { EndElsewhere(ExitSoon); }\n"
      << "static volatile sig_atomic_t urged;\n"
      << "static void Urged(int signal) { urged += signal == SIGURG; }\n"
      << "__attribute__((constructor)) static void TakeUrgent(void) {\n"
      << "  signal(SIGURG, Urged);\n"
      << "}\n"
      << "int urge(void) {\n"
      << "  raise(SIGURG);\n"
      << "  return urged;\n"
      << "}\n";
  const auto program = *tmp_or / "program";
  const auto built = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --top Test --dpi-link foreign.c -o '{}' test.sv",
          backend, program.string()));
  ASSERT_THAT(built, ExitedWithCode(0)) << backend << ": " << built.stderr_text;

  // A stop ended the run by itself, as its signal does, saying where it was,
  // and left every dump finished.
  const auto expect_stopped = [&](const ProcessOutcome& run, int signal,
                                  std::string_view how) {
    EXPECT_TRUE(EndedBy(run, signal)) << how << Describe(run.end) << "\n"
                                      << run.stderr_text;
    EXPECT_TRUE(run.stderr_text.contains("note: interrupted\n"))
        << how << run.stderr_text;
    EXPECT_TRUE(run.stderr_text.contains(" at time 7ns\n"))
        << how << run.stderr_text;
    expect_finished(how);
    expect_kept(how);
  };
  constexpr std::string_view kCue = "ready at 7\n";
  const auto with = [](std::string_view plusarg) {
    return std::vector<std::string>{std::string(plusarg)};
  };
  const EndRequest to_a_dumps_writer{
      .signal = SIGTERM, .thread = "lyra dump", .times = 1};
  const EndRequest interrupted{
      .signal = SIGINT, .thread = std::nullopt, .times = 1};
  const EndRequest twice{.signal = SIGTERM, .thread = std::nullopt, .times = 2};

  expect_stopped(
      RunChildProcessUntilItWrites(program, {}, kCue, *tmp_or), SIGTERM,
      std::format("{}, stopped: ", backend));
  expect_stopped(
      RunChildProcessUntilItWrites(
          program, {}, kCue, *tmp_or, to_a_dumps_writer),
      SIGTERM, std::format("{}, stopped at a dump's writer: ", backend));
  expect_stopped(
      RunChildProcessUntilItWrites(program, {}, kCue, *tmp_or, interrupted),
      SIGINT, std::format("{}, interrupted: ", backend));
  // The command the design waits on goes on past the stop, as one may.
  expect_stopped(
      RunChildProcessUntilItWrites(program, with("+command"), kCue, *tmp_or),
      SIGTERM, std::format("{}, stopped in a command: ", backend));
  expect_stopped(
      RunChildProcessUntilItWrites(program, with("+final"), kCue, *tmp_or),
      SIGTERM, std::format("{}, stopped in a final procedure: ", backend));

  // An interrupt while the design waits on a command it ran is the command's
  // to answer (LRM 20.17.1 runs it as C's `system` does, which ignores the
  // interrupt in its caller meanwhile), and the design reads how it ended.
  const auto interrupting_a_command = RunChildProcessUntilItWrites(
      program, with("+command"), kCue, *tmp_or, interrupted);
  EXPECT_TRUE(EndedWhenAsked(interrupting_a_command))
      << backend << ": " << Describe(interrupting_a_command.end) << "\n"
      << interrupting_a_command.stderr_text;
  EXPECT_TRUE(
      interrupting_a_command.stderr_text.contains("the command was stopped"))
      << backend << ": " << interrupting_a_command.stderr_text;
  EXPECT_FALSE(interrupting_a_command.stderr_text.contains("interrupted"))
      << backend << ": " << interrupting_a_command.stderr_text;

  // A run reaching its end as the stop arrives ends once, either way: it ends
  // by itself once asked, or has already ended, as it succeeds, before the stop
  // is sent.
  const auto finishing =
      RunChildProcessUntilItWrites(program, with("+finish"), kCue, *tmp_or);
  const auto* finished_first = std::get_if<Exited>(&finishing.end);
  EXPECT_TRUE(
      EndedWhenAsked(finishing) ||
      (finished_first != nullptr && finished_first->code == 0))
      << backend << ": " << Describe(finishing.end) << "\n"
      << finishing.stderr_text;
  EXPECT_EQ(
      finishing.stderr_text.find("note: interrupted\n"),
      finishing.stderr_text.rfind("note: interrupted\n"))
      << backend << ": " << finishing.stderr_text;

  // A file nobody reads holds its own hand-over, and the stop's ending with
  // it, so only the dumps are finished. What a stop leaves of a file's
  // hand-over stays the ending's to hand over, the file being closed or
  // written past its room; and what the design does once cut -- a command
  // it runs, a memory it writes to a file -- reaches nothing, as does a
  // command the stop arrived at while the design's output was handed over
  // ahead of it.
  const auto unread = MakeFullPipe(*tmp_or / "unread");
  ASSERT_NE(unread, nullptr) << backend;
  const auto on_an_unread_file =
      RunChildProcessUntilItWrites(program, with("+unread"), kCue, *tmp_or);
  EXPECT_TRUE(KilledOnceAsked(on_an_unread_file))
      << backend << ": " << Describe(on_an_unread_file.end) << "\n"
      << on_an_unread_file.stderr_text;
  expect_finished(std::format("{}, stopped closing an unread file: ", backend));
  EXPECT_FALSE(std::filesystem::exists(*tmp_or / "command.txt")) << backend;
  EXPECT_FALSE(std::filesystem::exists(*tmp_or / "memory.txt")) << backend;
  const auto writing_past_its_room = RunChildProcessUntilItWrites(
      program, std::vector<std::string>{"+unread", "+large"}, kCue, *tmp_or);
  EXPECT_TRUE(KilledOnceAsked(writing_past_its_room))
      << backend << ": " << Describe(writing_past_its_room.end) << "\n"
      << writing_past_its_room.stderr_text;
  expect_finished(
      std::format("{}, stopped writing past an unread file's room: ", backend));
  const auto handing_over_for_a_command = RunChildProcessUntilItWrites(
      program, std::vector<std::string>{"+unread", "+held"}, kCue, *tmp_or);
  EXPECT_TRUE(KilledOnceAsked(handing_over_for_a_command))
      << backend << ": " << Describe(handing_over_for_a_command.end) << "\n"
      << handing_over_for_a_command.stderr_text;
  expect_finished(
      std::format("{}, stopped handing output over for a command: ", backend));
  EXPECT_FALSE(std::filesystem::exists(*tmp_or / "command.txt")) << backend;

  // A second stop ends the run at once, and so does a fault, by its own
  // signal, whose report is still made.
  const auto stopped_twice = RunChildProcessUntilItWrites(
      program, with("+unread"), kCue, *tmp_or, twice);
  EXPECT_TRUE(EndedBy(stopped_twice, SIGTERM))
      << backend << ": " << Describe(stopped_twice.end) << "\n"
      << stopped_twice.stderr_text;
  const auto faulted_once_stopped = RunChildProcessUntilItWrites(
      program, std::vector<std::string>{"+unread", "+fault_once_stopped"}, kCue,
      *tmp_or);
  EXPECT_TRUE(EndedBy(faulted_once_stopped, SIGSEGV))
      << backend << ": " << Describe(faulted_once_stopped.end) << "\n"
      << faulted_once_stopped.stderr_text;
  EXPECT_TRUE(faulted_once_stopped.stderr_text.contains(
      "error: the simulation ran out of stack"))
      << backend << ": " << faulted_once_stopped.stderr_text;

  // A crash says, as any report of the run does, where the running process is
  // written and the time.
  const auto faulted = RunChildProcess(
      program, std::vector<std::string>{"+recurse"}, std::nullopt, *tmp_or);
  EXPECT_TRUE(faulted.stderr_text.contains(
      "test.sv:25:3: error: the simulation ran out of stack\n"
      "note: in 'Test' at time 7ns\n"))
      << backend << ": " << faulted.stderr_text;
  expect_finished(std::format("{}, faulted: ", backend));
  expect_kept(std::format("{}, faulted: ", backend));

  // A crash that left held what a dump's writer needs still ends the run, by
  // its own signal, naming each dump it could not finish. Another thread
  // crashing meanwhile waits for that ending rather than ending the run its
  // own way.
  // Far longer than this ending takes, so a run still going then waits for
  // good.
  constexpr std::chrono::seconds kHung{60};
  const auto faulted_holding_a_lock = RunChildProcess(
      program, std::vector<std::string>{"+held_lock"}, kHung, *tmp_or);
  const auto* signalled = std::get_if<Signalled>(&faulted_holding_a_lock.end);
  EXPECT_TRUE(signalled != nullptr && signalled->signal == SIGSEGV)
      << backend << ": " << Describe(faulted_holding_a_lock.end) << "\n"
      << faulted_holding_a_lock.stderr_text;
  for (const std::string_view dump : {"trace.vcd", "ports.evcd"}) {
    EXPECT_TRUE(faulted_holding_a_lock.stderr_text.contains(
        std::format(
            "error: the run ended before the dump file '{}' could be "
            "finished\n",
            dump)))
        << backend << ": " << faulted_holding_a_lock.stderr_text;
  }
  expect_kept(std::format("{}, faulted holding a lock: ", backend));

  // A refused request for memory is one request; the writers finish. The run's
  // address space is limited below what the design asks for, so the host
  // refuses it whatever it lets a process reserve.
  const auto refused = RunUnderAddressLimit(
      program, std::vector<std::string>{"+refused"}, 1'048'576, *tmp_or);
  EXPECT_THAT(refused, ExitedWithCode(1))
      << backend << ": " << Describe(refused.end) << "\n"
      << refused.stderr_text;
  EXPECT_TRUE(refused.stderr_text.contains(
      "test.sv:25:3: error: the simulation ran out of memory\n"
      "note: in 'Test' at time 7ns\n"))
      << backend << ": " << refused.stderr_text;
  expect_finished(std::format("{}, refused memory: ", backend));
  expect_kept(std::format("{}, refused memory: ", backend));

  // Foreign code ending the process by C's `exit` from a call the design made
  // leaves what a crash leaves, ends with the status it asked for, and says
  // nothing, as C's `exit` says nothing. A `$finish` it asked for is carried
  // out only once its call returns (LRM 38.4), which never comes.
  for (const std::string_view plusarg : {"+exit", "+finish_then_exit"}) {
    const std::string how = std::format("{}, {}: ", backend, plusarg);
    const auto exited = RunChildProcess(program, with(plusarg), kHung, *tmp_or);
    EXPECT_THAT(exited, ExitedWithCode(3))
        << how << Describe(exited.end) << "\n"
        << exited.stderr_text;
    EXPECT_EQ(exited.stderr_text, "") << how;
    expect_finished(how);
    expect_kept(how);
  }

  // An ending on a thread foreign code started -- its `exit`, its fault --
  // leaves what one on the design's thread leaves, once: the design's thread
  // lets go of its output for that ending, and what it writes from then on
  // reaches nothing. Where foreign code holds every signal off the design's
  // thread, which then cannot let go of it, the ending waits for it a while and
  // delivers nothing, as a kill from outside does.
  const auto exited_elsewhere =
      RunChildProcess(program, with("+elsewhere_exit"), kHung, *tmp_or);
  EXPECT_THAT(exited_elsewhere, ExitedWithCode(3))
      << backend << ": " << Describe(exited_elsewhere.end) << "\n"
      << exited_elsewhere.stderr_text;
  expect_finished(std::format("{}, exit on another thread: ", backend));
  expect_kept(std::format("{}, exit on another thread: ", backend));
  const auto faulted_elsewhere =
      RunChildProcess(program, with("+elsewhere_fault"), kHung, *tmp_or);
  const auto* faulted_by = std::get_if<Signalled>(&faulted_elsewhere.end);
  EXPECT_TRUE(faulted_by != nullptr && faulted_by->signal == SIGSEGV)
      << backend << ": " << Describe(faulted_elsewhere.end) << "\n"
      << faulted_elsewhere.stderr_text;
  expect_finished(std::format("{}, fault on another thread: ", backend));
  expect_kept(std::format("{}, fault on another thread: ", backend));
  const auto held_off =
      RunChildProcess(program, with("+elsewhere_signals_held"), kHung, *tmp_or);
  EXPECT_THAT(held_off, ExitedWithCode(3))
      << backend << ": " << Describe(held_off.end) << "\n"
      << held_off.stderr_text;
  EXPECT_EQ(ReadWholeFile(*tmp_or / "kept.txt"), "") << backend;
  // A design that runs on while the ending waits for it ends each dump where it
  // let go of its output, never where it ran on to: the file's last time is
  // the step after the last it recorded at most. Foreign code that took the
  // signal the run keeps for itself before the run began is still called for
  // each one the run did not send.
  const auto ran_on =
      RunChildProcess(program, with("+elsewhere_running"), kHung, *tmp_or);
  EXPECT_THAT(ran_on, ExitedWithCode(3))
      << backend << ": " << Describe(ran_on.end) << "\n"
      << ran_on.stderr_text;
  EXPECT_EQ(ran_on.stdout_text, "the foreign handler ran 1 times\n") << backend;
  expect_kept(std::format("{}, exit on another thread, running: ", backend));
  const std::string ran_on_trace = ReadWholeFile(*tmp_or / "trace.vcd");
  const std::vector<std::uint64_t> ran_on_times =
      CountsIn(ran_on_trace, "#", "");
  ASSERT_GE(ran_on_times.size(), 2U) << backend << ": " << ran_on_trace;
  EXPECT_LE(ran_on_times.back() - ran_on_times.at(ran_on_times.size() - 2), 1U)
      << backend << ": " << ran_on_trace;

  // A dump the run's own options ask for is finished the same way, here in
  // a format that is whole only once its writer has closed it.
  const auto fst = *tmp_or / "trace.fst";
  const auto stopped_fst = RunChildProcessUntilItWrites(
      program,
      std::vector<std::string>{
          "+lyra+dump+force", "+lyra+dump=" + fst.string()},
      kCue, *tmp_or);
  EXPECT_TRUE(EndedBy(stopped_fst, SIGTERM))
      << backend << ": " << Describe(stopped_fst.end) << "\n"
      << stopped_fst.stderr_text;
  EXPECT_THAT(
      FstValuesAt(fst, 6),
      testing::Contains("00000000000000000000000000000110"))
      << backend << ": " << stopped_fst.stderr_text;
  const auto exited_fst = RunChildProcess(
      program,
      std::vector<std::string>{
          "+exit", "+lyra+dump+force", "+lyra+dump=" + fst.string()},
      kHung, *tmp_or);
  EXPECT_THAT(exited_fst, ExitedWithCode(3))
      << backend << ": " << Describe(exited_fst.end) << "\n"
      << exited_fst.stderr_text;
  EXPECT_THAT(
      FstValuesAt(fst, 6),
      testing::Contains("00000000000000000000000000000110"))
      << backend << ": " << exited_fst.stderr_text;

  // A dump whose destination stops taking bytes holds no ending: here a pipe
  // the test holds open and never reads, given more than a pipe holds.
  // Opening either end of a pipe waits for the other, so the reading end is
  // opened on a thread of its own.
  const auto stalled = *tmp_or / "stalled.vcd";
  ASSERT_EQ(::mkfifo(stalled.c_str(), 0600), 0) << backend;
  std::ifstream never_read;
  std::thread opening(
      [&never_read, &stalled] { never_read.open(stalled, std::ios::binary); });
  std::ofstream held_open(stalled, std::ios::binary);
  opening.join();
  const auto stopped_stalled = RunChildProcessUntilItWrites(
      program,
      std::vector<std::string>{
          "+fill", "+lyra+dump+force", "+lyra+dump=" + stalled.string()},
      kCue, *tmp_or);
  held_open.close();
  never_read.close();
  EXPECT_TRUE(EndedBy(stopped_stalled, SIGTERM))
      << backend << ": " << Describe(stopped_stalled.end) << "\n"
      << stopped_stalled.stderr_text;
  EXPECT_TRUE(stopped_stalled.stderr_text.contains(
      std::format(
          "error: the run ended before the dump file '{}' could be finished\n",
          stalled.string())))
      << backend << ": " << stopped_stalled.stderr_text;
  EXPECT_TRUE(stopped_stalled.stderr_text.contains("note: interrupted\n"))
      << backend << ": " << stopped_stalled.stderr_text;
  EXPECT_TRUE(stopped_stalled.stderr_text.contains(" at time 7ns\n"))
      << backend << ": " << stopped_stalled.stderr_text;
}

// A dump of a large design takes a while to start -- every object enrolled,
// every scope declared -- and a stop arriving at any moment of it ends the run
// as one arriving later does: by itself, saying where it was, and leaving the
// file either never begun or one a reader opens.
TEST(LyraRun, ARunStoppedAsADumpStartsEndsWithTheDumpFinished) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Cell(input logic [31:0] d);\n"
                     << "  logic [31:0] q;\n"
                     << "  assign q = d + 1;\n"
                     << "endmodule\n"
                     << "module Test;\n"
                     << "  int count;\n"
                     << "  for (genvar i = 0; i < 2000; ++i) begin : cells\n"
                     << "    Cell one(.d(count));\n"
                     << "  end\n"
                     << "  initial begin\n"
                     << "    $dumpfile(\"start.fst\");\n"
                     << "    $fdisplay(32'h8000_0002, \"ready\");\n"
                     << "    $dumpvars;\n"
                     << "    forever #1 count = count + 1;\n"
                     << "  end\n"
                     << "endmodule\n";
  const auto program = *tmp_or / "program";
  const auto built = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --top Test -o '{}' test.sv", backend,
          program.string()));
  ASSERT_THAT(built, ExitedWithCode(0)) << backend << ": " << built.stderr_text;

  const auto run =
      RunChildProcessUntilItWrites(program, {}, "ready\n", *tmp_or);
  EXPECT_TRUE(EndedBy(run, SIGTERM))
      << backend << ": " << Describe(run.end) << "\n"
      << run.stderr_text;
  EXPECT_TRUE(run.stderr_text.contains("note: interrupted\n"))
      << backend << ": " << run.stderr_text;
  const auto dump = *tmp_or / "start.fst";
  if (std::filesystem::exists(dump)) {
    fstReaderContext* reader = fstReaderOpen(dump.c_str());
    EXPECT_NE(reader, nullptr) << backend;
    if (reader != nullptr) {
      fstReaderClose(reader);
    }
  }
}

// Work a process deferred runs while no process does, and a run stopped inside
// it was running the procedure that deferred it.
TEST(LyraRun, ARunStoppedInDeferredWorkSaysWhichProcedureDeferredIt) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  bit gate, toggled;\n"
                     << "  function automatic int spin();\n"
                     << "    $fdisplay(32'h8000_0002, \"spinning\");\n"
                     << "    while (!gate) toggled = ~toggled;\n"
                     << "    return 0;\n"
                     << "  endfunction\n"
                     << "  initial $strobe(\"%0d\", spin());\n"
                     << "endmodule\n";
  const auto program = *tmp_or / "program";
  const auto built = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --top Test -o '{}' test.sv", backend,
          program.string()));
  ASSERT_THAT(built, ExitedWithCode(0)) << backend << ": " << built.stderr_text;

  const auto run =
      RunChildProcessUntilItWrites(program, {}, "spinning\n", *tmp_or);
  EXPECT_TRUE(EndedBy(run, SIGTERM))
      << backend << ": " << Describe(run.end) << "\n"
      << run.stderr_text;
  EXPECT_TRUE(run.stderr_text.contains(
      "test.sv:8:3: note: interrupted\nnote: in 'Test' at time 0ns\n"))
      << backend << ": " << run.stderr_text;
}

// What foreign code printed to standard output (LRM 35) is held by the C
// library until something flushes it, and a run stopped from outside delivers
// it with what the design printed, in the order the two printed it, though
// foreign code never flushed it -- also where the stop left the design's
// output half handed over on the way into foreign code, to a reader that had
// stopped reading.
TEST(LyraRun, ARunStoppedFromOutsideDeliversWhatForeignCodePrinted) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  // A line of 64 bytes. Behind a reader that has stopped, the design first
  // fills all but 2 KiB of the pipe, then holds 9 KiB more, which the pipe
  // takes only some of on the way into foreign code. How much a pipe holds is
  // the system's to say, so foreign code asks it: one made while its user has
  // many open can hold a page or two (pipe(7)). The design's thread cannot say
  // it is waiting there, so a thread of foreign code's says it once the pipe
  // holds more than the design flushed itself. Only that hand-over writes more.
  // What it writes past whole pages goes into the page the last write left half
  // empty, so a pipe of one page takes some of it too.
  constexpr int kLinesHeld = 144;
  const std::string line = std::string(63, 'x') + "\n";
  WriteFile(
      *tmp_or / "test.sv",
      std::format(
          "module Test;\n"
          "  import \"DPI-C\" function int lines_to_flush();\n"
          "  import \"DPI-C\" function void talk();\n"
          "  bit gate, toggled;\n"
          "  initial begin\n"
          "    if ($test$plusargs(\"behind\")) begin\n"
          "      repeat (lines_to_flush()) $write(\"{0}\\n\");\n"
          "      $fflush(32'h8000_0001);\n"
          "      repeat ({1}) $write(\"{0}\\n\");\n"
          "    end else begin\n"
          "      $display(\"the design\");\n"
          "    end\n"
          "    talk();\n"
          "    while (!gate) toggled = ~toggled;\n"
          "  end\n"
          "endmodule\n",
          std::string(63, 'x'), kLinesHeld));
  WriteFile(
      *tmp_or / "foreign.c",
      "#define _GNU_SOURCE\n"
      "#include <fcntl.h>\n"
      "#include <pthread.h>\n"
      "#include <stdio.h>\n"
      "#include <sys/ioctl.h>\n"
      "#include <time.h>\n"
      "#include <unistd.h>\n"
      "static int flushed_bytes;\n"
      "static void* TellOnceHandingOver(void* unused) {\n"
      "  struct timespec wait = {0, 1000000};\n"
      "  int held = 0;\n"
      "  while (ioctl(1, FIONREAD, &held) == 0 && held <= flushed_bytes) {\n"
      "    nanosleep(&wait, NULL);\n"
      "    if (wait.tv_nsec < 64000000) wait.tv_nsec *= 2;\n"
      "  }\n"
      "  fputs(\"behind\\n\", stderr);\n"
      "  return unused;\n"
      "}\n"
      "int lines_to_flush(void) {\n"
      "  flushed_bytes = fcntl(1, F_GETPIPE_SZ) - 2048;\n"
      "  fprintf(stderr, \"flushed %d\\n\", flushed_bytes / 64);\n"
      "  pthread_t telling;\n"
      "  pthread_create(&telling, NULL, TellOnceHandingOver, NULL);\n"
      "  pthread_detach(telling);\n"
      "  return flushed_bytes / 64;\n"
      "}\n"
      "void talk(void) {\n"
      "  printf(\"foreign code\\n\");\n"
      "  int talked = open(\"talked\", O_WRONLY);\n"
      "  if (talked >= 0) close(talked);\n"
      "  fputs(\"ready\\n\", stderr);\n"
      "}\n");
  const auto program = *tmp_or / "program";
  const auto built = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --dpi-link foreign.c --top Test -o '{}' test.sv",
          backend, program.string()));
  ASSERT_THAT(built, ExitedWithCode(0)) << backend << ": " << built.stderr_text;

  const auto run =
      RunChildProcessUntilItWrites(program, {}, "ready\n", *tmp_or);
  EXPECT_TRUE(EndedBy(run, SIGTERM))
      << backend << ": " << Describe(run.end) << "\n"
      << run.stderr_text;
  EXPECT_EQ(run.stdout_text, "the design\nforeign code\n")
      << backend << ": " << run.stdout_text;

  // Standard output is a pipe read only once foreign code has run, which with
  // nothing reading the pipe it can do only once the stop has cut the
  // hand-over into it. Foreign code says it has run by opening a second pipe,
  // and opening either end of a pipe waits for the other, so both are opened
  // on the reading thread. Until the run ends, the first pipe is held open by
  // a writer of the test's own, so that the reading ends only once the run
  // has ended.
  const auto shell = FindOnPath("sh");
  ASSERT_TRUE(shell.has_value()) << backend;
  const auto behind = *tmp_or / "behind";
  ASSERT_EQ(::mkfifo(behind.c_str(), 0600), 0) << backend;
  const auto talked = *tmp_or / "talked";
  ASSERT_EQ(::mkfifo(talked.c_str(), 0600), 0) << backend;
  std::string delivered;
  std::thread reading([&behind, &talked, &delivered] {
    std::ifstream reader(behind, std::ios::binary);
    const std::ifstream told(talked);
    delivered.assign(
        std::istreambuf_iterator<char>(reader),
        std::istreambuf_iterator<char>());
  });
  std::ofstream held_open(behind, std::ios::binary);
  const std::vector<std::string> redirected = {
      "-c", "exec \"$0\" +behind > behind", program.string()};
  const auto stopped_behind =
      RunChildProcessUntilItWrites(*shell, redirected, "behind\n", *tmp_or);
  // A run that never reached foreign code had to be killed; the reading is
  // let go so the test says what arrived. The reading thread holds the second
  // pipe open until it has read the first, so this opening never waits.
  std::ofstream(talked).close();
  held_open.close();
  reading.join();
  EXPECT_TRUE(EndedBy(stopped_behind, SIGTERM))
      << backend << ": " << Describe(stopped_behind.end) << "\n"
      << stopped_behind.stderr_text;
  const auto lines = delivered.size() / line.size();
  EXPECT_TRUE(stopped_behind.stderr_text.contains(
      std::format("flushed {}\n", lines - kLinesHeld)))
      << backend << ": " << lines << " lines delivered\n"
      << stopped_behind.stderr_text;
  std::string expected;
  for (std::size_t i = 0; i < lines; ++i) expected += line;
  expected += "foreign code\n";
  EXPECT_TRUE(delivered == expected)
      << backend << ": " << delivered.size() << " bytes delivered, ending "
      << delivered.substr(
             delivered.size() - std::min<std::size_t>(delivered.size(), 80));
}

// Foreign code writes the process's standard output through the C library
// (LRM 35), and the design writes it through the runtime, so what the two
// print comes out in the order it was printed only if each hands what it holds
// over before the other runs -- on the way into foreign code, however the call
// of an import is written, and on the way back into the design through an
// export. Foreign code here never flushes, so both directions are held.
TEST(LyraRun, TheDesignsOutputAndForeignOutputKeepTheirOrder) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Test;\n"
      << "  import \"DPI-C\" function void plain();\n"
      << "  import \"DPI-C\" function int answer(int x);\n"
      << "  import \"DPI-C\" function void hand_back(output int y);\n"
      << "  import \"DPI-C\" task plain_task();\n"
      << "  import \"DPI-C\" context function void talk();\n"
      << "  export \"DPI-C\" function speak;\n"
      << "  function void speak();\n"
      << "    $display(\"11 the design, called back\");\n"
      << "  endfunction\n"
      << "  int initialized = answer(0);\n"
      << "  int y;\n"
      << "  initial begin\n"
      << "    $display(\"01 the design\");\n"
      << "    plain();\n"
      << "    $display(\"03 the design\");\n"
      << "    $display(\"05 the design, answered %0d\", answer(4));\n"
      << "    hand_back(y);\n"
      << "    $display(\"07 the design\");\n"
      << "    plain_task();\n"
      << "    $display(\"09 the design\");\n"
      << "    talk();\n"
      << "    $display(\"13 the design again\");\n"
      << "  end\n"
      << "endmodule\n";
  const auto foreign = *tmp_or / "foreign.c";
  std::ofstream(foreign) << "#include <stdio.h>\n"
                         << "#include \"dpi.h\"\n"
                         << "void plain(void) {\n"
                         << "  printf(\"02 a plain import\\n\");\n"
                         << "}\n"
                         << "int answer(int x) {\n"
                         << "  printf(\"%02d an import answering\\n\", x);\n"
                         << "  return x + 1;\n"
                         << "}\n"
                         << "void hand_back(int* y) {\n"
                         << "  printf(\"06 an import handing back\\n\");\n"
                         << "  *y = 6;\n"
                         << "}\n"
                         << "int plain_task(void) {\n"
                         << "  printf(\"08 a task import\\n\");\n"
                         << "  return 0;\n"
                         << "}\n"
                         << "void talk(void) {\n"
                         << "  printf(\"10 foreign code\\n\");\n"
                         << "  speak();\n"
                         << "  printf(\"12 foreign code again\\n\");\n"
                         << "}\n";

  const std::vector<std::string> args = {
      "run",  "--backend",  backend,          "--top",
      "Test", "--dpi-link", foreign.string(), src.string()};
  const auto run = RunChildProcess(lyra, args);
  EXPECT_THAT(run, ExitedWithCode(0))
      << backend << ": " << run.stdout_text << run.stderr_text;
  EXPECT_EQ(
      run.stdout_text,
      "00 an import answering\n01 the design\n02 a plain import\n"
      "03 the design\n04 an import answering\n"
      "05 the design, answered 5\n06 an import handing back\n"
      "07 the design\n08 a task import\n09 the design\n"
      "10 foreign code\n11 the design, called back\n"
      "12 foreign code again\n13 the design again\n")
      << backend << ": " << run.stdout_text;
}

// What foreign code does wrong under a `context` import is placed at the
// design's call of that import, the nearest statement the design wrote (LRM
// Annex H.9.3).
TEST(LyraRun, AFailureOfForeignCodeIsPlacedAtTheImportCall) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  struct Failure {
    std::string_view design;
    std::string_view scope_set;
    std::string_view report;
  };
  constexpr std::string_view kInAModule =
      "module Sub;\n"
      "endmodule\n"
      "module Test;\n"
      "  import \"DPI-C\" context function void talk();\n"
      "  export \"DPI-C\" function speak;\n"
      "  function void speak();\n"
      "  endfunction\n"
      "  Sub u();\n"
      "  initial begin\n"
      "    #1;\n"
      "    talk();\n"
      "  end\n"
      "endmodule\n";
  constexpr std::string_view kInAPackage =
      "package P;\n"
      "  import \"DPI-C\" context function void talk();\n"
      "endpackage\n"
      "module Test;\n"
      "  export \"DPI-C\" function speak;\n"
      "  function void speak();\n"
      "  endfunction\n"
      "  initial begin\n"
      "    #1;\n"
      "    P::talk();\n"
      "  end\n"
      "endmodule\n";
  constexpr std::string_view kOutsideAPackage =
      "package P;\n"
      "  export \"DPI-C\" function speak;\n"
      "  function void speak();\n"
      "  endfunction\n"
      "endpackage\n"
      "module Test;\n"
      "  import \"DPI-C\" context function void talk();\n"
      "  initial begin\n"
      "    talk();\n"
      "  end\n"
      "endmodule\n";
  for (const Failure& failure :
       {Failure{
            .design = kInAModule,
            .scope_set = "svSetScope((svScope)0x10);\n",
            .report =
                "test.sv:11:5: error: a DPI export was reached under a handle "
                "'svSetScope' was given that no DPI function returned"},
        Failure{
            .design = kInAModule,
            .scope_set = "svSetScope(svGetScopeFromName(\"Test.u\"));\n",
            .report =
                "test.sv:11:5: error: DPI export 'speak' was entered under "
                "scope 'Test.u', which declares no such export"},
        Failure{
            .design = kInAModule,
            .scope_set = "svSetScope(0);\n",
            .report = "test.sv:11:5: error: a DPI export was reached without a "
                      "scope"},
        Failure{
            .design = kInAPackage,
            .scope_set = "",
            .report =
                "test.sv:10:5: error: DPI export 'speak' was entered under "
                "scope 'P::', which declares no such export"},
        Failure{
            .design = kOutsideAPackage,
            .scope_set = "",
            .report =
                "test.sv:9:5: error: DPI export 'speak' was entered under "
                "scope 'Test', which declares no such export"}}) {
    SCOPED_TRACE(failure.report);
    const auto src = *tmp_or / "test.sv";
    std::ofstream(src) << failure.design;
    const auto foreign = *tmp_or / "foreign.c";
    std::ofstream(foreign) << "#include \"dpi.h\"\n"
                           << "#include <svdpi.h>\n"
                           << "void talk(void) {\n"
                           << "  " << failure.scope_set << "  speak();\n"
                           << "}\n";

    const std::vector<std::string> args = {
        "run",  "--backend",  backend,          "--top",
        "Test", "--dpi-link", foreign.string(), src.string()};
    const auto run = RunChildProcess(lyra, args);
    EXPECT_THAT(run, ExitedWithCode(1))
        << backend << ": " << run.stdout_text << run.stderr_text;
    EXPECT_NE(run.stderr_text.find(failure.report), std::string::npos)
        << backend << ": " << run.stderr_text;
  }
}

// A report goes to the error stream and the design's output to standard
// output; where the two are one file, as under `2>&1`, a report follows what
// the design printed before it.
TEST(LyraRun, AReportFollowsWhatTheDesignPrintedBeforeIt) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  initial begin\n"
                     << "    $display(\"one\");\n"
                     << "    $display(\"two\");\n"
                     << "    $error(\"after two lines\");\n"
                     << "    $display(\"three\");\n"
                     << "  end\n"
                     << "endmodule\n";
  const auto program = *tmp_or / "program";
  const auto built = RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "build --backend {} --top Test -o '{}' test.sv", backend,
          program.string()));
  ASSERT_THAT(built, ExitedWithCode(0)) << backend << ": " << built.stderr_text;

  const auto joined = *tmp_or / "joined.txt";
  const std::vector<std::string> positional = {
      program.string(), joined.string()};
  const auto run = RunShellScript(R"("$0" > "$1" 2>&1)", positional);
  EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  EXPECT_EQ(
      ReadWholeFile(joined),
      "one\ntwo\ntest.sv:5:5: error: after two lines\n"
      "note: in 'Test' at time 0ns\nthree\n")
      << backend;
}

// What the build of a run reports is shown as the build finds it, and the
// build's account of itself is closed before the program starts, so none of
// it lands among what the program prints, as Cargo's `run` ends its build's
// output before it starts the program.
TEST(LyraRun, WhatTheBuildReportsComesBeforeWhatTheProgramPrints) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Leaf(input uwire a);\n"
                     << "endmodule\n"
                     << "module Test;\n"
                     << "  wire w = 1'b1;\n"
                     << "  Leaf leaf(w);\n"
                     << "  initial $warning(\"from the program\");\n"
                     << "endmodule\n";
  const auto run = RunLyraFrom(
      lyra, *tmp_or,
      std::format("run --backend {} --no-color --top Test test.sv", backend));
  EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
  const std::size_t built = run.stderr_text.find(
      "test.sv:5:13: warning: port 'a' connects a 'uwire' net");
  const std::size_t closed = run.stderr_text.find("1 warning generated.\n");
  const std::size_t printed =
      run.stderr_text.find("test.sv:6:11: warning: from the program");
  ASSERT_NE(built, std::string::npos) << backend << ": " << run.stderr_text;
  ASSERT_NE(closed, std::string::npos) << backend << ": " << run.stderr_text;
  ASSERT_NE(printed, std::string::npos) << backend << ": " << run.stderr_text;
  EXPECT_LT(built, closed) << backend << ": " << run.stderr_text;
  EXPECT_LT(closed, printed) << backend << ": " << run.stderr_text;
}

// A build may skip an optional rewrite of MIR and check the unit after each
// one, and a program comes out the same with every optional rewrite skipped,
// since none changes what it does. A rewrite the program needs, a name no
// rewrite has, and a name with no sign are each refused, and so are a name no
// hint of a process has and a hint named with no sign.
TEST(LyraCommandLine, NamesWhichOptionalWorkABuildDoes) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  // A whole select written by a nonblocking assignment, a process stopping
  // only at its loop head, and a loop moving bits one at a time, which the
  // three optional rewrites each change.
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Test;\n"
      << "  logic clk = 0;\n"
      << "  logic [7:0] d = 8'h5a;\n"
      << "  logic [7:0] q;\n"
      << "  logic [99:0] moved = '0;\n"
      << "  always @(posedge clk) q[7:0] <= d[7:0];\n"
      << "  initial begin\n"
      << "    for (int i = 0; i < 8; i++) moved[i + 80] = d[i];\n"
      << "    #1 clk = 1;\n"
      << "    #1 $display(\"q=%h moved=%h\", q, moved);\n"
      << "  end\n"
      << "endmodule\n";
  const std::string store = "--cache-dir=" + (*tmp_or / "store").string();

  struct Refusal {
    std::string option;
    std::string value;
    std::string expected;
  };
  const std::vector<Refusal> refusals = {
      {.option = "--mir-enable-passes",
       .value = "-BoundFrames",
       .expected = "'BoundFrames' given to '--mir-enable-passes' names no "
                   "rewrite a build may skip"},
      {.option = "--mir-enable-passes",
       .value = "-OrderEvaluation",
       .expected = "'OrderEvaluation' given to '--mir-enable-passes' names no "
                   "rewrite a build may skip"},
      {.option = "--mir-enable-passes",
       .value = "-Nothing",
       .expected = "'Nothing' given to '--mir-enable-passes' names no "
                   "rewrite a build may skip"},
      {.option = "--mir-enable-passes",
       .value = "InstSimplify",
       .expected = "'InstSimplify' given to '--mir-enable-passes' does not "
                   "start with '+' or '-'"},
      {.option = "--process-hints",
       .value = "-Nothing",
       .expected = "'Nothing' given to '--process-hints' names no hint a "
                   "process states"},
      {.option = "--process-hints",
       .value = "Writes",
       .expected = "'Writes' given to '--process-hints' does not start with "
                   "'+' or '-'"}};
  for (const Refusal& refusal : refusals) {
    const auto refused = RunChildProcess(
        lyra,
        std::vector<std::string>{
            "dump", "mir", refusal.option + "=" + refusal.value, src.string()});
    EXPECT_THAT(refused, ExitedWithCode(Ne(0)))
        << refusal.expected << ": accepted";
    EXPECT_NE(refused.stderr_text.find(refusal.expected), std::string::npos)
        << refused.stderr_text;
  }

  const std::string disabled = "--mir-enable-passes=none";
  const auto every = RunChildProcess(
      lyra, std::vector<std::string>{
                "run", "--backend", backend, store, "--mir-verify-each",
                src.string()});
  EXPECT_THAT(every, ExitedWithCode(0)) << every.stderr_text;
  EXPECT_NE(every.stdout_text.find("q=5a"), std::string::npos)
      << every.stdout_text;
  const auto none = RunChildProcess(
      lyra, std::vector<std::string>{
                "run", "--backend", backend, store, "--mir-verify-each",
                disabled, src.string()});
  EXPECT_THAT(none, ExitedWithCode(0)) << none.stderr_text;
  EXPECT_EQ(none.stdout_text, every.stdout_text);

  // Each rewrite that runs is a span of the run's time trace, so which ran is
  // read off the trace.
  const auto spans_of = [&](const std::string& passes) {
    const auto trace_path = *tmp_or / "trace.json";
    const auto traced = RunChildProcess(
        lyra, std::vector<std::string>{
                  "dump", "mir", "--mir-enable-passes=" + passes,
                  "--time-trace=" + trace_path.string(),
                  "--time-trace-granularity=0", src.string()});
    EXPECT_THAT(traced, ExitedWithCode(0)) << traced.stderr_text;
    const nlohmann::json trace = ReadJson(trace_path);
    std::set<std::string> names;
    for (const auto& event : trace.at("traceEvents")) {
      if (event.contains("name")) {
        names.insert(event["name"].get<std::string>());
      }
    }
    return names;
  };
  const std::set<std::string> skipped = spans_of("-InstSimplify");
  EXPECT_FALSE(skipped.contains("InstSimplify"));
  EXPECT_TRUE(skipped.contains("LoopIdiomRecognize"));
  EXPECT_TRUE(skipped.contains("MergeWrites"));
  EXPECT_TRUE(skipped.contains("OutlineWrites"));
  EXPECT_TRUE(skipped.contains("OrderEvaluation"));
  EXPECT_TRUE(skipped.contains("BoundFrames"));
  EXPECT_TRUE(skipped.contains("SplitReactions"));
  EXPECT_TRUE(skipped.contains("MergeProcesses"));
  const std::set<std::string> asked_back =
      spans_of("-InstSimplify,+InstSimplify");
  EXPECT_TRUE(asked_back.contains("InstSimplify"));
  const std::set<std::string> required_only = spans_of("none");
  EXPECT_FALSE(required_only.contains("InstSimplify"));
  EXPECT_FALSE(required_only.contains("LoopIdiomRecognize"));
  EXPECT_FALSE(required_only.contains("MergeWrites"));
  EXPECT_FALSE(required_only.contains("OutlineWrites"));
  EXPECT_FALSE(required_only.contains("SplitReactions"));
  EXPECT_FALSE(required_only.contains("MergeProcesses"));
  EXPECT_TRUE(required_only.contains("OrderEvaluation"));
  EXPECT_TRUE(required_only.contains("BoundFrames"));
}

// Runs `checks`, a self-checking design of `tests/coalesced_comb_updates`,
// built with the option and with `options`.
void ExpectCoalescedChecksPass(
    std::string_view checks, const std::vector<std::string>& options) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = ResolveDeclaredInput(
      std::format("tests/coalesced_comb_updates/{}", checks));
  const std::string store = "--cache-dir=" + (*tmp_or / "store").string();

  std::vector<std::string> arguments{
      "run",   "--backend", backend,     store, "--coalesce-comb-updates",
      "--top", "Top",       src.string()};
  std::ranges::copy(options, std::back_inserter(arguments));
  const auto ran = RunChildProcess(lyra, arguments);
  EXPECT_THAT(ran, ExitedWithCode(0)) << backend << ": " << ran.stderr_text;
  EXPECT_NE(ran.stdout_text.find("All checks passed"), std::string::npos)
      << backend << ": " << ran.stdout_text;
}

// What a design built with the option does.
TEST(LyraCoalescedCombUpdates, AReaderIsToldTheNetChange) {
  ExpectCoalescedChecksPass("main.sv", {});
}

// It answers the same whether or not a run that cannot matter is left out.
TEST(LyraCoalescedCombUpdates, AProcessLeftOutAnswersAsOneThatIsNot) {
  const std::string foreign =
      ResolveDeclaredInput("tests/coalesced_comb_updates/written_within.c")
          .string();
  for (const std::string hints :
       {"--process-hints=+Demanded", "--process-hints=-Demanded"}) {
    SCOPED_TRACE(hints);
    ExpectCoalescedChecksPass("idle_runs.sv", {hints});
    ExpectCoalescedChecksPass(
        "written_within.sv", {hints, "--dpi-link", foreign});
  }
}

// What two hundred more changes of a clock add to the run of a design of so
// many gates of each kind, all shut: nothing but the clock's own runs, however
// many gates there are. The gates are a latch and what it gates, a gate giving
// a variable of its own, one giving a bit of a vector the others give too, and
// one giving a default that then stands.
TEST(LyraCoalescedCombUpdates, AShutGateIsNotRunByItsClock) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto dir = *tmp_or;
  const auto added_by_changes = [&](int gates, std::string_view hints) {
    const auto runs_over = [&](int changes) {
      const std::string name = std::format("gates{}_{}", gates, changes);
      WriteFile(
          dir / (name + ".sv"),
          std::format(
              "module Test;\n"
              "  localparam N = {};\n"
              "  logic clk = 0;\n"
              "  logic en[N], latched[N], own[N], defaulted[N];\n"
              "  logic [N-1:0] shared;\n"
              "  initial foreach (en[i]) en[i] = 0;\n"
              "  for (genvar i = 0; i < N; i++) begin : g\n"
              "    logic held;\n"
              "    always_latch if (!clk) held = en[i];\n"
              "    always_comb latched[i] = clk & held;\n"
              "    always_comb own[i] = clk & en[i];\n"
              "    always_comb shared[i] = clk & en[i];\n"
              "    always_comb begin\n"
              "      defaulted[i] = 0;\n"
              "      if (en[i]) defaulted[i] = clk;\n"
              "    end\n"
              "  end\n"
              "  initial begin\n"
              "    repeat ({}) #1 clk = ~clk;\n"
              "    en[0] = 1;\n"
              "    repeat (2) begin\n"
              "      #1 clk = ~clk;\n"
              "      #1 if (own[0] !== clk || shared[0] !== clk ||\n"
              "             defaulted[0] !== clk || own[1] !== 0) $fatal(1);\n"
              "    end\n"
              "  end\n"
              "endmodule\n",
              gates, changes));
      const std::filesystem::path stats_file = dir / (name + ".json");
      const auto ran = RunLyraFrom(
          lyra, dir,
          std::format(
              "run --backend {} --cache-dir store --coalesce-comb-updates "
              "--runtime-statistics {} --top Test {}.sv -- +lyra+stats={}",
              backend, hints, name, stats_file.string()));
      EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
      return ReadJson(stats_file)["work"].value("Active executions run", -1);
    };
    return runs_over(400) - runs_over(200);
  };
  EXPECT_EQ(added_by_changes(4, "--process-hints=+Demanded"), 200);
  EXPECT_EQ(added_by_changes(16, "--process-hints=+Demanded"), 200);
  EXPECT_EQ(
      added_by_changes(4, "--process-hints=-Demanded"), 200 * (1 + (5 * 4)));
}

// A build whose every input answers as it did for an earlier build on the same
// command line reads no design: it hits the cache and links what that build
// cached, and says so in its statistics, which still say how wide it was asked
// to build. Whatever the earlier build read answering otherwise -- a source's
// bytes, a file it included, a file an include search now finds first, a file
// now gone -- has it read the design again, and its statistics name the first
// question that answered otherwise. Bytes written again unchanged are no
// change, nor is a file the build never reached, and inputs answering as those
// of any earlier build, not only the last, hit what that one cached. A build
// told to verify the cache reads the design whatever was cached. Whatever each
// build cached or hit is what building everything again makes.
TEST(LyraBuild, ABuildWhoseInputsAnswerAsBeforeReadsNoDesign) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto dir = *tmp_or;
  std::filesystem::create_directories(dir / "first");
  std::filesystem::create_directories(dir / "second");
  const auto write_design = [&](std::string_view said) {
    WriteFile(
        dir / "design.sv", std::format(
                               "`include \"value.svh\"\n"
                               "module Test;\n"
                               "  initial $display(\"{}=%0d\", `VALUE);\n"
                               "endmodule\n",
                               said));
  };
  const auto write_value = [&](std::string_view searched, int value) {
    WriteFile(
        dir / searched / "value.svh", std::format("`define VALUE {}\n", value));
  };
  struct Built {
    std::string printed;
    nlohmann::json design_cache = nlohmann::json::object();
    std::size_t bodies = 0;
    std::size_t width = 0;
  };
  const auto build = [&](std::string_view after) {
    const std::string args = std::format(
        "--backend {} --cache-dir store --stats-file stats.json -I first -I "
        "second --top Test design.sv",
        backend);
    const auto run = RunLyraFrom(lyra, dir, "run " + args);
    EXPECT_THAT(run, ExitedWithCode(0))
        << backend << " " << after << ": " << run.stderr_text;
    const nlohmann::json stats = ReadJson(dir / "stats.json");
    const auto verified = RunLyraFrom(lyra, dir, "run --verify-cache " + args);
    EXPECT_THAT(verified, ExitedWithCode(0))
        << backend << " " << after << ": " << verified.stderr_text;
    const nlohmann::json verifying = DesignCacheOf(dir / "stats.json");
    EXPECT_EQ(verifying.value("miss_reason", ""), "unconditional_execution")
        << backend << " " << after << ": " << verifying.dump();
    if (stats.is_discarded() || !stats.contains("design_cache")) {
      ADD_FAILURE() << backend << " " << after << ": no report of itself";
      return Built{};
    }
    return Built{
        .printed = run.stdout_text,
        .design_cache = stats.at("design_cache"),
        .bodies = stats.at("bodies").size(),
        .width = stats.at("width").get<std::size_t>()};
  };
  const auto expect_hit = [&](const Built& built, std::string_view printed,
                              std::string_view after) {
    EXPECT_EQ(built.design_cache.value("hit", false), true)
        << backend << " " << after << ": " << built.design_cache.dump();
    EXPECT_EQ(built.bodies, 0U) << backend << " " << after;
    EXPECT_EQ(built.width, 1U)
        << backend << " " << after << ": a build is as wide as it was asked";
    EXPECT_NE(built.printed.find(printed), std::string::npos)
        << backend << " " << after << ": " << built.printed;
  };
  // A build that read the design again, for a question naming `changed`, and
  // cached what it read.
  const auto expect_read = [&](const Built& built, std::string_view printed,
                               std::string_view changed,
                               std::string_view after) {
    EXPECT_EQ(built.design_cache.value("hit", true), false)
        << backend << " " << after << ": " << built.design_cache.dump();
    EXPECT_NE(built.bodies, 0U) << backend << " " << after;
    EXPECT_NE(built.printed.find(printed), std::string::npos)
        << backend << " " << after << ": " << built.printed;
    EXPECT_EQ(built.design_cache.value("miss_reason", ""), "digest_mismatch")
        << backend << " " << after << ": " << built.design_cache.dump();
    EXPECT_THAT(
        built.design_cache.value("changed_input", ""), HasSubstr(changed))
        << backend << " " << after << ": " << built.design_cache.dump();
    EXPECT_EQ(built.design_cache.value("stored", false), true)
        << backend << " " << after << ": " << built.design_cache.dump();
  };

  write_design("value");
  write_value("second", 1);
  const Built first = build("first");
  EXPECT_EQ(first.design_cache.value("miss_reason", ""), "not_cached")
      << backend << ": " << first.design_cache.dump();
  EXPECT_EQ(first.design_cache.value("stored", false), true)
      << backend << ": " << first.design_cache.dump();
  expect_hit(build("again"), "value=1\n", "nothing changed");
  write_design("value");
  expect_hit(build("rewritten"), "value=1\n", "the source written again");

  write_value("second", 2);
  expect_read(build("included"), "value=2\n", "value.svh", "an included edit");
  expect_hit(build("again"), "value=2\n", "nothing changed since");
  write_value("first", 3);
  expect_read(build("found first"), "value=3\n", "value.svh", "found first");
  write_value("second", 5);
  expect_hit(build("unread"), "value=3\n", "a file the search never reached");
  std::filesystem::remove(dir / "first" / "value.svh");
  expect_read(build("gone"), "value=5\n", "value.svh", "a read file gone");
  write_value("first", 3);
  expect_hit(build("as before"), "value=3\n", "an earlier build's inputs");
  write_design("said");
  expect_read(build("source"), "said=3\n", "design.sv", "a source edit");
}

// What reading a design reads is everything the project around it states: its
// declaration, a dependency's source, a file a pattern on the command line
// matches, an environment variable a command file names. Each changing has the
// next build read the design again. Foreign code is not read by reading the
// design but by the link, so an edit to it links again what was cached. A build
// asked to rebuild reads the design whatever was cached, and says it was asked.
// Whatever each build cached or hit is what building everything again makes.
TEST(LyraBuild, ABuildReadsTheDesignAgainForWhatItsProjectStates) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto root = std::filesystem::weakly_canonical(*tmp_or);
  const auto project = root / "project";
  const auto prim = root / "prim";
  WriteProjectNamingItsFiles(project, prim);
  const auto store = root / "store";
  const auto stats = root / "stats.json";
  // The design cache record of a build run from `dir` with `variable` set,
  // after checking it ran and printed `printed`.
  const auto design_cache_from =
      [&](const std::filesystem::path& dir, std::string_view variable,
          std::string_view args, std::string_view printed,
          std::string_view after) {
        std::filesystem::remove(stats);
        const auto run_with = [&](std::string_view verifying) {
          return conformance::framework::RunShellScript(
              std::format(
                  "cd '{}' && {} '{}' run{} --backend {} --cache-dir '{}' "
                  "--stats-file '{}' {}",
                  dir.string(), variable, lyra.string(), verifying, backend,
                  store.string(), stats.string(), args));
        };
        const auto run = run_with("");
        EXPECT_THAT(run, ExitedWithCode(0))
            << backend << " " << after << ": " << run.stderr_text;
        EXPECT_NE(run.stdout_text.find(printed), std::string::npos)
            << backend << " " << after << ": " << run.stdout_text;
        const nlohmann::json design_cache = DesignCacheOf(stats);
        const auto verified = run_with(" --verify-cache");
        EXPECT_THAT(verified, ExitedWithCode(0))
            << backend << " " << after << ": " << verified.stderr_text;
        return design_cache;
      };
  const auto hit_from = [&](const std::filesystem::path& dir,
                            std::string_view variable, std::string_view args,
                            std::string_view printed, std::string_view after) {
    return design_cache_from(dir, variable, args, printed, after)
        .value("hit", false);
  };
  const auto in_project = [&](std::string_view args, std::string_view printed,
                              std::string_view after) {
    return hit_from(project, "", args, printed, after);
  };

  EXPECT_FALSE(in_project("", "c/model.c\n", "first"));
  EXPECT_TRUE(in_project("", "c/model.c\n", "unchanged"));
  WriteFile(
      project / "c" / "model.c",
      "#include <stdio.h>\n"
      "void model(void) {\n"
      "  printf(\"foreign edited\\n\");\n"
      "  fflush(stdout);\n"
      "}\n");
  EXPECT_TRUE(in_project("", "foreign edited\n", "foreign code"));
  WriteFile(
      prim / "rtl" / "stage.sv",
      "module stage;\n  initial $info(\"stage edited\");\nendmodule\n");
  EXPECT_FALSE(in_project("", "foreign edited\n", "a dependency"));
  std::ofstream(project / "lyra.toml", std::ios::app) << "\n";
  EXPECT_FALSE(in_project("", "foreign edited\n", "the declaration"));
  EXPECT_TRUE(in_project("", "foreign edited\n", "unchanged since"));
  const nlohmann::json rebuilt = design_cache_from(
      project, "", "--rebuild", "foreign edited\n", "--rebuild");
  EXPECT_EQ(rebuilt.value("hit", true), false) << backend << rebuilt.dump();
  EXPECT_EQ(rebuilt.value("miss_reason", ""), "unconditional_execution")
      << backend << rebuilt.dump();

  const auto named = root / "named";
  WriteFile(
      named / "src" / "test.sv",
      "module Test;\n  initial $display(\"value=%0d\", `VALUE);\nendmodule\n");
  WriteFile(named / "values.f", "+define+VALUE=${LYRA_TEST_VALUE}\n");
  const auto on_the_line = [&](int value, std::string_view after) {
    return hit_from(
        named, std::format("LYRA_TEST_VALUE={}", value),
        "--top Test -f values.f 'src/*.sv'", std::format("value={}\n", value),
        after);
  };
  EXPECT_FALSE(on_the_line(1, "named first"));
  EXPECT_TRUE(on_the_line(1, "named again"));
  EXPECT_FALSE(on_the_line(2, "the variable changed"));
  WriteFile(named / "src" / "other.sv", "module Other;\nendmodule\n");
  EXPECT_FALSE(on_the_line(2, "the pattern matches another file"));
  EXPECT_TRUE(on_the_line(2, "named unchanged"));
}

// A build hitting what an earlier one cached shows what that build showed while
// reading the design and counts its warnings in the closing count. A build
// that failed stored nothing, and says so, so the next reads the design again
// and fails the same way.
TEST(LyraBuild, ABuildHittingTheCacheShowsWhatItsReadingShowed) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "warns.sv",
      "module Leaf(input uwire a);\n"
      "endmodule\n"
      "module Test;\n"
      "  wire w = 1'b1;\n"
      "  Leaf leaf(w);\n"
      "  initial while (0);\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "fails.sv",
      "module Leaf (inout wire [3:0] p);\n"
      "endmodule\n"
      "module Test;\n"
      "  wire [7:0] q;\n"
      "  Leaf leaf (.p(q));\n"
      "endmodule\n");
  const auto build = [&](std::string_view source) {
    std::filesystem::remove(*tmp_or / "stats.json");
    return RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --cache-dir store --no-color --stats-file "
            "stats.json --top Test {}",
            backend, source));
  };
  const auto design_cache = [&] {
    return DesignCacheOf(*tmp_or / "stats.json");
  };
  const auto hit = [&] { return design_cache().value("hit", false); };
  for (const std::string_view attempt : {"first", "again"}) {
    const auto warned = build("warns.sv");
    EXPECT_THAT(warned, ExitedWithCode(0))
        << backend << " " << attempt << ": " << warned.stderr_text;
    EXPECT_NE(
        warned.stderr_text.find(
            "warns.sv:5:13: warning: port 'a' connects a 'uwire' net"),
        std::string::npos)
        << backend << " " << attempt << ": " << warned.stderr_text;
    EXPECT_NE(
        warned.stderr_text.find(
            "warns.sv:6:20: warning: while loop has empty body"),
        std::string::npos)
        << backend << " " << attempt << ": " << warned.stderr_text;
    EXPECT_NE(
        warned.stderr_text.find("2 warnings generated.\n"), std::string::npos)
        << backend << " " << attempt << ": " << warned.stderr_text;
    EXPECT_EQ(hit(), attempt == "again") << backend << " " << attempt;
  }
  for (const std::string_view attempt : {"first", "again"}) {
    const auto failed = build("fails.sv");
    EXPECT_THAT(failed, ExitedWithCode(Ne(0)))
        << backend << " " << attempt << ": " << failed.stderr_text;
    EXPECT_NE(
        failed.stderr_text.find(
            "fails.sv:5:17: error: an inout port connected to a net of a "
            "different width is not yet supported"),
        std::string::npos)
        << backend << " " << attempt << ": " << failed.stderr_text;
    const nlohmann::json cache = design_cache();
    EXPECT_EQ(cache.value("hit", true), false) << backend << " " << attempt;
    EXPECT_EQ(cache.value("stored", true), false)
        << backend << " " << attempt << ": " << cache.dump();
    EXPECT_EQ(cache.value("not_stored_reason", ""), "build_failed")
        << backend << " " << attempt << ": " << cache.dump();
  }
}

// `lyra run` leaves nobody holding the program it made, so the cache keeps it
// for the next run, which links nothing; `lyra build` hands the program to the
// person who asked, and the cache keeps only what it was linked from. Either
// way the program is the same one.
TEST(LyraBuild, OnlyAProgramThatWasRunIsKeptInTheCache) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteTrivialSource(*tmp_or / "design.sv");
  // Whether `command` linked the program, by its own account of its stages.
  const auto links_to = [&](std::string_view command) {
    const auto done = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "{} --backend {} --cache-dir store --stats-file stats.json "
            "design.sv",
            command, backend));
    EXPECT_THAT(done, ExitedWithCode(0))
        << backend << " " << command << ": " << done.stderr_text;
    const nlohmann::json stats = ReadJson(*tmp_or / "stats.json");
    return std::ranges::any_of(
        stats.value("stages", nlohmann::json::array()),
        [](const nlohmann::json& stage) {
          return stage.value("name", "") == "link";
        });
  };
  const auto keeps_the_program = [&] {
    const std::string program = ReadWholeFile(*tmp_or / "program");
    EXPECT_FALSE(program.empty()) << backend;
    return std::ranges::any_of(
        std::filesystem::directory_iterator(*tmp_or / "store" / "cas"),
        [&](const std::filesystem::directory_entry& kept) {
          return kept.file_size() == program.size() &&
                 ReadWholeFile(kept.path()) == program;
        });
  };

  EXPECT_TRUE(links_to("build -o program")) << backend;
  EXPECT_FALSE(keeps_the_program()) << backend;
  EXPECT_TRUE(links_to("run")) << backend;
  EXPECT_TRUE(keeps_the_program()) << backend;
  EXPECT_FALSE(links_to("run")) << backend;
}

// What a build makes names a source by its path from the directory of the
// manifest declaring the design, and a source outside that directory by its
// absolute path, as Cargo hands rustc its workspace's files: a report, the
// name `__FILE__` gives (LRM 20.10, 22.13) and foreign code's own `__FILE__`
// alike, while a line directive's name stays as it was written. So the same
// design built from another directory of the project, or from outside it,
// reads the design again but performs no step past it anew. A manifest linked
// from elsewhere declares its paths from where the link is.
TEST(LyraBuild, ADesignIsKeptWhereverItIsBuiltFrom) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto root = std::filesystem::weakly_canonical(*tmp_or);
  const auto project = root / "project";
  const auto prim = root / "prim";
  WriteProjectNamingItsFiles(project, prim);
  const std::string stage_report =
      std::format("{}:2:11: info: stage", (prim / "rtl" / "stage.sv").string());

  const auto store = root / "store";
  const std::string common =
      std::format("run --backend {} --cache-dir '{}'", backend, store.string());
  // Each build here goes by a name of its own, by where it runs or what its
  // command line says, so each keeps a record of the whole build beside the
  // steps every one of them shares.
  std::optional<std::size_t> steps;
  std::size_t builds = 0;
  const std::array<std::pair<std::filesystem::path, std::string>, 3> from = {
      {{project, common},
       {project / "rtl", common},
       {root, std::format("{} --config project/lyra.toml", common)}}};
  for (const auto& [dir, command] : from) {
    const auto run = RunLyraFrom(lyra, dir, command);
    ASSERT_THAT(run, ExitedWithCode(0))
        << backend << " from " << dir.string() << ": " << run.stderr_text;
    EXPECT_NE(
        run.stdout_text.find("rtl/top.sv include/where.svh 4\n"),
        std::string::npos)
        << backend << " from " << dir.string() << ": " << run.stdout_text;
    EXPECT_NE(run.stdout_text.find("c/model.c\n"), std::string::npos)
        << backend << " from " << dir.string() << ": " << run.stdout_text;
    EXPECT_NE(
        run.stderr_text.find("rtl/top.sv:11:5: info: top"), std::string::npos)
        << backend << " from " << dir.string() << ": " << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find("gen.sv:40:5: info: generated"), std::string::npos)
        << backend << " from " << dir.string() << ": " << run.stderr_text;
    EXPECT_NE(run.stderr_text.find(stage_report), std::string::npos)
        << backend << " from " << dir.string() << ": " << run.stderr_text;
    ++builds;
    if (!steps) {
      steps = CachedActions(store) - 1;
    }
    EXPECT_EQ(CachedActions(store), *steps + builds)
        << backend << " from " << dir.string()
        << " performed a step anew for a design that did not change";
  }

  const auto linked = root / "linked";
  std::filesystem::copy(
      project, linked, std::filesystem::copy_options::recursive);
  std::filesystem::remove(linked / "lyra.toml");
  std::filesystem::create_directories(root / "templates");
  std::filesystem::copy_file(
      project / "lyra.toml", root / "templates" / "lyra.toml");
  std::filesystem::create_symlink(
      std::filesystem::path("..") / "templates" / "lyra.toml",
      linked / "lyra.toml");
  const auto from_link = RunLyraFrom(
      lyra, linked,
      std::format(
          "run --backend {} --cache-dir '{}'", backend, store.string()));
  ASSERT_THAT(from_link, ExitedWithCode(0)) << from_link.stderr_text;
  EXPECT_NE(
      from_link.stdout_text.find("rtl/top.sv include/where.svh 4\n"),
      std::string::npos)
      << from_link.stdout_text;
}

// A build lowers a body past HIR only where what that lowering reads differs
// from what an earlier build kept: the HIR the body is lowered from and what
// the build asks of it. Text moved above the code changes neither, and the
// program then still reports where its statements now are; a program built for
// a debugger reads where every piece lies, so there every body whose text moved
// is lowered again. A setting no code of the path follows is no reason either:
// the text the source backend writes does not follow the optimization level,
// which the code generator's output does. An edit to one body makes nothing
// for any other. A lowering that refused leaves nothing kept, so the next
// build refuses again.
TEST(LyraBuild, ABodyIsLoweredAgainOnlyWhereWhatItsLoweringReadsChanged) {
  const std::string& backend = ThePathName();
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  constexpr std::string_view kDesign =
      "package P;\n"
      "  function automatic void note();\n"
      "    $info(\"package\");\n"
      "  endfunction\n"
      "endpackage\n"
      "module Leaf #(parameter int W = 1);\n"
      "  initial $info(\"leaf %0d\", W);\n"
      "endmodule\n"
      "module Test;\n"
      "  Leaf #(8) narrow ();\n"
      "  Leaf #(16) wide ();\n"
      "  initial P::note();\n"
      "endmodule\n";
  // The design moved down by `moved_by` lines, with the leaf reporting
  // `leaf_value`, which leaves what it reports alone but not its body.
  const auto write_design = [&](int moved_by,
                                std::string_view leaf_value = "W") {
    std::string design(kDesign);
    design.replace(design.find("W);"), 1, leaf_value);
    WriteFile(
        *tmp_or / "design.sv",
        std::string(static_cast<std::size_t>(moved_by), '\n') + design);
  };
  // The definitions of the bodies a run of the design lowered, one for each
  // body, after checking it ran and reported each statement where it is.
  const auto lowered_by = [&](std::string_view options, int moved_by) {
    const auto stats = *tmp_or / "stats.json";
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --cache-dir store --stats-file stats.json {} "
            "--top Test design.sv",
            backend, options));
    EXPECT_THAT(run, ExitedWithCode(0))
        << backend << " " << options << ": " << run.stderr_text;
    for (const std::string& report :
         {std::format("design.sv:{}:5: info: package", 3 + moved_by),
          std::format("design.sv:{}:11: info: leaf 8", 7 + moved_by),
          std::format("design.sv:{}:11: info: leaf 16", 7 + moved_by)}) {
      EXPECT_NE(run.stderr_text.find(report), std::string::npos)
          << backend << " " << options << ", expected " << report << ": "
          << run.stderr_text;
    }
    std::multiset<std::string> lowered;
    const nlohmann::json report = ReadJson(stats);
    if (report.is_discarded()) {
      ADD_FAILURE() << backend << " " << options << ": no report of itself";
      return lowered;
    }
    for (const nlohmann::json& body : report.at("bodies")) {
      if (body.at("lowered").get<bool>()) {
        lowered.insert(body.at("definition").get<std::string>());
      }
    }
    return lowered;
  };
  write_design(0);
  const std::multiset<std::string> every = lowered_by("", 0);
  for (const std::string_view definition : {"P", "Leaf", "Test"}) {
    EXPECT_TRUE(every.contains(std::string(definition)))
        << backend << ": the first build did not lower " << definition;
  }
  EXPECT_THAT(lowered_by("", 0), IsEmpty()) << backend << ": unchanged";
  write_design(3);
  EXPECT_THAT(lowered_by("", 3), IsEmpty()) << backend << ": text moved";

  // An edit to one body makes nothing for another: of every body but the one
  // lowered again, the record of where its pieces lie is found kept without
  // being made, and so is the program's entry, so the modules made are that
  // body's code and record and the design root's code.
  write_design(3, "W + 0");
  const std::multiset<std::string> edited = lowered_by("", 3);
  EXPECT_THAT(edited, AllOf(Not(IsEmpty()), Each(Eq("Leaf"))))
      << backend << ": one body edited";
  if (backend == "llvm") {
    EXPECT_EQ(
        ReadJson(*tmp_or / "stats.json")["work"]["llvm.modules"],
        (2 * edited.size()) + 1)
        << backend << ": modules made after one body was edited";
  }
  write_design(3);
  EXPECT_THAT(lowered_by("", 3), IsEmpty()) << backend << ": the edit undone";

  EXPECT_EQ(lowered_by("-g", 3), every) << backend << ": lines asked for";
  EXPECT_THAT(lowered_by("-g", 3), IsEmpty())
      << backend << ": lines asked for again";
  // The built-in package's text lies in no file of the design, so moving the
  // design's text moves none of its lines.
  std::multiset<std::string> in_the_moved_file = every;
  in_the_moved_file.erase("std");
  write_design(0);
  EXPECT_EQ(lowered_by("-g", 0), in_the_moved_file)
      << backend << ": text moved under lines";

  EXPECT_EQ(lowered_by("--process-hints=-Writes", 0), every)
      << backend << ": a hint left unstated";
  EXPECT_EQ(lowered_by("--mir-enable-passes=-InstSimplify", 0), every)
      << backend << ": a rewrite skipped";
  // Above the lowest level a parameter every object agrees on is read as its
  // value, which changes what some bodies state, so only a move between two
  // levels above it asks about the level alone.
  const std::multiset<std::string> above_the_lowest = lowered_by("-O1", 0);
  const std::multiset<std::string> at_another_level = lowered_by("-O2", 0);
  if (backend == "llvm") {
    EXPECT_EQ(at_another_level, above_the_lowest)
        << backend << ": another level";
  } else {
    EXPECT_THAT(at_another_level, IsEmpty()) << backend << ": another level";
  }

  WriteFile(
      *tmp_or / "widths.sv",
      "module Leaf (inout wire [3:0] p);\n"
      "endmodule\n"
      "module Test;\n"
      "  wire [7:0] q;\n"
      "  Leaf leaf (.p(q));\n"
      "endmodule\n");
  for (const std::string_view attempt : {"first", "again"}) {
    const auto refused = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --cache-dir store --no-color --top Test "
            "widths.sv",
            backend));
    EXPECT_THAT(refused, ExitedWithCode(Ne(0)))
        << backend << " " << attempt << ": " << refused.stderr_text;
    EXPECT_NE(
        refused.stderr_text.find(
            "widths.sv:5:17: error: an inout port connected to a net of a "
            "different width is not yet supported"),
        std::string::npos)
        << backend << " " << attempt << ": " << refused.stderr_text;
  }
}

}  // namespace
