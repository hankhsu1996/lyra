// What a design costs to compile as it gets larger is a property no program it
// simulates can observe, and one no single compile shows: a compiler that
// writes a file per repetition, or declares a loop in the square of its count,
// is correct at every size and fast at a small one. So each design here states
// one thing and takes N steps of it, and is compiled at N and at twice N, both
// runs asked to report on themselves, and at a size between them, which holds
// what the later steps did to what the earlier ones did. A step that repeats
// what is stated once adds nothing to what a compile leaves behind; a step
// unlike the others adds what its own statements are worth, which the design
// says kind by kind.
//
// What is held of what a compile leaves is every kind of thing the run reports
// holding, and of what it did every kind of work it reports counting,
// whichever kinds those are: a kind the design does not name must not follow
// its size, and one it names must follow it as named. So a kind of thing the
// compiler starts to make per step is held from the day it is reported,
// without this file naming it. How deep the text a run writes nests is held the
// same way, read off the text, since a compiler reading it bounds its depth and
// no design is bounded by one, and so is how deep a unit's code nests, which
// the run reports and every consumer walking that code pays for.
//
// Everything is held by what the larger run left beyond the smaller, so what
// both leave alike -- a library every program compiles, however large --
// cancels.
//
// Everything held here is a count the run reports or a property of the text it
// wrote, so one tree gives one answer. What a run spent -- a stage's time, its
// peak -- is read off the machine running it, and a busy one moves it from one
// run of a tree to the next, so it is no part of this test.
//
// A design that speaks of what its program holds as it runs is also run, built
// to count its run: such a program counts every block it takes and gives back,
// as the C library measures it, so what it held after the reactions were
// ranked, and the most it held while ranking and at any other moment, are
// counts too. Each is held under a number of bytes a step, which is what a
// bound on memory says.
//
// How many records of each kind the build holds as the design root starts,
// once every unit is lowered, is a count the run reports too, and is held as
// every other kind is. A record the build starts to hold per step shows from
// the day it is counted.

#include <algorithm>
#include <array>
#include <charconv>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <filesystem>
#include <format>
#include <fstream>
#include <gtest/gtest.h>
#include <ios>
#include <iterator>
#include <map>
#include <memory>
#include <nlohmann/json.hpp>
#include <optional>
#include <ostream>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <variant>
#include <vector>

#include "conformance/framework/process.hpp"
#include "lyra/base/overloaded.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/emitted_nesting.hpp"
#include "tests/framework/held_record.hpp"
#include "tools/cpp/runfiles/runfiles.h"

using bazel::tools::cpp::runfiles::Runfiles;
using conformance::framework::ExitCodeOf;
using conformance::framework::MakeScratchDir;
using conformance::framework::RunChildProcess;
using lyra::test::HoldToRecord;
using lyra::test::LoadByName;
using lyra::test::ReadJson;

namespace {

// How a design is compiled: by the C++ backend as far as its emitted project,
// or by the execution backend.
enum class Path : std::uint8_t {
  kCpp,
  kLlvm,
};

constexpr std::array<Path, 2> kPaths = {Path::kCpp, Path::kLlvm};

auto NameOf(Path path) -> std::string_view {
  switch (path) {
    case Path::kCpp:
      return "cpp";
    case Path::kLlvm:
      return "llvm";
  }
  std::unreachable();
}

// A step adds this many of a kind, which the source shows: one procedure
// written is one callable.
struct ThisMany {
  std::uint64_t count = 0;
};

// A step adds to a kind by an amount nobody can read off the source, as the
// bytes a unit leaves follow how much its bodies say.
struct SomeAmount {};

// A step adds to a kind no more than this many, as a program holds no more
// than a bound's bytes for each process it runs.
struct AtMost {
  std::uint64_t count = 0;
};

using Added = std::variant<ThisMany, SomeAmount, AtMost>;

// What one more step of a design's size adds, by kind.
using Adds = std::map<std::string, Added>;

// What a design's size counts: one more of what it repeats, or one more bit of
// a width. The least a step can leave in a file is a byte of the first and a
// bit of the second, and a file may also carry the size it was compiled at --
// a bound, an index -- in a few bytes whatever the size is. So the bytes a run
// leaves beyond the smaller run are held under one such least amount a step,
// which a file carrying its size stays under and anything made per step does
// not.
enum class Counted : std::uint8_t {
  kRepetitions,
  kBits,
};

// How a design's program is built. What a body keeps on its frame is what a
// compiler that optimizes leaves there, since one that does not shares no
// storage between values that are never in use at once.
enum class Built : std::uint8_t {
  kUnoptimized,
  kOptimized,
};

struct GrowthCase {
  std::string name;
  std::filesystem::path design;
  std::uint64_t size = 0;
  Counted counted = Counted::kRepetitions;
  Built built = Built::kUnoptimized;
  // What the design's own file says a step adds, along each path. A kind it
  // does not name is one a step adds none of.
  std::map<Path, Adds> each_adds;
  // How the larger run is recorded as departing from that today, along every
  // path.
  std::map<Path, std::set<std::string>> recorded;
};

// The kinds a run is read for beyond the ones it reports holding.
constexpr std::string_view kBodies = "bodies";
constexpr std::string_view kFiles = "files";
constexpr std::string_view kBytes = "bytes";
// How deep the text a run writes nests at the deepest, over every file, which
// a compiler reading the text bounds and a design does not.
constexpr std::string_view kDeepestNesting = "deepest nesting";
// How deep one form of a unit nests at the deepest, over every unit.
constexpr std::string_view kNestingDepth = "nesting depth";
// The form of what a design's program holds as it runs, which only a design
// that speaks of it is run for.
constexpr std::string_view kHeld = "held";
// The records the build holds as the design root starts, by kind.
constexpr std::string_view kDesignRoot = "design root";

// What one compile left behind and did, as the run itself recorded it: how
// many of each kind of thing its bodies left and hold, taken together, and how
// often each kind of work ran. Two runs at two sizes need not name their
// bodies alike, so only the whole of each can be held to the other. A kind a
// body holds in one of its forms is named `form.kind`.
using Reading = std::map<std::string, std::uint64_t>;

// The command compiling `design` at `size` into `dir`, building a program as
// `built` says and one that counts its run where `runs`.
auto CommandFor(
    Path path, Built built, const std::filesystem::path& design,
    std::uint64_t size, const std::filesystem::path& dir, bool runs)
    -> std::vector<std::string> {
  std::vector<std::string> command;
  switch (path) {
    case Path::kCpp:
      command = {"emit", "cpp", "-o", (dir / "project").string()};
      break;
    case Path::kLlvm:
      command = {
          "build",
          "--backend",
          "llvm",
          "-o",
          (dir / "program").string(),
          "--cache-dir",
          (dir / "cache").string()};
      switch (built) {
        case Built::kUnoptimized:
          break;
        case Built::kOptimized:
          command.emplace_back("-O2");
          break;
      }
      if (runs) {
        command.emplace_back("--runtime-statistics");
      }
      break;
  }
  const std::vector<std::string> common = {
      "--top",
      "Top",
      std::format("-GN={}", size),
      "--stats-file",
      (dir / "stats.json").string(),
      design.string()};
  command.insert(command.end(), common.begin(), common.end());
  return command;
}

// A design's text at `size`. A count the source writes out -- the members of a
// structure, the operands of a chain, the arguments of a call -- is no
// parameter the language can generate from, so the harness writes it: each
// `[[piece|separator]]` is the piece written `size` times, joined by the
// separator, which is what follows the last `|` and may be empty, with `{i}` in
// the piece each step's index from zero; and `{last}` anywhere is the last
// step's index.
auto TextAt(std::string_view text, std::uint64_t size) -> std::string {
  std::string out;
  while (true) {
    const std::size_t open = text.find("[[");
    out += text.substr(0, open);
    if (open == std::string_view::npos) {
      break;
    }
    const std::size_t close = text.find("]]", open);
    const std::string_view inner = text.substr(open + 2, close - open - 2);
    const std::size_t bar = inner.rfind('|');
    const std::string_view piece = inner.substr(0, bar);
    const std::string_view separator = bar == std::string_view::npos
                                           ? std::string_view{}
                                           : inner.substr(bar + 1);
    for (std::uint64_t step = 0; step < size; ++step) {
      if (step > 0) {
        out += separator;
      }
      std::string_view rest = piece;
      for (std::size_t at = rest.find("{i}"); at != std::string_view::npos;
           at = rest.find("{i}")) {
        out += rest.substr(0, at);
        out += std::to_string(step);
        rest = rest.substr(at + 3);
      }
      out += rest;
    }
    text = text.substr(close + 2);
  }
  const std::string last = std::to_string(size - 1);
  for (std::size_t at = out.find("{last}"); at != std::string::npos;
       at = out.find("{last}", at + last.size())) {
    out.replace(at, 6, last);
  }
  return out;
}

// `design` written at `size` to `path`, which a run then compiles.
auto WrittenAt(
    const std::filesystem::path& design, std::uint64_t size,
    const std::filesystem::path& path) -> std::filesystem::path {
  std::ifstream source(design);
  const std::string text{
      std::istreambuf_iterator<char>(source), std::istreambuf_iterator<char>()};
  std::ofstream(path) << TextAt(text, size);
  return path;
}

auto Joined(const std::vector<std::string>& command) -> std::string {
  std::string out = "lyra";
  for (const std::string& word : command) {
    out += ' ';
    out += word;
  }
  return out;
}

// What one compile left behind and did: its reading, the bytes of each file it
// wrote, by the file's name, which a report shows to say where bytes went, and
// which kinds of its reading are work it did.
struct Left {
  Reading reading;
  std::map<std::string, std::uint64_t> file_bytes;
  std::set<std::string> work;
};

// What the program built into `dir` held as it ran, each as `held.<what>`, read
// off the statistics it writes.
auto RunProgram(const std::filesystem::path& dir, Reading& reading)
    -> std::expected<void, std::string> {
  const std::filesystem::path program = dir / "program";
  const std::vector<std::string> args = {
      std::format("+lyra+stats={}", (dir / "run.json").string())};
  const auto ran = RunChildProcess(program, args, std::nullopt, dir);
  if (ExitCodeOf(ran) != 0) {
    return std::unexpected(
        std::format(
            "{} {} did not run to its end:\n{}{}", program.string(), args[0],
            ran.stdout_text, ran.stderr_text));
  }
  const nlohmann::json stats = ReadJson(dir / "run.json");
  if (stats.is_discarded()) {
    return std::unexpected(
        std::format("{} wrote no statistics of its run", program.string()));
  }
  for (const auto& [what, bytes] : stats.at("held").items()) {
    reading[std::format("{}.{}", kHeld, what)] = bytes.get<std::uint64_t>();
  }
  return {};
}

// What a compile left behind and did, and where `runs`, what the program it
// built held as it ran.
auto Compile(
    const std::filesystem::path& lyra, const std::vector<std::string>& command,
    const std::filesystem::path& dir, bool runs)
    -> std::expected<Left, std::string> {
  std::filesystem::remove_all(dir);
  std::filesystem::create_directories(dir);
  const auto ran = RunChildProcess(lyra, command);
  if (ExitCodeOf(ran) != 0) {
    return std::unexpected(
        std::format(
            "{} did not compile:\n{}{}", Joined(command), ran.stdout_text,
            ran.stderr_text));
  }
  const nlohmann::json stats = ReadJson(dir / "stats.json");
  if (stats.is_discarded()) {
    return std::unexpected(
        std::format("{} wrote no report of itself", Joined(command)));
  }

  Left left;
  Reading& reading = left.reading;
  for (const nlohmann::json& unit : stats.at("bodies")) {
    reading[std::string(kBodies)] += 1;
    for (const nlohmann::json& artifact : unit.at("artifacts")) {
      const auto bytes = artifact.at("bytes").get<std::uint64_t>();
      reading[std::string(kFiles)] += 1;
      reading[std::string(kBytes)] += bytes;
      left.file_bytes[artifact.at("name").get<std::string>()] = bytes;
      // What the unit wrote as text lies where the run wrote its project; a
      // path that writes none leaves nothing to read there.
      std::ifstream text_file(
          dir / "project" / artifact.at("name").get<std::string>(),
          std::ios::binary);
      if (!text_file) {
        continue;
      }
      const std::string text{
          std::istreambuf_iterator<char>(text_file),
          std::istreambuf_iterator<char>()};
      std::uint64_t& deepest = reading[std::string(kDeepestNesting)];
      deepest = std::max<std::uint64_t>(
          deepest, lyra::test::DeepestNesting(text).depth);
    }
    for (const auto& [form, held] : unit.at("counts").items()) {
      for (const auto& [kind, count] : held.items()) {
        reading[std::format("{}.{}", form, kind)] += count.get<std::uint64_t>();
      }
    }
    // How deep a unit nests is no count, so what the run left is the deepest
    // over every unit, as for the text it wrote.
    for (const auto& [form, depth] : unit.at("nesting_depth").items()) {
      std::uint64_t& deepest =
          reading[std::format("{}.{}", form, kNestingDepth)];
      deepest = std::max<std::uint64_t>(deepest, depth.get<std::uint64_t>());
    }
  }
  for (const auto& [kind, count] : stats.at("work").items()) {
    reading[kind] += count.get<std::uint64_t>();
    left.work.insert(kind);
  }
  for (const auto& [kind, count] : stats.at("design_root_start").items()) {
    reading[std::format("{}.{}", kDesignRoot, kind)] =
        count.get<std::uint64_t>();
  }
  if (runs) {
    if (auto run = RunProgram(dir, reading); !run.has_value()) {
      return std::unexpected(run.error());
    }
  }
  return left;
}

// The files of `left` that `other` has none of at that name and size, with
// their bytes. A unit's name carries the size, so a unit specialized on it
// differs by name whether or not its bytes moved.
auto FilesNotAlike(
    const std::map<std::string, std::uint64_t>& left,
    const std::map<std::string, std::uint64_t>& other) -> std::string {
  std::string out;
  for (const auto& [name, bytes] : left) {
    const auto found = other.find(name);
    if (found == other.end() || found->second != bytes) {
      out += std::format(" {} {}", name, bytes);
    }
  }
  return out;
}

// What departed, in the words a record names it by, each with the numbers that
// show it.
using Departed = std::map<std::string, std::string>;

// The form a kind is held in, which is what stands before the dot of its name,
// and nothing for a kind of the run as a whole.
auto FormOf(std::string_view kind) -> std::string_view {
  const std::size_t dot = kind.find('.');
  return dot == std::string_view::npos ? std::string_view{}
                                       : kind.substr(0, dot);
}

// The least one step can leave in a file: its name, and how many steps each
// leaving it leave one byte between them.
struct Least {
  std::string_view name;
  std::uint64_t steps_per_byte = 1;
};

auto LeastAStepLeaves(Counted counted) -> Least {
  switch (counted) {
    case Counted::kRepetitions:
      return Least{.name = "byte", .steps_per_byte = 1};
    case Counted::kBits:
      return Least{.name = "bit", .steps_per_byte = 8};
  }
  std::unreachable();
}

auto LeftOf(const Reading& reading, const std::string& kind) -> std::uint64_t {
  const auto found = reading.find(kind);
  return found == reading.end() ? 0 : found->second;
}

// The size between N and twice N a third run is compiled at, so that what the
// later steps add can be held to what the earlier ones did.
auto MiddleSizeOf(std::uint64_t size) -> std::uint64_t {
  return size + (size / 2);
}

// Whether the steps from the middle size to twice `size` each did more of some
// work than the steps from `size` to the middle, given what the three runs
// counted. Each side is what its steps did times how many the other side took,
// so no division rounds a step away.
auto LaterStepsDoMore(
    std::uint64_t size, std::uint64_t at_size, std::uint64_t at_middle,
    std::uint64_t at_twice) -> bool {
  const auto earlier_steps =
      static_cast<std::int64_t>(MiddleSizeOf(size) - size);
  const auto later_steps =
      static_cast<std::int64_t>((2 * size) - MiddleSizeOf(size));
  const std::int64_t earlier =
      static_cast<std::int64_t>(at_middle) - static_cast<std::int64_t>(at_size);
  const std::int64_t later = static_cast<std::int64_t>(at_twice) -
                             static_cast<std::int64_t>(at_middle);
  return later * earlier_steps > earlier * later_steps;
}

// Where what the larger run left departs from what the design says its extra
// steps add. The difference of two runs holds nothing that does not follow the
// size.
//
// A kind is held both ways. One the design names and that did not follow the
// size as named is a departure as much as one it does not name that did: a
// statement nothing answers to would otherwise stand after the compiler
// stopped making, or stopped reporting, what it speaks of.
//
// Work said to grow by some amount grows by the same amount each step, since
// what a compile does follows the size and never its square: the steps from
// the middle size to twice the size add, each, no more work than the steps from
// the size to the middle did. That holds to the count however much work every
// size does alike, where a ratio of two runs misses a square that work shared
// by every size outweighs. What a compile leaves need not hold to it, since a
// value past a width can take another shape for every step at once.
auto DepartedInWhatWasLeft(
    const GrowthCase& growth, Path path, const Reading& small,
    const Reading& middle, const Reading& large,
    const std::set<std::string>& work) -> Departed {
  const Adds& each_adds = growth.each_adds.at(path);
  std::set<std::string> kinds;
  for (const auto& [kind, count] : small) {
    kinds.insert(kind);
  }
  for (const auto& [kind, count] : large) {
    kinds.insert(kind);
  }
  // A design speaks of every form a unit may pass through, and a path takes a
  // unit through some of them, so what is said of a form this run never
  // reported is said of another path.
  std::set<std::string_view> forms;
  for (const std::string& kind : kinds) {
    forms.insert(FormOf(kind));
  }
  for (const auto& [kind, added] : each_adds) {
    if (forms.contains(FormOf(kind))) {
      kinds.insert(kind);
    }
  }

  Departed departed;
  for (const std::string& kind : kinds) {
    const std::uint64_t before = LeftOf(small, kind);
    const std::uint64_t after = LeftOf(large, kind);
    const auto said = each_adds.find(kind);
    if (said == each_adds.end()) {
      const bool followed =
          kind == kBytes
              ? after > before &&
                    (after - before) *
                            LeastAStepLeaves(growth.counted).steps_per_byte >=
                        growth.size
              : after > before;
      if (followed) {
        departed[kind] = std::format("{} -> {}", before, after);
      }
      continue;
    }
    std::visit(
        lyra::Overloaded{
            [&](const ThisMany& many) {
              const std::uint64_t expected =
                  before + (many.count * growth.size);
              if (after != expected) {
                departed[kind] = std::format(
                    "{} -> {}, where {} a step makes it {}", before, after,
                    many.count, expected);
              }
            },
            [&](const AtMost& most) {
              const std::uint64_t allowed = before + (most.count * growth.size);
              if (after > allowed) {
                departed[kind] = std::format(
                    "{} -> {}, {:.2f} a step, where at most {} a step makes it "
                    "at most {}",
                    before, after,
                    (static_cast<double>(after) - static_cast<double>(before)) /
                        static_cast<double>(growth.size),
                    most.count, allowed);
              }
            },
            [&](const SomeAmount&) {
              if (after <= before) {
                departed[kind] = std::format(
                    "{} -> {}, where a step is said to add", before, after);
              } else if (
                  work.contains(kind) &&
                  LaterStepsDoMore(
                      growth.size, before, LeftOf(middle, kind), after)) {
                departed[kind] = std::format(
                    "{} -> {} -> {} at N={}, {}, {}, a later step doing more "
                    "work than an earlier one",
                    before, LeftOf(middle, kind), after, growth.size,
                    MiddleSizeOf(growth.size), 2 * growth.size);
              }
            }},
        said->second);
  }
  return departed;
}

// Holds one design along one path to what is recorded for it. Nothing where
// it holds; otherwise what differs, with the numbers and the two commands
// that show it.
auto CheckGrowth(
    const std::filesystem::path& lyra, const GrowthCase& growth, Path path)
    -> std::optional<std::string> {
  auto scratch = MakeScratchDir();
  if (!scratch.has_value()) {
    return scratch.error();
  }
  // Only the execution backend's path builds a program to run.
  const bool runs =
      path == Path::kLlvm &&
      std::ranges::any_of(growth.each_adds.at(path), [](const auto& said) {
        return FormOf(said.first) == kHeld;
      });
  const std::vector<std::string> small_command = CommandFor(
      path, growth.built,
      WrittenAt(growth.design, growth.size, *scratch / "small.sv"), growth.size,
      *scratch / "small", runs);
  const std::uint64_t middle_size = MiddleSizeOf(growth.size);
  const std::vector<std::string> middle_command = CommandFor(
      path, growth.built,
      WrittenAt(growth.design, middle_size, *scratch / "middle.sv"),
      middle_size, *scratch / "middle", runs);
  const std::vector<std::string> large_command = CommandFor(
      path, growth.built,
      WrittenAt(growth.design, 2 * growth.size, *scratch / "large.sv"),
      2 * growth.size, *scratch / "large", runs);

  auto small = Compile(lyra, small_command, *scratch / "small", runs);
  if (!small.has_value()) {
    return small.error();
  }
  auto middle = Compile(lyra, middle_command, *scratch / "middle", runs);
  if (!middle.has_value()) {
    return middle.error();
  }
  auto large = Compile(lyra, large_command, *scratch / "large", runs);
  if (!large.has_value()) {
    return large.error();
  }
  std::set<std::string> work = small->work;
  work.insert(middle->work.begin(), middle->work.end());
  work.insert(large->work.begin(), large->work.end());
  const Departed departed = DepartedInWhatWasLeft(
      growth, path, small->reading, middle->reading, large->reading, work);

  // The numbers behind a kind, so whoever edits the record reads what moved
  // rather than a verdict; for bytes, how much a step against the least a step
  // can leave, and the files that differ.
  const auto numbers = [&](const std::string& kind,
                           std::string out) -> std::string {
    if (kind == kBytes) {
      const std::uint64_t before = LeftOf(small->reading, kind);
      const std::uint64_t after = LeftOf(large->reading, kind);
      out += std::format(
          ", {:.2f} bytes a step against less than one {} a step; files that "
          "differ by name or size, at N:{}; at 2N:{}",
          (static_cast<double>(after) - static_cast<double>(before)) /
              static_cast<double>(growth.size),
          LeastAStepLeaves(growth.counted).name,
          FilesNotAlike(small->file_bytes, large->file_bytes),
          FilesNotAlike(large->file_bytes, small->file_bytes));
    }
    return out;
  };

  std::set<std::string> found;
  for (const auto& [name, shown] : departed) {
    found.insert(name);
  }
  const lyra::test::Departures against_record =
      HoldToRecord(growth.recorded.at(path), found);
  std::string differs;
  for (const std::string& name : against_record.not_recorded) {
    differs += std::format(
        "  does not follow its size as the design says: {} ({})\n", name,
        numbers(name, departed.at(name)));
  }
  // A kind neither run reports was not measured, which says nothing of
  // whether it still departs.
  for (const std::string& name : against_record.no_longer_found) {
    differs +=
        !small->reading.contains(name) && !large->reading.contains(name)
            ? std::format(
                  "  recorded as departing and neither run reports it: {}\n",
                  name)
            : std::format(
                  "  recorded as departing and no longer does, so its line "
                  "goes: {} ({})\n",
                  name,
                  numbers(
                      name, std::format(
                                "{} -> {}", LeftOf(small->reading, name),
                                LeftOf(large->reading, name))));
  }
  if (differs.empty()) {
    return std::nullopt;
  }
  return std::format(
      "'{}' along the {} path, compiled at N={}, N={} and N={}:\n{}"
      "  the three runs:\n    {}\n    {}\n    {}\n",
      growth.name, NameOf(path), growth.size, middle_size, 2 * growth.size,
      differs, Joined(small_command), Joined(middle_command),
      Joined(large_command));
}

auto Trimmed(std::string_view text) -> std::string_view {
  constexpr std::string_view kBlank = " \t\r";
  const std::size_t first = text.find_first_not_of(kBlank);
  if (first == std::string_view::npos) {
    return {};
  }
  return text.substr(first, text.find_last_not_of(kBlank) - first + 1);
}

// What a design's file says one more step of its size adds, along each path:
// the kinds on its `// @each-adds:` lines, separated by commas, each followed
// by how many where the source shows how many, or by `at most` and how many
// where a bound says it, and each added along every path unless it ends
// `along <path>`, which one path makes and the other does not -- a file the
// C++ path writes for each type a design names. A design with no
// such line says a step adds nothing. A line that names nothing is reported
// into `problems`, since it would read as that.
auto EachAddsOf(
    std::span<const std::string> lines, std::string_view design,
    std::vector<std::string>& problems) -> std::map<Path, Adds> {
  constexpr std::string_view kKey = "// @each-adds:";
  std::map<Path, Adds> adds{{Path::kCpp, {}}, {Path::kLlvm, {}}};
  for (const std::string& line : lines) {
    if (!line.starts_with(kKey)) {
      continue;
    }
    std::string_view rest = std::string_view(line).substr(kKey.size());
    bool named = false;
    while (true) {
      const std::size_t comma = rest.find(',');
      std::string_view item = Trimmed(rest.substr(0, comma));
      std::optional<Path> along;
      for (const Path path : kPaths) {
        const std::string suffix = std::format(" along {}", NameOf(path));
        if (item.ends_with(suffix)) {
          along = path;
          item = Trimmed(item.substr(0, item.size() - suffix.size()));
        }
      }
      const std::size_t last_word = item.find_last_of(' ');
      std::uint64_t count = 0;
      const std::string_view number = last_word == std::string_view::npos
                                          ? std::string_view{}
                                          : item.substr(last_word + 1);
      const char* const number_end = std::to_address(number.end());
      const auto [past, error] =
          std::from_chars(std::to_address(number.begin()), number_end, count);
      const bool counted = error == std::errc{} && past == number_end;
      std::string_view kind =
          counted ? Trimmed(item.substr(0, last_word)) : item;
      constexpr std::string_view kAtMost = " at most";
      const bool bounded = counted && kind.ends_with(kAtMost);
      if (bounded) {
        kind = Trimmed(kind.substr(0, kind.size() - kAtMost.size()));
      }
      if (!kind.empty()) {
        Added added = SomeAmount{};
        if (bounded) {
          added = AtMost{.count = count};
        } else if (counted) {
          added = ThisMany{.count = count};
        }
        for (const Path path : kPaths) {
          if (!along.has_value() || *along == path) {
            adds.at(path)[std::string(kind)] = added;
          }
        }
        named = true;
      }
      if (comma == std::string_view::npos) {
        break;
      }
      rest = rest.substr(comma + 1);
    }
    if (!named) {
      problems.push_back(std::format("{} names no kind in '{}'", design, line));
    }
  }
  return adds;
}

// What a design's file says its size counts: bits where a `// @counted-in:
// bits` line says so, and repetitions otherwise. A line naming anything else is
// reported into `problems`, since it would read as repetitions.
auto CountedOf(
    std::span<const std::string> lines, std::string_view design,
    std::vector<std::string>& problems) -> Counted {
  constexpr std::string_view kKey = "// @counted-in:";
  Counted counted = Counted::kRepetitions;
  for (const std::string& line : lines) {
    if (!line.starts_with(kKey)) {
      continue;
    }
    if (Trimmed(std::string_view(line).substr(kKey.size())) == "bits") {
      counted = Counted::kBits;
    } else {
      problems.push_back(
          std::format(
              "{} counts in something other than bits in '{}'", design, line));
    }
  }
  return counted;
}

// How a design's file says its program is built: optimized where a
// `// @built: optimized` line says so, and not otherwise. A line saying
// anything else is reported into `problems`, since it would read as neither.
auto BuiltOf(
    std::span<const std::string> lines, std::string_view design,
    std::vector<std::string>& problems) -> Built {
  constexpr std::string_view kKey = "// @built:";
  Built built = Built::kUnoptimized;
  for (const std::string& line : lines) {
    if (!line.starts_with(kKey)) {
      continue;
    }
    if (Trimmed(std::string_view(line).substr(kKey.size())) == "optimized") {
      built = Built::kOptimized;
    } else {
      problems.push_back(
          std::format(
              "{} is built in a way other than optimized in '{}'", design,
              line));
    }
  }
  return built;
}

auto LinesOf(const std::filesystem::path& file) -> std::vector<std::string> {
  std::vector<std::string> lines;
  std::ifstream source(file);
  for (std::string line; std::getline(source, line);) {
    lines.push_back(std::move(line));
  }
  return lines;
}

// Every design under `designs_root`, at the size the file beside them gives
// it, with what its own file says the size counts and a step adds, and how each
// path's record under `paths_root` says it departs from that. A design given no
// size, and a size or a record naming no design, are reported into `problems`.
auto LoadGrowthCases(
    const std::filesystem::path& designs_root,
    const std::filesystem::path& paths_root, std::vector<std::string>& problems)
    -> std::vector<GrowthCase> {
  std::map<std::string, GrowthCase> cases;
  for (const auto& entry : std::filesystem::directory_iterator(designs_root)) {
    if (entry.path().extension() == ".sv") {
      const std::string name = entry.path().stem().string();
      const std::string file = entry.path().filename().string();
      const std::vector<std::string> lines = LinesOf(entry.path());
      cases[name] = GrowthCase{
          .name = name,
          .design = entry.path(),
          .size = 0,
          .counted = CountedOf(lines, file, problems),
          .built = BuiltOf(lines, file, problems),
          .each_adds = EachAddsOf(lines, file, problems),
          .recorded = {{Path::kCpp, {}}, {Path::kLlvm, {}}}};
    }
  }

  const auto sizes = LoadByName<std::uint64_t>(designs_root / "sizes.yaml");
  for (const auto& [name, size] : sizes) {
    if (const auto found = cases.find(name); found != cases.end()) {
      found->second.size = size;
    } else {
      problems.push_back(
          std::format("'{}' is given a size and is not a design", name));
    }
  }
  for (const Path path : kPaths) {
    const std::string file = std::format("{}.growth.yaml", NameOf(path));
    for (const auto& [name, outgrows] :
         LoadByName<std::vector<std::string>>(paths_root / file)) {
      if (const auto found = cases.find(name); found != cases.end()) {
        found->second.recorded.at(path).insert(
            outgrows.begin(), outgrows.end());
      } else {
        problems.push_back(
            std::format("{} records '{}', which is not a design", file, name));
      }
    }
  }
  std::vector<GrowthCase> loaded;
  for (auto& [name, growth] : cases) {
    if (growth.size == 0) {
      problems.push_back(std::format("design '{}' is given no size", name));
    } else if (MiddleSizeOf(growth.size) == growth.size) {
      problems.push_back(
          std::format(
              "design '{}' is given a size with none between it and twice it",
              name));
    } else {
      loaded.push_back(std::move(growth));
    }
  }
  return loaded;
}

// The designs and their record, found where the build put them.
struct Corpus {
  std::vector<GrowthCase> cases;
  std::vector<std::string> problems;
};

auto LoadCorpus() -> Corpus {
  Corpus corpus;
  std::string error;
  const std::unique_ptr<Runfiles> runfiles{Runfiles::CreateForTest(&error)};
  if (!runfiles) {
    corpus.problems.push_back(
        std::format("failed to create runfiles: {}", error));
    return corpus;
  }
  corpus.cases = LoadGrowthCases(
      runfiles->Rlocation("_main/tests/growth"),
      runfiles->Rlocation("_main/tests/paths"), corpus.problems);
  return corpus;
}

}  // namespace

namespace lyra::test {

// One design along one path. The test framework finds how to print a parameter
// by the parameter's own namespace, which is why this one has a name.
struct GrowthSubject {
  GrowthCase growth;
  Path path;

  friend auto PrintTo(const GrowthSubject& subject, std::ostream* out) -> void {
    *out << subject.growth.name << " along " << NameOf(subject.path);
  }
};

}  // namespace lyra::test

namespace {

using lyra::test::GrowthSubject;

// Every design along one path, then every design along the next. A sharded run
// gives test number i to shard i modulo the shard count, and one path costs
// about twice the other, so each design's two paths side by side would put
// every case of the costlier path on the same half of the shards.
auto Subjects() -> std::vector<GrowthSubject> {
  const std::vector<GrowthCase> cases = LoadCorpus().cases;
  std::vector<GrowthSubject> subjects;
  for (const Path path : kPaths) {
    for (const GrowthCase& growth : cases) {
      subjects.push_back(GrowthSubject{.growth = growth, .path = path});
    }
  }
  return subjects;
}

// A design given no size, or a record naming one that is not there, would
// leave the bound unmeasured for it and every other test here still passing.
TEST(GrowthRecord, NamesEveryDesignAndNothingElse) {
  const Corpus corpus = LoadCorpus();
  for (const std::string& problem : corpus.problems) {
    ADD_FAILURE() << problem;
  }
  EXPECT_FALSE(corpus.cases.empty());
}

class Growth : public testing::TestWithParam<GrowthSubject> {};

TEST_P(Growth, IsHeldToItsSize) {
  const auto lyra = lyra::test::ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  if (auto failure = CheckGrowth(lyra, GetParam().growth, GetParam().path)) {
    ADD_FAILURE() << *failure;
  }
}

INSTANTIATE_TEST_SUITE_P(
    Designs, Growth, testing::ValuesIn(Subjects()),
    [](const testing::TestParamInfo<GrowthSubject>& subject) {
      return std::format(
          "{}_{}", NameOf(subject.param.path), subject.param.growth.name);
    });

}  // namespace
