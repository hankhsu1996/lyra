#include "lyra/cli/command_line.hpp"

#include <algorithm>
#include <array>
#include <charconv>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <expected>
#include <filesystem>
#include <format>
#include <initializer_list>
#include <iterator>
#include <limits>
#include <memory>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <thread>
#include <unistd.h>
#include <utility>
#include <variant>
#include <vector>

#include <fmt/format.h>
#include <fmt/ranges.h>
#include <slang/diagnostics/Diagnostics.h>
#include <slang/diagnostics/DriverDiags.h>
#include <slang/driver/Driver.h>
#include <slang/text/Glob.h>
#include <slang/util/CommandLine.h>
#include <slang/util/SmallVector.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/cli/lock_file.hpp"
#include "lyra/cli/manifest.hpp"
#include "lyra/cli/object_code_switches.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/driver/action_cache.hpp"
#include "lyra/driver/dpi_boundary.hpp"
#include "lyra/driver/notices.hpp"
#include "lyra/driver/pch.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/frontend/load.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/mir_transform/transform.hpp"
#include "lyra/observed/inputs.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/status/status.hpp"
#include "lyra/support/assertion_policy.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/covergroup_policy.hpp"
#include "lyra/support/process_hints.hpp"
#include "lyra/support/sanitizer.hpp"

namespace lyra::cli {

auto QuotedList(
    std::span<const std::string> words, std::string_view conjunction)
    -> std::string {
  std::string out;
  for (std::size_t i = 0; i < words.size(); ++i) {
    if (i > 0) {
      out += i + 1 == words.size() ? std::format(" {} ", conjunction) : ", ";
    }
    out += std::format("'{}'", words[i]);
  }
  return out;
}

namespace {

// Each of Lyra's options, as one thing a command either acts on or does not.
enum class LyraOption : std::uint8_t {
  kColor,
  kNoColor,
  kFormat,
  kAssertions,
  kCovergroups,
  kCoalesceCombUpdates,
  kConfig,
  kPorts,
  kLocked,
  kOptimization,
  kDebugInfo,
  kLinkTime,
  kSanitize,
  kRuntimeStatistics,
  kNoPch,
  kCacheDir,
  kRebuild,
  kVerifyCache,
  kCxx,
  kJobs,
  kOut,
  kBackend,
  kDpiLink,
  kSvRoot,
  kSvLib,
  kSvLiblist,
  kTimeTrace,
  kTimeTraceGranularity,
  kStatsFile,
  kProgress,
  kMirEnablePasses,
  kMirVerifyEach,
  kProcessHints,
};

constexpr std::size_t kLyraOptionCount =
    static_cast<std::size_t>(LyraOption::kProcessHints) + 1;

// Which options a command acts on.
class OptionSet {
 public:
  constexpr OptionSet(std::initializer_list<LyraOption> options) {
    for (const LyraOption option : options) {
      bits_ |= Bit(option);
    }
  }

  [[nodiscard]] constexpr auto operator|(OptionSet other) const -> OptionSet {
    OptionSet joined = *this;
    joined.bits_ |= other.bits_;
    return joined;
  }

  [[nodiscard]] constexpr auto Contains(LyraOption option) const -> bool {
    return (bits_ & Bit(option)) != 0;
  }

 private:
  static constexpr auto Bit(LyraOption option) -> std::uint64_t {
    return std::uint64_t{1} << static_cast<unsigned>(option);
  }

  std::uint64_t bits_ = 0;
};
static_assert(kLyraOptionCount <= 64, "every option needs a bit of its own");

// What every command reading a design acts on: how its report is coloured,
// where the design's declaration is and the ports its supported libraries are
// taken from, whether its lock may change, whether the run reports on itself,
// and how it shows what it is doing meanwhile.
constexpr OptionSet kReadsADesign = {
    LyraOption::kColor,
    LyraOption::kNoColor,
    LyraOption::kConfig,
    LyraOption::kPorts,
    LyraOption::kLocked,
    LyraOption::kTimeTrace,
    LyraOption::kTimeTraceGranularity,
    LyraOption::kStatsFile,
    LyraOption::kProgress};
// What every command lowering the design acts on besides: the policies lowering
// follows.
constexpr OptionSet kLowersADesign =
    kReadsADesign |
    OptionSet{LyraOption::kAssertions, LyraOption::kCovergroups};
// What every command taking the design to MIR and past it acts on besides:
// what triggers a combinational procedure, which the wait MIR states for it
// says, which hints MIR states of each process, which of MIR's optional
// rewrites run, and how often the result is checked.
constexpr OptionSet kRewritesMir =
    kLowersADesign |
    OptionSet{
        LyraOption::kCoalesceCombUpdates, LyraOption::kProcessHints,
        LyraOption::kMirEnablePasses, LyraOption::kMirVerifyEach};
// What building the design's program acts on besides.
constexpr OptionSet kBuildsAProgram =
    kRewritesMir | OptionSet{
                       LyraOption::kOptimization,
                       LyraOption::kDebugInfo,
                       LyraOption::kLinkTime,
                       LyraOption::kSanitize,
                       LyraOption::kRuntimeStatistics,
                       LyraOption::kNoPch,
                       LyraOption::kCacheDir,
                       LyraOption::kRebuild,
                       LyraOption::kVerifyCache,
                       LyraOption::kCxx,
                       LyraOption::kJobs,
                       LyraOption::kBackend,
                       LyraOption::kDpiLink,
                       LyraOption::kSvRoot,
                       LyraOption::kSvLib,
                       LyraOption::kSvLiblist};
// What a command that acts on the build cache alone acts on.
constexpr OptionSet kActsOnTheCache = {
    LyraOption::kColor, LyraOption::kNoColor, LyraOption::kCacheDir};

// Where a command shows what it is doing when nobody said. The error stream
// carries it, so the answer follows from what else the command's streams are
// for: one whose product is what it prints shows nothing, one that runs the
// design leaves a stream that is not a terminal to the program, and the rest
// show it wherever that stream goes.
enum class SaysStatus : std::uint8_t { kNever, kOnATerminal, kAlways };

// What the words on a command's line other than its options name, which POSIX
// calls the command's operands.
enum class Operands : std::uint8_t {
  // The design's source files, which the front end reads with its own
  // options, so the command's line is the front end's.
  kDesignSources,
  // Supported libraries, as `cargo update` names packages.
  kLibraries,
  // How large the cache may grow.
  kCacheLimit,
  kNone,
};

// Every command in one place: how it is spelled, and the facts a command
// decides rather than inherits -- whether it needs somewhere to write, where it
// says how far it has got, and what its line holds: the options it acts on,
// what its operands name, and whether arguments after `--` are handed to
// anything. A command is named by a verb and an object, with an empty object
// for a verb that stands alone. The usage text, the parse, what each command's
// line holds and the output check all read this table, so adding a command is
// one row that has to say all of it, rather than several lists that drift
// apart.
struct CommandSpec {
  std::string_view verb;
  std::string_view object;
  CommandKind kind;
  bool requires_out;
  // When MIR is checked. A dump of it is not, as LLVM prints a module after a
  // pass whatever its verifier would say, since a person reads it, and a unit
  // the check refuses is the one a person most needs to see.
  mir_transform::VerifierKind mir_verifier =
      mir_transform::VerifierKind::kOutput;
  SaysStatus status;
  OptionSet takes;
  Operands operands;
  // Whether the simulation is run and handed its own arguments.
  bool takes_simulation_args;
};

// Entries sharing a verb stay adjacent: the usage line groups them by that
// adjacency into `dump hir|mir|lir|llvm`.
constexpr auto kCommands = std::to_array<CommandSpec>(
    {{.verb = "check",
      .object = "",
      .kind = CommandKind::kCheck,
      .requires_out = false,
      .status = SaysStatus::kAlways,
      .takes = kReadsADesign,
      .operands = Operands::kDesignSources,
      .takes_simulation_args = false},
     {.verb = "dump",
      .object = "ast",
      .kind = CommandKind::kDumpAst,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kReadsADesign,
      .operands = Operands::kDesignSources,
      .takes_simulation_args = false},
     {.verb = "dump",
      .object = "hir",
      .kind = CommandKind::kDumpHir,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kLowersADesign,
      .operands = Operands::kDesignSources,
      .takes_simulation_args = false},
     {.verb = "dump",
      .object = "mir",
      .kind = CommandKind::kDumpMir,
      .requires_out = false,
      .mir_verifier = mir_transform::VerifierKind::kNone,
      .status = SaysStatus::kNever,
      .takes = kRewritesMir,
      .operands = Operands::kDesignSources,
      .takes_simulation_args = false},
     {.verb = "dump",
      .object = "lir",
      .kind = CommandKind::kDumpLir,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kRewritesMir,
      .operands = Operands::kDesignSources,
      .takes_simulation_args = false},
     {.verb = "dump",
      .object = "llvm",
      .kind = CommandKind::kDumpLlvm,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kRewritesMir,
      .operands = Operands::kDesignSources,
      .takes_simulation_args = false},
     // The project's recipe is written with the compiler, the level it
     // compiles at, what it states for a debugger and what it checks the
     // program for baked in, and takes its own width and precompiled header
     // when it is run.
     {.verb = "emit",
      .object = "cpp",
      .kind = CommandKind::kEmitCpp,
      .requires_out = true,
      .status = SaysStatus::kAlways,
      .takes = kRewritesMir |
               OptionSet{
                   LyraOption::kFormat, LyraOption::kOptimization,
                   LyraOption::kDebugInfo, LyraOption::kLinkTime,
                   LyraOption::kSanitize, LyraOption::kCxx, LyraOption::kOut,
                   LyraOption::kDpiLink, LyraOption::kSvRoot,
                   LyraOption::kSvLib, LyraOption::kSvLiblist},
      .operands = Operands::kDesignSources,
      .takes_simulation_args = false},
     {.verb = "build",
      .object = "",
      .kind = CommandKind::kBuild,
      .requires_out = false,
      .status = SaysStatus::kAlways,
      .takes = kBuildsAProgram | OptionSet{LyraOption::kOut},
      .operands = Operands::kDesignSources,
      .takes_simulation_args = false},
     {.verb = "run",
      .object = "",
      .kind = CommandKind::kRun,
      .requires_out = false,
      .status = SaysStatus::kOnATerminal,
      .takes = kBuildsAProgram,
      .operands = Operands::kDesignSources,
      .takes_simulation_args = true},
     {.verb = "cache",
      .object = "clear",
      .kind = CommandKind::kCacheClear,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kActsOnTheCache,
      .operands = Operands::kNone,
      .takes_simulation_args = false},
     {.verb = "cache",
      .object = "show",
      .kind = CommandKind::kCacheShow,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kActsOnTheCache,
      .operands = Operands::kNone,
      .takes_simulation_args = false},
     {.verb = "cache",
      .object = "limit",
      .kind = CommandKind::kCacheLimit,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kActsOnTheCache,
      .operands = Operands::kCacheLimit,
      .takes_simulation_args = false},
     // Reads the project's declaration and its ports, never the design, and
     // exists to change the lock, which `--locked` forbids.
     {.verb = "update",
      .object = "",
      .kind = CommandKind::kUpdate,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes =
          {LyraOption::kColor, LyraOption::kNoColor, LyraOption::kConfig,
           LyraOption::kPorts},
      .operands = Operands::kLibraries,
      .takes_simulation_args = false}});

// The spelling of each backend on the command line. Returns nullopt
// for a name outside the table, which is a user typing a value the command
// line cannot restrict rather than a drift between two internal lists.
auto ParseBackend(std::string_view name) -> std::optional<Backend> {
  static constexpr std::array<std::pair<std::string_view, Backend>, 2> kNames =
      {{{"cpp", Backend::kCpp}, {"llvm", Backend::kLlvm}}};
  const auto* const it =
      std::ranges::find(kNames, name, &decltype(kNames)::value_type::first);
  if (it == kNames.end()) {
    return std::nullopt;
  }
  return it->second;
}

// The spelling of each assertion policy, in the same shape as the backend's: a
// name outside the table is a caller typing a value the command line cannot
// restrict rather than a drift between two internal lists.
auto ParseAssertionPolicy(std::string_view name)
    -> std::optional<support::AssertionPolicy> {
  static constexpr std::array<
      std::pair<std::string_view, support::AssertionPolicy>, 2>
      kNames = {
          {{"check", support::AssertionPolicy::kCheck},
           {"skip", support::AssertionPolicy::kSkip}}};
  const auto* const it =
      std::ranges::find(kNames, name, &decltype(kNames)::value_type::first);
  if (it == kNames.end()) {
    return std::nullopt;
  }
  return it->second;
}

// The spelling of each covergroup policy, in the same shape.
auto ParseCovergroupPolicy(std::string_view name)
    -> std::optional<support::CovergroupPolicy> {
  static constexpr std::array<
      std::pair<std::string_view, support::CovergroupPolicy>, 2>
      kNames = {
          {{"sample", support::CovergroupPolicy::kSample},
           {"skip", support::CovergroupPolicy::kSkip}}};
  const auto* const it =
      std::ranges::find(kNames, name, &decltype(kNames)::value_type::first);
  if (it == kNames.end()) {
    return std::nullopt;
  }
  return it->second;
}

// The spelling of each optimization level after `-O`, in the same shape.
auto ParseOptimizationLevel(std::string_view name)
    -> std::optional<driver::OptimizationLevel> {
  static constexpr std::array<
      std::pair<std::string_view, driver::OptimizationLevel>, 4>
      kNames = {
          {{"0", driver::OptimizationLevel::kO0},
           {"1", driver::OptimizationLevel::kO1},
           {"2", driver::OptimizationLevel::kO2},
           {"3", driver::OptimizationLevel::kO3}}};
  const auto* const it =
      std::ranges::find(kNames, name, &decltype(kNames)::value_type::first);
  if (it == kNames.end()) {
    return std::nullopt;
  }
  return it->second;
}

// The spelling of each sanitizer after `--sanitize`, in the same shape, as
// clang's `-fsanitize=` names it.
auto ParseSanitizer(std::string_view name)
    -> std::optional<support::Sanitizer> {
  static constexpr std::array<
      std::pair<std::string_view, support::Sanitizer>, 1>
      kNames = {{{"address", support::Sanitizer::kAddress}}};
  const auto* const it =
      std::ranges::find(kNames, name, &decltype(kNames)::value_type::first);
  if (it == kNames.end()) {
    return std::nullopt;
  }
  return it->second;
}

// What `--progress` asks for: the display the command would choose for itself,
// lines whatever the stream is, or nothing.
enum class Progress : std::uint8_t { kAuto, kPlain, kNone };

auto ParseProgress(std::string_view name) -> std::optional<Progress> {
  static constexpr std::array<std::pair<std::string_view, Progress>, 3> kNames =
      {{{"auto", Progress::kAuto},
        {"plain", Progress::kPlain},
        {"none", Progress::kNone}}};
  const auto* const it =
      std::ranges::find(kNames, name, &decltype(kNames)::value_type::first);
  if (it == kNames.end()) {
    return std::nullopt;
  }
  return it->second;
}

// Whether the terminal shows how far a command has got on its own window when
// told. The sequence that tells it means something else to some terminals that
// were not written for it, so it is sent only to the ones known to take it,
// each recognized by what it sets in the environment of what it runs.
auto TerminalShowsProgress() -> bool {
  const auto set_to = [](const char* variable) -> std::string_view {
    const char* const value = std::getenv(variable);
    return value == nullptr ? std::string_view{} : std::string_view(value);
  };
  const std::string_view program = set_to("TERM_PROGRAM");
  return !set_to("WT_SESSION").empty() || set_to("ConEmuANSI") == "ON" ||
         program == "WezTerm" || program == "ghostty";
}

// Whether diagnostics carry ANSI colour. `kAuto` asks the terminal; the other
// two are the caller overriding that answer in either direction.
enum class ColorPreference : std::uint8_t { kAuto, kAlways, kNever };

auto ColorPreferenceOf(const CliOptions& opts) -> ColorPreference {
  if (opts.no_color.value_or(false)) {
    return ColorPreference::kNever;
  }
  if (opts.color.value_or(false)) {
    return ColorPreference::kAlways;
  }
  return ColorPreference::kAuto;
}

auto FindCommand(CommandKind cmd) -> const CommandSpec& {
  const auto* const it = std::ranges::find(kCommands, cmd, &CommandSpec::kind);
  if (it == kCommands.end()) {
    throw InternalError("command kind is absent from the command table");
  }
  return *it;
}

auto CommandSpelling(CommandKind cmd) -> std::string {
  const auto& spec = FindCommand(cmd);
  return spec.object.empty() ? std::string(spec.verb)
                             : std::format("{} {}", spec.verb, spec.object);
}

// Which commands write their output somewhere the caller has to name.
auto RequiresOut(CommandKind cmd) -> bool {
  return FindCommand(cmd).requires_out;
}

// Every command, those sharing a verb as one: `dump hir|mir|lir|llvm`.
auto CommandNames() -> std::vector<std::string> {
  std::vector<std::string> names;
  std::string_view grouped_verb;
  for (const auto& spec : kCommands) {
    if (spec.verb == grouped_verb) {
      names.back() += std::format("|{}", spec.object);
      continue;
    }
    names.push_back(CommandSpelling(spec.kind));
    grouped_verb = spec.verb;
  }
  return names;
}

auto CommandList() -> std::string {
  std::string commands;
  for (const std::string& name : CommandNames()) {
    commands += std::format("{}{}", commands.empty() ? "" : ", ", name);
  }
  return commands;
}

// One word of a list an option of optional work takes: the work it names, and
// whether it turns that on.
template <typename Work>
struct SwitchedWork {
  Work work;
  bool on = false;
};

// The words of the list `option` takes, each the name of one of `every` after
// '+' (on) or '-' (off), separated by commas. A word with no sign, or naming
// none of `every` -- each a `kind`, named by `name_of` -- is refused.
template <typename Work, typename NameOf>
auto ParseSwitchedWork(
    std::string_view option, std::string_view list, std::span<const Work> every,
    NameOf name_of, std::string_view kind)
    -> diag::Result<std::vector<SwitchedWork<Work>>> {
  std::vector<SwitchedWork<Work>> switched;
  for (const auto word : std::views::split(list, ',')) {
    const std::string_view asked(word.begin(), word.end());
    if (!asked.starts_with('+') && !asked.starts_with('-')) {
      return diag::Fail(
          diag::DiagCode::kHostInvalidCliArgs,
          "'{}' given to '{}' does not start with '+' or '-'", asked, option);
    }
    const std::string_view name = asked.substr(1);
    const auto named = std::ranges::find_if(
        every, [&](const Work& each) { return name_of(each) == name; });
    if (named == every.end()) {
      std::vector<std::string> names;
      for (const Work& each : every) {
        names.emplace_back(name_of(each));
      }
      return std::unexpected(
          diag::Make(
              diag::DiagCode::kHostInvalidCliArgs,
              "'{}' given to '{}' names no {}", name, option, kind)
              .WithNote("name one of {}", QuotedList(names, "or")));
    }
    switched.push_back(
        SwitchedWork<Work>{.work = *named, .on = asked.starts_with('+')});
  }
  return switched;
}

// The rewrites `--mir-enable-passes` asks to have run or skipped, or `none`,
// which skips every one. A required rewrite is no rewrite a build may skip, so
// naming one is refused as an unknown name is.
auto ParseMirPassOverrides(std::string_view list)
    -> diag::Result<std::vector<mir_transform::PassOverride>> {
  const std::vector<std::string> optional = mir_transform::OptionalPasses();
  std::vector<mir_transform::PassOverride> overrides;
  if (list == "none") {
    for (const std::string& name : optional) {
      overrides.push_back(
          mir_transform::PassOverride{.name = name, .runs = false});
    }
    return overrides;
  }
  auto switched = ParseSwitchedWork(
      "--mir-enable-passes", list, std::span<const std::string>(optional),
      [](const std::string& name) -> std::string_view { return name; },
      "rewrite a build may skip");
  if (!switched) return std::unexpected(std::move(switched.error()));
  for (SwitchedWork<std::string>& each : *switched) {
    overrides.push_back(
        mir_transform::PassOverride{
            .name = std::move(each.work), .runs = each.on});
  }
  return overrides;
}

// The hints `--process-hints` asks each static process to state: every one
// but those it leaves out, or none for `none`.
auto ParseProcessHints(std::string_view list)
    -> diag::Result<support::ProcessHints> {
  if (list == "none") {
    return support::ProcessHints::None();
  }
  auto switched = ParseSwitchedWork(
      "--process-hints", list,
      std::span<const support::ProcessHint>(support::kEveryProcessHint),
      [](support::ProcessHint hint) { return support::NameOf(hint); },
      "hint a process states");
  if (!switched) return std::unexpected(std::move(switched.error()));
  support::ProcessHints hints = support::ProcessHints::Every();
  for (const SwitchedWork<support::ProcessHint>& each : *switched) {
    hints.Set(each.work, each.on);
  }
  return hints;
}

// What a caller reads when the command line names no command it has.
auto NoSuchCommand(std::string_view verb) -> diag::Diagnostic {
  auto refused = verb.empty() ? diag::Make(
                                    diag::DiagCode::kHostInvalidCliArgs,
                                    "no command is given")
                              : diag::Make(
                                    diag::DiagCode::kHostInvalidCliArgs,
                                    "'{}' is not a command", verb);
  return std::move(refused).WithNote(
      "start the command line with one of {}",
      QuotedList(CommandNames(), "or"));
}

// The command the leading words name, and how many leading words name it.
struct ParsedCommand {
  CommandKind kind;
  std::size_t words = 0;
};

// Reads the leading words that name the command. They are consumed here rather
// than read by the command's line, because the command decides what its line
// holds.
auto ParseCommand(std::span<char* const> words) -> diag::Result<ParsedCommand> {
  const auto word = [&](std::size_t i) -> std::string_view {
    return i < words.size() ? std::string_view(words[i]) : std::string_view{};
  };
  const auto verb = word(0);
  const auto object = word(1);

  std::vector<std::string> objects;
  for (const auto& spec : kCommands) {
    if (spec.verb != verb) {
      continue;
    }
    if (spec.object.empty()) {
      return ParsedCommand{.kind = spec.kind, .words = 1};
    }
    if (spec.object == object) {
      return ParsedCommand{.kind = spec.kind, .words = 2};
    }
    objects.emplace_back(spec.object);
  }
  if (objects.empty()) {
    return std::unexpected(NoSuchCommand(verb));
  }
  return diag::Fail(
      diag::DiagCode::kHostInvalidCliArgs, "'{}' requires {}", verb,
      QuotedList(objects, "or"));
}

// Keeps each occurrence of an LRM Annex J switch in the order given, since a
// root applies only to the paths after it.
template <class Switch>
auto KeepEach(CliOptions& opts) {
  return [&opts](std::string_view value) {
    opts.object_code_switches.emplace_back(Switch{std::string(value)});
    return std::string();
  };
}

// Registers `option` on `cmd`, which writes what it is given into `opts`.
void Register(LyraOption option, slang::CommandLine& cmd, CliOptions& opts) {
  switch (option) {
    case LyraOption::kColor:
      cmd.add(
          "--color", opts.color,
          "force ANSI color in diagnostics, overriding TTY detection");
      return;
    case LyraOption::kNoColor:
      cmd.add("--no-color", opts.no_color, "disable ANSI color in diagnostics");
      return;
    case LyraOption::kFormat:
      cmd.add(
          "--format", opts.format,
          "reformat the emitted C++ with the clang-format on the PATH");
      return;
    case LyraOption::kAssertions:
      cmd.add(
          "--assertions", opts.assertions,
          "check the design's assertions, or run it with them turned off "
          "throughout, their conditions unevaluated; check unless given here "
          "or in lyra.toml",
          "check|skip");
      return;
    case LyraOption::kCovergroups:
      cmd.add(
          "--covergroups", opts.covergroups,
          "sample the design's covergroups, or run it with them stopped "
          "throughout, so nothing the run does adds to their coverage, no "
          "illegal bin is reported and no coverage database is written; sample "
          "unless given here or in lyra.toml",
          "sample|skip");
      return;
    case LyraOption::kCoalesceCombUpdates:
      cmd.add(
          "--coalesce-comb-updates", opts.coalesce_comb_updates,
          "trigger an always_comb or always_latch by the net change an "
          "execution of another leaves, not by each change it makes, so a "
          "value written and written back is no change; off unless given here "
          "or in lyra.toml");
      return;
    case LyraOption::kConfig:
      cmd.add(
          "--config", opts.config,
          "read this lyra.toml instead of searching for one", "<file>",
          slang::CommandLineFlags::FilePath);
      return;
    case LyraOption::kPorts:
      cmd.add(
          "--ports", opts.ports,
          "take the ports of supported libraries from this store instead of "
          "the one Lyra ships",
          "<dir>", slang::CommandLineFlags::FilePath);
      return;
    case LyraOption::kLocked:
      cmd.add(
          "--locked", opts.locked,
          "refuse to build where the project's lyra.lock would have to "
          "change");
      return;
    case LyraOption::kOptimization:
      cmd.add(
          "-O", opts.optimization,
          "how hard the design's code is optimized, as a C++ compiler's -O: a "
          "higher level builds slower and simulates faster; 0 when not given",
          "0|1|2|3");
      return;
    case LyraOption::kDebugInfo:
      cmd.add(
          "-g", opts.debug_info,
          "state the source file and line of the program's code, which a "
          "debugger, a profiler and a sanitizer's report read");
      return;
    case LyraOption::kLinkTime:
      cmd.add(
          "--lto", opts.link_time,
          "optimize the design together with the runtime it calls, at the "
          "link, at the level -O gives");
      return;
    case LyraOption::kSanitize:
      cmd.add(
          "--sanitize", opts.sanitize,
          "build the program to check its memory as it runs: a read or write "
          "of storage that has ended, or was never its own, ends the run with "
          "a report",
          "address");
      return;
    case LyraOption::kRuntimeStatistics:
      cmd.add(
          "--runtime-statistics", opts.runtime_statistics,
          "link the runtime built to count its run -- its scheduling work, "
          "and the time and memory each procedure and scope took -- which a "
          "run writes to the file its +lyra+stats=<file> names");
      return;
    case LyraOption::kNoPch:
      cmd.add(
          "--no-pch", opts.no_pch,
          "compile the C++ backend's output without a precompiled header");
      return;
    case LyraOption::kCacheDir:
      cmd.add(
          "--cache-dir", opts.cache_dir,
          "where compiled units, prepared headers and the programs `lyra run` "
          "built are kept for reuse, the least recently used removed past the "
          "size `lyra cache limit` sets, 10 GiB unless set; "
          "$XDG_CACHE_HOME/lyra, then ~/.cache/lyra, when not given",
          "<dir>", slang::CommandLineFlags::FilePath);
      return;
    case LyraOption::kRebuild:
      cmd.add(
          "--rebuild", opts.rebuild,
          "build as though nothing were cached, and cache what is built");
      return;
    case LyraOption::kVerifyCache:
      cmd.add(
          "--verify-cache", opts.verify_cache,
          "build as though nothing were cached, and stop where a step makes "
          "other than what was cached for it");
      return;
    case LyraOption::kCxx:
      cmd.add(
          "--cxx", opts.cxx,
          "host C++ compiler a program is compiled and linked with: a path, or "
          "a name found on PATH; clang++, then c++, when not given",
          "<program>");
      return;
    case LyraOption::kJobs:
      cmd.add(
          "-j,--jobs", opts.jobs,
          "how many of the design's units to build at once; 1 when not given, "
          "and 0 asks for one per processor",
          "<count>");
      return;
    case LyraOption::kOut:
      cmd.add(
          "-o,--out", opts.out,
          "where to write the output: the program for `build`, ./<library name "
          "or top> when not given; the project directory for `emit cpp`, which "
          "has to be given",
          "<path>", slang::CommandLineFlags::FilePath);
      return;
    case LyraOption::kBackend:
      cmd.add(
          "--backend", opts.backend,
          "which backend turns the design into a program; llvm when not given",
          "cpp|llvm");
      return;
    case LyraOption::kDpiLink:
      cmd.add(
          "--dpi-link", opts.dpi_link,
          "foreign code a DPI-C import is defined in: a C or C++ source, which "
          "is compiled, or an object, archive or shared library, linked as it "
          "is",
          "<file>", slang::CommandLineFlags::FilePath);
      return;
    // LRM Annex J spells these with one dash, which the parser also reads as
    // the long name.
    case LyraOption::kSvRoot:
      cmd.add(
          "--sv_root", KeepEach<SvRoot>(opts),
          "the directory each later relative '-sv_lib' and '-sv_liblist' path "
          "is taken from; the working directory before any",
          "<dir>");
      return;
    case LyraOption::kSvLib:
      cmd.add(
          "--sv_lib", KeepEach<SvLib>(opts),
          "a shared library of DPI-C foreign code, named without its '.so'",
          "<path>");
      return;
    case LyraOption::kSvLiblist:
      cmd.add(
          "--sv_liblist", KeepEach<SvLiblist>(opts),
          "a bootstrap file naming shared libraries of DPI-C foreign code, one "
          "a line after '#!SV_LIBRARIES'",
          "<file>");
      return;
    case LyraOption::kTimeTrace:
      cmd.add(
          "--time-trace", opts.time_trace,
          "write where this run's time went, per stage, unit, scope and "
          "function, as a Chrome trace",
          "<file>", slang::CommandLineFlags::FilePath);
      return;
    case LyraOption::kTimeTraceGranularity:
      cmd.add(
          "--time-trace-granularity", opts.time_trace_granularity,
          "leave out of the time trace any span shorter than this many "
          "microseconds; 500 when not given",
          "<us>");
      return;
    case LyraOption::kStatsFile:
      cmd.add(
          "--stats-file", opts.stats_file,
          "write this run's numbers as JSON: each stage's peak memory, what "
          "each unit wrote, and how long each tool the build ran took",
          "<file>", slang::CommandLineFlags::FilePath);
      return;
    case LyraOption::kProgress:
      cmd.add(
          "--progress", opts.progress,
          "how the command shows what it is doing: redrawn in place on a "
          "terminal and a line at intervals elsewhere, but nothing from "
          "`dump`, nor from `run` off a terminal (auto), lines wherever it is "
          "written (plain), or nothing (none); auto when not given",
          "auto|plain|none");
      return;
    case LyraOption::kMirEnablePasses:
      cmd.add(
          "--mir-enable-passes", opts.mir_enable_passes,
          "run (+Name) or skip (-Name) each named optional rewrite of MIR, or "
          "skip every one (none), for finding which one changed an answer; "
          "every one runs when not given",
          "<+Name|-Name,...>|none");
      return;
    case LyraOption::kMirVerifyEach:
      cmd.add(
          "--mir-verify-each", opts.mir_verify_each,
          "check MIR with every check, as lowered, after every optional "
          "rewrite and on reaching each phase, rather than with what every "
          "build checks, once after the last");
      return;
    case LyraOption::kProcessHints:
      cmd.add(
          "--process-hints", opts.process_hints,
          "state (+Name) or leave out (-Name) each named hint a process gives "
          "the run before it runs, which the run may use to do less work, or "
          "leave out every one (none); every one is stated unless left out",
          "<+Name|-Name,...>|none");
      return;
  }
  throw InternalError("an option is registered nowhere");
}

}  // namespace

auto ReadsADesign(CommandKind cmd) -> bool {
  switch (FindCommand(cmd).operands) {
    case Operands::kDesignSources:
      return true;
    case Operands::kLibraries:
    case Operands::kCacheLimit:
    case Operands::kNone:
      return false;
  }
  throw InternalError("a command's operands name nothing");
}

void RegisterOptions(
    slang::CommandLine& cmd, std::optional<CommandKind> command,
    CliOptions& opts) {
  for (std::size_t i = 0; i < kLyraOptionCount; ++i) {
    const auto option = static_cast<LyraOption>(i);
    if (!command || FindCommand(*command).takes.Contains(option)) {
      Register(option, cmd, opts);
    }
  }
  if (!command) {
    return;
  }
  switch (FindCommand(*command).operands) {
    case Operands::kLibraries:
      cmd.setPositional(opts.libraries, "libraries");
      return;
    case Operands::kCacheLimit:
      cmd.setPositional(opts.cache_limit, "size");
      return;
    // The front end's own line reads the design's sources.
    case Operands::kDesignSources:
    case Operands::kNone:
      return;
  }
  throw InternalError("a command's operands name nothing");
}

auto SplitAtSeparator(std::span<char* const> raw) -> SplitArgv {
  const auto separator = std::ranges::find_if(
      raw, [](const char* word) { return std::string_view(word) == "--"; });
  SplitArgv out;
  out.lyra.assign(raw.begin(), separator);
  for (const auto* const word : std::ranges::subrange(
           separator == raw.end() ? separator : std::next(separator),
           raw.end())) {
    out.child.emplace_back(word);
  }
  return out;
}

auto WantsHelp(std::span<char* const> words) -> bool {
  return std::ranges::any_of(words, [](const char* raw) {
    const auto word = std::string_view(raw);
    return word == "-h" || word == "--help";
  });
}

auto WantsVersion(std::span<char* const> words) -> bool {
  return words.size() > 1 && std::string_view(words[1]) == "--version";
}

void PrintHelp(slang::CommandLine& cmd, std::optional<CommandKind> command) {
  // The usage line is rendered from the program name, so naming the program
  // after the command is what puts the command words where a reader expects
  // them.
  cmd.setProgramName(
      std::format(
          "lyra {}", command ? CommandSpelling(*command) : "<command>"));
  constexpr std::string_view kSimulationArgs =
      "Everything after a standalone `--` is the simulation's own argv, which "
      "is where\nplusargs go.";
  // The front end lists `-D` among its own options, in its own words, so what
  // Lyra defines beside every `-D` is said here.
  constexpr std::string_view kToolMacros =
      "Every text the design is read from has `__lyra__` and `__slang__` "
      "defined as 1;\n`-U __lyra__` or `-U __slang__` removes either.";
  // The front end lists `--std` too, and names no default.
  constexpr std::string_view kStandard =
      "The design is read as IEEE 1800-2023 where neither `--std` nor "
      "lyra.toml names\nanother version.";
  constexpr std::string_view kSimulationStreams =
      "The simulation writes what `$display`, `$write` and `$strobe` print to "
      "standard\noutput, and what `$info`, `$warning`, `$error`, `$fatal`, a "
      "failing assertion,\n`$finish` and `$stop` report to standard error.";
  std::vector<std::string> paragraphs;
  if (!command) {
    paragraphs.emplace_back("lyra -- a SystemVerilog simulator");
    paragraphs.push_back(std::format("commands: {}", CommandList()));
    paragraphs.emplace_back(
        "`lyra --version` prints the version and the commit of the checkout "
        "it was\nbuilt in.");
  }
  if (!command || FindCommand(*command).takes_simulation_args) {
    paragraphs.emplace_back(kSimulationArgs);
  }
  // A command that takes a backend turns the design into a program.
  if (!command || FindCommand(*command).takes.Contains(LyraOption::kBackend)) {
    paragraphs.emplace_back(kSimulationStreams);
  }
  if (!command || ReadsADesign(*command)) {
    paragraphs.emplace_back(kStandard);
    paragraphs.emplace_back(kToolMacros);
  }
  fmt::print(
      "{}", cmd.getHelpText(fmt::format("{}", fmt::join(paragraphs, "\n\n"))));
}

auto TakeCommandWords(std::vector<char*>& words) -> diag::Result<CommandKind> {
  auto parsed = ParseCommand(
      std::span<char* const>(words).subspan(words.empty() ? 0 : 1));
  if (!parsed) {
    return std::unexpected(std::move(parsed.error()));
  }
  // What the command's line reads is the program name followed by its
  // options and operands.
  words.erase(
      std::next(words.begin()),
      std::next(words.begin(), 1 + static_cast<std::ptrdiff_t>(parsed->words)));
  return parsed->kind;
}

auto CheckSimulationArgs(CommandKind cmd, std::span<const std::string> args)
    -> diag::Result<void> {
  if (args.empty() || FindCommand(cmd).takes_simulation_args) {
    return {};
  }
  std::vector<std::string> takers;
  for (const CommandSpec& spec : kCommands) {
    if (spec.takes_simulation_args) {
      takers.push_back(CommandSpelling(spec.kind));
    }
  }
  return diag::Fail(
      diag::DiagCode::kHostInvalidCliArgs,
      "arguments after '--' mean nothing to '{}'; they are taken by {}",
      CommandSpelling(cmd), QuotedList(takers, "and"));
}

void PredefineToolIdentity(slang::driver::Driver& driver) {
  driver.options.defines.emplace(driver.options.defines.begin(), "__lyra__=1");
}

auto UseColor(const CliOptions& opts) -> bool {
  switch (ColorPreferenceOf(opts)) {
    case ColorPreference::kNever:
      return false;
    case ColorPreference::kAlways:
      return true;
    case ColorPreference::kAuto:
      return ::isatty(STDERR_FILENO) != 0;
  }
  return false;
}

namespace {

// The display a command chooses when nobody said.
auto OwnDisplayOf(CommandKind cmd) -> status::Display {
  // A terminal that says it is dumb takes no instruction to redraw a line.
  const char* const terminal = std::getenv("TERM");
  const bool redraws = ::isatty(STDERR_FILENO) != 0 && terminal != nullptr &&
                       std::string_view(terminal) != "dumb";
  switch (FindCommand(cmd).status) {
    case SaysStatus::kNever:
      return status::Display::kNone;
    case SaysStatus::kOnATerminal:
      return redraws ? status::Display::kInPlace : status::Display::kNone;
    case SaysStatus::kAlways:
      return redraws ? status::Display::kInPlace
                     : status::Display::kPeriodicLines;
  }
  throw InternalError("a command does not say where it shows its status");
}

auto DisplayOf(CommandKind cmd, Progress asked) -> status::Display {
  switch (asked) {
    case Progress::kAuto:
      return OwnDisplayOf(cmd);
    case Progress::kPlain:
      return status::Display::kPeriodicLines;
    case Progress::kNone:
      return status::Display::kNone;
  }
  throw InternalError("a request for progress names no display");
}

}  // namespace

auto StatusLookOf(CommandKind cmd, const CliOptions& opts, bool use_color)
    -> diag::Result<status::Look> {
  const auto asked = ParseProgress(opts.progress.value_or("auto"));
  if (!asked) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidCliArgs,
        "'{}' given to '--progress' is not one of 'auto', 'plain' or 'none'",
        *opts.progress);
  }
  return status::Look{
      .display = DisplayOf(cmd, *asked),
      .color = use_color,
      .tells_the_terminal = TerminalShowsProgress()};
}

auto ParseCacheLimit(std::span<const std::string> words)
    -> diag::Result<std::uintmax_t> {
  constexpr std::string_view kForm =
      "give a whole number followed by MiB, GiB or TiB, such as 50GiB";
  if (words.size() != 1) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostInvalidCliArgs, "'cache limit' takes one size")
            .WithNote("{}", kForm));
  }
  static constexpr std::array<std::pair<std::string_view, unsigned>, 3> kUnits =
      {{{"MiB", 20}, {"GiB", 30}, {"TiB", 40}}};
  const std::string& word = words.front();
  const char* const end = std::to_address(word.end());
  std::uintmax_t count = 0;
  const auto read = std::from_chars(word.data(), end, count);
  const auto* const unit = std::ranges::find(
      kUnits, std::string_view(read.ptr, end),
      &decltype(kUnits)::value_type::first);
  if (read.ec != std::errc{} || unit == kUnits.end() || count == 0 ||
      count > std::numeric_limits<std::uintmax_t>::max() >> unit->second) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostInvalidCliArgs,
            "'{}' given to 'cache limit' is not a size", word)
            .WithNote("{}", kForm));
  }
  return count << unit->second;
}

// How many host compiles this invocation may run at once, resolved to a
// positive count here so no later step has to read a zero as a request.
//
// One unless asked otherwise. How much of a machine to take is a claim about
// what else is running on it, and an invocation that was told nothing has no
// basis for one -- a conformance run drives several of these builds at a time,
// and a width each of them picked for itself would multiply rather than add.
// Zero is how the caller says "this machine is mine", which is the claim a
// person at a terminal is making and a wrapping tool is not.
auto ResolveCompileWidth(std::optional<std::int32_t> jobs)
    -> diag::Result<std::size_t> {
  if (!jobs.has_value()) {
    return 1;
  }
  if (*jobs < 0) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidCliArgs,
        "'{}' given to '--jobs' is not a count", *jobs);
  }
  if (*jobs > 0) {
    return static_cast<std::size_t>(*jobs);
  }
  const unsigned detected = std::thread::hardware_concurrency();
  return detected == 0 ? 1 : static_cast<std::size_t>(detected);
}

namespace {

// Brings the root's lock to what this build takes, or, told the lock may not
// change, refuses the build and writes nothing.
auto UpdateLockFile(const Declarations& declared, bool locked)
    -> diag::Result<void> {
  if (declared.lock == declared.lock_found) {
    return {};
  }
  if (locked) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostInvalidManifest,
            "'{}' does not record what this build takes, and '--locked' says "
            "it may not change",
            declared.lock_path.string())
            .WithNote(
                "build once without '--locked' to bring the lock up to date, "
                "and commit it"));
  }
  return WriteLockFile(declared.lock_path, declared.lock);
}

}  // namespace

auto ResolveDesignDeclaration(
    const CliOptions& opts, slang::driver::Driver& driver,
    std::string_view binary_path, const LibrariesToUpdate& to_update,
    source::SpanTableBuilder& numbering) -> diag::Result<DesignDeclaration> {
  const PortStoreChoice ports{
      .given = opts.ports ? std::optional<std::filesystem::path>{*opts.ports}
                          : std::nullopt,
      .binary_path = binary_path};
  const bool locked = opts.locked.value_or(false);
  const auto load = [&](const std::filesystem::path& path)
      -> diag::Result<DesignDeclaration> {
    auto loaded = LoadDeclarations(
        path, driver.sourceManager, driver, ports, to_update, numbering);
    if (!loaded) {
      return std::unexpected(std::move(loaded.error()));
    }
    if (auto updated = UpdateLockFile(*loaded, locked); !updated) {
      return std::unexpected(std::move(updated.error()));
    }
    return DesignDeclaration{*std::move(loaded)};
  };

  // A command line naming sources names a whole design, and so does a
  // declaration, so naming both names two, and a build reads one.
  if (opts.config && driver.sourceLoader.hasFiles()) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostInvalidCliArgs,
            "'--config' names a declared design, and the command line names "
            "source files as well; a build reads one design")
            .WithNote(
                "list the files in the declaration, or leave out '--config'"));
  }
  if (opts.config) {
    return load(*opts.config);
  }
  if (driver.sourceLoader.hasFiles()) {
    return DesignDeclaration{NoSearchNeeded{}};
  }
  std::error_code ec;
  const std::filesystem::path here = std::filesystem::current_path(ec);
  if (ec) {
    return DesignDeclaration{NoSearchNeeded{}};
  }
  auto search = FindManifest(here);
  if (const auto* absent = std::get_if<ManifestAbsent>(&search)) {
    return DesignDeclaration{*absent};
  }
  return load(std::get<ManifestFound>(search).path);
}

namespace {

// The paths a declaration names, without where it names them.
auto PathsOf(std::span<const DeclaredPath> declared)
    -> std::vector<std::string> {
  std::vector<std::string> paths;
  paths.reserve(declared.size());
  for (const DeclaredPath& named : declared) {
    paths.push_back(named.path);
  }
  return paths;
}

// An include directory naming no directory stops nothing: the front end warns
// of one on its command line and reads on. This warns where the declaration
// writes it, under the front end's name for that warning, and `warnings` holds
// it until the front end has the options that say its level.
void WarnOfIncludeDirectory(
    const DeclaredPath& dir, std::error_code ec, const source::SpanTable& spans,
    slang::Diagnostics& warnings) {
  warnings.add(
      slang::diag::CommandLineWarning,
      frontend::ShownLocation(spans.SpanOf(dir.declared_at)))
      << base::DiagMessage(
             "cannot read include directory '{}' ({})", dir.path, ec.message())
             .TakeText();
}

// The error the front end's reading of `path` on its command line meets, where
// the path names nothing it takes; none where it names something.
auto GlobError(const std::string& path, slang::GlobMode wanted)
    -> std::error_code {
  slang::SmallVector<std::filesystem::path> named;
  std::error_code ec;
  slang::svGlob({}, path, wanted, named, false, ec);
  return ec;
}

// The units the front end reads a set into look in a directory only when an
// include or a cell is searched for, and report a source file without the
// place the declaration writes it. So each path is asked here what the front
// end asks of the same path on its command line, and answered where the
// declaration writes it: an include directory naming none is warned of, and a
// search directory or a source file naming nothing stops the build.
auto CheckWhatEachPathNames(
    const SourceSet& set, const source::SpanTable& spans,
    slang::Diagnostics& warnings) -> diag::Result<void> {
  for (const DeclaredPath& dir : set.incdir) {
    if (const std::error_code ec =
            GlobError(dir.path, slang::GlobMode::Directories)) {
      WarnOfIncludeDirectory(dir, ec, spans, warnings);
    }
  }
  for (const DeclaredPath& dir : set.searchdir) {
    if (const std::error_code ec =
            GlobError(dir.path, slang::GlobMode::Directories)) {
      return std::unexpected(
          diag::Make(
              dir.declared_at, diag::DiagCode::kHostInvalidManifest,
              "cannot read search directory '{}' ({})", dir.path,
              ec.message()));
    }
  }
  for (const DeclaredPath& file : set.files) {
    if (const std::error_code ec =
            GlobError(file.path, slang::GlobMode::Files)) {
      return std::unexpected(
          diag::Make(
              file.declared_at, diag::DiagCode::kHostInvalidManifest,
              "cannot read source file '{}' ({})", file.path, ec.message()));
    }
  }
  return {};
}

// A directory every unit of the build searches, after the ones given to that
// unit alone and after any added before it: the first directory holding a file
// wins.
void AddIncludeDirectories(
    std::span<const DeclaredPath> dirs, const source::SpanTable& spans,
    slang::driver::Driver& driver, slang::Diagnostics& warnings) {
  for (const DeclaredPath& dir : dirs) {
    if (const std::error_code ec =
            driver.sourceManager.addUserDirectories(dir.path)) {
      WarnOfIncludeDirectory(dir, ec, spans, warnings);
    }
  }
}

// What a cell of this library may name: its own library's cells first, then
// those of each library it declared, in the order it wrote them.
auto LibraryListOf(const Manifest& manifest, std::string own_name)
    -> std::vector<std::string> {
  std::vector<std::string> list = {std::move(own_name)};
  for (const DeclaredDependency& dependency : manifest.dependencies) {
    list.push_back(dependency.name);
  }
  return list;
}

void Append(std::vector<std::string>& to, std::span<const std::string> more) {
  to.insert(to.end(), more.begin(), more.end());
}

// The macros a text is read under, in the order the front end takes them: it
// keeps the first definition it is given of a macro, and removes each one
// undefined once every definition is given.
struct Macros {
  std::vector<std::string> defines;
  std::vector<std::string> undefines;

  // These, with `after`'s behind them, so where both define a macro the
  // definition read is this one's.
  [[nodiscard]] auto Then(const Macros& after) const -> Macros {
    Macros joined = *this;
    Append(joined.defines, after.defines);
    Append(joined.undefines, after.undefines);
    return joined;
  }
};

// A table's sources with what its command files list, which stands beneath
// the table itself: the listing's files are read first, and the table's
// definition of a macro is the one read.
struct ExpandedSet {
  SourceSet listed;
  const SourceSet* table;

  [[nodiscard]] auto InReadingOrder() const -> std::array<const SourceSet*, 2> {
    return {&listed, table};
  }

  [[nodiscard]] auto StatedMacros() const -> Macros {
    Macros stated;
    const std::array<const SourceSet*, 2> sets = InReadingOrder();
    for (const SourceSet* set : sets | std::views::reverse) {
      Append(stated.defines, set->defines);
      Append(stated.undefines, set->undefines);
    }
    return stated;
  }
};

auto Expand(
    const SourceSet& table, slang::SourceManager& sources,
    source::SpanTableBuilder& numbering) -> diag::Result<ExpandedSet> {
  auto listed = ReadCommandFiles(table.command_files, sources, numbering);
  if (!listed) {
    return std::unexpected(std::move(listed.error()));
  }
  return ExpandedSet{.listed = *std::move(listed), .table = &table};
}

// Where one library of a build stands in it.
struct LibraryInBuild {
  const Manifest* declaration;
  // The sources read for it, the more specific after what they stand on: the
  // library's alone where something depends on it, and the design's after
  // them where it is the one being built.
  std::vector<const ExpandedSet*> sets;
  // Every macro its text is read under: the build's, then its own.
  Macros macros;
  // What the front end calls its library; empty for the build's default one.
  std::string front_end_library;
  bool single_unit;
};

// Reads one library in compilation units of its own, one for all its files or
// one per file (LRM 3.12.1), each under the macros it is given, the include
// directories the command line gave and then its own, and none of another
// library's. A file it lists more than once, under any spelling of its path, is
// one file of it, read where it is first listed, as the front end reads a
// command file given with '-F'; another library listing the same file reads it
// into itself as well. What it offers its dependents is searched by every unit
// of the build besides, after what each was given for itself; an include is
// taken from the first directory holding it.
auto AddLibrary(
    const LibraryInBuild& library, std::span<const std::string> command_incdir,
    slang::driver::Driver& driver, source::SpanTableBuilder& numbering,
    slang::Diagnostics& warnings) -> diag::Result<void> {
  const Manifest& manifest = *library.declaration;
  slang::driver::SeparateUnitOptions how{
      .includePaths = {command_incdir.begin(), command_incdir.end()},
      .defines = library.macros.defines,
      .undefines = library.macros.undefines,
      .libraryName = library.front_end_library,
      .warningOptions = {},
      .searchDirectories = {},
      .searchExtensions = {},
      .standalone = true};
  std::vector<std::string> files;
  std::set<std::filesystem::path> listed;
  const std::shared_ptr<const source::SpanTable> spans = numbering.Table();
  for (const ExpandedSet* expanded : library.sets) {
    for (const SourceSet* set : expanded->InReadingOrder()) {
      if (auto checked = CheckWhatEachPathNames(*set, *spans, warnings);
          !checked) {
        return checked;
      }
      for (const DeclaredPath& file : set->files) {
        if (listed.insert(observed::Canonical(file.path)).second) {
          files.push_back(file.path);
        }
      }
      Append(how.includePaths, PathsOf(set->incdir));
      Append(how.searchDirectories, PathsOf(set->searchdir));
      Append(how.searchExtensions, set->searchext);
    }
  }
  Append(how.includePaths, PathsOf(manifest.library.export_incdir));

  const std::span<const std::string> all_files = files;
  const std::size_t files_per_unit = library.single_unit ? files.size() : 1;
  for (std::size_t at = 0; at < files.size(); at += files_per_unit) {
    driver.sourceLoader.addSeparateUnit(
        all_files.subspan(at, files_per_unit), how);
  }
  AddIncludeDirectories(
      manifest.library.export_incdir, *spans, driver, warnings);
  return {};
}

}  // namespace

auto ApplyDeclarations(
    const Declarations& declared, slang::driver::Driver& driver,
    source::SpanTableBuilder& numbering) -> diag::Result<slang::Diagnostics> {
  // The front end names a file it reads by the path it resolves to, so a port's
  // files are named so too, wherever the links of a store lead.
  for (const std::filesystem::path& file : declared.published_files) {
    if (const std::error_code ec =
            frontend::TreatAsPublished(driver, file.string())) {
      return diag::Fail(
          diag::DiagCode::kHostIoError, "cannot read '{}' ({})", file.string(),
          ec.message());
    }
  }

  const Manifest& root = declared.root;
  std::vector<std::string> command_incdir;
  for (const auto& dir : driver.sourceManager.getUserDirectories()) {
    command_incdir.push_back(dir.string());
  }
  auto root_library =
      Expand(root.library.sources, driver.sourceManager, numbering);
  if (!root_library) {
    return std::unexpected(std::move(root_library.error()));
  }
  auto design = Expand(root.design.sources, driver.sourceManager, numbering);
  if (!design) {
    return std::unexpected(std::move(design.error()));
  }
  // A text macro is named by its name alone (LRM 3.13), and one library's
  // exported header is read by every library including it, so a value the
  // build gives a macro is every library's, ahead of what each states for
  // itself. The build gives it on the command line, which stands, and in the
  // design run of the root.
  const Macros build =
      Macros{
          .defines = driver.options.defines,
          .undefines = driver.options.undefines}
          .Then(design->StatedMacros());
  // Which compilation-unit model (LRM 3.12.1) a library's text is read under is
  // selection, so the command line's answer replaces every library's own.
  const auto single_unit = [&](const Manifest& library) {
    return driver.options.singleUnit.value_or(
        library.single_unit.value_or(false));
  };

  // Every cell compiled here belongs to the declared library: it is this
  // build's default library (LRM 33.3.1).
  if (!driver.options.defaultLibName) {
    driver.options.defaultLibName = LibraryName(root.library);
  }
  driver.options.libraryLiblists[*driver.options.defaultLibName] =
      LibraryListOf(root, *driver.options.defaultLibName);
  slang::Diagnostics warnings;
  if (auto ok = AddLibrary(
          {.declaration = &root,
           .sets = {&*root_library, &*design},
           .macros = build.Then(root_library->StatedMacros()),
           .front_end_library = "",
           .single_unit = single_unit(root)},
          command_incdir, driver, numbering, warnings);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  for (const Manifest& reached : declared.dependencies) {
    const std::string name = LibraryName(reached.library);
    driver.options.libraryLiblists[name] = LibraryListOf(reached, name);
    auto library =
        Expand(reached.library.sources, driver.sourceManager, numbering);
    if (!library) {
      return std::unexpected(std::move(library.error()));
    }
    if (auto ok = AddLibrary(
            {.declaration = &reached,
             .sets = {&*library},
             .macros = build.Then(library->StatedMacros()),
             .front_end_library = name,
             .single_unit = single_unit(reached)},
            command_incdir, driver, numbering, warnings);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }

  // The front end keeps the first override it is given of a parameter, so the
  // command line's go ahead of the declared ones.
  driver.options.paramOverrides.insert(
      driver.options.paramOverrides.end(), root.design.params.begin(),
      root.design.params.end());
  if (driver.options.topModules.empty()) {
    driver.options.topModules = root.design.top;
  }
  return warnings;
}

namespace {

// The dialect `coalesce_comb_updates` names, as a library or the command line
// states it.
auto DialectOf(bool coalesces) -> support::CombinationalUpdates {
  return coalesces ? support::CombinationalUpdates::kPerInterval
                   : support::CombinationalUpdates::kPerChange;
}

}  // namespace

auto ResolveCliOptions(
    const CliOptions& opts, const Declarations* declared,
    std::string_view root_library, CommandKind cmd,
    std::span<const std::string> simulation_args) -> diag::Result<ParsedArgs> {
  ParsedArgs out;
  out.simulation_args.assign(simulation_args.begin(), simulation_args.end());
  out.formatting = opts.format.value_or(false) ? driver::SourceFormatting::kOn
                                               : driver::SourceFormatting::kOff;
  if (opts.optimization) {
    auto level = ParseOptimizationLevel(*opts.optimization);
    if (!level) {
      return diag::Fail(
          diag::DiagCode::kHostInvalidCliArgs,
          "'{}' given to '-O' is not one of 0, 1, 2 and 3", *opts.optimization);
    }
    out.code_gen.optimization = *level;
  }
  out.code_gen.debug_info = opts.debug_info.value_or(false)
                                ? driver::DebugInfo::kLineTablesOnly
                                : driver::DebugInfo::kNone;
  out.link_time = opts.link_time.value_or(false)
                      ? driver::LinkTimeOptimization::kThin
                      : driver::LinkTimeOptimization::kNone;
  if (opts.sanitize) {
    auto sanitizer = ParseSanitizer(*opts.sanitize);
    if (!sanitizer) {
      return diag::Fail(
          diag::DiagCode::kHostInvalidCliArgs,
          "'{}' given to '--sanitize' is not 'address'", *opts.sanitize);
    }
    out.code_gen.sanitizer = *sanitizer;
  }
  if (opts.runtime_statistics.value_or(false)) {
    // The library built to count is the plain one counting, and the one built
    // for the sanitizer counts nothing.
    switch (out.code_gen.sanitizer) {
      case support::Sanitizer::kNone:
        break;
      case support::Sanitizer::kAddress:
        return diag::Fail(
            diag::DiagCode::kHostInvalidCliArgs,
            "'--runtime-statistics' and '--sanitize' cannot be given together");
    }
    out.runtime_statistics = driver::RuntimeStatistics::kKept;
  }
  out.pch = opts.no_pch.value_or(false) ? driver::pch::Policy::kSkip
                                        : driver::pch::Policy::kAttempt;
  out.cxx = opts.cxx;
  auto width = ResolveCompileWidth(opts.jobs);
  if (!width) {
    return std::unexpected(std::move(width.error()));
  }
  out.compile_width = *width;
  if (opts.out && !opts.out->empty()) {
    out.out = std::filesystem::path(*opts.out);
  }
  out.store = driver::LocateStore(
      opts.cache_dir && !opts.cache_dir->empty()
          ? std::optional<std::filesystem::path>{*opts.cache_dir}
          : std::nullopt);
  if (opts.verify_cache.value_or(false)) {
    out.cache_mode = driver::CacheMode::kVerify;
  } else if (opts.rebuild.value_or(false)) {
    out.cache_mode = driver::CacheMode::kRebuild;
  }

  // The declared foreign inputs are the base, a library's before those of what
  // depends on it; the command line's are extras this invocation adds, so they
  // follow.
  if (declared != nullptr) {
    const Manifest& root = declared->root;
    out.library_name = root.library.name;
    const auto link = [&](const SourceSet& sources) {
      const driver::ForeignPreprocessing preprocessing{
          .defines = sources.dpi_defines,
          .incdir = {sources.dpi_incdir.begin(), sources.dpi_incdir.end()}};
      for (const std::string& path : sources.dpi) {
        out.dpi_link_inputs.push_back(
            driver::DpiLinkRequest{
                .path = path, .preprocessing = preprocessing});
      }
    };
    // What triggers a combinational procedure is how each library's units
    // are compiled, so each library's own answer is kept for its units, under
    // the library they are compiled in.
    const auto state_dialect = [&](const Manifest& library,
                                   std::string_view compiled_in) {
      if (library.coalesce_comb_updates.has_value()) {
        out.combinational_updates.by_library.insert_or_assign(
            std::string{compiled_in},
            DialectOf(*library.coalesce_comb_updates));
      }
    };
    // A library naming no file its notices are in has nothing for a program
    // to carry.
    const auto note = [&](const DeclaredLibrary& library) {
      if (library.license_files.empty()) {
        return;
      }
      out.library_notices.push_back(
          driver::LibraryNotices{
              .name = LibraryName(library),
              .files = {
                  library.license_files.begin(), library.license_files.end()}});
    };
    for (const Manifest& reached : declared->dependencies) {
      link(reached.library.sources);
      state_dialect(reached, LibraryName(reached.library));
      note(reached.library);
    }
    state_dialect(root, root_library);
    link(root.library.sources);
    link(root.design.sources);
    note(root.library);
    // Whether an assertion is checked or a covergroup sampled is asked of a
    // whole run, so it is the build's to say and the root's answer covers every
    // library.
    if (root.assertions) {
      out.assertions = *root.assertions;
    }
    if (root.covergroups) {
      out.covergroups = *root.covergroups;
    }
  }
  auto libraries = SharedLibrariesNamedBy(opts.object_code_switches);
  if (!libraries) {
    return std::unexpected(std::move(libraries.error()));
  }
  const auto named = [&](const std::vector<std::string>& paths) {
    for (const std::string& path : paths) {
      out.dpi_link_inputs.push_back(
          driver::DpiLinkRequest{.path = path, .preprocessing = {}});
    }
  };
  named(opts.dpi_link);
  named(*libraries);

  if (opts.assertions) {
    auto policy = ParseAssertionPolicy(*opts.assertions);
    if (!policy) {
      return diag::Fail(
          diag::DiagCode::kHostInvalidCliArgs,
          "'{}' given to '--assertions' is neither 'check' nor 'skip'",
          *opts.assertions);
    }
    out.assertions = *policy;
  }
  if (opts.covergroups) {
    auto policy = ParseCovergroupPolicy(*opts.covergroups);
    if (!policy) {
      return diag::Fail(
          diag::DiagCode::kHostInvalidCliArgs,
          "'{}' given to '--covergroups' is neither 'sample' nor 'skip'",
          *opts.covergroups);
    }
    out.covergroups = *policy;
  }
  if (opts.coalesce_comb_updates.has_value()) {
    out.combinational_updates.every_library =
        DialectOf(*opts.coalesce_comb_updates);
  }

  if (opts.backend) {
    auto backend = ParseBackend(*opts.backend);
    if (!backend) {
      return diag::Fail(
          diag::DiagCode::kHostInvalidCliArgs,
          "'{}' given to '--backend' is neither 'cpp' nor 'llvm'",
          *opts.backend);
    }
    out.backend = *backend;
  }

  if (opts.mir_enable_passes) {
    auto overrides = ParseMirPassOverrides(*opts.mir_enable_passes);
    if (!overrides) {
      return std::unexpected(std::move(overrides.error()));
    }
    out.mir_passes.overrides = *std::move(overrides);
  }
  if (opts.process_hints) {
    auto hints = ParseProcessHints(*opts.process_hints);
    if (!hints) {
      return std::unexpected(std::move(hints.error()));
    }
    out.process_hints = *hints;
  }
  out.mir_passes.verifier = opts.mir_verify_each.value_or(false)
                                ? mir_transform::VerifierKind::kEachStep
                                : FindCommand(cmd).mir_verifier;

  if (RequiresOut(cmd) && !out.out) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidCliArgs, "'{}' requires '--out'",
        CommandSpelling(cmd));
  }
  return out;
}

}  // namespace lyra::cli
