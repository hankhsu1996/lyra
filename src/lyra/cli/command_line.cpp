#include "lyra/cli/command_line.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <expected>
#include <filesystem>
#include <format>
#include <initializer_list>
#include <iterator>
#include <memory>
#include <optional>
#include <ranges>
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
#include "lyra/driver/pch.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/frontend/load.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/mir_transform/transform.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/status/status.hpp"
#include "lyra/support/assertion_policy.hpp"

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

// Each option Lyra adds to the command line, as one thing a command either
// acts on or does not. The words that are no option count too: the source files
// the front end is given, which a command reading no design has nobody to read,
// and the simulation's own arguments, which a command running no simulation has
// nobody to hand.
enum class LyraOption : std::uint8_t {
  kColor,
  kNoColor,
  kFormat,
  kAssertions,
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
  kSourceFiles,
  kSimulationArgs,
};

constexpr std::size_t kLyraOptionCount =
    static_cast<std::size_t>(LyraOption::kSimulationArgs) + 1;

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

// What every command reading a design acts on: its source files, how its
// report is coloured, where the design's declaration is and the ports its
// supported libraries are taken from, whether its lock may change, whether the
// run reports on itself, and how it shows what it is doing meanwhile.
constexpr OptionSet kReadsADesign = {
    LyraOption::kSourceFiles, LyraOption::kColor,
    LyraOption::kNoColor,     LyraOption::kConfig,
    LyraOption::kPorts,       LyraOption::kLocked,
    LyraOption::kTimeTrace,   LyraOption::kTimeTraceGranularity,
    LyraOption::kStatsFile,   LyraOption::kProgress};
// What every command lowering the design acts on besides: the policy lowering
// follows.
constexpr OptionSet kLowersADesign =
    kReadsADesign | OptionSet{LyraOption::kAssertions};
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
                       LyraOption::kCxx,
                       LyraOption::kJobs,
                       LyraOption::kBackend,
                       LyraOption::kDpiLink,
                       LyraOption::kSvRoot,
                       LyraOption::kSvLib,
                       LyraOption::kSvLiblist};

// Where a command shows what it is doing when nobody said. The error stream
// carries it, so the answer follows from what else the command's streams are
// for: one whose product is what it prints shows nothing, one that runs the
// design leaves a stream that is not a terminal to the program, and the rest
// show it wherever that stream goes.
enum class SaysStatus : std::uint8_t { kNever, kOnATerminal, kAlways };

// Every command in one place: how it is spelled, and the facts a command
// decides rather than inherits -- whether it needs somewhere to write, where it
// says how far it has got, which options it acts on, and whether the words
// after it name libraries. A command is named by a verb and an object, with an
// empty object for a verb that stands alone. The
// usage text, the parse, the output check, and the check that refuses an option
// a command does not act on all read this table, so adding a command is one row
// that has to say all of it, rather than several lists that drift apart.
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
  // As `cargo update` names packages, rather than the front end's sources.
  bool names_libraries = false;
};

// Entries sharing a verb stay adjacent: the usage line groups them by that
// adjacency into `dump hir|mir|lir|llvm`.
constexpr auto kCommands = std::to_array<CommandSpec>(
    {{.verb = "check",
      .object = "",
      .kind = CommandKind::kCheck,
      .requires_out = false,
      .status = SaysStatus::kAlways,
      .takes = kReadsADesign},
     {.verb = "dump",
      .object = "ast",
      .kind = CommandKind::kDumpAst,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kReadsADesign},
     {.verb = "dump",
      .object = "hir",
      .kind = CommandKind::kDumpHir,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kLowersADesign},
     {.verb = "dump",
      .object = "mir",
      .kind = CommandKind::kDumpMir,
      .requires_out = false,
      .mir_verifier = mir_transform::VerifierKind::kNone,
      .status = SaysStatus::kNever,
      .takes = kRewritesMir},
     {.verb = "dump",
      .object = "lir",
      .kind = CommandKind::kDumpLir,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kRewritesMir},
     {.verb = "dump",
      .object = "llvm",
      .kind = CommandKind::kDumpLlvm,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes = kRewritesMir},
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
                   LyraOption::kSvLib, LyraOption::kSvLiblist}},
     {.verb = "build",
      .object = "",
      .kind = CommandKind::kBuild,
      .requires_out = false,
      .status = SaysStatus::kAlways,
      .takes = kBuildsAProgram | OptionSet{LyraOption::kOut}},
     {.verb = "run",
      .object = "",
      .kind = CommandKind::kRun,
      .requires_out = false,
      .status = SaysStatus::kOnATerminal,
      .takes = kBuildsAProgram | OptionSet{LyraOption::kSimulationArgs}},
     {.verb = "cache",
      .object = "clear",
      .kind = CommandKind::kCacheClear,
      .requires_out = false,
      .status = SaysStatus::kNever,
      .takes =
          {LyraOption::kColor, LyraOption::kNoColor, LyraOption::kCacheDir}},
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
      .names_libraries = true}});

// How an option is spelled on the command line.
auto Spelling(LyraOption option) -> std::string_view {
  switch (option) {
    case LyraOption::kColor:
      return "--color";
    case LyraOption::kNoColor:
      return "--no-color";
    case LyraOption::kFormat:
      return "--format";
    case LyraOption::kAssertions:
      return "--assertions";
    case LyraOption::kCoalesceCombUpdates:
      return "--coalesce-comb-updates";
    case LyraOption::kConfig:
      return "--config";
    case LyraOption::kPorts:
      return "--ports";
    case LyraOption::kLocked:
      return "--locked";
    case LyraOption::kOptimization:
      return "-O";
    case LyraOption::kDebugInfo:
      return "-g";
    case LyraOption::kLinkTime:
      return "--lto";
    case LyraOption::kSanitize:
      return "--sanitize";
    case LyraOption::kRuntimeStatistics:
      return "--runtime-statistics";
    case LyraOption::kNoPch:
      return "--no-pch";
    case LyraOption::kCacheDir:
      return "--cache-dir";
    case LyraOption::kRebuild:
      return "--rebuild";
    case LyraOption::kCxx:
      return "--cxx";
    case LyraOption::kJobs:
      return "--jobs";
    case LyraOption::kOut:
      return "--out";
    case LyraOption::kBackend:
      return "--backend";
    case LyraOption::kDpiLink:
      return "--dpi-link";
    case LyraOption::kSvRoot:
      return "-sv_root";
    case LyraOption::kSvLib:
      return "-sv_lib";
    case LyraOption::kSvLiblist:
      return "-sv_liblist";
    case LyraOption::kTimeTrace:
      return "--time-trace";
    case LyraOption::kTimeTraceGranularity:
      return "--time-trace-granularity";
    case LyraOption::kStatsFile:
      return "--stats-file";
    case LyraOption::kProgress:
      return "--progress";
    case LyraOption::kMirEnablePasses:
      return "--mir-enable-passes";
    case LyraOption::kMirVerifyEach:
      return "--mir-verify-each";
    case LyraOption::kProcessHints:
      return "--process-hints";
    case LyraOption::kSimulationArgs:
      return "--";
    case LyraOption::kSourceFiles:
      break;
  }
  throw InternalError("an option has no spelling");
}

// Whether the caller gave any `Switch` of LRM Annex J.
template <class Switch>
auto GivesObjectCodeSwitch(const CliOptions& opts) -> bool {
  return std::ranges::any_of(
      opts.object_code_switches, [](const ObjectCodeSwitch& given) {
        return std::holds_alternative<Switch>(given);
      });
}

// Whether the caller gave the option.
auto IsGiven(
    LyraOption option, const CliOptions& opts, const WordsBesideOptions& words)
    -> bool {
  switch (option) {
    case LyraOption::kColor:
      return opts.color.has_value();
    case LyraOption::kNoColor:
      return opts.no_color.has_value();
    case LyraOption::kFormat:
      return opts.format.has_value();
    case LyraOption::kAssertions:
      return opts.assertions.has_value();
    case LyraOption::kCoalesceCombUpdates:
      return opts.coalesce_comb_updates.has_value();
    case LyraOption::kConfig:
      return opts.config.has_value();
    case LyraOption::kPorts:
      return opts.ports.has_value();
    case LyraOption::kLocked:
      return opts.locked.has_value();
    case LyraOption::kOptimization:
      return opts.optimization.has_value();
    case LyraOption::kDebugInfo:
      return opts.debug_info.has_value();
    case LyraOption::kLinkTime:
      return opts.link_time.has_value();
    case LyraOption::kSanitize:
      return opts.sanitize.has_value();
    case LyraOption::kRuntimeStatistics:
      return opts.runtime_statistics.has_value();
    case LyraOption::kNoPch:
      return opts.no_pch.has_value();
    case LyraOption::kCacheDir:
      return opts.cache_dir.has_value();
    case LyraOption::kRebuild:
      return opts.rebuild.has_value();
    case LyraOption::kCxx:
      return opts.cxx.has_value();
    case LyraOption::kJobs:
      return opts.jobs.has_value();
    case LyraOption::kOut:
      return opts.out.has_value();
    case LyraOption::kBackend:
      return opts.backend.has_value();
    case LyraOption::kDpiLink:
      return !opts.dpi_link.empty();
    case LyraOption::kSvRoot:
      return GivesObjectCodeSwitch<SvRoot>(opts);
    case LyraOption::kSvLib:
      return GivesObjectCodeSwitch<SvLib>(opts);
    case LyraOption::kSvLiblist:
      return GivesObjectCodeSwitch<SvLiblist>(opts);
    case LyraOption::kTimeTrace:
      return opts.time_trace.has_value();
    case LyraOption::kTimeTraceGranularity:
      return opts.time_trace_granularity.has_value();
    case LyraOption::kStatsFile:
      return opts.stats_file.has_value();
    case LyraOption::kProgress:
      return opts.progress.has_value();
    case LyraOption::kMirEnablePasses:
      return opts.mir_enable_passes.has_value();
    case LyraOption::kMirVerifyEach:
      return opts.mir_verify_each.has_value();
    case LyraOption::kProcessHints:
      return opts.process_hints.has_value();
    case LyraOption::kSourceFiles:
      return words.source_files;
    case LyraOption::kSimulationArgs:
      return words.simulation_args;
  }
  throw InternalError("an option has no reading");
}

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

// The command the leading words name, and how many leading words it takes.
struct ParsedCommand {
  NamedCommand command;
  std::size_t words = 0;
};

// The command `spec` names, read from `words` after the `named_by` words that
// name it: with the libraries that follow, up to the first option, where it
// takes libraries.
auto CommandOf(
    const CommandSpec& spec, std::span<char* const> words, std::size_t named_by)
    -> ParsedCommand {
  ParsedCommand parsed{
      .command = {.kind = spec.kind, .libraries = {}}, .words = named_by};
  if (!spec.names_libraries) {
    return parsed;
  }
  for (const char* word : words.subspan(named_by)) {
    if (std::string_view(word).starts_with('-')) {
      break;
    }
    parsed.command.libraries.emplace_back(word);
    ++parsed.words;
  }
  return parsed;
}

// Reads the leading words that name the command. They are positional and
// consumed here rather than registered as options, because a command chooses
// which options even apply.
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
    if (spec.object.empty()) return CommandOf(spec, words, 1);
    if (spec.object == object) return CommandOf(spec, words, 2);
    objects.emplace_back(spec.object);
  }
  if (objects.empty()) {
    return std::unexpected(NoSuchCommand(verb));
  }
  return diag::Fail(
      diag::DiagCode::kHostInvalidCliArgs, "'{}' requires {}", verb,
      QuotedList(objects, "or"));
}

}  // namespace

void RegisterCliOptions(slang::CommandLine& cmd, CliOptions& opts) {
  cmd.add(
      "--color", opts.color,
      "force ANSI color in diagnostics, overriding TTY detection");
  cmd.add("--no-color", opts.no_color, "disable ANSI color in diagnostics");
  cmd.add(
      "--format", opts.format,
      "reformat the emitted C++ with the clang-format on the PATH");
  cmd.add(
      "--assertions", opts.assertions,
      "hold the design to its assertions, or leave them out of the build",
      "check|skip");
  cmd.add(
      "--coalesce-comb-updates", opts.coalesce_comb_updates,
      "trigger an always_comb or always_latch by the net change an execution "
      "of another leaves, not by each change it makes, so a value written and "
      "written back is no change");
  cmd.add(
      "--config", opts.config,
      "read this lyra.toml instead of searching for one", "<file>",
      slang::CommandLineFlags::FilePath);
  cmd.add(
      "--ports", opts.ports,
      "take the ports of supported libraries from this store instead of the "
      "one Lyra ships",
      "<dir>", slang::CommandLineFlags::FilePath);
  cmd.add(
      "--locked", opts.locked,
      "refuse to build where the project's lyra.lock would have to change");
  cmd.add(
      "-O", opts.optimization,
      "how hard the design's code is optimized, as a C++ compiler's -O: a "
      "higher level builds slower and simulates faster; 0 when not given",
      "0|1|2|3");
  cmd.add(
      "-g", opts.debug_info,
      "state the source file and line of the program's code, which a "
      "debugger, a profiler and a sanitizer's report read");
  cmd.add(
      "--lto", opts.link_time,
      "optimize the design together with the runtime it calls, at the link, "
      "at the level -O gives");
  cmd.add(
      "--sanitize", opts.sanitize,
      "build the program to check its memory as it runs: a read or write of "
      "storage that has ended, or was never its own, ends the run with a "
      "report",
      "address");
  cmd.add(
      "--runtime-statistics", opts.runtime_statistics,
      "link the runtime built to count its run -- its scheduling work, and "
      "the time and memory each procedure and scope took -- which a run "
      "writes to the file its +lyra+stats=<file> names");
  cmd.add(
      "--no-pch", opts.no_pch,
      "compile the C++ backend's output without a precompiled header");
  cmd.add(
      "--cache-dir", opts.cache_dir,
      "where built programs, compiled units and prepared headers are kept for "
      "reuse",
      "<dir>", slang::CommandLineFlags::FilePath);
  cmd.add(
      "--rebuild", opts.rebuild,
      "build as though nothing were kept, and keep what is built");
  cmd.add(
      "--cxx", opts.cxx,
      "host C++ compiler a program is compiled and linked with: a path, or a "
      "name found on PATH; clang++, then c++, when not given",
      "<program>");
  cmd.add(
      "-j,--jobs", opts.jobs,
      "how many of the design's units to build at once; "
      "0 asks for one per processor",
      "<count>");
  cmd.add(
      "-o,--out", opts.out,
      "where to write the output: the program for `build`, the project "
      "directory for `emit cpp`",
      "<path>", slang::CommandLineFlags::FilePath);
  cmd.add(
      "--backend", opts.backend,
      "which backend turns the design into a program; llvm when not given",
      "cpp|llvm");
  cmd.add(
      "--dpi-link", opts.dpi_link,
      "foreign code a DPI-C import is defined in: a C or C++ source, which is "
      "compiled, or an object, archive or shared library, linked as it is",
      "<file>", slang::CommandLineFlags::FilePath);
  // LRM Annex J spells these with one dash, which the parser also reads as
  // the long name. A root applies only to the paths after it, so each
  // occurrence is kept in the order given.
  const auto keep = [&opts](auto make) {
    return [&opts, make](std::string_view value) {
      opts.object_code_switches.emplace_back(make(std::string(value)));
      return std::string();
    };
  };
  cmd.add(
      "--sv_root",
      keep([](std::string value) { return SvRoot{std::move(value)}; }),
      "the directory each later relative '-sv_lib' and '-sv_liblist' path is "
      "taken from; the working directory before any",
      "<dir>");
  cmd.add(
      "--sv_lib",
      keep([](std::string value) { return SvLib{std::move(value)}; }),
      "a shared library of DPI-C foreign code, named without its '.so'",
      "<path>");
  cmd.add(
      "--sv_liblist",
      keep([](std::string value) { return SvLiblist{std::move(value)}; }),
      "a bootstrap file naming shared libraries of DPI-C foreign code, one a "
      "line after '#!SV_LIBRARIES'",
      "<file>");
  cmd.add(
      "--time-trace", opts.time_trace,
      "write where this run's time went, per stage, unit, scope and function, "
      "as a Chrome trace",
      "<file>", slang::CommandLineFlags::FilePath);
  cmd.add(
      "--time-trace-granularity", opts.time_trace_granularity,
      "leave out of the time trace any span shorter than this many "
      "microseconds; 500 when not given",
      "<us>");
  cmd.add(
      "--stats-file", opts.stats_file,
      "write this run's numbers as JSON: each stage's peak memory, what each "
      "unit wrote, and how long each tool the build ran took",
      "<file>", slang::CommandLineFlags::FilePath);
  cmd.add(
      "--progress", opts.progress,
      "how the command shows what it is doing: redrawn in place on a "
      "terminal and a line at intervals elsewhere (auto), lines wherever it "
      "is written (plain), or nothing (none)",
      "auto|plain|none");
  cmd.add(
      "--mir-enable-passes", opts.mir_enable_passes,
      "run (+Name) or skip (-Name) each named optional rewrite of MIR, or "
      "skip every one (none), for finding which one changed an answer",
      "<+Name|-Name,...>|none");
  cmd.add(
      "--process-hints", opts.process_hints,
      "state (+Name) or leave out (-Name) each named hint a process gives the "
      "run before it runs, which the run may use to do less work, or leave "
      "out every one (none); every one is stated unless left out",
      "<+Name|-Name,...>|none");
  cmd.add(
      "--mir-verify-each", opts.mir_verify_each,
      "check MIR with every check, as lowered, after every optional rewrite "
      "and on reaching each phase, rather than with what every build checks, "
      "once after the last");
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

void PrintHelp(slang::driver::Driver& driver) {
  // The usage line is rendered from the program name, so naming the program
  // "lyra <command>" is what puts the command word where a reader expects it.
  driver.cmdLine.setProgramName("lyra <command>");
  fmt::print(
      "{}", driver.cmdLine.getHelpText(
                std::format(
                    "lyra -- a SystemVerilog simulator\n\ncommands: {}\n\n"
                    "Everything after a standalone `--` is the simulation's "
                    "own argv, "
                    "which is where\nplusargs go.",
                    CommandList())));
}

auto TakeCommandWords(std::vector<char*>& words) -> diag::Result<NamedCommand> {
  auto parsed = ParseCommand(
      std::span<char* const>(words).subspan(words.empty() ? 0 : 1));
  if (!parsed) {
    return std::unexpected(std::move(parsed.error()));
  }
  // What the parser sees is the program name followed by options and sources.
  words.erase(
      std::next(words.begin()),
      std::next(words.begin(), 1 + static_cast<std::ptrdiff_t>(parsed->words)));
  return std::move(parsed->command);
}

void PredefineToolIdentity(slang::driver::Driver& driver) {
  driver.options.defines.emplace(driver.options.defines.begin(), "__lyra__=1");
}

namespace {

// The refusal of `option`, given to `cmd`, which the commands `taken_by` act
// on.
auto RefusalOf(LyraOption option, CommandKind cmd, const std::string& taken_by)
    -> diag::Diagnostic {
  switch (option) {
    case LyraOption::kSimulationArgs:
      return diag::Make(
          diag::DiagCode::kHostInvalidCliArgs,
          "arguments after '{}' mean nothing to '{}'; they are taken by {}",
          Spelling(option), CommandSpelling(cmd), taken_by);
    case LyraOption::kSourceFiles: {
      auto refused = diag::Make(
          diag::DiagCode::kHostInvalidCliArgs,
          "source files mean nothing to '{}'; they are taken by {}",
          CommandSpelling(cmd), taken_by);
      // A word after an option is a source to the front end, so a library
      // named there reads as one.
      if (FindCommand(cmd).names_libraries) {
        return std::move(refused).WithNote(
            "name the libraries right after '{}'", CommandSpelling(cmd));
      }
      return refused;
    }
    case LyraOption::kColor:
    case LyraOption::kNoColor:
    case LyraOption::kFormat:
    case LyraOption::kAssertions:
    case LyraOption::kCoalesceCombUpdates:
    case LyraOption::kConfig:
    case LyraOption::kPorts:
    case LyraOption::kLocked:
    case LyraOption::kOptimization:
    case LyraOption::kDebugInfo:
    case LyraOption::kLinkTime:
    case LyraOption::kSanitize:
    case LyraOption::kRuntimeStatistics:
    case LyraOption::kNoPch:
    case LyraOption::kCacheDir:
    case LyraOption::kRebuild:
    case LyraOption::kCxx:
    case LyraOption::kJobs:
    case LyraOption::kOut:
    case LyraOption::kBackend:
    case LyraOption::kDpiLink:
    case LyraOption::kSvRoot:
    case LyraOption::kSvLib:
    case LyraOption::kSvLiblist:
    case LyraOption::kTimeTrace:
    case LyraOption::kTimeTraceGranularity:
    case LyraOption::kStatsFile:
    case LyraOption::kProgress:
    case LyraOption::kMirEnablePasses:
    case LyraOption::kMirVerifyEach:
    case LyraOption::kProcessHints:
      return diag::Make(
          diag::DiagCode::kHostInvalidCliArgs,
          "'{}' means nothing to '{}'; it is taken by {}", Spelling(option),
          CommandSpelling(cmd), taken_by);
  }
  throw InternalError("an option has no refusal");
}

}  // namespace

auto RefuseOptionsNotTaken(
    const CliOptions& opts, CommandKind cmd, const WordsBesideOptions& words)
    -> std::vector<diag::Diagnostic> {
  std::vector<diag::Diagnostic> refused;
  for (std::size_t i = 0; i < kLyraOptionCount; ++i) {
    const auto option = static_cast<LyraOption>(i);
    if (!IsGiven(option, opts, words) ||
        FindCommand(cmd).takes.Contains(option)) {
      continue;
    }
    std::vector<std::string> takers;
    for (const CommandSpec& spec : kCommands) {
      if (spec.takes.Contains(option)) {
        takers.push_back(CommandSpelling(spec.kind));
      }
    }
    refused.push_back(RefusalOf(option, cmd, QuotedList(takers, "and")));
  }
  return refused;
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
// writes it, under the front end's name for that warning, which the front end
// shows itself.
void WarnOfIncludeDirectory(
    const DeclaredPath& dir, std::error_code ec, const source::SpanTable& spans,
    slang::driver::Driver& driver) {
  slang::Diagnostic warning(
      slang::diag::CommandLineWarning,
      frontend::ShownLocation(spans.SpanOf(dir.declared_at)));
  warning << base::DiagMessage(
                 "cannot read include directory '{}' ({})", dir.path,
                 ec.message())
                 .TakeText();
  driver.diagEngine.issue(warning);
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
    slang::driver::Driver& driver) -> diag::Result<void> {
  for (const DeclaredPath& dir : set.incdir) {
    if (const std::error_code ec =
            GlobError(dir.path, slang::GlobMode::Directories)) {
      WarnOfIncludeDirectory(dir, ec, spans, driver);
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
    slang::driver::Driver& driver) {
  for (const DeclaredPath& dir : dirs) {
    if (const std::error_code ec =
            driver.sourceManager.addUserDirectories(dir.path)) {
      WarnOfIncludeDirectory(dir, ec, spans, driver);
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

// What every library of the build is read under ahead of what it declared for
// itself -- the macro naming the tool, then what the command line said about
// reading source: the front end keeps the first definition it is given of a
// macro, and an include is taken from the first directory holding it.
struct InvocationMaterial {
  std::vector<std::string> defines;
  std::vector<std::string> undefines;
  std::vector<std::string> incdir;
};

// Where one library of a build stands in it.
struct LibraryInBuild {
  const Manifest* declaration;
  // The sources read for it, the more specific after what they stand on: the
  // library's alone where something depends on it, and the design's after
  // them where it is the one being built.
  std::vector<const SourceSet*> sets;
  // What the front end calls its library; empty for the build's default one.
  std::string front_end_library;
  bool single_unit;
};

// Reads one library in compilation units of its own, one for all its files or
// one per file (LRM 3.12.1), each under the macros and include directories the
// command line gave and the library declared for itself, and none of another
// library's. What it offers its dependents is searched by every unit of the
// build besides, after what each was given for itself.
auto AddLibrary(
    const LibraryInBuild& library, const InvocationMaterial& invocation,
    slang::driver::Driver& driver, source::SpanTableBuilder& numbering)
    -> diag::Result<void> {
  const Manifest& manifest = *library.declaration;
  slang::driver::SeparateUnitOptions how{
      .includePaths = invocation.incdir,
      .defines = invocation.defines,
      .undefines = invocation.undefines,
      .libraryName = library.front_end_library,
      .warningOptions = {},
      .searchDirectories = {},
      .searchExtensions = {},
      .standalone = true};
  // What a set's command files list stands beneath the set itself, as the
  // library's own sources stand beneath the design's.
  std::vector<SourceSet> listed;
  listed.reserve(library.sets.size());
  std::vector<const SourceSet*> sets;
  for (const SourceSet* set : library.sets) {
    auto read =
        ReadCommandFiles(set->command_files, driver.sourceManager, numbering);
    if (!read) {
      return std::unexpected(std::move(read.error()));
    }
    sets.push_back(&listed.emplace_back(*std::move(read)));
    sets.push_back(set);
  }
  std::vector<std::string> files;
  const auto add = [](std::vector<std::string>& to,
                      std::span<const std::string> more) {
    to.insert(to.end(), more.begin(), more.end());
  };
  const std::shared_ptr<const source::SpanTable> spans = numbering.Table();
  for (const SourceSet* set : sets) {
    if (auto checked = CheckWhatEachPathNames(*set, *spans, driver); !checked) {
      return checked;
    }
    add(files, PathsOf(set->files));
    add(how.includePaths, PathsOf(set->incdir));
    add(how.undefines, set->undefines);
    add(how.searchDirectories, PathsOf(set->searchdir));
    add(how.searchExtensions, set->searchext);
  }
  for (const SourceSet* set : sets | std::views::reverse) {
    add(how.defines, set->defines);
  }
  add(how.includePaths, PathsOf(manifest.library.export_incdir));

  const std::span<const std::string> all_files = files;
  const std::size_t files_per_unit = library.single_unit ? files.size() : 1;
  for (std::size_t at = 0; at < files.size(); at += files_per_unit) {
    driver.sourceLoader.addSeparateUnit(
        all_files.subspan(at, files_per_unit), how);
  }
  AddIncludeDirectories(manifest.library.export_incdir, *spans, driver);
  return {};
}

}  // namespace

auto ApplyDeclarations(
    const Declarations& declared, slang::driver::Driver& driver,
    source::SpanTableBuilder& numbering) -> diag::Result<void> {
  // Ahead of every library, since adding one already warns at what its
  // declaration names, and a port's declaration is the port's text.
  for (const std::filesystem::path& tree : declared.published_trees) {
    if (const std::error_code ec =
            frontend::TreatAsPublished(driver, (tree / "...").string())) {
      return diag::Fail(
          diag::DiagCode::kHostIoError, "cannot read '{}' ({})", tree.string(),
          ec.message());
    }
  }

  const Manifest& root = declared.root;
  InvocationMaterial invocation{
      .defines = driver.options.defines,
      .undefines = driver.options.undefines,
      .incdir = {}};
  for (const auto& dir : driver.sourceManager.getUserDirectories()) {
    invocation.incdir.push_back(dir.string());
  }

  // Every cell compiled here belongs to the declared library: it is this
  // build's default library (LRM 33.3.1).
  if (!driver.options.defaultLibName) {
    driver.options.defaultLibName = LibraryName(root.library);
  }
  driver.options.libraryLiblists[*driver.options.defaultLibName] =
      LibraryListOf(root, *driver.options.defaultLibName);
  if (auto ok = AddLibrary(
          {.declaration = &root,
           .sets = {&root.library.sources, &root.design.sources},
           .front_end_library = "",
           .single_unit = driver.options.singleUnit.value_or(
               root.single_unit.value_or(false))},
          invocation, driver, numbering);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  for (const Manifest& reached : declared.dependencies) {
    const std::string name = LibraryName(reached.library);
    driver.options.libraryLiblists[name] = LibraryListOf(reached, name);
    if (auto ok = AddLibrary(
            {.declaration = &reached,
             .sets = {&reached.library.sources},
             .front_end_library = name,
             .single_unit = reached.single_unit.value_or(false)},
            invocation, driver, numbering);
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
  return {};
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
  out.rebuild = opts.rebuild.value_or(false);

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
    // Whether an assertion is checked changes nothing the design computes, so
    // it is the build's to say and the root's answer covers every library.
    if (root.assertions) {
      out.assertions = *root.assertions;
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
