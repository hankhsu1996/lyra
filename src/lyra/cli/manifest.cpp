#include "lyra/cli/manifest.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <filesystem>
#include <format>
#include <iterator>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <toml.hpp>
#include <utility>
#include <variant>
#include <vector>

#include <slang/analysis/AnalysisOptions.h>
#include <slang/ast/Compilation.h>
#include <slang/diagnostics/DiagnosticClient.h>
#include <slang/diagnostics/DiagnosticEngine.h>
#include <slang/diagnostics/Diagnostics.h>
#include <slang/driver/CompatSettings.h>
#include <slang/driver/Driver.h>
#include <slang/numeric/Time.h>
#include <slang/parsing/Lexer.h>
#include <slang/parsing/Preprocessor.h>
#include <slang/text/SourceLocation.h>
#include <slang/text/SourceManager.h>
#include <slang/util/Bag.h>
#include <slang/util/CommandLine.h>
#include <slang/util/LanguageVersion.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/cli/lock_file.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/frontend/load.hpp"
#include "lyra/frontend/reporter.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/observed/inputs.hpp"
#include "lyra/ports/port.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/support/assertion_policy.hpp"
#include "lyra/support/covergroup_policy.hpp"
#include "lyra/support/simple_identifier.hpp"
#include "lyra/toml_file/parse.hpp"

namespace lyra::cli {

namespace {

namespace fs = std::filesystem;

constexpr std::string_view kManifestFileName = "lyra.toml";

// Keys naming a property of one invocation or one machine, each with the
// option that says it, written out since not every one is its key with
// hyphens (`-O`). They are refused with the rule rather than as unrecognized,
// because whoever wrote one had a coherent idea and needs to hear why this
// file is not its home.
struct InvocationKey {
  std::string_view key;
  std::string_view option;
};

constexpr std::array<InvocationKey, 35> kInvocationKeys = {{
    {.key = "out", .option = "--out"},
    {.key = "error_limit", .option = "--error-limit"},
    {.key = "max_include_depth", .option = "--max-include-depth"},
    {.key = "max_parse_depth", .option = "--max-parse-depth"},
    {.key = "max_lexer_errors", .option = "--max-lexer-errors"},
    {.key = "max_hierarchy_depth", .option = "--max-hierarchy-depth"},
    {.key = "max_generate_steps", .option = "--max-generate-steps"},
    {.key = "max_constexpr_depth", .option = "--max-constexpr-depth"},
    {.key = "max_constexpr_steps", .option = "--max-constexpr-steps"},
    {.key = "max_constant_size", .option = "--max-constant-size"},
    {.key = "constexpr_backtrace_limit",
     .option = "--constexpr-backtrace-limit"},
    {.key = "max_instance_array", .option = "--max-instance-array"},
    {.key = "max_enum_values", .option = "--max-enum-values"},
    {.key = "max_udp_coverage_notes", .option = "--max-udp-coverage-notes"},
    {.key = "max_case_analysis_steps", .option = "--max-case-analysis-steps"},
    {.key = "max_loop_analysis_steps", .option = "--max-loop-analysis-steps"},
    {.key = "backend", .option = "--backend"},
    {.key = "optimization", .option = "-O"},
    {.key = "debug", .option = "-g"},
    {.key = "lto", .option = "--lto"},
    {.key = "sanitize", .option = "--sanitize"},
    {.key = "cxx", .option = "--cxx"},
    {.key = "format", .option = "--format"},
    {.key = "no_pch", .option = "--no-pch"},
    {.key = "rebuild", .option = "--rebuild"},
    {.key = "verify_cache", .option = "--verify-cache"},
    {.key = "cache_dir", .option = "--cache-dir"},
    {.key = "ports", .option = "--ports"},
    {.key = "locked", .option = "--locked"},
    {.key = "color", .option = "--color"},
    {.key = "no_color", .option = "--no-color"},
    {.key = "jobs", .option = "--jobs"},
    {.key = "time_trace", .option = "--time-trace"},
    {.key = "time_trace_granularity", .option = "--time-trace-granularity"},
    {.key = "stats_file", .option = "--stats-file"},
}};

// What each part of a front end that has processed its options is handed,
// which is what that part reads: the lexer's, the preprocessor's, the
// compilation's and the analysis's options. The source manager keeps the
// include order itself.
struct ProcessedOptions {
  slang::parsing::LexerOptions lexer;
  slang::parsing::PreprocessorOptions preprocessor;
  slang::ast::CompilationOptions compilation;
  slang::analysis::AnalysisOptions analysis;
};

template <typename Part>
auto HandedTo(const slang::Bag& bag) -> const Part& {
  const Part* handed = bag.get<Part>();
  if (handed == nullptr) {
    throw InternalError("the front end's option bag lacks a part's options");
  }
  return *handed;
}

auto ProcessedOptionsOf(const slang::driver::Driver& front_end)
    -> ProcessedOptions {
  const slang::Bag bag = front_end.createOptionBag();
  return ProcessedOptions{
      .lexer = HandedTo<slang::parsing::LexerOptions>(bag),
      .preprocessor = HandedTo<slang::parsing::PreprocessorOptions>(bag),
      .compilation = HandedTo<slang::ast::CompilationOptions>(bag),
      .analysis = front_end.getAnalysisOptions()};
}

// Where a front end that has processed its options hands a flag's value to the
// part that reads it.
using HeldFlag = std::variant<
    slang::ast::CompilationFlags, slang::analysis::AnalysisFlags,
    bool slang::parsing::LexerOptions::*,
    bool slang::parsing::PreprocessorOptions::*,
    bool (slang::SourceManager::*)() const>;

// An option the key turns on or off.
struct FlagOption {
  HeldFlag held_in;
};

// An option given once for each string of the key's list, whose values the
// front end keeps as a set, read off it by `resolved` as the option spells
// each one.
struct ListOption {
  auto (*resolved)(const ProcessedOptions& processed) -> std::set<std::string>;
};

// An option given one string, read off it by `resolved` as the front end names
// the value it keeps, which may be none.
struct ValueOption {
  auto (*resolved)(const ProcessedOptions& processed) -> std::set<std::string>;
};

// An option given one string, choosing one of a fixed set of modes, `modes` as
// the option spells each, where a mode gives other settings a value wherever
// their own options are not given. No part of the front end reads the mode
// once its options are processed, only what it gave.
struct ModeOption {
  auto (*modes)() -> std::vector<std::string>;
};

// The name the front end's `--compat` takes for `mode`.
auto CompatName(slang::driver::CompatMode mode) -> std::string_view {
  switch (mode) {
    case slang::driver::CompatMode::Default:
      return "default";
    case slang::driver::CompatMode::Vcs:
      return "vcs";
    case slang::driver::CompatMode::All:
      return "all";
  }
  throw InternalError("CompatName: invalid CompatMode");
}

auto CompatModes() -> std::vector<std::string> {
  std::vector<std::string> modes;
  for (const slang::driver::CompatMode mode :
       slang::driver::CompatMode_traits::values) {
    modes.emplace_back(CompatName(mode));
  }
  return modes;
}

auto LanguageVersionOf(const ProcessedOptions& processed)
    -> std::set<std::string> {
  return {std::string(slang::toString(processed.compilation.languageVersion))};
}

auto TimeScaleOf(const ProcessedOptions& processed) -> std::set<std::string> {
  const std::optional<slang::TimeScale>& scale =
      processed.compilation.defaultTimeScale;
  if (!scale) {
    return {};
  }
  return {scale->toString()};
}

// Whether a comment handler is one a translate-off format installs; the front
// end installs others of its own, for legacy protection and lint control.
auto IsTranslateOff(slang::parsing::CommentHandler::Kind kind) -> bool {
  switch (kind) {
    case slang::parsing::CommentHandler::TranslateOff:
      return true;
    case slang::parsing::CommentHandler::Protect:
    case slang::parsing::CommentHandler::LintOn:
    case slang::parsing::CommentHandler::LintOff:
    case slang::parsing::CommentHandler::LintSave:
    case slang::parsing::CommentHandler::LintRestore:
      return false;
  }
  throw InternalError("IsTranslateOff: invalid comment handler kind");
}

auto TranslateOffFormatsOf(const ProcessedOptions& processed)
    -> std::set<std::string> {
  std::set<std::string> formats;
  for (const auto& [common, starts] : processed.lexer.commentHandlers) {
    for (const auto& [start, handler] : starts) {
      if (IsTranslateOff(handler.kind)) {
        formats.insert(
            std::format("{},{},{}", common, start, handler.endRegion));
      }
    }
  }
  return formats;
}

auto IgnoredDirectivesOf(const ProcessedOptions& processed)
    -> std::set<std::string> {
  std::set<std::string> directives;
  for (const std::string_view directive :
       processed.preprocessor.ignoreDirectives) {
    directives.emplace(directive);
  }
  return directives;
}

}  // namespace

// A key naming an option of the front end's that a text is written for, with
// what the option sets: a setting of its own, read where the front end hands
// it to the part that reads it once its options are processed, the only place
// what the front end made of the option shows; or, for a mode, other options'
// settings. A key is the option's name with its words joined by underscores,
// as the other keys of the file are spelled.
struct FrontEndOptionKey {
  std::string_view key;
  std::variant<FlagOption, ListOption, ValueOption, ModeOption> kind;
};

namespace {

// The option `key` names, as the front end's command line spells it.
auto OptionOf(std::string_view key) -> std::string {
  std::string option = "--";
  std::ranges::replace_copy(key, std::back_inserter(option), '_', '-');
  return option;
}

// The word of the front end's command line that gives `statement`.
auto WordOf(const FrontEndOption& statement) -> std::string {
  return std::format("{}={}", OptionOf(statement.option->key), statement.value);
}

// The options of the front end's that say how a text is read rather than how
// one invocation runs: the language version, the default time scale, each
// tolerance of a single form the standard forbids or leaves to the tool, each
// way the text is read before it is parsed, and the compatibility mode, which
// gives many of those a value at once and comes last, so a key
// setting a value itself is the one a refusal names. How diagnostics are
// shown, and how far elaboration may go, are an invocation's.
constexpr std::array<FrontEndOptionKey, 29> kFrontEndOptions = {{
    {.key = "std", .kind = ValueOption{.resolved = LanguageVersionOf}},
    {.key = "timescale", .kind = ValueOption{.resolved = TimeScaleOf}},
    {.key = "allow_use_before_declare",
     .kind =
         FlagOption{
             .held_in = slang::ast::CompilationFlags::AllowUseBeforeDeclare}},
    {.key = "relax_enum_conversions",
     .kind =
         FlagOption{
             .held_in = slang::ast::CompilationFlags::RelaxEnumConversions}},
    {.key = "relax_string_conversions",
     .kind =
         FlagOption{
             .held_in = slang::ast::CompilationFlags::RelaxStringConversions}},
    {.key = "allow_hierarchical_const",
     .kind =
         FlagOption{
             .held_in = slang::ast::CompilationFlags::AllowHierarchicalConst}},
    {.key = "allow_toplevel_iface_ports",
     .kind =
         FlagOption{
             .held_in = slang::ast::CompilationFlags::AllowTopLevelIfacePorts}},
    {.key = "allow_recursive_implicit_call",
     .kind =
         FlagOption{
             .held_in =
                 slang::ast::CompilationFlags::AllowRecursiveImplicitCall}},
    {.key = "allow_bare_value_param_assignment",
     .kind =
         FlagOption{
             .held_in =
                 slang::ast::CompilationFlags::AllowBareValParamAssignment}},
    {.key = "allow_self_determined_stream_concat",
     .kind =
         FlagOption{
             .held_in = slang::ast::CompilationFlags::
                 AllowSelfDeterminedStreamConcat}},
    {.key = "allow_merging_ansi_ports",
     .kind =
         FlagOption{
             .held_in = slang::ast::CompilationFlags::AllowMergingAnsiPorts}},
    {.key = "allow_genblk_reference",
     .kind =
         FlagOption{
             .held_in = slang::ast::CompilationFlags::AllowUnnamedGenerate}},
    {.key = "allow_virtual_iface_with_override",
     .kind =
         FlagOption{
             .held_in =
                 slang::ast::CompilationFlags::AllowVirtualIfaceWithOverride}},
    {.key = "allow_virtual_iface_hier_refs",
     .kind =
         FlagOption{
             .held_in =
                 slang::ast::CompilationFlags::AllowVirtualIfaceHierRefs}},
    {.key = "allow_array_concat_assign_pattern",
     .kind =
         FlagOption{
             .held_in =
                 slang::ast::CompilationFlags::AllowArrayConcatAssignPattern}},
    {.key = "allow_lib_module_redef",
     .kind =
         FlagOption{
             .held_in =
                 slang::ast::CompilationFlags::AllowLibModuleRedefinition}},
    {.key = "allow_cross_auto_bin_max",
     .kind =
         FlagOption{
             .held_in = slang::ast::CompilationFlags::AllowCrossAutoBinMax}},
    {.key = "infer_input_ports_as_vars",
     .kind =
         FlagOption{
             .held_in = slang::ast::CompilationFlags::InferInputPortsAsVars}},
    {.key = "allow_multi_driven_locals",
     .kind =
         FlagOption{
             .held_in =
                 slang::analysis::AnalysisFlags::AllowMultiDrivenLocals}},
    {.key = "allow_dup_initial_drivers",
     .kind =
         FlagOption{
             .held_in =
                 slang::analysis::AnalysisFlags::AllowDupInitialDrivers}},
    {.key = "allow_multi_driven_dynamically_sized_arrays",
     .kind =
         FlagOption{
             .held_in = slang::analysis::AnalysisFlags::
                 AllowMultiDrivenDynamicallySizedArrays}},
    {.key = "enable_legacy_protect",
     .kind =
         FlagOption{
             .held_in = &slang::parsing::LexerOptions::enableLegacyProtect}},
    {.key = "allow_macro_trailing_space",
     .kind =
         FlagOption{
             .held_in =
                 &slang::parsing::LexerOptions::allowMacroTrailingSpace}},
    {.key = "allow_missing_protected_scope_end",
     .kind =
         FlagOption{
             .held_in = &slang::parsing::PreprocessorOptions::
                            allowMissingProtectedScopeEnd}},
    {.key = "incdir_first",
     .kind = FlagOption{.held_in = &slang::SourceManager::getIncDirFirst}},
    {.key = "disable_local_includes",
     .kind =
         FlagOption{.held_in = &slang::SourceManager::getDisableLocalIncludes}},
    {.key = "translate_off_format",
     .kind = ListOption{.resolved = TranslateOffFormatsOf}},
    {.key = "ignore_directive",
     .kind = ListOption{.resolved = IgnoredDirectivesOf}},
    {.key = "compat", .kind = ModeOption{.modes = CompatModes}},
}};

// What a front end that has processed its options reads, setting by setting,
// each value named as the front end names it: each key's own setting, named as
// the file names the key, a flag as true or false and any other as the set of
// values the front end keeps; and every diagnostic's severity, named by the
// warning option that sets it, else by its code. A warning option naming two
// codes is one setting holding both their severities.
using Settings = std::map<std::string, std::set<std::string>>;

auto KeySetting(std::string_view key) -> std::string {
  return std::format("'[compile] {}'", key);
}

auto DiagnosticSetting(
    const slang::DiagnosticEngine& engine, slang::DiagCode code)
    -> std::string {
  std::string_view name = engine.getOptionName(code);
  if (name.empty()) {
    name = slang::toString(code);
  }
  return std::format("diagnostic '{}'", name);
}

// The diagnostics a warning's name stands for: those of the group it names,
// else the ones the option it names sets.
auto DiagnosticsNamedBy(
    const slang::DiagnosticEngine& engine, std::string_view name)
    -> std::span<const slang::DiagCode> {
  if (const slang::DiagGroup* group = engine.findDiagGroup(name);
      group != nullptr) {
    return group->getDiags();
  }
  return engine.findFromOptionName(name);
}

constexpr std::array<WarningLevel, 3> kWarningLevels = {
    WarningLevel::kIgnore, WarningLevel::kWarn, WarningLevel::kError};

// How `[compile.warnings]` spells `level`.
auto LevelName(WarningLevel level) -> std::string_view {
  switch (level) {
    case WarningLevel::kIgnore:
      return "ignore";
    case WarningLevel::kWarn:
      return "warn";
    case WarningLevel::kError:
      return "error";
  }
  throw InternalError("LevelName: invalid WarningLevel");
}

// The front end's `-W` options giving `warning` its level.
auto WarningOptionsOf(const DeclaredWarning& warning)
    -> std::vector<std::string> {
  switch (warning.level) {
    case WarningLevel::kIgnore:
      return {std::format("no-{}", warning.name)};
    case WarningLevel::kWarn:
      return {warning.name, std::format("no-error={}", warning.name)};
    case WarningLevel::kError:
      return {std::format("error={}", warning.name)};
  }
  throw InternalError("WarningOptionsOf: invalid WarningLevel");
}

auto SettingsOf(const slang::driver::Driver& front_end) -> Settings {
  const ProcessedOptions processed = ProcessedOptionsOf(front_end);
  Settings settings;
  for (const FrontEndOptionKey& row : kFrontEndOptions) {
    std::visit(
        Overloaded{
            [&](const FlagOption& flag) {
              const bool set = std::visit(
                  Overloaded{
                      [&](slang::ast::CompilationFlags held) {
                        return processed.compilation.flags.has(held);
                      },
                      [&](slang::analysis::AnalysisFlags held) {
                        return processed.analysis.flags.has(held);
                      },
                      [&](bool slang::parsing::LexerOptions::* held) {
                        return processed.lexer.*held;
                      },
                      [&](bool slang::parsing::PreprocessorOptions::* held) {
                        return processed.preprocessor.*held;
                      },
                      [&](bool (slang::SourceManager::*held)() const) {
                        return (front_end.sourceManager.*held)();
                      }},
                  flag.held_in);
              settings.emplace(
                  KeySetting(row.key),
                  std::set<std::string>{set ? "true" : "false"});
            },
            [&](const ListOption& list) {
              settings.emplace(KeySetting(row.key), list.resolved(processed));
            },
            [&](const ValueOption& single) {
              settings.emplace(KeySetting(row.key), single.resolved(processed));
            },
            [](const ModeOption&) {}},
        row.kind);
  }
  for (const slang::DiagCode code : frontend::KnownDiagnostics()) {
    settings[DiagnosticSetting(front_end.diagEngine, code)].emplace(
        slang::toString(
            front_end.diagEngine.getSeverity(code, slang::SourceLocation())));
  }
  return settings;
}

// What a front end of its own says, as it would of its own command line,
// while it processes nothing but the options it was given.
class HeardMessages final : public slang::DiagnosticClient {
 public:
  void report(const slang::ReportedDiagnostic& diagnostic) override {
    heard_.push_back(diagnostic.formattedMessage);
  }

  // What it said first about `refused`, which it did not take.
  [[nodiscard]] auto First(std::string_view refused) const
      -> const std::string& {
    if (heard_.empty()) {
      throw InternalError(
          std::format("the front end refused {} and said nothing", refused));
    }
    return heard_.front();
  }

 private:
  std::vector<std::string> heard_;
};

// A front end of Lyra's own, taking a command line as the build's does, whose
// every message `heard` keeps rather than prints.
auto QuietFrontEnd(std::shared_ptr<HeardMessages> heard)
    -> std::unique_ptr<slang::driver::Driver> {
  auto front_end = std::make_unique<slang::driver::Driver>();
  front_end->addStandardArgs();
  front_end->diagEngine.clearClients();
  front_end->diagEngine.addClient(std::move(heard));
  frontend::AddOwnDiagnostics(front_end->diagEngine);
  return front_end;
}

// What the front end objects to in `statement`, or nothing where it takes it.
// It is asked of a front end given that statement alone, so the answer is
// about this one value and is in hand while the file is read, where the value
// is shown, rather than once the build is put together, where nothing says
// which file wrote it.
auto FrontEndObjection(const FrontEndOption& statement)
    -> std::optional<std::string> {
  const auto heard = std::make_shared<HeardMessages>();
  const auto front_end = QuietFrontEnd(heard);
  slang::CommandLine::ParseOptions how;
  how.ignoreProgramName = true;
  const std::string word = WordOf(statement);
  const std::array<std::string_view, 1> words = {word};
  if (!front_end->cmdLine.parse(words, how)) {
    return std::string(front_end->cmdLine.getErrors().front().message);
  }
  if (front_end->processOptions(false)) {
    return std::nullopt;
  }
  return heard->First(std::format("'{}'", word));
}

auto Contains(std::span<const std::string_view> names, std::string_view name)
    -> bool {
  return std::ranges::find(names, name) != names.end();
}

// The option standing for `key`, where it names a property of one invocation.
auto InvocationOption(std::string_view key) -> std::optional<std::string_view> {
  const auto* const found =
      std::ranges::find(kInvocationKeys, key, &InvocationKey::key);
  if (found == kInvocationKeys.end()) {
    return std::nullopt;
  }
  return found->option;
}

// One declaration's text, as the source manager holds it, so a place in it is
// shown the way a place in the design is: by file, line and column, with the
// line under it. Each place a declaration or a refusal names is numbered in
// the reading's numbering, under the file.
class ManifestText {
 public:
  ManifestText(
      fs::path path, slang::SourceBuffer buffer,
      source::SpanTableBuilder& numbering)
      : path_(std::move(path)),
        buffer_(buffer),
        numbering_(&numbering),
        owner_(
            numbering
                .Enter(
                    frontend::PointSpanOf(slang::SourceLocation{buffer.id, 0}))
                .owner) {
    std::string_view text = buffer.data;
    // The source manager ends every buffer with a terminating zero, which is
    // no part of the file.
    if (text.ends_with('\0')) {
      text.remove_suffix(1);
    }
    text_ = text;
    line_starts_.push_back(0);
    for (std::size_t at = 0; at < text_.size(); ++at) {
      if (text_[at] == '\n') {
        line_starts_.push_back(at + 1);
      }
    }
  }

  [[nodiscard]] auto Path() const -> const fs::path& {
    return path_;
  }

  [[nodiscard]] auto Text() const -> std::string_view {
    return text_;
  }

  // The piece of this text the parser placed a node or a key at.
  [[nodiscard]] auto InternSpan(const toml::source_region& region) const
      -> source::SpanId {
    const slang::SourceLocation begin = LocationOf(region.begin);
    const slang::SourceLocation end = LocationOf(region.end);
    if (!begin.valid()) {
      return {};
    }
    return numbering_->Intern(
        owner_,
        frontend::SpanOf(slang::SourceRange{begin, end.valid() ? end : begin}));
  }

 private:
  // The parser counts lines and columns from one, and a column in characters
  // rather than bytes; a position it could not place is no location.
  [[nodiscard]] auto LocationOf(const toml::source_position& position) const
      -> slang::SourceLocation {
    if (!position || position.line > line_starts_.size()) {
      return {};
    }
    std::size_t at = line_starts_[position.line - 1];
    for (toml::source_index column = 1;
         column < position.column && at < text_.size(); ++column) {
      ++at;
      while (at < text_.size() &&
             (static_cast<unsigned char>(text_[at]) & 0xC0U) == 0x80U) {
        ++at;
      }
    }
    return slang::SourceLocation{buffer_.id, at};
  }

  fs::path path_;
  slang::SourceBuffer buffer_;
  source::SpanTableBuilder* numbering_;
  source::OwnerId owner_;
  std::string_view text_;
  std::vector<std::size_t> line_starts_;
};

template <typename... Args>
auto Refusal(
    source::SpanId span, base::DiagFormatFor<Args...> format, Args&&... args)
    -> diag::Diagnostic {
  return diag::Make(
      span, diag::DiagCode::kHostInvalidManifest, format,
      std::forward<Args>(args)...);
}

template <typename... Args>
auto Refusal(
    const ManifestText& file, const toml::source_region& at,
    base::DiagFormatFor<Args...> format, Args&&... args) -> diag::Diagnostic {
  return Refusal(file.InternSpan(at), format, std::forward<Args>(args)...);
}

template <typename... Args>
auto Fail(
    const ManifestText& file, const toml::source_region& at,
    base::DiagFormatFor<Args...> format, Args&&... args)
    -> std::unexpected<diag::Diagnostic> {
  return std::unexpected(
      Refusal(file, at, format, std::forward<Args>(args)...));
}

auto CheckKeys(
    const ManifestText& file, std::string_view table, const toml::table& node,
    std::span<const std::string_view> known) -> diag::Result<void> {
  for (const auto& entry : node) {
    const std::string_view name = entry.first.str();
    if (Contains(known, name)) {
      continue;
    }
    if (const auto option = InvocationOption(name)) {
      return std::unexpected(
          Refusal(
              file, entry.first.source(),
              "'[{}] {}' names a property of one invocation or one machine, "
              "not of what the file declares",
              table, name)
              .WithNote("pass '{}' on the command line instead", *option));
    }
    return Fail(
        file, entry.first.source(), "'[{}] {}' is not a recognized key", table,
        name);
  }
  return {};
}

auto ReadStrings(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::vector<std::string>& out) -> diag::Result<void> {
  if (node == nullptr) {
    return {};
  }
  const auto* array = node->as_array();
  if (array == nullptr) {
    return Fail(file, node->source(), "'{}' is not an array of strings", where);
  }
  for (const auto& element : *array) {
    const auto* text = element.as_string();
    if (text == nullptr) {
      return Fail(
          file, element.source(), "'{}' is not an array of strings", where);
    }
    out.emplace_back(text->get());
  }
  return {};
}

// A pattern names whatever the filesystem happens to hold, which also leaves
// source order undefined, and source order is significant.
auto IsPattern(std::string_view path) -> bool {
  return path.find_first_of("*?[") != std::string_view::npos ||
         path.contains("...");
}

// A path is resolved here rather than where it is used, because the base is the
// declaring file's directory and nothing downstream knows it. An entry that is
// already absolute is kept as written. A pattern is refused with `instead`,
// which says how the key names what a pattern would have.
auto ReadPathsWithAdvice(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::vector<DeclaredPath>& out, std::string_view instead)
    -> diag::Result<void> {
  std::vector<std::string> written;
  if (auto read = ReadStrings(file, where, node, written); !read) {
    return std::unexpected(std::move(read.error()));
  }
  const fs::path base = file.Path().parent_path();
  for (std::size_t i = 0; i < written.size(); ++i) {
    const std::string& entry = written[i];
    const toml::source_region& written_at = (*node->as_array())[i].source();
    if (IsPattern(entry)) {
      return std::unexpected(
          Refusal(
              file, written_at,
              "'{}' names '{}', which is a pattern; which files it reads, and "
              "in what order, would be whatever the filesystem holds",
              where, entry)
              .WithNote("{}", instead));
    }
    out.push_back(
        {.path = (base / entry).lexically_normal().string(),
         .declared_at = file.InternSpan(written_at)});
  }
  return {};
}

auto ReadPaths(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::vector<DeclaredPath>& out) -> diag::Result<void> {
  return ReadPathsWithAdvice(file, where, node, out, "list each path");
}

// The paths of a key the front end does not read -- the foreign compiler's,
// or the files a program's notices are in -- which keep no place, since
// whatever reads them reports on them as paths alone.
auto ReadOtherPaths(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::vector<std::string>& out) -> diag::Result<void> {
  std::vector<DeclaredPath> declared;
  if (auto read = ReadPaths(file, where, node, declared); !read) {
    return read;
  }
  for (DeclaredPath& named : declared) {
    out.push_back(std::move(named.path));
  }
  return {};
}

// The source files, where a cell a pattern would have reached is found by name
// instead.
auto ReadSourceFiles(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::vector<DeclaredPath>& out) -> diag::Result<void> {
  return ReadPathsWithAdvice(
      file, where, node, out,
      "list the files, and find a cell by name with 'searchdir' and "
      "'searchext'");
}

// `path` as the operating system reaches it, so a '..' after a link climbs from
// where the link leads, as it does for the front end, which changes into a
// command file's directory to read the paths in it.
auto Reached(const fs::path& path) -> diag::Result<fs::path> {
  std::error_code ec;
  fs::path reached = observed::Resolve(path, ec);
  if (ec) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidManifest, "cannot resolve '{}' ({})",
        path.string(), ec.message());
  }
  return reached;
}

// Reads command files into one library's material, a relative path spelled
// from the directory the file naming it lies in, which a nested '-f' keeps and
// a nested '-F' moves to the nested file's own. The front end's parser is
// given only what a set holds, and a pattern is refused as it is in a source
// list. Where each word lies is numbered in `numbering`, under the file it is
// written in.
class CommandFileReader {
 public:
  CommandFileReader(
      slang::SourceManager& sources, source::SpanTableBuilder& numbering)
      : sources_(&sources), numbering_(&numbering) {
  }

  // Reads `path`, spelling each relative path it lists from `base`.
  auto Read(const fs::path& path, const fs::path& base) -> diag::Result<void> {
    auto buffer = sources_->readSource(path);
    if (!buffer) {
      return diag::Fail(
          diag::DiagCode::kHostInvalidManifest,
          "cannot read command file '{}' ({})", path.string(),
          buffer.error().message());
    }
    if (!reading_.insert(path).second) {
      return diag::Fail(
          diag::DiagCode::kHostInvalidManifest,
          "'{}' is named again while it is being read", path.string());
    }
    auto read = ReadWords(*buffer, base);
    reading_.erase(path);
    return read;
  }

  auto Listed() && -> SourceSet {
    return std::move(listed_);
  }

 private:
  auto ReadWords(const slang::SourceBuffer& buffer, const fs::path& base)
      -> diag::Result<void> {
    // The front end's parser takes a refusal as text and places it at the word
    // it refuses, so the refusal itself, note and all, waits here until the
    // parser says where that was.
    std::vector<diag::Diagnostic> objections;
    const auto object = [&](diag::Diagnostic objection) {
      std::string message = objection.message;
      objections.push_back(std::move(objection));
      return message;
    };
    const source::OwnerId owner =
        numbering_
            ->Enter(frontend::PointSpanOf(slang::SourceLocation{buffer.id, 0}))
            .owner;
    const auto intern = [&](slang::SourceLocation location) {
      return numbering_->Intern(owner, frontend::PointSpanOf(location));
    };
    // The parser says, while it hands a word over, where the word is written.
    slang::CommandLine words;
    const auto word_at = [&] { return intern(words.getCurrentLocation()); };
    const auto add_path = [&](std::string_view word,
                              std::vector<DeclaredPath>& into) -> std::string {
      if (IsPattern(word)) {
        return object(
            diag::Make(
                diag::DiagCode::kHostInvalidManifest,
                "'{}' is a pattern; which files it reads, and in what order, "
                "would be whatever the filesystem holds",
                word)
                .WithNote("list each path"));
      }
      auto reached = Reached(base / word);
      if (!reached) {
        return object(std::move(reached.error()));
      }
      into.push_back({.path = reached->string(), .declared_at = word_at()});
      return {};
    };
    const auto add_value = [](std::string_view word,
                              std::vector<std::string>& into) -> std::string {
      into.emplace_back(word);
      return {};
    };
    const auto read_nested = [&](const fs::path& path,
                                 const fs::path& nested_base) -> std::string {
      auto read = Read(path, nested_base);
      return read ? std::string{} : object(std::move(read.error()));
    };
    const auto not_yet = [&](std::string_view option) {
      return object(
          diag::Make(
              diag::DiagCode::kHostInvalidManifest,
              "'{}' in a command file a 'lyra.toml' names is not yet supported",
              option));
    };
    constexpr auto kList = slang::CommandLineFlags::CommaList;

    words.setPositional(
        [&](std::string_view word) { return add_path(word, listed_.files); },
        "files");
    words.add(
        "-I,--include-directory,+incdir",
        [&](std::string_view word) { return add_path(word, listed_.incdir); },
        "", "", kList);
    words.add(
        "-D,--define-macro,+define",
        [&](std::string_view word) { return add_value(word, listed_.defines); },
        "", "");
    words.add(
        "-U,--undefine-macro",
        [&](std::string_view word) {
          return add_value(word, listed_.undefines);
        },
        "", "", kList);
    words.add(
        "-y,--libdir",
        [&](std::string_view word) {
          return add_path(word, listed_.searchdir);
        },
        "", "", kList);
    words.add(
        "-Y,--libext,+libext",
        [&](std::string_view word) {
          return add_value(word, listed_.searchext);
        },
        "", "", kList);
    words.add(
        "-f",
        [&](std::string_view word) { return read_nested(base / word, base); },
        "", "", kList);
    words.add(
        "-F",
        [&](std::string_view word) {
          const fs::path named = base / word;
          auto lies_in = Reached(named.parent_path());
          if (!lies_in) {
            return object(std::move(lies_in.error()));
          }
          return read_nested(named, *lies_in);
        },
        "", "", kList);
    for (const std::string_view names : {"-v,--libfile", "--libmap", "-C"}) {
      words.add(
          names,
          [&not_yet, spelled = std::string(names.substr(0, names.find(',')))](
              std::string_view) { return not_yet(spelled); },
          "", "");
    }

    slang::CommandLine::ParseOptions how;
    how.supportComments = true;
    how.ignoreProgramName = true;
    how.expandEnvVars = true;
    how.ignoreDuplicates = true;
    how.sourceBuffer = buffer;
    if (words.parse(buffer.data, how)) {
      return {};
    }
    const slang::CommandLine::Error& first = words.getErrors().front();
    const source::SpanId span = intern(first.location);
    const auto objection = std::ranges::find(
        objections, first.message,
        [](const diag::Diagnostic& d) -> const std::string& {
          return d.message;
        });
    if (objection != objections.end()) {
      return std::unexpected(diag::WithFallbackSpan(*objection, span));
    }
    // The front end's own refusal, which knows nothing of what a declaration
    // lets the file list.
    return std::unexpected(
        Refusal(span, "{}", first.message)
            .WithNote(
                "a command file a 'lyra.toml' names lists only sources, "
                "include directories, macros, and where a cell is searched "
                "for"));
  }

  slang::SourceManager* sources_;
  source::SpanTableBuilder* numbering_;
  SourceSet listed_;
  // The files being read, each from within the one before, so a file reached
  // again from within itself is refused rather than read without end.
  std::set<fs::path> reading_;
};

auto ReadString(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::optional<std::string>& out) -> diag::Result<void> {
  if (node == nullptr) {
    return {};
  }
  const auto* text = node->as_string();
  if (text == nullptr) {
    return Fail(file, node->source(), "'{}' is not a string", where);
  }
  out = text->get();
  return {};
}

auto ReadBool(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::optional<bool>& out) -> diag::Result<void> {
  if (node == nullptr) {
    return {};
  }
  const auto* flag = node->as_boolean();
  if (flag == nullptr) {
    return Fail(file, node->source(), "'{}' is neither true nor false", where);
  }
  out = flag->get();
  return {};
}

auto ReadAssertionPolicy(
    const ManifestText& file, const toml::node* node,
    std::optional<support::AssertionPolicy>& out) -> diag::Result<void> {
  std::optional<std::string> spelled;
  if (auto read = ReadString(file, "[compile] assertions", node, spelled);
      !read) {
    return std::unexpected(std::move(read.error()));
  }
  if (!spelled) {
    return {};
  }
  if (*spelled == "check") {
    out = support::AssertionPolicy::kCheck;
    return {};
  }
  if (*spelled == "skip") {
    out = support::AssertionPolicy::kSkip;
    return {};
  }
  return Fail(
      file, node->source(),
      "'{}' given to '[compile] assertions' is neither 'check' nor 'skip'",
      *spelled);
}

auto ReadCovergroupPolicy(
    const ManifestText& file, const toml::node* node,
    std::optional<support::CovergroupPolicy>& out) -> diag::Result<void> {
  std::optional<std::string> spelled;
  if (auto read = ReadString(file, "[compile] covergroups", node, spelled);
      !read) {
    return std::unexpected(std::move(read.error()));
  }
  if (!spelled) {
    return {};
  }
  if (*spelled == "sample") {
    out = support::CovergroupPolicy::kSample;
    return {};
  }
  if (*spelled == "skip") {
    out = support::CovergroupPolicy::kSkip;
    return {};
  }
  return Fail(
      file, node->source(),
      "'{}' given to '[compile] covergroups' is neither 'sample' nor 'skip'",
      *spelled);
}

// Refuses `statement`, given to `where` and written at `at`, unless the front
// end takes its value. Which values an option takes is the front end's to say.
auto CheckFrontEndTakes(
    const ManifestText& file, std::string_view where,
    const FrontEndOption& statement, const toml::node& at)
    -> diag::Result<void> {
  if (const std::optional<std::string> objection =
          FrontEndObjection(statement)) {
    return Fail(
        file, at.source(), "'{}' given to '{}' is not what '{}' takes ({})",
        statement.value, where, OptionOf(statement.option->key), *objection);
  }
  return {};
}

// Every option of the front end's that `compile` states, one entry for each
// value given the option.
auto ReadFrontEndOptions(
    const ManifestText& file, const toml::table& compile,
    std::vector<FrontEndOption>& out) -> diag::Result<void> {
  for (const FrontEndOptionKey& row : kFrontEndOptions) {
    const toml::node* node = compile.get(row.key);
    if (node == nullptr) {
      continue;
    }
    const std::string where = std::format("[compile] {}", row.key);
    const auto add_taken = [&](std::string value,
                               const toml::node& at) -> diag::Result<void> {
      FrontEndOption statement{.option = &row, .value = std::move(value)};
      if (auto taken = CheckFrontEndTakes(file, where, statement, at); !taken) {
        return taken;
      }
      out.push_back(std::move(statement));
      return {};
    };
    const auto read_one_string = [&] -> diag::Result<void> {
      std::optional<std::string> value;
      if (auto read = ReadString(file, where, node, value); !read) {
        return std::unexpected(std::move(read.error()));
      }
      return add_taken(*std::move(value), *node);
    };
    auto stated = std::visit(
        Overloaded{
            [&](const FlagOption&) -> diag::Result<void> {
              std::optional<bool> flag;
              if (auto read = ReadBool(file, where, node, flag); !read) {
                return std::unexpected(std::move(read.error()));
              }
              out.push_back(
                  FrontEndOption{
                      .option = &row, .value = *flag ? "true" : "false"});
              return {};
            },
            [&](const ListOption&) -> diag::Result<void> {
              std::vector<std::string> values;
              if (auto read = ReadStrings(file, where, node, values); !read) {
                return std::unexpected(std::move(read.error()));
              }
              const toml::array& written = *node->as_array();
              for (std::size_t i = 0; i < values.size(); ++i) {
                if (auto taken = add_taken(std::move(values[i]), written[i]);
                    !taken) {
                  return taken;
                }
              }
              return {};
            },
            [&](const ValueOption&) { return read_one_string(); },
            [&](const ModeOption&) { return read_one_string(); }},
        row.kind);
    if (!stated) {
      return stated;
    }
  }
  return {};
}

// How `[compile.warnings]` has each warning it names reported: by a name the
// warning or a group of them is given, at one of three levels.
auto ReadWarnings(
    const ManifestText& file, const toml::node* node,
    const slang::SourceManager& sources, std::vector<DeclaredWarning>& out)
    -> diag::Result<void> {
  if (node == nullptr) {
    return {};
  }
  const auto* table = node->as_table();
  if (table == nullptr) {
    return Fail(file, node->source(), "'[compile] warnings' is not a table");
  }
  slang::DiagnosticEngine engine(sources);
  frontend::AddOwnDiagnostics(engine);
  for (const auto& [key, value] : *table) {
    const std::string_view name = key.str();
    if (DiagnosticsNamedBy(engine, name).empty()) {
      return Fail(
          file, key.source(),
          "'[compile.warnings] {}' names no warning and no group of them",
          name);
    }
    const std::string where = std::format("[compile.warnings] {}", name);
    std::optional<std::string> spelled;
    if (auto read = ReadString(file, where, &value, spelled); !read) {
      return std::unexpected(std::move(read.error()));
    }
    const auto* const level =
        std::ranges::find(kWarningLevels, *spelled, LevelName);
    if (level == kWarningLevels.end()) {
      return Fail(
          file, value.source(),
          "'{}' given to '{}' is not 'ignore', 'warn' or 'error'", *spelled,
          where);
    }
    out.push_back(DeclaredWarning{.name = std::string(name), .level = *level});
  }
  return {};
}

// A key of a source set and the list it fills: paths the front end reads, each
// with its place, or text.
template <typename Entry>
struct SourceSetField {
  std::string_view key;
  diag::Result<void> (*read)(
      const ManifestText&, std::string_view, const toml::node*,
      std::vector<Entry>&);
  std::vector<Entry> SourceSet::* member;
};

constexpr std::array<SourceSetField<DeclaredPath>, 4> kSourceSetPaths = {
    {{.key = "command_files",
      .read = ReadPaths,
      .member = &SourceSet::command_files},
     {.key = "files", .read = ReadSourceFiles, .member = &SourceSet::files},
     {.key = "incdir", .read = ReadPaths, .member = &SourceSet::incdir},
     {.key = "searchdir", .read = ReadPaths, .member = &SourceSet::searchdir}}};

constexpr std::array<SourceSetField<std::string>, 6> kSourceSetTexts = {
    {{.key = "defines", .read = ReadStrings, .member = &SourceSet::defines},
     {.key = "undefines", .read = ReadStrings, .member = &SourceSet::undefines},
     {.key = "searchext", .read = ReadStrings, .member = &SourceSet::searchext},
     {.key = "dpi", .read = ReadOtherPaths, .member = &SourceSet::dpi},
     {.key = "dpi_defines",
      .read = ReadStrings,
      .member = &SourceSet::dpi_defines},
     {.key = "dpi_incdir",
      .read = ReadOtherPaths,
      .member = &SourceSet::dpi_incdir}}};

// A table that holds a source set takes the set's keys beside its own.
auto ReadSourceSet(
    const ManifestText& file, std::string_view table_name,
    const toml::table& table, std::span<const std::string_view> own_keys,
    SourceSet& out) -> diag::Result<void> {
  std::vector<std::string_view> known(own_keys.begin(), own_keys.end());
  for (const auto& field : kSourceSetPaths) {
    known.push_back(field.key);
  }
  for (const auto& field : kSourceSetTexts) {
    known.push_back(field.key);
  }
  if (auto ok = CheckKeys(file, table_name, table, known); !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  const auto read = [&](const auto& field) {
    return field.read(
        file, std::format("[{}] {}", table_name, field.key),
        table.get(field.key), out.*field.member);
  };
  for (const auto& field : kSourceSetPaths) {
    if (auto ok = read(field); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }
  for (const auto& field : kSourceSetTexts) {
    if (auto ok = read(field); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }
  return {};
}

auto ReadLibrary(
    const ManifestText& file, const toml::table& table, DeclaredLibrary& out)
    -> diag::Result<void> {
  static constexpr std::array<std::string_view, 3> kKeys = {
      "name", "export_incdir", "license_files"};
  if (auto ok = ReadSourceSet(file, "library", table, kKeys, out.sources);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  if (auto ok = ReadPaths(
          file, "[library] export_incdir", table.get("export_incdir"),
          out.export_incdir);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  if (auto ok = ReadOtherPaths(
          file, "[library] license_files", table.get("license_files"),
          out.license_files);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  const toml::node* name = table.get("name");
  if (auto ok = ReadString(file, "[library] name", name, out.name); !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  // A library's name is an identifier (LRM 33.3.1).
  if (out.name && !support::IsSimpleIdentifier(*out.name)) {
    return Fail(
        file, name->source(),
        "library name '{}' is not an identifier, which a library's name has to "
        "be",
        *out.name);
  }
  // A program carrying the notices heads them with the library's name, which
  // is another thing calling the library by it.
  if (!out.name && !out.license_files.empty()) {
    return std::unexpected(
        Refusal(
            file, table.get("license_files")->source(),
            "a library naming the files its notices are in has to give itself "
            "a name, which heads those notices in every program built of it")
            .WithNote("state it as '[library] name'"));
  }
  return {};
}

auto ReadDesign(
    const ManifestText& file, const toml::table& table, DeclaredDesign& out)
    -> diag::Result<void> {
  static constexpr std::array<std::string_view, 2> kKeys = {"top", "params"};
  if (auto ok = ReadSourceSet(file, "design", table, kKeys, out.sources); !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  if (auto ok = ReadStrings(file, "[design] top", table.get("top"), out.top);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  if (auto ok =
          ReadStrings(file, "[design] params", table.get("params"), out.params);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  return {};
}

// Each entry names a library and how its declaration is found: the directory
// it is in, or a release of a library Lyra supports. They are handed back in
// the order the file writes them, which the parser does not keep: it holds a
// table sorted by key.
auto ReadDependencies(
    const ManifestText& file, const toml::table& table,
    std::vector<DeclaredDependency>& out) -> diag::Result<void> {
  struct Written {
    toml::source_position at;
    DeclaredDependency dependency;
  };
  std::vector<Written> written;
  for (const auto& entry : table) {
    const std::string name{entry.first.str()};
    // A library's name is an identifier (LRM 33.3.1).
    if (!support::IsSimpleIdentifier(name)) {
      return Fail(
          file, entry.first.source(),
          "'[dependencies] {}' is not an identifier, which a library's name "
          "has to be",
          name);
    }
    const auto* spec = entry.second.as_table();
    if (spec == nullptr) {
      return std::unexpected(
          Refusal(
              file, entry.second.source(),
              "'[dependencies] {}' is not a table saying where the library is "
              "declared",
              name)
              .WithNote(
                  "write it as '{}'",
                  std::format("{} = {{ path = \"../{}\" }}", name, name)));
    }
    static constexpr std::array<std::string_view, 2> kKeys = {
        "path", "version"};
    const std::string table_name = std::format("dependencies.{}", name);
    if (auto ok = CheckKeys(file, table_name, *spec, kKeys); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    std::optional<std::string> directory;
    if (auto ok = ReadString(
            file, std::format("[{}] path", table_name), spec->get("path"),
            directory);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    std::optional<std::string> version;
    if (auto ok = ReadString(
            file, std::format("[{}] version", table_name), spec->get("version"),
            version);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    // A library of the project's own is found where it lies; a release of a
    // supported one is found by its version. Naming both, or neither, says
    // nothing a build could follow.
    if (directory.has_value() == version.has_value()) {
      return Fail(
          file, entry.first.source(),
          "'[{}]' has to name either a 'path', the directory declaring a "
          "library of the project's own, or a 'version' of a library Lyra "
          "supports",
          table_name);
    }
    const DependencySource source =
        directory ? DependencySource{LocalLibrary{
                        .manifest = (file.Path().parent_path() / *directory /
                                     kManifestFileName)
                                        .lexically_normal()}}
                  : DependencySource{SupportedLibrary{.version = *version}};
    written.push_back(
        {.at = entry.second.source().begin,
         .dependency = {
             .name = name,
             .source = source,
             .declared_at = file.InternSpan(entry.first.source())}});
  }
  std::ranges::sort(written, {}, [](const Written& entry) {
    return std::pair{entry.at.line, entry.at.column};
  });
  for (Written& entry : written) {
    out.push_back(std::move(entry.dependency));
  }
  return {};
}

auto LoadManifest(
    const fs::path& path, slang::SourceManager& sources,
    source::SpanTableBuilder& numbering) -> diag::Result<Manifest>;

// Values as prose naming each in quotes, or none.
auto Quoted(const std::set<std::string>& values) -> std::string {
  std::string quoted;
  for (const std::string& value : values) {
    quoted += std::format("{}'{}'", quoted.empty() ? "" : ", ", value);
  }
  return quoted.empty() ? "none" : quoted;
}

// Gives `front_end` every option `given` holds. Its command line holds each
// flag as that flag's entry in one of two maps, so those maps keep their
// entries and take the given values one by one; a flag `given` holds no entry
// for was not given.
void GiveOptions(
    const slang::driver::Driver::Options& given,
    slang::driver::Driver& front_end) {
  const auto take = [](auto& held, const auto& from) {
    for (auto& [flag, value] : held) {
      const auto found = from.find(flag);
      value = found != from.end() ? found->second : std::nullopt;
    }
  };
  auto compilation_flags = std::move(front_end.options.compilationFlags);
  auto analysis_flags = std::move(front_end.options.analysisFlags);
  front_end.options = given;
  take(compilation_flags, given.compilationFlags);
  take(analysis_flags, given.analysisFlags);
  front_end.options.compilationFlags = std::move(compilation_flags);
  front_end.options.analysisFlags = std::move(analysis_flags);
}

// A front end of its own, given `given` and then `statements` and `warnings`
// as the build's front end is given them, and Lyra's reading under all of
// them, with every option processed, so what it reads can be asked of it. What
// it says is heard rather than printed: a command line it cannot take is
// reported here, once, and the build's own front end is never reached.
auto ProcessedFrontEnd(
    const slang::driver::Driver::Options& given,
    std::span<const FrontEndOption> statements,
    std::span<const DeclaredWarning> warnings)
    -> diag::Result<std::unique_ptr<slang::driver::Driver>> {
  const auto heard = std::make_shared<HeardMessages>();
  auto front_end = QuietFrontEnd(heard);
  GiveOptions(given, *front_end);
  // Which diagnostics are waived is no part of the reading, and the front end
  // prints a fault in a waiver file straight to the error stream, where the
  // build's own front end then prints it again.
  front_end->options.waiverFiles.clear();
  ApplyReading(statements, warnings, *front_end);
  if (!frontend::ProcessOptions(*front_end)) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidCliArgs, "{}", heard->First("its options"));
  }
  return front_end;
}

// The libraries a build reaches, gathered by following each declaration's
// dependencies, a library's own before the library. A supported library is
// taken from a port: the one the lock it is given records for the version asked
// for, else the latest of that version the store holds.
class ReachedLibraries {
 public:
  ReachedLibraries(
      const Manifest& root, slang::SourceManager& sources,
      source::SpanTableBuilder& numbering, const slang::driver::Driver& build,
      const PortStoreChoice& ports, fs::path lock_path, const LockFile& lock)
      : sources_(&sources),
        numbering_(&numbering),
        build_settings_(SettingsOf(build)),
        ports_(&ports),
        lock_path_(std::move(lock_path)),
        lock_(&lock) {
    declared_by_.emplace(
        LibraryName(root.library),
        FoundDeclaration{
            .file = observed::Canonical(root.path),
            .shown =
                std::format("the library declared by '{}'", root.path.string()),
            .port = std::nullopt});
  }

  auto Follow(const Manifest& from) -> diag::Result<void> {
    const std::string name = LibraryName(from.library);
    following_.push_back(name);
    const FoundDeclaration& found = declared_by_.at(name);
    for (const DeclaredDependency& dependency : from.dependencies) {
      if (auto ok = Reach(dependency, found); !ok) {
        return std::unexpected(std::move(ok.error()));
      }
    }
    following_.pop_back();
    return {};
  }

  auto Take() -> std::vector<Manifest> {
    return std::move(reached_);
  }

  // Every file of each port.
  [[nodiscard]] auto PublishedFiles() const -> std::vector<fs::path> {
    std::vector<fs::path> files;
    for (const FoundDeclaration& found : std::views::values(declared_by_)) {
      if (found.port) {
        files.insert(
            files.end(), found.port->files.begin(), found.port->files.end());
      }
    }
    return files;
  }

  // What the lock states once this build is resolved: each port taken, in the
  // order of its library's name.
  [[nodiscard]] auto Lock() const -> LockFile {
    LockFile lock;
    for (const FoundDeclaration& found : std::views::values(declared_by_)) {
      if (found.port) {
        lock.libraries.push_back(found.port->metadata);
      }
    }
    return lock;
  }

 private:
  // A library's declaration as the build found it: its file, how a message
  // shows where it came from, and the port it is part of where it is one.
  struct FoundDeclaration {
    fs::path file;
    std::string shown;
    std::optional<ports::PreparedPort> port;
  };

  // Every refusal is placed at the entry of the depending file that names the
  // dependency, which is where the build reached it from. A port is a release
  // used as it was published, so what it reaches is published too, as a
  // package is published only once each of its dependencies names a release.
  auto Reach(const DeclaredDependency& dependency, const FoundDeclaration& from)
      -> diag::Result<void> {
    const source::SpanId span = dependency.declared_at;
    auto found = std::visit(
        Overloaded{
            [&](const LocalLibrary& local) -> diag::Result<FoundDeclaration> {
              if (from.port) {
                return std::unexpected(Refusal(
                    span,
                    "'[dependencies] {}' names a path; {} is a published "
                    "release, which can depend only on another release",
                    dependency.name, from.shown));
              }
              return FoundDeclaration{
                  .file = local.manifest,
                  .shown = std::format(
                      "the library declared by '{}'", local.manifest.string()),
                  .port = std::nullopt};
            },
            [&](const SupportedLibrary& supported) {
              return TakePort(dependency, supported);
            }},
        dependency.source);
    if (!found) {
      return std::unexpected(std::move(found.error()));
    }
    const fs::path manifest = found->file;
    const fs::path file = observed::Canonical(manifest);
    if (const auto met = declared_by_.find(dependency.name);
        met != declared_by_.end()) {
      if (met->second.file != file) {
        return std::unexpected(Refusal(
            span,
            "'[dependencies] {}' names {}, and the build already holds a "
            "library of that name, {}",
            dependency.name, found->shown, met->second.shown));
      }
      if (const auto loop = std::ranges::find(following_, dependency.name);
          loop != following_.end()) {
        std::string chain;
        for (auto link = loop; link != following_.end(); ++link) {
          chain += *link + " -> ";
        }
        return std::unexpected(Refusal(
            span, "'[dependencies] {}' makes a library depend on itself ({}{})",
            dependency.name, chain, dependency.name));
      }
      return {};
    }

    if (!observed::Exists(manifest)) {
      return std::unexpected(Refusal(
          span, "'[dependencies] {}' names '{}', which does not exist",
          dependency.name, manifest.string()));
    }
    auto loaded = LoadManifest(manifest, *sources_, *numbering_);
    if (!loaded) {
      return std::unexpected(std::move(loaded.error()));
    }
    // The dependent's key is the name it calls the library by, so the library
    // has to give itself that name.
    if (!loaded->library.name) {
      return std::unexpected(
          Refusal(
              span,
              "'[dependencies] {}' names a library whose declaration gives it "
              "no name",
              dependency.name)
              .WithNote(
                  "name it in '{}' with '{}'", manifest.string(),
                  std::format("[library] name = \"{}\"", dependency.name)));
    }
    if (*loaded->library.name != dependency.name) {
      return std::unexpected(Refusal(
          span, "'[dependencies] {}' names '{}', which declares library '{}'",
          dependency.name, manifest.string(), *loaded->library.name));
    }
    if (auto ok = CheckReadableInTheBuild(*loaded, dependency); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    declared_by_.emplace(
        dependency.name, FoundDeclaration{
                             .file = file,
                             .shown = std::move(found->shown),
                             .port = std::move(found->port)});
    if (auto ok = Follow(*loaded); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    reached_.push_back(*std::move(loaded));
    return {};
  }

  // The front end reads every option a file may state, and every warning's
  // level, once over the whole build for all its libraries. A library leaving
  // one unstated makes no claim on it, and is read under the build's; one
  // stating it is read as it declares exactly where the front end reads every
  // setting the statement decides the same under the library's statements and
  // under the build's reading. A warning's level decides the severity of each
  // diagnostic its name stands for. A refusal is shown where `dependency`
  // names the library.
  [[nodiscard]] auto CheckReadableInTheBuild(
      const Manifest& library, const DeclaredDependency& dependency)
      -> diag::Result<void> {
    const source::SpanId span = dependency.declared_at;
    auto declared =
        ProcessedFrontEnd({}, library.front_end_options, library.warnings);
    if (!declared) {
      return std::unexpected(std::move(declared.error()));
    }
    const Settings library_settings = SettingsOf(**declared);
    const slang::DiagnosticEngine& engine = (*declared)->diagEngine;
    for (const DeclaredWarning& warning : library.warnings) {
      for (const slang::DiagCode code :
           DiagnosticsNamedBy(engine, warning.name)) {
        const std::string setting = DiagnosticSetting(engine, code);
        const std::set<std::string>& library_value =
            library_settings.at(setting);
        const std::set<std::string>& build_value = build_settings_.at(setting);
        if (library_value != build_value) {
          return std::unexpected(Refusal(
              span,
              "'[compile.warnings] {}' is '{}' for library '{}', which reads "
              "{} as {}, and the build reads it as {}; reading the libraries "
              "of one build under different warning levels is not yet "
              "supported",
              warning.name, LevelName(warning.level), dependency.name, setting,
              Quoted(library_value), Quoted(build_value)));
        }
      }
    }
    for (const FrontEndOptionKey& row : kFrontEndOptions) {
      std::set<std::string> given;
      for (const FrontEndOption& statement : library.front_end_options) {
        if (statement.option == &row) {
          given.insert(statement.value);
        }
      }
      if (given.empty()) {
        continue;
      }
      for (const std::string& setting : SettingsDecidedBy(row)) {
        const std::set<std::string>& library_value =
            library_settings.at(setting);
        const std::set<std::string>& build_value = build_settings_.at(setting);
        if (library_value == build_value) {
          continue;
        }
        if (setting == KeySetting(row.key)) {
          return std::unexpected(Refusal(
              span,
              "'[compile] {}' is {} for library '{}', and the build is read "
              "under {}; reading the libraries of one build under different "
              "values of it is not yet supported",
              row.key, Quoted(library_value), dependency.name,
              Quoted(build_value)));
        }
        return std::unexpected(Refusal(
            span,
            "'[compile] {}' is {} for library '{}', which reads {} as {}, and "
            "the build reads it as {}; reading the libraries of one build "
            "under different values of it is not yet supported",
            row.key, Quoted(given), dependency.name, setting,
            Quoted(library_value), Quoted(build_value)));
      }
    }
    return {};
  }

  // Every setting a statement of `row`'s key decides: its own, and each one
  // that differs among the settings of a front end given that key alone, once
  // for each value the key can take where those are fixed, which is what the
  // front end lets that key decide. Asked of the front end once for each key.
  auto SettingsDecidedBy(const FrontEndOptionKey& row)
      -> const std::set<std::string>& {
    if (const auto met = decided_by_.find(row.key); met != decided_by_.end()) {
      return met->second;
    }
    std::set<std::string> decided;
    std::vector<std::string> tried;
    std::visit(
        Overloaded{
            [&](const FlagOption&) {
              decided.emplace(KeySetting(row.key));
              tried = {"true", "false"};
            },
            [&](const ListOption&) { decided.emplace(KeySetting(row.key)); },
            [&](const ValueOption&) { decided.emplace(KeySetting(row.key)); },
            [&](const ModeOption& mode) { tried = mode.modes(); }},
        row.kind);
    std::vector<Settings> settings_by_value;
    for (std::string& value : tried) {
      const std::array<FrontEndOption, 1> alone = {
          FrontEndOption{.option = &row, .value = std::move(value)}};
      auto front_end = ProcessedFrontEnd({}, alone, {});
      if (!front_end) {
        throw InternalError(
            std::format(
                "the front end refused '{}', which Lyra spelled itself",
                WordOf(alone.front())));
      }
      settings_by_value.push_back(SettingsOf(**front_end));
    }
    for (const Settings& other : settings_by_value | std::views::drop(1)) {
      for (const auto& [setting, values] : other) {
        if (settings_by_value.front().at(setting) != values) {
          decided.insert(setting);
        }
      }
    }
    return decided_by_.emplace(row.key, std::move(decided)).first->second;
  }

  // The port a supported library is taken from, checked against what it was
  // prepared with and against what the lock recorded of it.
  auto TakePort(
      const DeclaredDependency& dependency, const SupportedLibrary& supported)
      -> diag::Result<FoundDeclaration> {
    const source::SpanId span = dependency.declared_at;
    if (const auto met = declared_by_.find(dependency.name);
        met != declared_by_.end() && met->second.port &&
        met->second.port->metadata.identity.version == supported.version) {
      return met->second;
    }
    auto store = Store(span);
    if (!store) {
      return std::unexpected(std::move(store.error()));
    }
    const ports::PortMetadata* locked = lock_->Find(dependency.name);
    if (locked != nullptr && locked->identity.version != supported.version) {
      locked = nullptr;
    }
    ports::PortIdentity port;
    if (locked != nullptr) {
      port = locked->identity;
    } else {
      const std::vector<std::int64_t> held =
          ports::PortVersionsIn(*store, dependency.name, supported.version);
      if (held.empty()) {
        return std::unexpected(Refusal(
            span,
            "'[dependencies] {}' asks for version '{}', and '{}' holds no "
            "port of it",
            dependency.name, supported.version, store->string()));
      }
      port = {
          .name = dependency.name,
          .version = supported.version,
          .port_version = held.back()};
    }
    const std::string shown = ports::ShownPort(port);
    auto prepared = ports::VerifiedPort(*store, port);
    if (!prepared) {
      if (locked != nullptr) {
        return std::unexpected(Refusal(
            span, "'{}' records {}, which cannot be taken from '{}' ({})",
            lock_path_.string(), shown, store->string(), prepared.error()));
      }
      return std::unexpected(Refusal(
          span, "'[dependencies] {}' cannot be taken from {} ({})",
          dependency.name, shown, prepared.error()));
    }
    if (locked != nullptr && locked->digest != prepared->metadata.digest) {
      return std::unexpected(Refusal(
          span,
          "'{}' records {} with the digest {}, and the port this build would "
          "take has {}",
          lock_path_.string(), shown, locked->digest,
          prepared->metadata.digest));
    }
    return FoundDeclaration{
        .file = prepared->root / kManifestFileName,
        .shown = std::format("{} as Lyra prepares it", shown),
        .port = *std::move(prepared)};
  }

  // The store a port is taken from, found once, as an absolute path so the
  // declarations read from it name their files absolutely.
  auto Store(source::SpanId span) -> diag::Result<fs::path> {
    if (store_) {
      return *store_;
    }
    fs::path store;
    if (ports_->given) {
      store = *ports_->given;
    } else {
      auto shipped = driver::ResolveShippedPortStore(ports_->binary_path);
      if (!shipped) {
        return std::unexpected(
            diag::WithFallbackSpan(std::move(shipped.error()), span));
      }
      store = *std::move(shipped);
    }
    std::error_code ec;
    fs::path absolute = fs::absolute(store, ec);
    store_ = ec ? store : absolute.lexically_normal();
    return *store_;
  }

  slang::SourceManager* sources_;
  source::SpanTableBuilder* numbering_;
  Settings build_settings_;
  // What each key a library has stated decides, asked of the front end once.
  std::map<std::string_view, std::set<std::string>> decided_by_;
  const PortStoreChoice* ports_;
  fs::path lock_path_;
  const LockFile* lock_;
  std::optional<fs::path> store_;
  std::vector<Manifest> reached_;
  std::map<std::string, FoundDeclaration> declared_by_;
  std::vector<std::string> following_;
};

auto LoadManifest(
    const fs::path& path, slang::SourceManager& sources,
    source::SpanTableBuilder& numbering) -> diag::Result<Manifest> {
  // Read through the source manager that shows every diagnostic, so a refusal
  // of this file is shown at its place in it.
  auto buffer = sources.readSource(path);
  if (!buffer) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidManifest, "cannot read '{}' ({})",
        path.string(), buffer.error().message());
  }
  const ManifestText file(path, *buffer, numbering);
  const auto parsed = toml_file::Parse(file.Text(), path);
  if (!parsed) {
    return Fail(
        file, parsed.error().source(), "this text is not valid TOML ({})",
        parsed.error().description());
  }

  const toml::table& root = *parsed;
  static constexpr std::array<std::string_view, 4> kTables = {
      "library", "design", "dependencies", "compile"};
  for (const auto& entry : root) {
    const std::string_view name = entry.first.str();
    if (!Contains(kTables, name)) {
      if (const auto option = InvocationOption(name)) {
        return std::unexpected(
            Refusal(
                file, entry.first.source(),
                "'{}' names a property of one invocation or one machine, not "
                "of what the file declares",
                name)
                .WithNote("pass '{}' on the command line instead", *option));
      }
      return Fail(
          file, entry.first.source(), "'[{}]' is not a recognized table", name);
    }
    if (entry.second.as_table() == nullptr) {
      return Fail(file, entry.second.source(), "'{}' is not a table", name);
    }
  }

  Manifest manifest;
  manifest.path = path;
  if (const auto* library = root.get_as<toml::table>("library");
      library != nullptr) {
    if (auto ok = ReadLibrary(file, *library, manifest.library); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }

  if (const auto* design = root.get_as<toml::table>("design");
      design != nullptr) {
    if (auto ok = ReadDesign(file, *design, manifest.design); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }

  if (const auto* dependencies = root.get_as<toml::table>("dependencies");
      dependencies != nullptr) {
    if (auto ok = ReadDependencies(file, *dependencies, manifest.dependencies);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }

  if (const auto* compile = root.get_as<toml::table>("compile");
      compile != nullptr) {
    std::vector<std::string_view> keys = {
        "single_unit", "assertions", "covergroups", "coalesce_comb_updates",
        "warnings"};
    for (const FrontEndOptionKey& option : kFrontEndOptions) {
      keys.push_back(option.key);
    }
    if (auto ok = CheckKeys(file, "compile", *compile, keys); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok =
            ReadFrontEndOptions(file, *compile, manifest.front_end_options);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok = ReadWarnings(
            file, compile->get("warnings"), sources, manifest.warnings);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok = ReadBool(
            file, "[compile] single_unit", compile->get("single_unit"),
            manifest.single_unit);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok = ReadAssertionPolicy(
            file, compile->get("assertions"), manifest.assertions);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok = ReadCovergroupPolicy(
            file, compile->get("covergroups"), manifest.covergroups);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok = ReadBool(
            file, "[compile] coalesce_comb_updates",
            compile->get("coalesce_comb_updates"),
            manifest.coalesce_comb_updates);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }

  return manifest;
}

}  // namespace

auto ReadCommandFiles(
    std::span<const DeclaredPath> paths, slang::SourceManager& sources,
    source::SpanTableBuilder& numbering) -> diag::Result<SourceSet> {
  CommandFileReader reader(sources, numbering);
  for (const DeclaredPath& named : paths) {
    const fs::path path = named.path;
    auto read = Reached(path.parent_path()).and_then([&](const fs::path& base) {
      return reader.Read(path, base);
    });
    if (!read) {
      return std::unexpected(
          diag::WithFallbackSpan(std::move(read.error()), named.declared_at));
    }
  }
  return std::move(reader).Listed();
}

auto LibraryName(const DeclaredLibrary& library) -> std::string {
  return library.name.value_or("work");
}

auto FindManifest(const fs::path& start) -> ManifestSearch {
  std::error_code ec;
  fs::path dir = fs::absolute(start, ec);
  if (ec) {
    dir = start;
  }
  dir = dir.lexically_normal();
  const fs::path started = dir;
  while (true) {
    if (observed::Exists(dir / kManifestFileName)) {
      return ManifestFound{.path = dir / kManifestFileName};
    }
    // A repository boundary ends the search: a declaration above a repository's
    // root belongs to whatever contains that repository.
    if (observed::Exists(dir / ".git")) {
      return ManifestAbsent{.started = started, .stopped = dir};
    }
    const fs::path parent = dir.parent_path();
    if (parent.empty() || parent == dir) {
      return ManifestAbsent{.started = started, .stopped = dir};
    }
    dir = parent;
  }
}

// Told to ignore a duplicate, the front end reads these as it reads a command
// file: of every option that takes one value it keeps the command line's over
// the file's. Of two `-W` options naming one warning it keeps the later, so the
// file's go before the command line's.
void ApplyReading(
    std::span<const FrontEndOption> options,
    std::span<const DeclaredWarning> warnings,
    slang::driver::Driver& front_end) {
  std::vector<std::string> declared_levels;
  for (const DeclaredWarning& warning : warnings) {
    std::ranges::move(
        WarningOptionsOf(warning), std::back_inserter(declared_levels));
  }
  std::vector<std::string>& levels = front_end.options.warningOptions;
  levels.insert(levels.begin(), declared_levels.begin(), declared_levels.end());

  slang::CommandLine::ParseOptions how;
  how.ignoreProgramName = true;
  how.ignoreDuplicates = true;
  for (const FrontEndOption& statement : options) {
    const std::size_t before = front_end.cmdLine.getErrors().size();
    const std::string word = WordOf(statement);
    const std::array<std::string_view, 1> words = {word};
    front_end.cmdLine.parse(words, how);
    const auto refused = front_end.cmdLine.getErrors().subspan(before);
    if (!refused.empty()) {
      throw InternalError(
          std::format(
              "the front end refused '{}', which it takes given alone ({})",
              word, refused.front().message));
    }
  }
}

namespace {

// `lock` but for the records `to_update` sets aside.
auto WithoutRecordsOf(const LockFile& lock, const LibrariesToUpdate& to_update)
    -> LockFile {
  return std::visit(
      Overloaded{
          [&](const NamedLibraries& named) {
            LockFile kept;
            for (const ports::PortMetadata& recorded : lock.libraries) {
              if (!std::ranges::contains(named.names, recorded.identity.name)) {
                kept.libraries.push_back(recorded);
              }
            }
            return kept;
          },
          [](const EveryLibrary&) { return LockFile{}; }},
      to_update);
}

// Refuses a library `to_update` names that the build takes no port of, as a
// name it cannot move.
auto CheckEachNamedIsTaken(
    const LibrariesToUpdate& to_update, const LockFile& resolved)
    -> diag::Result<void> {
  return std::visit(
      Overloaded{
          [&](const NamedLibraries& named) -> diag::Result<void> {
            for (const std::string& name : named.names) {
              if (resolved.Find(name) == nullptr) {
                return diag::Fail(
                    diag::DiagCode::kHostInvalidCliArgs,
                    "'{}' names no supported library this project takes", name);
              }
            }
            return {};
          },
          [](const EveryLibrary&) -> diag::Result<void> { return {}; }},
      to_update);
}

}  // namespace

auto LoadDeclarations(
    const fs::path& path, slang::SourceManager& sources,
    slang::driver::Driver& invocation, const PortStoreChoice& ports,
    const LibrariesToUpdate& to_update, source::SpanTableBuilder& numbering)
    -> diag::Result<Declarations> {
  // Read from its directory as that lies, however the command named it, so
  // every path it and the libraries it reaches name is spelled from the root
  // directory as the front end spells each file it opens, which a compiler's
  // prefix map compares as text. The file itself is not followed: a manifest
  // linked from elsewhere still declares paths from where the link is.
  std::error_code ec;
  const fs::path dir_lies_at =
      observed::Resolve(fs::absolute(path, ec).parent_path(), ec);
  const fs::path manifest = ec ? path : dir_lies_at / path.filename();
  auto root = LoadManifest(manifest, sources, numbering);
  if (!root) {
    return std::unexpected(std::move(root.error()));
  }
  fs::path lock_path = manifest.parent_path() / kLockFileName;
  auto lock = ReadLockFile(lock_path);
  if (!lock) {
    return std::unexpected(std::move(lock.error()));
  }
  // The build is read under what the command line gave its front end, and
  // then the root's own statements, which the front end puts beneath it.
  ApplyReading(root->front_end_options, root->warnings, invocation);
  auto build = ProcessedFrontEnd(invocation.options, {}, {});
  if (!build) {
    return std::unexpected(std::move(build.error()));
  }
  const LockFile held = WithoutRecordsOf(*lock, to_update);
  ReachedLibraries reached(
      *root, sources, numbering, **build, ports, lock_path, held);
  if (auto ok = reached.Follow(*root); !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  // A missing lock records nothing, so a project that takes no supported
  // library is never given one.
  LockFile resolved = reached.Lock();
  if (auto taken = CheckEachNamedIsTaken(to_update, resolved); !taken) {
    return std::unexpected(std::move(taken.error()));
  }
  return Declarations{
      .dependencies = reached.Take(),
      .published_files = reached.PublishedFiles(),
      .root = *std::move(root),
      .lock_path = std::move(lock_path),
      .lock_found = *std::move(lock),
      .lock = std::move(resolved)};
}

}  // namespace lyra::cli
