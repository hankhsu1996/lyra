#pragma once

#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

#include <slang/driver/Driver.h>
#include <slang/util/CommandLine.h>

#include "lyra/cli/manifest.hpp"
#include "lyra/cli/object_code_switches.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/driver/dpi_boundary.hpp"
#include "lyra/driver/notices.hpp"
#include "lyra/driver/pch.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/status/status.hpp"
#include "lyra/support/assertion_policy.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/process_hints.hpp"

namespace lyra::cli {

// Words as prose naming each in quotes, the last joined by `conjunction`:
// 'a', 'b' or 'c'.
auto QuotedList(
    std::span<const std::string> words, std::string_view conjunction)
    -> std::string;

enum class CommandKind : std::uint8_t {
  kCheck,
  kDumpAst,
  kDumpHir,
  kDumpMir,
  kDumpLir,
  kDumpLlvm,
  kEmitCpp,
  kBuild,
  kRun,
  kCacheClear,
  kUpdate,
};

// A command as its words name it: which command, and the libraries named
// after it where it takes them.
struct NamedCommand {
  CommandKind kind;
  std::vector<std::string> libraries;
};

// Which backend turns the design into a program. The C++ backend emits a C++
// project and builds it with the host compiler; the LLVM backend compiles each
// unit to a module itself and links them with the host's driver. Either way
// the product is one program, which `build` hands back and `run` executes.
enum class Backend : std::uint8_t { kCpp, kLlvm };

struct ParsedArgs {
  Backend backend = Backend::kLlvm;
  support::AssertionPolicy assertions = support::AssertionPolicy::kCheck;
  support::CombinationalUpdatesByLibrary combinational_updates{};
  driver::SourceFormatting formatting = driver::SourceFormatting::kOff;
  // What the caller asked every compile of the program to be told: the level,
  // the source lines, and the check, whichever compiler carries each out.
  driver::CodeGenOptions code_gen;
  driver::LinkTimeOptimization link_time = driver::LinkTimeOptimization::kNone;
  driver::RuntimeStatistics runtime_statistics =
      driver::RuntimeStatistics::kNotKept;
  driver::pch::Policy pch = driver::pch::Policy::kAttempt;
  // The host C++ compiler a program is compiled or linked with, when the caller
  // named one: a program name or path, never flags.
  std::optional<std::string> cxx;
  // How many of the design's translation units the host compiler may work on
  // at once. Already resolved to a positive count here, so nothing downstream
  // reads a zero as a request for the processor count.
  std::size_t compile_width = 1;
  // Where the command writes what it produces, when the caller named a place:
  // the program for `build`, the project directory for `emit cpp`.
  std::optional<std::filesystem::path> out;
  // Where programs and prepared headers are kept for reuse. Absent when no
  // cache directory is known, which every command that reads the store
  // refuses.
  std::optional<std::filesystem::path> store;
  // Build as though the store held nothing, and keep what was built.
  bool rebuild = false;
  // The name the declaration gives the library being built, where one was read
  // and gives one.
  std::optional<std::string> library_name;
  // The simulation's own arguments, which is where LRM 21.6 plusargs land: the
  // program takes them as its argv. Everything after a standalone `--`, so a
  // simulation argument never has to be told apart from a compiler one by its
  // spelling.
  std::vector<std::string> simulation_args;
  // LRM 35 DPI-C link inputs, the foreign code an `import "DPI-C"` calls, in
  // the order they are linked: what the declaration names, then what the
  // command line does, the shared libraries the LRM Annex J switches name
  // last. Each is a source compiled for the program, with what its source set
  // states for compiling it, or compiled code linked into it.
  std::vector<driver::DpiLinkRequest> dpi_link_inputs;
  // Each library of the build that names files its notices are in, a library
  // before what depends on it, which a program built from them carries after
  // the runtime's.
  std::vector<driver::LibraryNotices> library_notices;
  // Which optional rewrites of MIR run, and whether the unit is checked after
  // each, where a compiler developer asked.
  mir_transform::PassOptions mir_passes;
  // Which hints each static process states to the run before it runs.
  support::ProcessHints process_hints = support::ProcessHints::Every();
};

// What Lyra adds to the front end's command line. Every field is optional
// because that is how the parser says "not given", which is a different fact
// from the default Lyra then chooses.
struct CliOptions {
  std::optional<bool> color;
  std::optional<bool> no_color;
  std::optional<bool> format;
  std::optional<std::string> assertions;
  std::optional<bool> coalesce_comb_updates;
  std::optional<bool> no_pch;
  std::optional<std::string> optimization;
  std::optional<bool> debug_info;
  std::optional<bool> link_time;
  std::optional<std::string> sanitize;
  std::optional<bool> runtime_statistics;
  std::optional<std::string> config;
  std::optional<std::string> ports;
  std::optional<bool> locked;
  std::optional<std::string> cache_dir;
  std::optional<bool> rebuild;
  std::optional<std::string> cxx;
  std::optional<int32_t> jobs;
  std::optional<std::string> out;
  std::optional<std::string> backend;
  std::vector<std::string> dpi_link;
  // Each `-sv_root`, `-sv_lib` and `-sv_liblist`, in the order given.
  std::vector<ObjectCodeSwitch> object_code_switches;
  std::optional<std::string> time_trace;
  std::optional<std::int32_t> time_trace_granularity;
  std::optional<std::string> stats_file;
  std::optional<std::string> progress;
  std::optional<std::string> mir_enable_passes;
  std::optional<bool> mir_verify_each;
  std::optional<std::string> process_hints;
};

// What Lyra parses and what it hands the simulation, told apart by a standalone
// `--`. Splitting there keeps the front end from ever having to decide whether
// a `+`-prefixed word is one of its options or one of the design's plusargs.
struct SplitArgv {
  std::vector<char*> lyra;
  std::vector<std::string> child;
};

auto SplitAtSeparator(std::span<char* const> raw) -> SplitArgv;

auto WantsHelp(std::span<char* const> words) -> bool;

// The one merged option list: Lyra's own options and every front-end option
// inherited alongside them. Asking the parser to render it is what keeps the
// help honest about which options a build may actually pass.
void PrintHelp(slang::driver::Driver& driver);

// Registers Lyra's own options beside the front end's on one command line, so
// a build that already knows how to describe a design to slang describes it to
// Lyra the same way, and one help text covers both.
void RegisterCliOptions(slang::CommandLine& cmd, CliOptions& opts);

// Reads the command words, which are positional and so come first, and removes
// them from `words`, leaving the options for the parser both halves share. A
// command taking libraries takes every word after it up to the first option,
// since a word the parser reads alone is a source file.
auto TakeCommandWords(std::vector<char*>& words) -> diag::Result<NamedCommand>;

// Defines the macro naming Lyra for every text this invocation reads, in every
// library of the build. It goes ahead of what the command line defines: the
// front end keeps the first definition it is given of a macro, so a `-D` gives
// the name no other value, while a `-U` still takes it away.
void PredefineToolIdentity(slang::driver::Driver& driver);

// What the command line gave besides options: whether the front end was given
// anything to read as a source -- a word naming no file included, which it
// keeps only as an error until it reads its sources -- and whether anything
// followed a standalone `--`.
struct WordsBesideOptions {
  bool source_files = false;
  bool simulation_args = false;
};

// Refuses, by name, every one of Lyra's options the caller gave that the
// command acts on none of, naming the commands that do, and the words beside
// them alike. An option a command acts on is never refused for having no effect
// this time -- `--no-pch` given to a build on the backend that compiles no C++
// -- because what is refused has to be a function of the command alone for a
// caller to predict it. Answers one refusal for each such option.
auto RefuseOptionsNotTaken(
    const CliOptions& opts, CommandKind cmd, const WordsBesideOptions& words)
    -> std::vector<diag::Diagnostic>;

// Answered from what the parser recorded, so a command line that fails to
// resolve can still report why in the colour the caller asked for.
auto UseColor(const CliOptions& opts) -> bool;

// How the command shows what it is doing while it works. Left to itself that
// follows from where its error stream goes: redrawn in place on a terminal, a
// line at intervals elsewhere, and nothing for a command whose streams are
// spoken for. `--progress` overrides it in either direction, and a value it
// does not have is the error.
auto StatusLookOf(CommandKind cmd, const CliOptions& opts, bool use_color)
    -> diag::Result<status::Look>;

// Nothing was searched for, because the command line named its own sources.
// This is not the absence of a search: there is nowhere to report having
// looked, and no declaration elsewhere on the machine could have applied.
struct NoSearchNeeded {};

using DesignDeclaration =
    std::variant<Declarations, ManifestAbsent, NoSearchNeeded>;

// A declaration named outright is read, and refused beside a source the command
// line names, since each names a whole design. Otherwise one is searched for,
// and only when the command line named no source of its own --
// which is what makes an invocation independent of every file outside the
// inputs it names. A declaration read is held by the driver's source manager,
// and each place in it a declaration or a refusal names is numbered in
// `numbering`, so a refusal of it is shown at its place in the file.
//
// Resolving a declaration settles which port of each supported library the
// build takes, the libraries `to_update` names taken as though the lock
// recorded nothing of them, and the root's lock is written to say so once the
// whole graph resolved, or refused where the run was told the lock may not
// change. `binary_path` is where the ports Lyra ships are found from. The
// root's options and warning levels for the front end are given to `driver`,
// beneath its command line's, since the front end reads them once over the
// whole build.
auto ResolveDesignDeclaration(
    const CliOptions& opts, slang::driver::Driver& driver,
    std::string_view binary_path, const LibrariesToUpdate& to_update,
    source::SpanTableBuilder& numbering) -> diag::Result<DesignDeclaration>;

// Adds the declared material to what the command line already named, and makes
// a selection only where the command line left one unmade.
//
// Every library of the build is read apart from the others (LRM 3.12.1): in
// compilation units of its own, under the macro naming the tool and the macros
// and include directories the command line gave and the library declared for
// itself, with none of another library's. The one being built is read under
// what its design declares besides. A cell instantiated from a library's cell
// is searched for in that library and then in the ones it declared it depends
// on, in the order it wrote them, and nowhere else.
//
// Call this after the command line is parsed, since what it selects is only
// what the command line left unselected. `numbering` is the one `declared` was
// read in, where each place in the command files it names is numbered too.
auto ApplyDeclarations(
    const Declarations& declared, slang::driver::Driver& driver,
    source::SpanTableBuilder& numbering) -> diag::Result<void>;

// Turns what the parser recorded into the choices the rest of the run needs,
// applying Lyra's defaults and rejecting a value no command can act on. A
// declaration is read first and the command line over it, which is the whole of
// the precedence rule: material accumulates, selection replaces. Where there is
// a declaration, `root_library` is the library the front end compiles the
// root's own units in, which is what the root's answers about its units are
// kept under.
auto ResolveCliOptions(
    const CliOptions& opts, const Declarations* declared,
    std::string_view root_library, CommandKind cmd,
    std::span<const std::string> simulation_args) -> diag::Result<ParsedArgs>;

}  // namespace lyra::cli
