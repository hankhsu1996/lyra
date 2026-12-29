#pragma once

#include <filesystem>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#include <slang/driver/Driver.h>

#include "lyra/cli/command_line.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/driver/claimed_file.hpp"
#include "lyra/driver/dpi_boundary.hpp"
#include "lyra/frontend/reporter.hpp"
#include "lyra/observed/inputs.hpp"

namespace lyra::cli {

// The files a run was asked to write about itself, each claimed before the
// command starts.
struct SelfReport {
  std::optional<driver::ClaimedFile> time_trace;
  std::optional<driver::ClaimedFile> statistics;
};

// A command line whose command is known and whose options are the ones that
// command acts on, which is everything read before deciding what the command
// needs. A command that reads a design finds and elaborates it from here; one
// that reads none never looks for one, so a declaration elsewhere on the
// machine cannot stop it.
struct Invocation {
  slang::driver::Driver* driver;
  const CliOptions* options;
  CommandKind command;
  // The words of the command's own line, as given: after the command words and
  // before a standalone `--`.
  std::vector<std::string> command_line;
  std::vector<std::string> simulation_args;
  std::string_view program_path;
  // What every command shows its messages through, so none of them re-decides
  // how one is shown.
  frontend::Reporter* report;
  // Every question the invocation has asked of what lies outside it, from
  // before its command line was read.
  const observed::Inputs* inputs;
  // What the run is to write about itself once the command is done, left empty
  // by a command that refuses its request.
  SelfReport* self_report;
};

// The exit status of a run in which the compiler failed through a fault of its
// own, which a caller tells apart from a design it refused.
inline constexpr int kCompilerFailureExit = 2;

// Carries out the command and answers with the process exit code.
auto RunCommand(const Invocation& invocation) -> int;

// Whether the run records where its cost went is settled before the command
// starts, so the record covers all of it and a file that cannot be written is
// refused before the work it would have described. What was recorded is written
// once the command is done.
auto StartSelfReport(const CliOptions& options) -> diag::Result<SelfReport>;
auto WriteSelfReport(SelfReport& report) -> diag::Result<void>;

// What every step of a command that reads a design receives: the request, and
// the channel for anything it has to report. What the front end elaborated is
// handed only to the steps that read the design, since a build whose inputs
// did not change links its program without elaborating anything.
//
// A command writes what it has to report into the sink and renders nothing.
// Every stage above it already writes there, so one account covers the whole
// run and what reaches the terminal is decided in one place -- which is also
// why a command answering with nothing always means the same thing. Members are
// non-owning pointers rather than references: this outlives nothing, and a
// reference member would make the type unassignable for no gain.
struct CommandContext {
  const ParsedArgs* args;
  diag::DiagnosticSink* sink;
  std::span<const driver::DpiLinkInput> dpi_inputs;
  // What the build makes names a source under this directory by its path from
  // it, foreign sources included, and any other source by its absolute path.
  std::filesystem::path root_dir;
  std::string_view program_path;
};

}  // namespace lyra::cli
