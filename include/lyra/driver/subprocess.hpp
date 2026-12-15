#pragma once

#include <cstddef>
#include <expected>
#include <filesystem>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/base/diag_message.hpp"

namespace lyra::driver {

// How a process ended and what it wrote. A process may write any amount, so
// each stream is kept to its whole lines within a bound, and one that went past
// it ends with a line saying the rest is not shown. A process a signal ended
// reports 128 plus the signal, as a shell does.
struct ProcessResult {
  int exit_code = 0;
  std::string stdout_text;
  std::string stderr_text;
};

// A variable a child is started with, in place of any of that name this
// process has.
struct EnvironmentVariable {
  std::string name;
  std::string value;
};

// One process to run, held as a value so a batch of them can be described
// before any of it starts. It is started with this process's environment and
// `environment` in it.
struct ProcessRequest {
  std::filesystem::path exe;
  std::vector<std::string> args;
  std::vector<EnvironmentVariable> environment;
};

// Resolve an executable `name` to an absolute path. An absolute or
// parent-qualified name is checked directly; a bare name is searched on PATH.
auto FindOnPath(std::string_view name)
    -> std::expected<std::filesystem::path, base::DiagMessage>;

// Run `exe args...`, or the process `request` describes, capturing stdout and
// stderr. A non-zero exit code is a successful result (reported via
// ProcessResult::exit_code); an error is returned only when the process cannot
// be spawned or reaped.
auto RunProcessCaptured(
    const std::filesystem::path& exe, std::span<const std::string> args)
    -> std::expected<ProcessResult, base::DiagMessage>;
auto RunProcessCaptured(const ProcessRequest& request)
    -> std::expected<ProcessResult, base::DiagMessage>;

// Run every request, keeping at most `max_concurrent` of them alive at once,
// and answer with one result per request in the order given. Every request is
// run even where an earlier one exited non-zero, so a caller reports each
// failure rather than the first. An error is returned only when a process
// cannot be spawned or reaped. How long each process took goes into the run's
// statistics.
auto RunProcessesCaptured(
    std::span<const ProcessRequest> requests, std::size_t max_concurrent)
    -> std::expected<std::vector<ProcessResult>, base::DiagMessage>;

// The same, with every request a piece of the phase the command says it is in:
// counted, and shown under its entry in `names` for as long as it runs.
auto RunProcessesCaptured(
    std::span<const ProcessRequest> requests, std::size_t max_concurrent,
    std::span<const std::string> names)
    -> std::expected<std::vector<ProcessResult>, base::DiagMessage>;

// Run `request` inheriting this process's stdout and stderr, so the child's
// output streams straight to the terminal. Returns the child's exit code. This
// is the program a run executes and not a tool the build ran, so the run's
// statistics do not count it.
auto RunProcessStreaming(const ProcessRequest& request)
    -> std::expected<int, base::DiagMessage>;

}  // namespace lyra::driver
