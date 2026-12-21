#include <cstddef>
#include <cstdio>
#include <exception>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <unistd.h>
#include <utility>

#include <fmt/format.h>
#include <llvm/Support/ErrorHandling.h>
#include <slang/driver/Driver.h>
#include <slang/text/SourceManager.h>

#include "lyra/base/memory_watch.hpp"
#include "lyra/base/stack_thread.hpp"
#include "lyra/base/write_all.hpp"
#include "lyra/cli/command_line.hpp"
#include "lyra/cli/commands.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/render.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/driver/signals.hpp"
#include "lyra/frontend/slang_diagnostic_renderer.hpp"
#include "lyra/observed/inputs.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/status/status.hpp"

namespace {

// What the command had written to standard output reaches it before the
// process ends for lack of memory, and the reason it ends is said last. A
// refused request arrives in ordinary code, where the standard streams may be
// flushed.
void EndOnRefusal() noexcept {
  std::fflush(stdout);
  constexpr std::string_view kOutOfMemory =
      "error: the compiler ran out of memory\n";
  lyra::base::WriteAsMuchAsTaken(STDERR_FILENO, kOutOfMemory);
}

// The code generator's own allocator answers a refused request here rather
// than through `operator new`, and its code cannot be unwound through. What
// it hands over is not read, since the process ends with the same words
// whichever allocator refused.
void EndForLackOfMemoryInCodeGenerator(
    [[maybe_unused]] void* user_data, [[maybe_unused]] const char* reason,
    [[maybe_unused]] bool gen_crash_diag) {
  lyra::base::EndForLackOfMemory();
}

auto RunLyra(int argc, char** argv) -> int {
  const std::span<char* const> raw_args(argv, static_cast<std::size_t>(argc));
  const std::string program_path =
      raw_args.empty() ? std::string{} : std::string(raw_args.front());
  auto argv_split = lyra::cli::SplitAtSeparator(raw_args);
  auto command = lyra::cli::TakeCommandWords(argv_split.lyra);
  const std::optional<lyra::cli::CommandKind> named =
      command ? std::optional{*command} : std::nullopt;

  // What a build reads begins with its command line, which may name a command
  // file, and every variable that file expands.
  lyra::observed::Inputs inputs;
  const lyra::observed::Capture capture(inputs);

  // The front end's line holds its options whichever command is named, since
  // a declaration's `[compile]` table states them and `update` reads one.
  slang::driver::Driver driver;
  driver.addStandardArgs();
  std::optional<slang::driver::Driver> own;
  slang::driver::Driver& reader =
      named && !lyra::cli::ReadsADesign(*named) ? own.emplace() : driver;
  lyra::cli::CliOptions cli_options;
  lyra::cli::RegisterOptions(reader.cmdLine, named, cli_options);

  if (lyra::cli::WantsHelp(argv_split.lyra)) {
    lyra::cli::PrintHelp(reader.cmdLine, named);
    return 0;
  }

  // The parser prints its own account of what is wrong with the options.
  const bool options_parsed =
      named &&
      reader.parseCommandLine(
          static_cast<int>(argv_split.lyra.size()), argv_split.lyra.data());

  const bool use_color = lyra::cli::UseColor(cli_options);
  const lyra::frontend::SlangDiagnosticRenderer renderer(
      driver.sourceManager, use_color);
  const lyra::cli::Reporter report{renderer};

  if (!command) {
    report(command.error());
    return 1;
  }
  if (!options_parsed) {
    return 1;
  }
  driver.setTerminalColorsEnabled(use_color);
  lyra::cli::PredefineToolIdentity(driver);

  if (auto taken = lyra::cli::CheckSimulationArgs(*command, argv_split.child);
      !taken) {
    report(std::move(taken.error()));
    return 1;
  }

  auto self_report = lyra::cli::StartSelfReport(cli_options);
  if (!self_report) {
    report(std::move(self_report.error()));
    return 1;
  }
  const auto look = lyra::cli::StatusLookOf(*command, cli_options, use_color);
  if (!look) {
    report(look.error());
    return 1;
  }
  const lyra::status::Shown shown(*look);
  const int exit_code = lyra::cli::RunCommand(
      lyra::cli::Invocation{
          .driver = &driver,
          .options = &cli_options,
          .command = *command,
          .command_line =
              {std::next(argv_split.lyra.begin()), argv_split.lyra.end()},
          .simulation_args = std::move(argv_split.child),
          .program_path = program_path,
          .report = &report,
          .inputs = &inputs});
  lyra::status::Clear();
  if (auto written = lyra::cli::WriteSelfReport(*self_report); !written) {
    report(std::move(written.error()));
    return exit_code == 0 ? 1 : exit_code;
  }
  return exit_code;
}

// Shows a failure that ended the command. Nothing a command read is left by
// then, so the failure is shown against no source at all: plain, and about no
// piece of source, since a piece it still names is one of a numbering that is
// gone.
auto ShowFailure(const std::exception& failure) -> int {
  const slang::SourceManager nothing_read;
  const lyra::frontend::SlangDiagnosticRenderer renderer(nothing_read, false);
  lyra::diag::Diagnostic report = lyra::diag::InternalFailure(failure);
  report.span = lyra::source::SpanId{};
  lyra::diag::DiagnosticSink sink(
      0, [&](const lyra::diag::DiagnosticSink::Entry& entry) {
        fmt::print(stderr, "{}", lyra::diag::RenderDiagnostic(entry, renderer));
      });
  sink.Report(std::move(report));
  fmt::print(stderr, "{}", lyra::diag::RenderSummary(sink));
  return lyra::cli::kCompilerFailureExit;
}

}  // namespace

// Everything a command does is done on a thread with the stack compiling
// takes, so the process's own limit stays what its invoker set.
auto main(int argc, char** argv) -> int {
  lyra::base::InstallOutOfMemoryHandler(EndOnRefusal);
  llvm::install_bad_alloc_error_handler(EndForLackOfMemoryInCodeGenerator);
  try {
    lyra::driver::EndOnSignal();
    int exit_code = lyra::cli::kCompilerFailureExit;
    lyra::base::StackThread command([&] { exit_code = RunLyra(argc, argv); });
    command.Join();
    return exit_code;
  } catch (const std::exception& failure) {
    return ShowFailure(failure);
  }
}
