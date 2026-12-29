#include "tests/framework/design_run.hpp"

#include <algorithm>
#include <cctype>
#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <format>
#include <iterator>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "conformance/framework/process.hpp"
#include "lyra/base/overloaded.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/compiles_at_once.hpp"
#include "tests/framework/external_design.hpp"

namespace lyra::test {

namespace {

using conformance::framework::CouldNotRun;
using conformance::framework::Describe;
using conformance::framework::ExitCodeOf;
using conformance::framework::Exited;
using conformance::framework::ProcessOutcome;
using conformance::framework::RunShellScript;
using conformance::framework::Signalled;
using conformance::framework::StoppedOnCue;
using conformance::framework::TestTimedOut;
using conformance::framework::TimedOut;

// What a step may address, in kibibytes. A build's memory is the compiler's
// own and the host compiler's it starts, and nothing else bounds either: one
// design that asks for more than the machine has takes the machine with it,
// and every case after it. Past this a design stops at the step that asked,
// which is the finding. It is set under what the smallest machine these run on
// holds, so a case ends the same way wherever it is run.
constexpr std::uint64_t kStepAddressLimitKib = 12ULL << 20;

auto ShellQuoted(std::string_view word) -> std::string {
  std::string out = "'";
  for (const char c : word) {
    if (c == '\'') {
      out += "'\\''";
    } else {
      out += c;
    }
  }
  out += "'";
  return out;
}

// Runs a shell command from `dir`, since where a step runs is part of what it
// is: a declaration is found from there, and a test reads and writes there.
auto RunFrom(const std::filesystem::path& dir, const std::string& command)
    -> ProcessOutcome {
  return RunShellScript(
      std::format(
          "ulimit -v {} && cd {} && {}", kStepAddressLimitKib,
          ShellQuoted(dir.string()), command));
}

// How a step ended where it did not succeed, with `written`, what it wrote
// beside its own output, after what it said; nothing where it succeeded.
auto EndOf(
    DesignStep step, const ProcessOutcome& outcome,
    const std::string& written = {}) -> std::optional<CaseEnd> {
  const std::string said = outcome.stdout_text + outcome.stderr_text + written;
  const auto stopped = [&]() -> std::optional<CaseEnd> {
    return DesignStop{.at = step, .said = said};
  };
  const auto late = [&]() -> std::optional<CaseEnd> {
    return OutOfTime{
        .at = step, .said = std::format("{}\n{}", Describe(outcome.end), said)};
  };
  return std::visit(
      Overloaded{
          [&](const Exited& exited) -> std::optional<CaseEnd> {
            if (exited.code == 0) return std::nullopt;
            return stopped();
          },
          [&](const CouldNotRun&) { return stopped(); },
          [&](const StoppedOnCue&) { return stopped(); },
          [&](const Signalled&) { return stopped(); },
          [&](const TimedOut&) { return late(); },
          [&](const TestTimedOut&) { return late(); }},
      outcome.end);
}

// Whether a line opens a report of an error: the word is first on the line, or
// right after the place the report is about, which ends in a column. Further on
// it is only text some other report holds.
auto OpensAnError(std::string_view line) -> bool {
  constexpr std::string_view kWord = "error: ";
  if (line.starts_with(kWord)) return true;
  const std::size_t place_end = line.find(": ");
  if (place_end == std::string_view::npos || place_end == 0) return false;
  const auto before = static_cast<unsigned char>(line[place_end - 1]);
  return std::isdigit(before) != 0 &&
         line.substr(place_end + 2).starts_with(kWord);
}

// What a run reported from its first error on; nothing where it reported none.
auto FromFirstError(std::string_view reported) -> std::optional<std::string> {
  for (std::size_t start = 0; start < reported.size();) {
    const std::size_t end =
        std::min(reported.find('\n', start), reported.size());
    if (OpensAnError(reported.substr(start, end - start))) {
      return std::string(reported.substr(start));
    }
    start = end + 1;
  }
  return std::nullopt;
}

// Each word quoted, after a space.
auto QuotedWords(const std::vector<std::string>& words) -> std::string {
  std::string out;
  for (const std::string& word : words) {
    out += ' ';
    out += ShellQuoted(word);
  }
  return out;
}

auto LyraCommand(
    const std::filesystem::path& lyra, std::string_view command,
    const std::vector<std::string>& options) -> std::string {
  return std::format(
      "{} {}{}", ShellQuoted(lyra.string()), command, QuotedWords(options));
}

}  // namespace

// A design of this size draws warnings by the thousand, and what stops it is
// an error, so only errors are asked for. Its MIR is put to every check, as
// each conformance case's is, since a real design reaches shapes no case writes
// and what holds only across a whole body is checked where a run asks for it.
auto BuildCommand(const std::filesystem::path& lyra, const DesignCase& design)
    -> std::string {
  std::vector<std::string> given = design.build_options;
  std::ranges::copy(design.options, std::back_inserter(given));
  return LyraCommand(
      lyra,
      std::format(
          "build --backend llvm --progress=none -Wnone --mir-verify-each -j {} "
          "--cache-dir cache -o sim",
          CompilesAtOnce()),
      given);
}

auto Carry(
    const std::filesystem::path& lyra, const DesignCase& design,
    const std::filesystem::path& work) -> CaseEnd {
  const std::filesystem::path run = LayOutDesign(design, work);
  const auto built = RunFrom(work, BuildCommand(lyra, design));
  if (auto ended = EndOf(DesignStep::kBuild, built)) {
    return *std::move(ended);
  }

  // The program is the step's process itself, so that asking the step to end
  // asks the program, and the step ends when the program does.
  const std::string command = "exec ../sim" + QuotedWords(design.arguments);
  const auto ran =
      RunFrom(run, command + " > _execute/stdout.log 2> _execute/stderr.log");
  const std::string reported = ReadWholeFile(run / "_execute" / "stderr.log");
  if (auto ended = EndOf(
          DesignStep::kRun, ran,
          ReadWholeFile(run / "_execute" / "stdout.log") + reported)) {
    return *std::move(ended);
  }
  if (auto wrong = FromFirstError(reported)) {
    return DesignStop{.at = DesignStep::kCheck, .said = *std::move(wrong)};
  }

  if (design.check) {
    // A check is a program of its own, so each is written in whatever its
    // first line names.
    const auto checked = RunFrom(run, QuotedWords(*design.check));
    if (auto ended = EndOf(DesignStep::kCheck, checked)) {
      return *std::move(ended);
    }
  }
  if (design.cycles) {
    if (auto outside = CycleCountOutside(run, *design.cycles)) {
      return DesignStop{.at = DesignStep::kCheck, .said = *std::move(outside)};
    }
  }
  return GotAllTheWay{};
}

auto OptionsNotNeeded(
    const std::filesystem::path& lyra, const DesignCase& design,
    const std::filesystem::path& work) -> std::vector<std::string> {
  std::vector<std::string> not_needed;
  for (const std::string& option : design.options) {
    std::vector<std::string> others;
    std::ranges::copy_if(
        design.options, std::back_inserter(others),
        [&](const std::string& other) { return other != option; });
    const auto checked =
        RunFrom(work, LyraCommand(lyra, "check -Wnone", others));
    if (ExitCodeOf(checked) == 0) {
      not_needed.push_back(option);
    }
  }
  return not_needed;
}

}  // namespace lyra::test
