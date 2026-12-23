#include "tests/framework/randomize_check.hpp"

#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <format>
#include <iterator>
#include <optional>
#include <sstream>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <variant>
#include <vector>

#include "conformance/framework/process.hpp"
#include "lyra/base/overloaded.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/legal_draws.hpp"
#include "tests/framework/random_class.hpp"

namespace lyra::test {

namespace {

using conformance::framework::ExitCodeOf;
using conformance::framework::MakeScratchDir;
using conformance::framework::ProcessOutcome;
using conformance::framework::RunChildProcess;

// How many times each class is drawn: enough that a share that is wrong by a
// tenth shows, where a class has few answers.
constexpr std::size_t kCalls = 600;

// How long a program of this many classes may take to build and run, twice what
// it takes or more, so what runs past it is a call that never answers. It
// follows how many there are, so naming the class of such a call takes little
// more than the first program did.
auto TimeFor(std::size_t classes) -> std::chrono::seconds {
  return std::chrono::seconds{30 + (5 * classes)};
}

// What one class printed: every assignment it can hold with the conditions
// that hold there, and what each call drew.
struct Printed {
  std::vector<Assignment> every;
  std::vector<std::optional<std::uint32_t>> calls;
};

auto Read(std::string_view text, std::size_t classes) -> std::vector<Printed> {
  std::vector<Printed> out(classes);
  std::istringstream lines{std::string{text}};
  for (std::string line; std::getline(lines, line);) {
    std::istringstream words{line};
    std::size_t of = 0;
    std::string what;
    if (!(words >> of >> what) || of >= classes) {
      continue;
    }
    Printed& printed = out[of];
    Assignment at;
    if (what == "may" && words >> at.values >> at.holds) {
      printed.every.push_back(at);
    } else if (what == "drew" && words >> at.values) {
      printed.calls.emplace_back(at.values);
    } else if (what == "failed") {
      printed.calls.emplace_back(std::nullopt);
    }
  }
  return out;
}

auto ProgramOf(const std::vector<RandomClass>& classes) -> std::string {
  std::string text =
      std::format("module Test;\n{}", DeclarationsOfDrawnClasses());
  for (std::size_t n = 0; n < classes.size(); ++n) {
    text += CheckedTextOf(classes[n], std::format("C{}", n));
  }
  text += std::format(
      "  task automatic check(int n, int bits, Drawn o);\n"
      "    for (int values = 0; values < 1 << bits; ++values) begin\n"
      "      o.put(16'(values));\n"
      "      if (o.now() == 16'(values))\n"
      "        $display(\"%0d may %0d %0d\", n, values, o.holds());\n"
      "    end\n"
      "    repeat ({})\n"
      "      if (o.randomize()) $display(\"%0d drew %0d\", n, o.now());\n"
      "      else $display(\"%0d failed\", n);\n"
      "  endtask\n"
      "  initial begin\n",
      kCalls);
  for (std::size_t n = 0; n < classes.size(); ++n) {
    text += std::format(
        "    begin automatic C{0} o = new; check({0}, {1}, o); end\n", n,
        AssignmentBits(classes[n]));
  }
  return text + "  end\nendmodule\n";
}

auto RunProgram(
    const std::filesystem::path& lyra, const std::vector<RandomClass>& classes)
    -> ProcessOutcome {
  const auto made = MakeScratchDir();
  if (!made) {
    return {
        .end = conformance::framework::CouldNotRun{.reason = made.error()},
        .stdout_text = "",
        .stderr_text = ""};
  }
  WriteFile(*made / "test.sv", ProgramOf(classes));
  // One compile at a time: how much goes on at once is the caller's to say, by
  // how many programs it checks together.
  const std::vector<std::string> arguments{"run",   "-j",   "1",
                                           "--top", "Test", "test.sv"};
  ProcessOutcome outcome =
      RunChildProcess(lyra, arguments, TimeFor(classes.size()), *made);
  std::error_code unread;
  std::filesystem::remove_all(*made, unread);
  return outcome;
}

// The line that says what stopped the program, past any warning before it.
auto ErrorIn(const std::string& text) -> std::string {
  const std::size_t error = text.find("error:");
  if (error == std::string::npos) {
    return text.substr(0, text.find('\n'));
  }
  return text.substr(error, text.find('\n', error) - error);
}

auto IsFoundAgain(Disagreement disagreement, const Finding& finding) -> bool {
  const auto* found = finding ? std::get_if<Disagreement>(&*finding) : nullptr;
  return found != nullptr && *found == disagreement;
}

}  // namespace

auto NameOf(const std::variant<DidNotRun, Disagreement>& found)
    -> std::string_view {
  return std::visit(
      Overloaded{
          [](const DidNotRun&) -> std::string_view { return "did not run"; },
          [](Disagreement disagreement) { return NameOf(disagreement); }},
      found);
}

auto CheckRandomize(
    const std::filesystem::path& lyra, const std::vector<RandomClass>& classes)
    -> std::vector<Finding> {
  const ProcessOutcome outcome = RunProgram(lyra, classes);
  const std::vector<Printed> printed =
      Read(outcome.stdout_text, classes.size());
  const bool ran = ExitCodeOf(outcome) == 0 &&
                   std::ranges::all_of(printed, [](const Printed& one) {
                     return one.calls.size() == kCalls;
                   });
  std::vector<Finding> out;
  if (ran) {
    for (std::size_t n = 0; n < classes.size(); ++n) {
      const std::optional<Disagreement> disagreement =
          DisagreementOf(classes[n], printed[n].every, printed[n].calls);
      out.push_back(disagreement ? Finding{*disagreement} : Finding{});
    }
    return out;
  }
  if (classes.size() == 1) {
    out.emplace_back(
        DidNotRun{
            .said = std::format(
                "{}: {}", conformance::framework::Describe(outcome.end),
                ErrorIn(outcome.stderr_text))});
    return out;
  }
  const auto half =
      classes.begin() + static_cast<std::ptrdiff_t>(classes.size() / 2);
  for (const auto& part :
       {std::vector<RandomClass>(classes.begin(), half),
        std::vector<RandomClass>(half, classes.end())}) {
    std::ranges::move(CheckRandomize(lyra, part), std::back_inserter(out));
  }
  return out;
}

auto Shrink(
    const std::filesystem::path& lyra, RandomClass drawn,
    Disagreement disagreement) -> RandomClass {
  while (true) {
    std::vector<RandomClass> smaller = Reductions(drawn);
    if (smaller.empty()) {
      return drawn;
    }
    const std::vector<Finding> of_smaller = CheckRandomize(lyra, smaller);
    const auto still =
        std::ranges::find_if(of_smaller, [&](const Finding& finding) {
          return IsFoundAgain(disagreement, finding);
        });
    if (still == of_smaller.end()) {
      return drawn;
    }
    drawn = std::move(
        smaller[static_cast<std::size_t>(still - of_smaller.begin())]);
  }
}

}  // namespace lyra::test
