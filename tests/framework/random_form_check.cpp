#include "tests/framework/random_form_check.hpp"

#include <algorithm>
#include <array>
#include <charconv>
#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <format>
#include <functional>
#include <map>
#include <memory>
#include <nlohmann/json.hpp>
#include <numeric>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <stdexcept>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <vector>

#include "conformance/framework/process.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/draw_tally.hpp"
#include "tests/framework/held_record.hpp"
#include "tests/framework/random_form.hpp"

namespace lyra::test {

namespace {

using conformance::framework::Describe;
using conformance::framework::ExitCodeOf;
using conformance::framework::ProcessOutcome;
using conformance::framework::RunChildProcess;

// A sixteenth of the nodes a diagram may have where a run does not say. The
// work a call may do is the same with it as without.
constexpr std::string_view kSmallNodeBudget = "+lyra+randomize+nodes=16384";
constexpr std::string_view kOnlyEven = "+lyra+randomize+uniform";
constexpr std::string_view kStatistics = "stats.json";
constexpr std::size_t kStates = 8;

// The most work a form is promised to take, in the visits a run counts. A draw
// that reads its values down a count takes some four a bit, and one that
// settles a value before the rest up to fifty; one made again until it fits
// takes any number. Finding what is drawn from may take a sixteenth of what one
// question may plan on by default.
constexpr std::uint64_t kMostDrawingABit = 64;
constexpr std::uint64_t kMostFinding = 524288;

// What a run says where a call could not do what was asked of it: draw evenly,
// or draw at all within its work.
constexpr std::array<std::string_view, 2> kSaidOfAForm{
    "cannot give every solution of its constraints an equal chance",
    "needs more work to solve its constraints"};

auto ProgramOf(
    const RandomForm& form, std::span<const std::size_t> elements,
    std::span<const unsigned> widths) -> std::string {
  // An object left to itself draws from numbers set by what else the program
  // makes (LRM 18.14), so each is given its own, and a size draws the same
  // whatever sizes are built beside it.
  std::string text;
  for (const std::size_t n : elements) {
    text += TextOf(form, n);
  }
  text +=
      "module Test;\n"
      "  int elements, width, state, calls, changes;\n"
      "  initial begin\n"
      "    void'($value$plusargs(\"elements=%d\", elements));\n"
      "    void'($value$plusargs(\"width=%d\", width));\n"
      "    void'($value$plusargs(\"state=%d\", state));\n"
      "    void'($value$plusargs(\"calls=%d\", calls));\n"
      "    void'($value$plusargs(\"changes=%d\", changes));\n"
      "  end\n";
  for (const std::size_t n : elements) {
    for (const unsigned w : widths) {
      text += std::format(
          "  initial #1 if (elements == {0} && width == {1}) begin\n"
          "    automatic Form{0} #({1}) form = new;\n"
          "    form.srandom(1);\n"
          "    for (int i = 0; i < calls; i++) begin\n"
          "      form.s = changes && i > 1 ? (i - 1) % {2} : state;\n"
          "      if (form.randomize()) form.show();\n"
          "      else $display(\"failed %0h\", form.s);\n"
          "    end\n"
          "  end\n",
          n, w, kStates);
    }
  }
  return text + "endmodule\n";
}

auto EndOf(const ProcessOutcome& outcome) -> std::string {
  return std::format(
      "{}: {}", Describe(outcome.end), ErrorIn(outcome.stderr_text));
}

auto Shown(std::uint64_t state, std::span<const std::uint64_t> values)
    -> std::string {
  std::string text = std::format("s = {}:", state);
  for (const std::uint64_t value : values) {
    text += std::format(" {}", value);
  }
  return text;
}

}  // namespace

auto NameOf(FormMiss miss) -> std::string_view {
  switch (miss) {
    case FormMiss::kIllegal:
      return "drew an illegal value";
    case FormMiss::kFailedWithAnswer:
      return "failed with an answer";
    case FormMiss::kNoAnswer:
      return "no answer";
    case FormMiss::kUneven:
      return "uneven";
    case FormMiss::kTooMuchWork:
      return "too much work";
    case FormMiss::kWrongShares:
      return "wrong shares";
  }
  std::unreachable();
}

auto EveryElementCount() -> std::vector<std::size_t> {
  std::vector<std::size_t> every(kListedElements.back());
  std::ranges::iota(every, std::size_t{1});
  return every;
}

auto SizeName(std::size_t elements, unsigned width) -> std::string {
  return std::format("{} of {} bits", elements, width);
}

auto SizeNames(
    std::span<const std::size_t> elements, std::span<const unsigned> widths)
    -> std::set<std::string> {
  std::set<std::string> names;
  for (const std::size_t n : elements) {
    for (const unsigned width : widths) {
      names.insert(SizeName(n, width));
    }
  }
  return names;
}

auto SizesRecorded(std::string_view path) -> std::map<std::string, MissBySize> {
  using CountsByWidth = std::map<unsigned, std::vector<std::size_t>>;
  constexpr std::array kRecorded{
      FormMiss::kNoAnswer, FormMiss::kUneven, FormMiss::kTooMuchWork};
  std::map<std::string, MissBySize> by_form;
  for (const auto& [form, by_miss] :
       LoadByName<std::map<std::string, CountsByWidth>>(
           ResolveDeclaredInput(path))) {
    for (const auto& [words, by_width] : by_miss) {
      const auto* const miss = std::ranges::find(kRecorded, words, NameOf);
      if (miss == kRecorded.end()) {
        throw std::runtime_error(
            std::format("{} records '{}' of {}", path, words, form));
      }
      for (const auto& [width, counts] : by_width) {
        for (const std::size_t elements : counts) {
          if (!by_form[form].emplace(SizeName(elements, width), *miss).second) {
            throw std::runtime_error(
                std::format(
                    "{} records {} of {} twice", path,
                    SizeName(elements, width), form));
          }
        }
      }
    }
  }
  return by_form;
}

auto Flat(const FormValues& values) -> std::vector<std::uint64_t> {
  std::vector<std::uint64_t> out;
  for (const std::vector<std::uint64_t>& of_variable : values) {
    out.insert(out.end(), of_variable.begin(), of_variable.end());
  }
  return out;
}

FormProgram::FormProgram(
    const std::filesystem::path& lyra, const std::filesystem::path& directory,
    const RandomForm& form, std::span<const std::size_t> elements,
    std::span<const unsigned> widths)
    : form_(&form),
      elements_(elements.begin(), elements.end()),
      widths_(widths.begin(), widths.end()),
      directory_(directory) {
  WriteFile(directory / "test.sv", ProgramOf(form, elements, widths));
  // One compile at a time: how much goes on at once is the caller's to say, by
  // how many programs it checks together.
  const std::vector<std::string> arguments{
      "build", "-j",      "1",      "--runtime-statistics", "--top", "Test",
      "-o",    "program", "test.sv"};
  const ProcessOutcome outcome =
      RunChildProcess(lyra, arguments, std::nullopt, directory);
  if (ExitCodeOf(outcome) != 0) {
    throw std::runtime_error(
        std::format("{} does not build: {}", form.name, EndOf(outcome)));
  }
}

auto FormProgram::Run(
    const FormSize& size, std::size_t calls, bool state_changes,
    bool only_even) const -> RunResult {
  std::vector<std::string> arguments{
      std::format("+elements={}", size.elements),
      std::format("+width={}", size.width),
      std::format("+state={}", size.state),
      std::format("+calls={}", calls),
      std::format("+changes={}", state_changes ? 1 : 0),
      std::string{kSmallNodeBudget},
      std::format("+lyra+stats={}", kStatistics)};
  if (only_even) {
    arguments.emplace_back(kOnlyEven);
  }
  const ProcessOutcome outcome = RunChildProcess(
      directory_ / "program", arguments, std::nullopt, directory_);
  const bool ended = ExitCodeOf(outcome) == 0;
  // Any other end -- the clock's, a signal's, an error of its own -- says
  // nothing of the constraints.
  if (!ended && std::ranges::none_of(kSaidOfAForm, [&](std::string_view said) {
        return outcome.stderr_text.contains(said);
      })) {
    throw std::runtime_error(
        std::format(
            "{}, {}, {}", form_->name, SizeName(size.elements, size.width),
            EndOf(outcome)));
  }
  RunResult run;
  for (const auto line : std::views::split(outcome.stdout_text, '\n')) {
    std::string_view what;
    std::vector<std::uint64_t> numbers;
    for (const auto word : std::views::split(line, ' ')) {
      const std::string_view text{word};
      if (what.empty()) {
        what = text;
        continue;
      }
      std::uint64_t number = 0;
      const char* const last = std::to_address(text.end());
      const auto [end, error] =
          std::from_chars(std::to_address(text.begin()), last, number, 16);
      if (error != std::errc{} || end != last) {
        throw std::runtime_error(
            std::format("{} prints what is no number: {}", form_->name, text));
      }
      numbers.push_back(number);
    }
    if (what == "failed") {
      run.calls.push_back({.state = numbers.at(0), .drew = std::nullopt});
    } else if (what == "drew") {
      const std::uint64_t state = numbers.at(0);
      numbers.erase(numbers.begin());
      run.calls.push_back({.state = state, .drew = std::move(numbers)});
    }
  }
  if (!ended) {
    run.stopped = EndOf(outcome);
    return run;
  }
  if (run.calls.size() != calls) {
    throw std::runtime_error(
        std::format(
            "{} made {} calls of {}", form_->name, run.calls.size(), calls));
  }
  const nlohmann::json written = ReadJson(directory_ / kStatistics);
  for (const nlohmann::json& call : written.at("randomize_calls")) {
    run.finding += call.at("finding").get<std::uint64_t>();
    for (const nlohmann::json& drawn : call.at("drawn")) {
      run.uneven += drawn.at("uneven").get<std::uint64_t>();
      run.drawing += drawn.at("drawing").get<std::uint64_t>();
      run.most_finding = std::max(
          run.most_finding, drawn.at("most_finding").get<std::uint64_t>());
    }
  }
  return run;
}

auto FormProgram::Judge(const FormSize& size, const std::vector<Call>& calls)
    const -> std::optional<FormFinding> {
  for (const Call& call : calls) {
    const FormSize at{
        .elements = size.elements, .width = size.width, .state = call.state};
    if (!call.drew) {
      if (form_->possible(at)) {
        return FormFinding{
            .miss = FormMiss::kFailedWithAnswer,
            .shown = Shown(call.state, {})};
      }
    } else if (
        call.drew->size() != ValueCountOf(*form_, at) ||
        !form_->legal(ByVariable(*form_, at, *call.drew), at)) {
      return FormFinding{
          .miss = FormMiss::kIllegal, .shown = Shown(call.state, *call.drew)};
    }
  }
  return std::nullopt;
}

auto FormProgram::MissAt(std::size_t elements, unsigned width) const
    -> std::optional<FormFinding> {
  const FormSize size{.elements = elements, .width = width};
  // One call by itself, which may answer unevenly: what it draws has to be
  // legal all the same, and only a first call finds everything it asks, since
  // what it finds is kept for the next.
  const RunResult first = Run(size, 1, false, false);
  if (auto found = Judge(size, first.calls)) {
    return found;
  }
  if (!first.stopped.empty()) {
    return FormFinding{.miss = FormMiss::kNoAnswer, .shown = first.stopped};
  }
  if (first.uneven > 0) {
    return FormFinding{
        .miss = FormMiss::kUneven, .shown = "a first call says it is not even"};
  }
  constexpr std::size_t kCalls = kStates + 2;
  const RunResult run = Run(size, kCalls, true, true);
  if (auto found = Judge(size, run.calls)) {
    return found;
  }
  if (!run.stopped.empty()) {
    return FormFinding{.miss = FormMiss::kUneven, .shown = run.stopped};
  }
  struct Taken {
    std::string_view what;
    std::uint64_t visits;
    std::uint64_t most;
  };
  const std::array<Taken, 3> all{
      {{.what = "the draws of a call take",
        .visits = run.drawing / kCalls,
        .most = kMostDrawingABit * BitCountOf(*form_, size)},
       {.what = "finding what a draw is made from takes",
        .visits = run.most_finding,
        .most = kMostFinding},
       {.what = "a first call finds what it asks in",
        .visits = first.finding,
        .most = kMostFinding}}};
  for (const Taken& taken : all) {
    if (taken.visits > taken.most) {
      return FormFinding{
          .miss = FormMiss::kTooMuchWork,
          .shown = std::format(
              "{} {} visits, of {} at most", taken.what, taken.visits,
              taken.most)};
    }
  }
  return std::nullopt;
}

auto FormProgram::DeparturesFrom(
    const MissBySize& recorded, const std::set<std::string>& left_out) const
    -> std::vector<std::string> {
  std::vector<std::string> departures;
  for (const unsigned width : widths_) {
    for (const std::size_t elements : elements_) {
      const std::string size = SizeName(elements, width);
      if (left_out.contains(size)) {
        continue;
      }
      const auto listed = recorded.find(size);
      const std::optional<FormMiss> due = listed == recorded.end()
                                              ? std::nullopt
                                              : std::optional{listed->second};
      const std::optional<FormFinding> found = MissAt(elements, width);
      const std::optional<FormMiss> miss =
          found ? std::optional{found->miss} : std::nullopt;
      if (miss == due) {
        continue;
      }
      std::string departure =
          found ? std::format("{} {}: {}", size, NameOf(*miss), found->shown)
                : std::format("{} is as promised", size);
      if (due) {
        departure += std::format(", and is recorded as {}", NameOf(*due));
      }
      departures.push_back(
          std::format("{}\n{}", departure, TextOf(*form_, elements)));
    }
  }
  return departures;
}

auto FormProgram::DifferenceAt(
    const FormSize& size, std::size_t draws,
    const std::function<FormValues(NumberSource&)>& reference) const
    -> std::optional<FormFinding> {
  const RunResult run = Run(size, draws, false, true);
  if (!run.stopped.empty()) {
    return FormFinding{.miss = FormMiss::kUneven, .shown = run.stopped};
  }
  if (auto found = Judge(size, run.calls)) {
    return found;
  }
  NumberSource from{1};
  DrawTally drawn{[&] { return Flat(reference(from)); }};
  DrawTally due = drawn;
  for (const Call& call : run.calls) {
    drawn.Add(*call.drew);
    due.Add(Flat(reference(from)));
  }
  if (auto differs = drawn.DifferenceFrom(due)) {
    return FormFinding{
        .miss = FormMiss::kWrongShares, .shown = *std::move(differs)};
  }
  return std::nullopt;
}

}  // namespace lyra::test
