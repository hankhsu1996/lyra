// Whether a design that works for its authors works when somebody brings it to
// Lyra. The conformance corpus cannot say: each of its cases is one small unit,
// and what stops a real design is a hierarchy, a size, or a way of writing that
// no clause-by-clause case thinks to write. So a design is built as its authors
// give it to a simulator that follows the standard, and its run is judged by
// everything they wrote to judge it, its assertions included.
//
// A case is built in the directory its declaration is written to, with the
// command a failure names. What it is recorded as stopping on is held exactly:
// a case that stops somewhere else, says something else, or stops no longer
// fails until the record says so, which makes the record the account of how
// far each design gets. A case has the time its test is declared to take, the
// same in every run of it and well past the slowest case measured, and a step
// still going when that is up fails whatever the record says, since how long a
// step takes is the machine's answer as much as the design's. A run ended so
// says the simulation time it had reached, which tells one that hangs from one
// slower than anything measured.
//
// A text the standard does not settle is refused, and so is one it forbids; a
// reader may ask for either by name. A design written in such a text is built
// with the front end's options listed for it, the way someone who cannot edit
// it would build it, so what stands behind that text is still reached. The list
// is held the way the record is, so an option the design no longer needs fails
// until it goes. A design written in a dialect of Lyra's is built with Lyra's
// option selecting it, listed apart.

#include "tests/framework/external_design.hpp"

#include <cctype>
#include <chrono>
#include <cstddef>
#include <filesystem>
#include <format>
#include <gtest/gtest.h>
#include <iostream>
#include <memory>
#include <optional>
#include <ostream>
#include <string>
#include <string_view>
#include <system_error>
#include <variant>
#include <vector>

#include "conformance/framework/process.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/cli/lock_file.hpp"
#include "lyra/ports/port.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/design_run.hpp"
#include "tools/cpp/runfiles/runfiles.h"

using bazel::tools::cpp::runfiles::Runfiles;
using conformance::framework::MakeScratchDir;
using lyra::test::BuildCommand;
using lyra::test::Carry;
using lyra::test::CaseEnd;
using lyra::test::DesignCase;
using lyra::test::DesignCorpus;
using lyra::test::DesignStop;
using lyra::test::GotAllTheWay;
using lyra::test::NameOf;
using lyra::test::OutOfTime;

namespace {

// How much of what a step said is shown. A design that stops can say thousands
// of lines; the first name what a build refused, and the last say how a run
// ended, the time it had reached included when it was asked to end.
constexpr std::size_t kFirstLinesShown = 30;
constexpr std::size_t kLastLinesShown = 10;

// Where the first `count` lines of `text` end.
auto EndOfFirstLines(std::string_view text, std::size_t count) -> std::size_t {
  std::size_t end = 0;
  for (std::size_t line = 0; line < count && end < text.size(); ++line) {
    const std::size_t next = text.find('\n', end);
    end = next == std::string_view::npos ? text.size() : next + 1;
  }
  return end;
}

// Where the last `count` lines of `text` begin.
auto StartOfLastLines(std::string_view text, std::size_t count) -> std::size_t {
  std::size_t start = text.ends_with('\n') ? text.size() - 1 : text.size();
  for (std::size_t line = 0; line < count && start > 0; ++line) {
    const std::size_t previous = text.rfind('\n', start - 1);
    start = previous == std::string_view::npos ? 0 : previous;
  }
  return start == 0 ? 0 : start + 1;
}

auto LastLines(std::string_view text) -> std::string {
  return std::string(text.substr(StartOfLastLines(text, kLastLinesShown)));
}

// What a step said, its first and its last lines where it said more.
auto Shown(std::string_view text) -> std::string {
  const std::size_t first = EndOfFirstLines(text, kFirstLinesShown);
  const std::size_t last = StartOfLastLines(text, kLastLinesShown);
  if (last <= first) {
    return std::string(text);
  }
  return std::format("{}...\n{}", text.substr(0, first), text.substr(last));
}

// Holds what a case did against what is recorded of it. Nothing where they
// agree; otherwise what differs and what the record would have to say.
auto Differs(const CaseEnd& end, const std::optional<DesignStop>& recorded)
    -> std::optional<std::string> {
  return std::visit(
      lyra::Overloaded{
          [&](const GotAllTheWay&) -> std::optional<std::string> {
            if (!recorded) return std::nullopt;
            return std::format(
                "is recorded as stopping at its {} and no longer stops, so its "
                "entry goes",
                NameOf(recorded->at));
          },
          [&](const DesignStop& stop) -> std::optional<std::string> {
            if (recorded && recorded->at == stop.at &&
                stop.said.find(recorded->said) != std::string::npos) {
              return std::nullopt;
            }
            const std::string was =
                recorded ? std::format(
                               "recorded as stopping at its {} saying '{}'",
                               NameOf(recorded->at), recorded->said)
                         : std::string("recorded as stopping nowhere");
            return std::format(
                "stops at its {}, and is {}. What the step said:\n{}",
                NameOf(stop.at), was, Shown(stop.said));
          },
          [](const OutOfTime& late) -> std::optional<std::string> {
            return std::format(
                "did not end its {} in time, which no record holds. What the "
                "step said:\n{}",
                NameOf(late.at), Shown(late.said));
          }},
      end);
}

auto HowFar(const CaseEnd& end) -> std::string {
  return std::visit(
      lyra::Overloaded{
          [](const GotAllTheWay&) -> std::string {
            return "builds, runs and passes its check";
          },
          [](const DesignStop& stop) {
            return std::format("stops at its {}", NameOf(stop.at));
          },
          [](const OutOfTime& late) {
            return std::format("did not end its {} in time", NameOf(late.at));
          }},
      end);
}

// What a case's last step said, where it ended short of getting all the way.
auto LastSaid(const CaseEnd& end) -> const std::string* {
  return std::visit(
      lyra::Overloaded{
          [](const GotAllTheWay&) -> const std::string* { return nullptr; },
          [](const DesignStop& stop) -> const std::string* {
            return &stop.said;
          },
          [](const OutOfTime& late) -> const std::string* {
            return &late.said;
          }},
      end);
}

auto LoadCorpus() -> DesignCorpus {
  std::string error;
  const std::unique_ptr<Runfiles> runfiles{Runfiles::CreateForTest(&error)};
  if (!runfiles) {
    DesignCorpus corpus;
    corpus.problems.push_back(
        std::format("failed to create runfiles: {}", error));
    return corpus;
  }
  return lyra::test::LoadDesignCorpus(*runfiles);
}

}  // namespace

namespace lyra::test {

// One case with what is recorded of it. The test framework finds how to print a
// parameter by the parameter's own namespace, which is why this one has a name.
struct DesignSubject {
  DesignCase design;
  std::optional<DesignStop> recorded;

  friend auto PrintTo(const DesignSubject& subject, std::ostream* out) -> void {
    *out << subject.design.name;
  }
};

}  // namespace lyra::test

namespace {

using lyra::test::DesignSubject;

auto Subjects() -> std::vector<DesignSubject> {
  const DesignCorpus corpus = LoadCorpus();
  std::vector<DesignSubject> subjects;
  for (const DesignCase& design : corpus.cases) {
    const auto recorded = corpus.recorded.find(design.name);
    subjects.push_back(
        DesignSubject{
            .design = design,
            .recorded = recorded == corpus.recorded.end()
                            ? std::nullopt
                            : std::optional{recorded->second}});
  }
  return subjects;
}

// A design of the benchmark suite no case is listed for, something said of a
// design, a case or a macro the suite does not have, a record naming a case no
// suite has, or a suite described with an input this run lacks, would hold
// nothing or leave cases out, and every other test here would still pass.
TEST(DesignRecord, AgreesWithTheSuites) {
  const DesignCorpus corpus = LoadCorpus();
  for (const std::string& problem : corpus.problems) {
    ADD_FAILURE() << problem;
  }
  EXPECT_FALSE(corpus.cases.empty());
}

class Design : public testing::TestWithParam<DesignSubject> {};

TEST_P(Design, GetsAsFarAsIsRecordedOfIt) {
  const auto lyra = lyra::test::ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto work = MakeScratchDir();
  ASSERT_TRUE(work.has_value()) << work.error();

  const DesignSubject& subject = GetParam();
  const auto began = std::chrono::steady_clock::now();
  const CaseEnd end = Carry(lyra, subject.design, *work);
  const std::string* last_said = LastSaid(end);
  const auto took = std::chrono::duration_cast<std::chrono::seconds>(
      std::chrono::steady_clock::now() - began);
  // Written as each case ends, so a run that is cut short has still said how
  // far the cases before it got. A case that ends short is said with where it
  // was built, since one that stops as recorded is looked into from there as
  // much as one that does not, and with the last lines its step wrote, which
  // say how it ended. Each port of a supported library the case took is said
  // by its identity and digest, which is what the result was measured against.
  std::string taken;
  if (const auto lock =
          lyra::cli::ReadLockFile(*work / lyra::cli::kLockFileName)) {
    for (const lyra::ports::PortMetadata& port : lock->libraries) {
      taken += std::format(
          ", taking port {} of {} {} ({})", port.identity.port_version,
          port.identity.name, port.identity.version, port.digest);
    }
  }
  std::cout << std::format(
                   "{}: {}{} after {} s{}", subject.design.name, HowFar(end),
                   taken, took.count(),
                   last_said != nullptr
                       ? std::format(
                             ", built in\n{}\n{}", work->string(),
                             LastLines(*last_said))
                       : std::string())
            << std::endl;

  if (const auto differs = Differs(end, subject.recorded)) {
    ADD_FAILURE() << subject.design.name << " " << *differs
                  << (last_said != nullptr
                          ? std::format(
                                "\nIt is built from the directory above by\n{}",
                                BuildCommand(lyra, subject.design))
                          : std::string());
  }
  for (const std::string& option :
       lyra::test::OptionsNotNeeded(lyra, subject.design, *work)) {
    ADD_FAILURE() << subject.design.name << " is built with " << option
                  << " and no longer needs it, so it goes.";
  }
  // A design's objects and program are gigabytes, and nobody looks into one
  // that got all the way.
  if (last_said == nullptr) {
    std::error_code left;
    std::filesystem::remove_all(*work, left);
    EXPECT_FALSE(left) << work->string()
                       << " was not removed: " << left.message();
  }
}

INSTANTIATE_TEST_SUITE_P(
    Suite, Design, testing::ValuesIn(Subjects()),
    [](const testing::TestParamInfo<DesignSubject>& subject) {
      std::string name;
      for (const char c : subject.param.design.name) {
        name += std::isalnum(static_cast<unsigned char>(c)) != 0 ? c : '_';
      }
      return name;
    });

}  // namespace
