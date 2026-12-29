#include "conformance/framework/verdict.hpp"

#include <algorithm>
#include <cstddef>
#include <format>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "conformance/framework/case.hpp"
#include "conformance/framework/observation.hpp"
#include "conformance/framework/overloaded.hpp"
#include "conformance/framework/value_change_dump.hpp"

namespace conformance::framework {
namespace {

// A report at fatal severity is a report at error severity that also ends the
// run, so forbidding an error forbids it too. It never answers a claim of an
// error: a case's own failing check is a $fatal.
auto Forbids(ReportKind forbidden, ReportKind seen) -> bool {
  return forbidden == seen ||
         (forbidden == ReportKind::kError && seen == ReportKind::kFatal);
}

template <class T>
auto EqualWhereAsked(
    const std::optional<T>& asked, const std::optional<T>& seen) -> bool {
  return !asked || seen == asked;
}

// The message a claim names is the whole of what the program supplied, which
// a reader has already taken out of the tool's own wording, so one that merely
// begins with it is another value: "final saw 2" is not "final saw 23".
auto Matches(const ReportPattern& asked, const ObservedReport& seen) -> bool {
  return asked.kind == seen.kind && EqualWhereAsked(asked.line, seen.line) &&
         EqualWhereAsked(asked.time, seen.time) &&
         EqualWhereAsked(asked.scope, seen.scope) &&
         EqualWhereAsked(asked.message, seen.message);
}

// A field the claim names and the report did not give is not read, which is
// not the same as one that differs.
template <class T>
auto EqualOrNotRead(const std::optional<T>& asked, const std::optional<T>& seen)
    -> bool {
  return !asked || !seen || seen == asked;
}

// The report may be the one asked for: nothing it gave differs from the claim,
// though something the claim names was not read from it.
auto MayMatch(const ReportPattern& asked, const ObservedReport& seen) -> bool {
  return asked.kind == seen.kind && EqualOrNotRead(asked.line, seen.line) &&
         EqualOrNotRead(asked.time, seen.time) &&
         EqualOrNotRead(asked.scope, seen.scope) &&
         EqualOrNotRead(asked.message, seen.message);
}

auto Times(std::size_t n) -> std::string {
  return n == 1 ? std::string("once") : std::format("{} times", n);
}

// The reports a claim asks for, each answered by a report of its own: a claim
// of two violations is not met by one. What is left is the reports the run
// issued that answered nothing asked.
struct Answered {
  std::vector<const ReportPattern*> answered;
  std::vector<const ReportPattern*> missing;
  std::vector<const ObservedReport*> left;
};

// Pairs items of one list with items of another, each with one of its own, so
// that as many of the first list are paired as can be. Taking the first partner
// that fits each in turn can leave one unpaired that another pairing serves --
// a claim of a line taking the one report that also carries the message another
// claim names -- so an item that finds every fitting partner taken moves the
// one holding it to another partner where it can (an augmenting path).
template <class Fits>
class Pairing {
 public:
  Pairing(std::size_t items, std::size_t partners, Fits fits)
      : fits_(std::move(fits)), item_of_(partners), partner_of_(items) {
    for (std::size_t item = 0; item < items; ++item) {
      tried_.assign(partners, false);
      Place(item);
    }
  }

  [[nodiscard]] auto PartnerOf(std::size_t item) const
      -> std::optional<std::size_t> {
    return partner_of_[item];
  }

  [[nodiscard]] auto ItemOf(std::size_t partner) const
      -> std::optional<std::size_t> {
    return item_of_[partner];
  }

  // The first item left without a partner. An item once paired stays so, so
  // which items are left does not follow from the partners' order.
  [[nodiscard]] auto FirstUnpaired() const -> std::optional<std::size_t> {
    for (std::size_t item = 0; item < partner_of_.size(); ++item) {
      if (!partner_of_[item]) {
        return item;
      }
    }
    return std::nullopt;
  }

 private:
  auto Place(std::size_t item) -> bool {
    for (std::size_t partner = 0; partner < item_of_.size(); ++partner) {
      if (tried_[partner] || !fits_(item, partner)) {
        continue;
      }
      tried_[partner] = true;
      if (!item_of_[partner] || Place(*item_of_[partner])) {
        item_of_[partner] = item;
        partner_of_[item] = partner;
        return true;
      }
    }
    return false;
  }

  Fits fits_;
  std::vector<std::optional<std::size_t>> item_of_;
  std::vector<std::optional<std::size_t>> partner_of_;
  std::vector<bool> tried_;
};

auto AnswerEach(
    std::span<const ReportPattern> asked,
    std::span<const ObservedReport> issued) -> Answered {
  const Pairing pairing(
      asked.size(), issued.size(), [&](std::size_t p, std::size_t r) {
        return Matches(asked[p], issued[r]);
      });
  Answered out;
  for (std::size_t p = 0; p < asked.size(); ++p) {
    (pairing.PartnerOf(p) ? out.answered : out.missing).push_back(&asked[p]);
  }
  for (std::size_t r = 0; r < issued.size(); ++r) {
    if (!pairing.ItemOf(r)) {
      out.left.push_back(&issued[r]);
    }
  }
  return out;
}

// Whether what was not read of the reports leaves room for every one asked for
// to be among them, each answered by a report of its own.
auto MayAnswerEach(
    std::span<const ReportPattern> asked,
    std::span<const ObservedReport> issued) -> bool {
  return !Pairing(
              asked.size(), issued.size(),
              [&](std::size_t p, std::size_t r) {
                return MayMatch(asked[p], issued[r]);
              })
              .FirstUnpaired();
}

// The line ties a report to the statement that issued it, and nothing else in
// a report names a statement. A report from a line a claim names answers that
// line's claims, or a claim of its kind naming no line, which any line's report
// may answer; one more than those can take is the statement reporting an
// execution the standard does not have it report.
auto Overreported(const HeldToItsReports& asked, const Observation& seen)
    -> std::optional<std::string> {
  for (const ReportPattern& p : asked.required) {
    if (!p.line) {
      continue;
    }
    const auto from_the_line = [&](const auto& r) {
      return r.kind == p.kind && r.line == p.line;
    };
    const auto wanted = std::ranges::count_if(asked.required, from_the_line);
    const auto anywhere = std::ranges::count_if(
        asked.required,
        [&](const ReportPattern& q) { return q.kind == p.kind && !q.line; });
    const auto issued = std::ranges::count_if(seen.reports, from_the_line);
    if (issued > wanted + anywhere) {
      return std::format(
          "the standard allows {} {} report{} from line {}, and the run "
          "issued {}",
          wanted, SpellingOf(p.kind), wanted == 1 ? "" : "s", *p.line, issued);
    }
  }
  return std::nullopt;
}

// A report of a kind the claim forbids that is none of those it requires, or
// null where each of that kind may be one of them, no two the same one. The
// reports read as required are paired first, so the one given is another.
auto ForbiddenIssued(const HeldToItsReports& asked, const Observation& seen)
    -> const ObservedReport* {
  std::vector<const ObservedReport*> of_the_kinds;
  for (const ObservedReport& r : seen.reports) {
    if (std::ranges::any_of(asked.forbidden, [&](ReportKind kind) {
          return Forbids(kind, r.kind);
        })) {
      of_the_kinds.push_back(&r);
    }
  }
  std::ranges::stable_partition(of_the_kinds, [&](const ObservedReport* r) {
    return std::ranges::any_of(
        asked.required, [&](const ReportPattern& p) { return Matches(p, *r); });
  });
  const auto another =
      Pairing(
          of_the_kinds.size(), asked.required.size(),
          [&](std::size_t r, std::size_t p) {
            return MayMatch(asked.required[p], *of_the_kinds[r]);
          })
          .FirstUnpaired();
  return another ? of_the_kinds[*another] : nullptr;
}

auto Unchecked(std::string_view marker) -> Verdict {
  return DoesNotConform{std::format(
      "the program never printed '{}', so a check failed or not every "
      "check ran",
      marker)};
}

auto ExitedNonZero(int exit_code) -> Verdict {
  return DoesNotConform{std::format(
      "every check passed, but the program exited with status {} instead of 0",
      exit_code)};
}

// A program that ran is judged against what it claims. Every claim but a
// rejection needs its marker, which is printed only once every check before
// it has passed; a run without it never reached the point the claim is about.
// The status a run ends with is read only where nothing the claim asks for may
// end it: a tool may end a run at a report, and how it then exits is its own.
auto JudgeRun(const Claim& claim, const Ran& ran, const Observation& seen)
    -> Verdict {
  const auto unplaced = [&](std::string_view about) -> Verdict {
    return Unresolved{std::format(
        "{}. The run also wrote a line that looks like a report of this "
        "tool, but it could not be matched to a statement: {}",
        about, seen.unplaced.front())};
  };
  return std::visit(
      Overloaded{
          // A correct program may well be one the standard requires reports
          // of -- a failed $cast, an $error that the run outlives -- and a case
          // says a check failed by $fatal, which leaves no sentinel. So a
          // program that runs is judged by its sentinel and its status alone.
          [&](const RunsToItsChecks&) -> Verdict {
            if (!seen.checks_passed) {
              return Unchecked(kAllChecksPassed);
            }
            if (ran.exit_code != 0) {
              return ExitedNonZero(ran.exit_code);
            }
            return Conforms{};
          },
          [&](const RejectedBeforeRunning&) -> Verdict {
            return DoesNotConform{
                "the tool ran a program that the standard requires it to "
                "refuse"};
          },
          // Where the run may end at a report, the case prints that it is
          // ready for it before the report, and its sentinel only once the run
          // has gone on past every report, or from a final procedure after a
          // fatal error. A check after a report holds where the run reaches it:
          // a $fatal there that no claim asked for is a check that failed.
          [&](const HeldToItsReports& asked) -> Verdict {
            const bool may_end = std::ranges::any_of(
                asked.required,
                [](const ReportPattern& r) { return MayEndTheRun(r.kind); });
            const std::string_view marker =
                may_end ? kReadyForTheReport : kAllChecksPassed;
            const bool marked =
                may_end ? seen.ready_for_the_report : seen.checks_passed;
            const Answered answered = AnswerEach(asked.required, seen.reports);
            const auto may_be_required = [&](const ObservedReport* r) {
              return std::ranges::any_of(
                  asked.required,
                  [&](const ReportPattern& p) { return MayMatch(p, *r); });
            };
            const auto failed_check = std::ranges::find_if(
                answered.left, [&](const ObservedReport* r) {
                  return r->kind == ReportKind::kFatal && !may_be_required(r);
                });
            if (failed_check != answered.left.end()) {
              return DoesNotConform{std::format(
                  "a check of the case failed: {}", (*failed_check)->written)};
            }
            // The case is ready for its report before the standard lets the
            // report be issued, so a run ended at that report short of the
            // marker was ended by a report the tool issued too early.
            const auto ending = std::ranges::find_if(
                answered.answered,
                [](const ReportPattern* p) { return MayEndTheRun(p->kind); });
            if (!marked && ending != answered.answered.end()) {
              return DoesNotConform{std::format(
                  "the tool issued {} too early, before the program reached "
                  "the statement that should issue it, and the run ended "
                  "there",
                  DescribeReport(**ending, 1))};
            }
            if (!marked) {
              return Unchecked(marker);
            }
            // What is shown wrong is said before anything that leaves the
            // verdict open, since nothing left unread can make it right.
            if (std::optional<std::string> over = Overreported(asked, seen)) {
              return DoesNotConform{std::move(*over)};
            }
            if (const ObservedReport* issued = ForbiddenIssued(asked, seen);
                issued != nullptr) {
              return DoesNotConform{std::format(
                  "the standard allows no {}{} report, and the run issued one: "
                  "{}",
                  asked.required.empty() ? "" : "other ",
                  SpellingOf(issued->kind), issued->written)};
            }
            if (!may_end && ran.exit_code != 0) {
              return ExitedNonZero(ran.exit_code);
            }
            if (answered.missing.empty()) {
              // A count is exact, so a report that may be one more of those
              // asked for -- of a kind asked for by kind alone, or lacking
              // what would tell it apart -- leaves the count undecided, and so
              // does a line the reader could not place.
              const auto more =
                  std::ranges::find_if(answered.left, may_be_required);
              if (more != answered.left.end()) {
                return Unresolved{std::format(
                    "every required report was found, but the run issued "
                    "another that may also be one of them: {}",
                    (*more)->written)};
              }
              // An absence is of the whole run, and only the sentinel shows
              // that a run was seen to its end.
              if (!asked.forbidden.empty() && !seen.checks_passed) {
                return Unresolved{std::format(
                    "every required report was found, but the run ended at "
                    "one without printing '{}', so nothing shows that no "
                    "report the standard forbids would have followed",
                    kAllChecksPassed)};
              }
              if (!seen.unplaced.empty()) {
                return unplaced(
                    asked.required.empty()
                        ? "no report the standard forbids was found"
                        : "every required report was found");
              }
              return Conforms{};
            }
            const ReportPattern& first = *answered.missing.front();
            const auto times = std::ranges::count(asked.required, first);
            const auto read = std::ranges::count_if(
                answered.answered,
                [&](const ReportPattern* p) { return *p == first; });
            const std::string missing =
                times == 1
                    ? std::format(
                          "the standard requires {}, and the run did not issue "
                          "it",
                          DescribeReport(first, 1))
                    : std::format(
                          "the standard requires {} {}, and the run issued it "
                          "{}",
                          DescribeReport(first, 1),
                          Times(static_cast<std::size_t>(times)),
                          Times(static_cast<std::size_t>(read)));
            // A run that ended at a report the standard lets it end at, short
            // of going on past them all, may have been ended there by the
            // tool, so that fails nothing; but a report it never reached was
            // never observed, so nothing shows whether it would have been
            // issued.
            if (ending != answered.answered.end() && !seen.checks_passed) {
              return Unresolved{std::format(
                  "{}. The run ended at an earlier report, as the standard "
                  "allows, so the rest could not be checked",
                  missing)};
            }
            // A report missing something the claim names -- a line, a time, a
            // scope, a message the reader could not cut out -- may be the one
            // asked for, and cannot be told from it.
            if (MayAnswerEach(asked.required, seen.reports)) {
              return Unresolved{std::format(
                  "{}. The run issued enough reports that it may have, but one "
                  "of them lacks the detail to tell",
                  missing)};
            }
            if (!seen.unplaced.empty()) {
              return unplaced(missing);
            }
            return DoesNotConform{missing};
          }},
      claim);
}

}  // namespace

auto Judge(const Claim& claim, const Observation& observation) -> Verdict {
  return std::visit(
      Overloaded{
          [](const HarnessFailed& failed) -> Verdict {
            return NotRun{failed.why};
          },
          [](const ToolLacks& lacks) -> Verdict {
            return DoesNotConform{std::format(
                "the tool has no {}, which {} requires of every tool",
                lacks.use_model, lacks.clause)};
          },
          [&](const Rejected&) -> Verdict {
            if (std::holds_alternative<RejectedBeforeRunning>(claim)) {
              return Conforms{};
            }
            return DoesNotConform{
                "the tool refused a program that the standard accepts"};
          },
          [](const ToolFailed& failed) -> Verdict {
            return DoesNotConform{failed.how};
          },
          [](const StoppedAtALimit& stopped) -> Verdict {
            return Unresolved{
                std::format("the run was stopped by {}", stopped.limit)};
          },
          [&](const Ran& ran) -> Verdict {
            return JudgeRun(claim, ran, observation);
          }},
      observation.end);
}

auto JudgeCase(const Case& test_case, const Observation& observation)
    -> Verdict {
  Verdict verdict = Judge(test_case.claim, observation);
  if (!std::holds_alternative<Conforms>(verdict)) {
    return verdict;
  }
  for (const ExpectedOutput& expected : test_case.expected_outputs) {
    const auto written = std::ranges::find(
        observation.outputs, expected.name, &WrittenOutput::name);
    if (written == observation.outputs.end() || !written->text) {
      return DoesNotConform{
          std::format("the program did not write '{}'", expected.name)};
    }
    if (const std::optional<std::string> difference =
            DumpDifference(expected.text, *written->text)) {
      return DoesNotConform{
          std::format("'{}' differs: {}", expected.name, *difference)};
    }
  }
  return verdict;
}

auto Describe(const Verdict& verdict) -> std::string {
  return std::visit(
      Overloaded{
          [](const Conforms&) -> std::string { return "conforms"; },
          [](const DoesNotConform& v) -> std::string {
            return std::format("does not conform: {}", v.why);
          },
          [](const Unresolved& v) -> std::string {
            return std::format("unresolved: {}", v.why);
          },
          [](const NotRun& v) -> std::string {
            return std::format("not run: {}", v.why);
          }},
      verdict);
}

}  // namespace conformance::framework
