#include "lyra/runtime/attempt_evaluation.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <gtest/gtest.h>
#include <map>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include "lyra/runtime/pending_obligations.hpp"
#include "lyra/support/property_answer.hpp"
#include "lyra/support/property_program.hpp"

namespace {

using lyra::runtime::AttemptEvaluation;
using lyra::runtime::ContextId;
using lyra::runtime::ContextNumbering;
using lyra::runtime::LocalContexts;
using lyra::runtime::Prepare;
using lyra::runtime::PreparedProperty;
using lyra::runtime::PropertyClocks;
using lyra::runtime::PropertyHost;
using lyra::runtime::PropertyOutcome;
using lyra::support::ActionId;
using lyra::support::ClockId;
using lyra::support::ConditionId;
using lyra::support::CountSlotId;
using lyra::support::kLeadingClock;
using lyra::support::kUnbounded;
using lyra::support::LiveLocalsId;
using lyra::support::PropertyAnswer;
using lyra::support::PropertyNodeId;
using lyra::support::PropertyProgram;
using lyra::support::SequenceNodeId;
namespace program = lyra::support;

auto Clock(std::uint32_t number) -> ClockId {
  return ClockId{.value = number};
}

auto Cond(std::uint32_t number) -> ConditionId {
  return ConditionId{.value = number};
}

auto Act(std::uint32_t number) -> ActionId {
  return ActionId{.value = number};
}

auto Slot(std::uint32_t number) -> CountSlotId {
  return CountSlotId{.value = number};
}

auto SeqNode(std::uint32_t number) -> SequenceNodeId {
  return SequenceNodeId{.value = number};
}

auto PropNode(std::uint32_t number) -> PropertyNodeId {
  return PropertyNodeId{.value = number};
}

auto Live(std::uint32_t number) -> std::optional<LiveLocalsId> {
  return LiveLocalsId{.value = number};
}

// A trace is one letter per step, each a tick of a property with one clock; a
// letter names the Booleans that hold at that step by their characters, and
// carries the value a local variable may take as its one digit. Where a
// property has a second clock, `L` and `S` name the leading and the second one
// as ticking.
using Letter = std::string;
using Context = std::vector<int>;

auto Has(const Letter& letter, char name) -> bool {
  return letter.find(name) != std::string::npos;
}

auto DigitOf(const Letter& letter) -> int {
  for (const char c : letter) {
    if (c >= '0' && c <= '9') return c - '0';
  }
  return -1;
}

class TraceHost final : public PropertyHost {
 public:
  using Condition = std::function<bool(const Letter&, const Context&)>;
  using Action = std::function<void(
      const Letter&, Context& context, const Context& other)>;

  TraceHost(std::vector<Condition> conditions, std::vector<Action> actions)
      : conditions_(std::move(conditions)), actions_(std::move(actions)) {
  }

  void At(const Letter& letter) {
    letter_ = letter;
    asked_.clear();
  }

  // How many times `condition` was asked at the current tick: once per
  // thread reading it.
  [[nodiscard]] auto Asked(ConditionId condition) const -> std::size_t {
    return condition.value < asked_.size() ? asked_[condition.value] : 0;
  }

  auto Holds(ConditionId condition, ContextId context) -> bool override {
    if (condition.value >= asked_.size()) asked_.resize(condition.value + 1);
    ++asked_[condition.value];
    return conditions_.at(condition.value)(letter_, ContextAt(context));
  }
  void Act(ActionId action, ContextId context, ContextId other) override {
    const Context copy = ContextAt(other);
    actions_.at(action.value)(letter_, ContextAt(context), copy);
  }
  void StartContext(ContextId context) override {
    ContextAt(context) = Context(1, 0);
  }
  void CopyContext(ContextId from, ContextId to) override {
    const Context copy = ContextAt(from);
    ContextAt(to) = copy;
  }
  // The set of live local variables numbered n is the one variable at n.
  auto SameContext(LiveLocalsId live, ContextId lhs, ContextId rhs)
      -> bool override {
    return ContextAt(lhs).at(live.value) == ContextAt(rhs).at(live.value);
  }

 private:
  auto ContextAt(ContextId context) -> Context& {
    return contexts_[context];
  }

  std::vector<Condition> conditions_;
  std::vector<Action> actions_;
  std::map<ContextId, Context> contexts_;
  Letter letter_;
  std::vector<std::size_t> asked_;
};

auto Named(char name) -> TraceHost::Condition {
  return [name](const Letter& letter, const Context&) {
    return Has(letter, name);
  };
}

// Builds a program back to front, so each node names nodes already made.
class Builder {
 public:
  auto Seq(program::SequenceNode node) -> SequenceNodeId {
    program_.sequences.push_back(std::move(node));
    return SeqNode(static_cast<std::uint32_t>(program_.sequences.size() - 1));
  }
  auto Prop(program::PropertyNode node) -> PropertyNodeId {
    program_.properties.push_back(std::move(node));
    return PropNode(static_cast<std::uint32_t>(program_.properties.size() - 1));
  }
  void Set(PropertyNodeId at, program::PropertyNode node) {
    program_.properties.at(at.value) = std::move(node);
  }
  auto Match() -> SequenceNodeId {
    return Seq(program::MatchNode{});
  }
  // A sequence reading `condition` at its one tick.
  auto Boolean(ConditionId condition, bool strong) -> PropertyNodeId {
    return Prop(
        program::SequenceProperty{
            .start =
                Seq(program::TestNode{
                    .clock = kLeadingClock,
                    .condition = condition,
                    .then = {Now(Match())}}),
            .strong = strong});
  }
  // The program, with the one local variable a context holds, where it has
  // one, live at every node.
  auto Finish(
      PropertyNodeId root, std::size_t conditions, bool has_context = false,
      std::uint32_t count_slots = 0) -> PropertyProgram {
    program_.root = root;
    program_.shared_conditions.assign(conditions, !has_context);
    program_.shared_disable = !has_context;
    program_.has_context = has_context;
    program_.count_slots = count_slots;
    program_.live_locals.assign(
        program_.sequences.size(),
        has_context ? Live(0) : std::optional<LiveLocalsId>{});
    return std::move(program_);
  }

  static auto Now(SequenceNodeId to) -> program::SequenceEdge {
    return program::SequenceEdge{.to = to, .next_step = false};
  }
  static auto Next(SequenceNodeId to) -> program::SequenceEdge {
    return program::SequenceEdge{.to = to, .next_step = true};
  }

 private:
  PropertyProgram program_;
};

// How an evaluation of `property` numbers its contexts in `pool`, as the
// storage of the assertion holding it decides.
auto NumberingIn(const PropertyProgram& property, LocalContexts& pool)
    -> ContextNumbering {
  return property.has_context ? ContextNumbering(pool) : ContextNumbering();
}

// The clocks of one property reach the step of `letter`: its one clock ticks at
// it, or of two, those the letter names.
void Reach(PropertyClocks& clocks, std::uint32_t count, const Letter& letter) {
  clocks.BeginStep();
  if (count == 1 || Has(letter, 'L')) clocks.Tick(kLeadingClock);
  if (count > 1 && Has(letter, 'S')) clocks.Tick(Clock(1));
}

// The answer after each step of the trace.
auto Answers(
    const PropertyProgram& property, TraceHost& host,
    const std::vector<Letter>& trace) -> std::vector<PropertyAnswer> {
  const PreparedProperty prepared = Prepare(property);
  AttemptEvaluation evaluation(prepared);
  LocalContexts pool;
  const ContextNumbering contexts = NumberingIn(property, pool);
  PropertyClocks clocks(property.clock_count);
  std::vector<PropertyAnswer> answers;
  for (const Letter& letter : trace) {
    host.At(letter);
    Reach(clocks, property.clock_count, letter);
    evaluation.Step(host, contexts, clocks);
    answers.push_back(evaluation.Outcome().answer);
  }
  return answers;
}

auto Final(
    const PropertyProgram& property, TraceHost& host,
    const std::vector<Letter>& trace) -> PropertyOutcome {
  const PreparedProperty prepared = Prepare(property);
  AttemptEvaluation evaluation(prepared);
  LocalContexts pool;
  const ContextNumbering contexts = NumberingIn(property, pool);
  PropertyClocks clocks(property.clock_count);
  for (const Letter& letter : trace) {
    host.At(letter);
    Reach(clocks, property.clock_count, letter);
    evaluation.Step(host, contexts, clocks);
  }
  return evaluation.Outcome();
}

constexpr PropertyAnswer kFails = PropertyAnswer::kFails;
constexpr PropertyAnswer kPending = PropertyAnswer::kPending;
constexpr PropertyAnswer kHolds = PropertyAnswer::kHolds;
constexpr PropertyAnswer kHoldsStrongly = PropertyAnswer::kHoldsStrongly;

// `strong(a ##[lo:hi] b)`: a delay counts ticks, and a window of any width is
// one count range (LRM 16.7).
auto DelayProgram(std::uint32_t lo, std::uint32_t hi) -> PropertyProgram {
  Builder b;
  const SequenceNodeId read_b = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(b.Match())}});
  const SequenceNodeId delay = b.Seq(
      program::DelayNode{
          .clock = kLeadingClock,
          .min = lo - 1,
          .max = hi == kUnbounded ? kUnbounded : hi - 1,
          .then = {Builder::Now(read_b)}});
  const SequenceNodeId read_a = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Next(delay)}});
  return b.Finish(
      b.Prop(program::SequenceProperty{.start = read_a, .strong = true}), 2);
}

TEST(AttemptEvaluation, ADelayWindowMatchesAtEachOfItsTicks) {
  TraceHost host({Named('a'), Named('b')}, {});
  const PropertyProgram window = DelayProgram(1, 3);
  EXPECT_EQ(
      Answers(window, host, {"a", "", "", "b"}),
      (std::vector{kPending, kPending, kPending, kHoldsStrongly}));
  EXPECT_EQ(
      Answers(window, host, {"a", "", "", ""}),
      (std::vector{kPending, kPending, kPending, kFails}));
  EXPECT_EQ(
      Answers(window, host, {"a", "b"}),
      (std::vector{kPending, kHoldsStrongly}));
  EXPECT_EQ(Answers(window, host, {""}), (std::vector{kFails}));

  std::vector<Letter> late(101, "");
  late.front() = "a";
  late.emplace_back("b");
  EXPECT_EQ(Final(DelayProgram(1, 65536), host, late).answer, kHoldsStrongly);
  EXPECT_EQ(
      Final(DelayProgram(1, kUnbounded), host, late).answer, kHoldsStrongly);
  late.back() = "";
  EXPECT_EQ(Final(DelayProgram(1, kUnbounded), host, late).answer, kPending);
}

// Two ways of reaching one delay three ticks apart stay apart where a tick
// between them would be read as neither's.
TEST(AttemptEvaluation, CountRangesJoinOnlyWhereTheWindowIsReachedTheSame) {
  TraceHost host({Named('b')}, {});
  Builder b;
  const SequenceNodeId read_b = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Now(b.Match())}});
  const SequenceNodeId three = b.Seq(
      program::DelayNode{
          .clock = kLeadingClock,
          .min = 3,
          .max = 3,
          .then = {Builder::Now(read_b)}});
  const SequenceNodeId two = b.Seq(
      program::DelayNode{
          .clock = kLeadingClock,
          .min = 2,
          .max = 2,
          .then = {Builder::Now(three)}});
  const SequenceNodeId fork = b.Seq(
      program::ForkNode{.then = {Builder::Now(three), Builder::Now(two)}});
  const PropertyProgram either = b.Finish(
      b.Prop(program::SequenceProperty{.start = fork, .strong = true}), 1);
  EXPECT_EQ(Final(either, host, {"", "", "", "b"}).answer, kHoldsStrongly);
  EXPECT_EQ(
      Final(either, host, {"", "", "", "", "", "b"}).answer, kHoldsStrongly);
  EXPECT_EQ(Final(either, host, {"", "", "", "", "b", ""}).answer, kFails);
}

auto RepetitionProgram(
    program::CountKind kind, std::uint32_t lo, std::uint32_t hi)
    -> PropertyProgram {
  Builder b;
  const SequenceNodeId read_c = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(b.Match())}});
  const SequenceNodeId repeat = b.Seq(
      program::CountNode{
          .clock = kLeadingClock,
          .kind = kind,
          .condition = Cond(0),
          .min = lo,
          .max = hi,
          .then = {Builder::Next(read_c)}});
  return b.Finish(
      b.Prop(program::SequenceProperty{.start = repeat, .strong = true}), 2);
}

// `b[*2:3] ##1 c`, `b[->2] ##1 c` and `b[=2] ##1 c` (LRM 16.9.2).
TEST(AttemptEvaluation, RepetitionsCountTheirBoolean) {
  TraceHost host({Named('b'), Named('c')}, {});
  const PropertyProgram consecutive =
      RepetitionProgram(program::CountKind::kConsecutive, 2, 3);
  EXPECT_EQ(Final(consecutive, host, {"b", "b", "c"}).answer, kHoldsStrongly);
  EXPECT_EQ(
      Final(consecutive, host, {"b", "b", "b", "c"}).answer, kHoldsStrongly);
  EXPECT_EQ(Answers(consecutive, host, {"b", "", "c"}).at(1), kFails);
  EXPECT_EQ(
      Answers(consecutive, host, {"b", "b", "b", "b", "c"}).at(3), kFails);

  const PropertyProgram go_to =
      RepetitionProgram(program::CountKind::kGoto, 2, 2);
  EXPECT_EQ(Final(go_to, host, {"b", "", "b", "c"}).answer, kHoldsStrongly);
  EXPECT_EQ(Final(go_to, host, {"b", "", "b", "", "c"}).answer, kFails);

  const PropertyProgram nonconsecutive =
      RepetitionProgram(program::CountKind::kNonconsecutive, 2, 2);
  EXPECT_EQ(
      Final(nonconsecutive, host, {"b", "", "b", "", "c"}).answer,
      kHoldsStrongly);
  EXPECT_EQ(
      Answers(nonconsecutive, host, {"b", "b", "", "b", "c"}).at(3), kFails);
}

// `(a ##1 b)[*2]` (LRM 16.9.2): a sequence longer than a tick repeated.
TEST(AttemptEvaluation, ASequenceRepeatsByItsOwnCount) {
  TraceHost host({Named('a'), Named('b')}, {});
  Builder b;
  const SequenceNodeId match = b.Match();
  // The read of `a` is made after the repetition's end, which names it; the
  // end is laid down first with a placeholder edge filled in below.
  const SequenceNodeId end = b.Seq(
      program::RepeatEndNode{
          .slot = Slot(0),
          .min = 2,
          .max = 2,
          .leave = {Builder::Now(match)},
          .again = {}});
  const SequenceNodeId read_b = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(end)}});
  const SequenceNodeId read_a = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Next(read_b)}});
  const SequenceNodeId start = b.Seq(
      program::RepeatStartNode{
          .slot = Slot(0), .then = {Builder::Now(read_a)}});
  PropertyProgram twice = b.Finish(
      b.Prop(program::SequenceProperty{.start = start, .strong = true}), 2,
      false, 1);
  std::get<program::RepeatEndNode>(twice.sequences[end.value]).again = {
      Builder::Next(read_a)};
  EXPECT_EQ(Final(twice, host, {"a", "b", "a", "b"}).answer, kHoldsStrongly);
  EXPECT_EQ(Final(twice, host, {"a", "b", "a", ""}).answer, kFails);
  EXPECT_EQ(Final(twice, host, {"a", "b", "a"}).answer, kPending);
}

// How many threads read `condition` at the last tick of `trace`.
auto AskedAtLast(
    const PropertyProgram& property, TraceHost& host,
    const std::vector<Letter>& trace, ConditionId condition) -> std::size_t {
  const PreparedProperty prepared = Prepare(property);
  AttemptEvaluation evaluation(prepared);
  LocalContexts pool;
  const ContextNumbering contexts = NumberingIn(property, pool);
  PropertyClocks clocks(property.clock_count);
  for (const Letter& letter : trace) {
    host.At(letter);
    Reach(clocks, property.clock_count, letter);
    evaluation.Step(host, contexts, clocks);
  }
  return host.Asked(condition);
}

// `(a ##1 b)[*1:1000] ##1 c[->1]`: the threads that left the repetition after
// different numbers of iterations wait on `c` as one, since nothing reads how
// many iterations a thread made once it has left (Annex F.5.2).
TEST(AttemptEvaluation, ALeftRepetitionsCountKeepsNoThreadApart) {
  TraceHost host({Named('a'), Named('b'), Named('c')}, {});
  Builder b;
  const SequenceNodeId wait_c = b.Seq(
      program::CountNode{
          .clock = kLeadingClock,
          .kind = program::CountKind::kGoto,
          .condition = Cond(2),
          .min = 1,
          .max = 1,
          .then = {Builder::Now(b.Match())}});
  const SequenceNodeId end = b.Seq(
      program::RepeatEndNode{
          .slot = Slot(0),
          .min = 1,
          .max = 1000,
          .leave = {Builder::Next(wait_c)},
          .again = {}});
  const SequenceNodeId read_b = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(end)}});
  const SequenceNodeId read_a = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Next(read_b)}});
  const SequenceNodeId start = b.Seq(
      program::RepeatStartNode{
          .slot = Slot(0), .then = {Builder::Now(read_a)}});
  PropertyProgram repeated = b.Finish(
      b.Prop(program::SequenceProperty{.start = start, .strong = false}), 3,
      false, 1);
  std::get<program::RepeatEndNode>(repeated.sequences[end.value]).again = {
      Builder::Next(read_a)};
  EXPECT_EQ(
      AskedAtLast(repeated, host, std::vector<Letter>(40, "ab"), Cond(2)), 1U);
}

// `(a or (a ##1 a))[*1:$] ##1 b` over a run of `a`: the ways of splitting the
// run into iterations grow as the Fibonacci numbers, and every way standing at
// one place at one tick is one thread (Annex F.5.2), so `b` is asked once.
TEST(AttemptEvaluation, WaysToOnePlaceAreOneThread) {
  TraceHost host({Named('a'), Named('b')}, {});
  Builder b;
  const SequenceNodeId read_b = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(b.Match())}});
  const SequenceNodeId end = b.Seq(
      program::RepeatEndNode{
          .slot = Slot(0),
          .min = 1,
          .max = kUnbounded,
          .leave = {Builder::Next(read_b)},
          .again = {}});
  const SequenceNodeId second_a = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Now(end)}});
  const SequenceNodeId first_a = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Next(second_a)}});
  const SequenceNodeId one_a = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Now(end)}});
  const SequenceNodeId fork = b.Seq(
      program::ForkNode{.then = {Builder::Now(one_a), Builder::Now(first_a)}});
  const SequenceNodeId start = b.Seq(
      program::RepeatStartNode{.slot = Slot(0), .then = {Builder::Now(fork)}});
  PropertyProgram repeated = b.Finish(
      b.Prop(program::SequenceProperty{.start = start, .strong = false}), 2,
      false, 1);
  std::get<program::RepeatEndNode>(repeated.sequences[end.value]).again = {
      Builder::Next(fork)};
  EXPECT_EQ(
      AskedAtLast(repeated, host, std::vector<Letter>(40, "a"), Cond(1)), 1U);
}

// `((a, x = t) or b)[*1:$] ##1 c`, where nothing reads `x`: the threads that
// took `b` at different ticks hold different values of `x` and are one,
// since no later read sees it (Annex F.5.2).
TEST(AttemptEvaluation, AnUnreadLocalKeepsNoThreadApart) {
  int clock = 0;
  TraceHost host(
      {Named('a'), Named('b'), Named('c')},
      {[&clock](const Letter&, Context& context, const Context&) {
        context.at(0) = clock;
      }});
  Builder b;
  const SequenceNodeId read_c = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(2),
          .then = {Builder::Now(b.Match())}});
  const SequenceNodeId end = b.Seq(
      program::RepeatEndNode{
          .slot = Slot(0),
          .min = 1,
          .max = kUnbounded,
          .leave = {Builder::Next(read_c)},
          .again = {}});
  const SequenceNodeId assign =
      b.Seq(program::ActionNode{.action = Act(0), .then = {Builder::Now(end)}});
  const SequenceNodeId read_a = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Now(assign)}});
  const SequenceNodeId read_b = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(end)}});
  const SequenceNodeId fork = b.Seq(
      program::ForkNode{.then = {Builder::Now(read_a), Builder::Now(read_b)}});
  const SequenceNodeId start = b.Seq(
      program::RepeatStartNode{.slot = Slot(0), .then = {Builder::Now(fork)}});
  PropertyProgram repeated = b.Finish(
      b.Prop(program::SequenceProperty{.start = start, .strong = false}), 3,
      true, 1);
  std::get<program::RepeatEndNode>(repeated.sequences[end.value]).again = {
      Builder::Next(fork)};
  repeated.live_locals.assign(repeated.sequences.size(), std::nullopt);
  const PreparedProperty prepared = Prepare(repeated);
  AttemptEvaluation evaluation(prepared);
  LocalContexts pool;
  const ContextNumbering contexts = NumberingIn(repeated, pool);
  PropertyClocks clocks(repeated.clock_count);
  for (clock = 0; clock < 40; ++clock) {
    host.At("ab");
    Reach(clocks, repeated.clock_count, "ab");
    evaluation.Step(host, contexts, clocks);
  }
  EXPECT_EQ(host.Asked(Cond(2)), 1U);
}

// `(a ##[1:3] b) intersect (1 ##2 1)` and `first_match(a ##[1:2] b) ##1 c`
// (LRM 16.9.6, 16.9.8).
TEST(AttemptEvaluation, IntersectAndFirstMatchTakeTheirMatches) {
  TraceHost host({Named('a'), Named('b'), Named('c')}, {});
  Builder b;
  const SequenceNodeId match = b.Match();
  const SequenceNodeId inner_match = b.Match();
  const SequenceNodeId read_b = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(inner_match)}});
  const SequenceNodeId window = b.Seq(
      program::DelayNode{
          .clock = kLeadingClock,
          .min = 0,
          .max = 2,
          .then = {Builder::Now(read_b)}});
  const SequenceNodeId left = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Next(window)}});
  const SequenceNodeId two = b.Seq(
      program::DelayNode{
          .clock = kLeadingClock,
          .min = 2,
          .max = 2,
          .then = {Builder::Now(inner_match)}});
  const SequenceNodeId both = b.Seq(
      program::IntersectNode{
          .left = left,
          .right = two,
          .join = std::nullopt,
          .then = {Builder::Now(match)}});
  const PropertyProgram intersect = b.Finish(
      b.Prop(program::SequenceProperty{.start = both, .strong = true}), 3);
  EXPECT_EQ(Final(intersect, host, {"a", "", "b"}).answer, kHoldsStrongly);
  EXPECT_EQ(Answers(intersect, host, {"a", "b", ""}).at(2), kFails);

  Builder f;
  const SequenceNodeId done = f.Match();
  const SequenceNodeId operand_match = f.Match();
  const SequenceNodeId read_c = f.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(2),
          .then = {Builder::Now(done)}});
  const SequenceNodeId then_b = f.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(operand_match)}});
  const SequenceNodeId up_to_two = f.Seq(
      program::DelayNode{
          .clock = kLeadingClock,
          .min = 0,
          .max = 1,
          .then = {Builder::Now(then_b)}});
  const SequenceNodeId read_a = f.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Next(up_to_two)}});
  const SequenceNodeId first = f.Seq(
      program::FirstMatchNode{
          .operand = read_a, .then = {Builder::Next(read_c)}});
  const PropertyProgram first_match = f.Finish(
      f.Prop(program::SequenceProperty{.start = first, .strong = true}), 3);
  EXPECT_EQ(Final(first_match, host, {"a", "b", "c"}).answer, kHoldsStrongly);
  EXPECT_EQ(Answers(first_match, host, {"a", "b", "b", "c"}).at(2), kFails);
}

// `(1 ##1 1) intersect y[=2]` and `(1 ##3 1) intersect (1 ##1 1)`: a weak
// sequence holds on the trace so far only where the trace, going on with
// letters every Boolean holds at, gives it a match (Annex F.5.3.1), which two
// sides each still able to match do not where they cannot end at one tick
// (LRM 16.9.6).
auto IntersectProgram(
    program::SequenceNode left, program::SequenceNode right, bool strong)
    -> PropertyProgram {
  Builder b;
  const SequenceNodeId match = b.Match();
  const SequenceNodeId left_at = b.Seq(std::move(left));
  const SequenceNodeId right_at = b.Seq(std::move(right));
  const SequenceNodeId both = b.Seq(
      program::IntersectNode{
          .left = left_at,
          .right = right_at,
          .join = std::nullopt,
          .then = {Builder::Now(match)}});
  return b.Finish(
      b.Prop(program::SequenceProperty{.start = both, .strong = strong}), 1);
}

TEST(AttemptEvaluation, AnIntersectWhoseSidesCannotEndTogetherFails) {
  TraceHost host({Named('y')}, {});
  // Every node's end is the program's first node, its match.
  const auto two_ticks = program::DelayNode{
      .clock = kLeadingClock,
      .min = 1,
      .max = 1,
      .then = {Builder::Now(SeqNode(0))}};
  const auto two_ys = program::CountNode{
      .clock = kLeadingClock,
      .kind = program::CountKind::kNonconsecutive,
      .condition = Cond(0),
      .min = 2,
      .max = 2,
      .then = {Builder::Now(SeqNode(0))}};
  const PropertyProgram counted = IntersectProgram(two_ticks, two_ys, false);
  EXPECT_EQ(Answers(counted, host, {""}), (std::vector{kFails}));
  EXPECT_EQ(
      Answers(counted, host, {"y", "y"}),
      (std::vector{kHolds, kHoldsStrongly}));
  EXPECT_EQ(
      Answers(IntersectProgram(two_ticks, two_ys, true), host, {"y"}),
      (std::vector{kPending}));

  const auto four_ticks = program::DelayNode{
      .clock = kLeadingClock,
      .min = 3,
      .max = 3,
      .then = {Builder::Now(SeqNode(0))}};
  EXPECT_EQ(
      Answers(IntersectProgram(four_ticks, two_ticks, false), host, {"y"}),
      (std::vector{kFails}));
}

// `left and right` over the two nodes, each ending at the program's first
// node, its match (LRM 16.9.5).
auto AndProgram(
    program::SequenceNode left, program::SequenceNode right, bool strong,
    bool left_matches_empty = false) -> PropertyProgram {
  Builder b;
  const SequenceNodeId match = b.Match();
  const SequenceNodeId left_at = b.Seq(std::move(left));
  const SequenceNodeId right_at = b.Seq(std::move(right));
  const SequenceNodeId both = b.Seq(
      program::AndNode{
          .left = left_at,
          .right = right_at,
          .join = std::nullopt,
          .left_matches_empty = left_matches_empty,
          .right_matches_empty = false,
          .then = {Builder::Now(match)}});
  return b.Finish(
      b.Prop(program::SequenceProperty{.start = both, .strong = strong}), 2);
}

// `(1 ##3 1) and (1 ##1 1)`, `y[=2] and (1 ##1 1)` and `y[*1] and z[->1]`,
// the last with and without an empty match of its left side: a match of one
// side waits for the other's, the pair ending where the later one does, and
// an empty match stands matched from the start (LRM 16.9.5). Two sides that
// can each still end can end together, whenever each does (Annex F.5.3.1).
TEST(AttemptEvaluation, AnAndMatchesWhereItsLaterSideDoes) {
  TraceHost host({Named('y'), Named('z')}, {});
  const auto two_ticks = program::DelayNode{
      .clock = kLeadingClock,
      .min = 1,
      .max = 1,
      .then = {Builder::Now(SeqNode(0))}};
  const auto four_ticks = program::DelayNode{
      .clock = kLeadingClock,
      .min = 3,
      .max = 3,
      .then = {Builder::Now(SeqNode(0))}};
  EXPECT_EQ(
      Answers(AndProgram(four_ticks, two_ticks, false), host, {"", "", "", ""}),
      (std::vector{kHolds, kHolds, kHolds, kHoldsStrongly}));
  EXPECT_EQ(
      Answers(AndProgram(two_ticks, four_ticks, true), host, {"", "", "", ""}),
      (std::vector{kPending, kPending, kPending, kHoldsStrongly}));

  const auto two_ys = program::CountNode{
      .clock = kLeadingClock,
      .kind = program::CountKind::kNonconsecutive,
      .condition = Cond(0),
      .min = 2,
      .max = 2,
      .then = {Builder::Now(SeqNode(0))}};
  EXPECT_EQ(
      Answers(AndProgram(two_ys, two_ticks, true), host, {"y", "", "", "y"}),
      (std::vector{kPending, kPending, kPending, kHoldsStrongly}));

  const auto one_y = program::CountNode{
      .clock = kLeadingClock,
      .kind = program::CountKind::kConsecutive,
      .condition = Cond(0),
      .min = 1,
      .max = 1,
      .then = {Builder::Now(SeqNode(0))}};
  const auto wait_z = program::CountNode{
      .clock = kLeadingClock,
      .kind = program::CountKind::kGoto,
      .condition = Cond(1),
      .min = 1,
      .max = 1,
      .then = {Builder::Now(SeqNode(0))}};
  EXPECT_EQ(
      Answers(AndProgram(one_y, wait_z, true), host, {"", "z"}),
      (std::vector{kFails, kFails}));
  EXPECT_EQ(
      Answers(AndProgram(one_y, wait_z, true, true), host, {"", "", "z"}),
      (std::vector{kPending, kPending, kHoldsStrongly}));
}

// `strong(((1 ##1 (1, f()) ##1 1) intersect (1 ##1 1)) or c[->1])`: the
// `intersect` can never match, while the sequence holding it still can,
// through `c`. The left side of the `intersect` still reaches the end of
// `(1, f())` and calls `f` there (LRM 16.11).
TEST(AttemptEvaluation, APartialMatchThatCannotEndRunsItsMatchItems) {
  int calls = 0;
  TraceHost host(
      {Named('c')},
      {[&calls](const Letter&, Context&, const Context&) { ++calls; }});
  Builder b;
  const SequenceNodeId match = b.Match();
  const SequenceNodeId side_match = b.Match();
  const SequenceNodeId call = b.Seq(
      program::ActionNode{
          .action = Act(0), .then = {Builder::Next(side_match)}});
  const SequenceNodeId to_call = b.Seq(
      program::DelayNode{
          .clock = kLeadingClock,
          .min = 1,
          .max = 1,
          .then = {Builder::Now(call)}});
  const SequenceNodeId two_ticks = b.Seq(
      program::DelayNode{
          .clock = kLeadingClock,
          .min = 1,
          .max = 1,
          .then = {Builder::Now(side_match)}});
  const SequenceNodeId both = b.Seq(
      program::IntersectNode{
          .left = to_call,
          .right = two_ticks,
          .join = std::nullopt,
          .then = {Builder::Now(match)}});
  const SequenceNodeId wait_c = b.Seq(
      program::CountNode{
          .clock = kLeadingClock,
          .kind = program::CountKind::kGoto,
          .condition = Cond(0),
          .min = 1,
          .max = 1,
          .then = {Builder::Now(match)}});
  const SequenceNodeId either_way = b.Seq(
      program::ForkNode{.then = {Builder::Now(both), Builder::Now(wait_c)}});
  const PropertyProgram either = b.Finish(
      b.Prop(program::SequenceProperty{.start = either_way, .strong = true}),
      1);
  EXPECT_EQ(
      Answers(either, host, {"", "", ""}),
      (std::vector{kPending, kPending, kPending}));
  EXPECT_EQ(calls, 1);
}

// `always (a |-> ##1 b)` (LRM 16.12.7, 16.12.11), with its vacuity (LRM
// 16.14.8 h, p).
TEST(AttemptEvaluation, AlwaysOfAnImplicationHoldsUntilAConsequentFails) {
  TraceHost host({Named('a'), Named('b')}, {});
  Builder b;
  const SequenceNodeId read_b = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(b.Match())}});
  const SequenceNodeId one = b.Seq(
      program::DelayNode{
          .clock = kLeadingClock,
          .min = 1,
          .max = 1,
          .then = {Builder::Now(read_b)}});
  const PropertyNodeId consequent =
      b.Prop(program::SequenceProperty{.start = one, .strong = false});
  const SequenceNodeId antecedent = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Now(b.Match())}});
  const PropertyNodeId implication = b.Prop(
      program::ImplicationProperty{
          .antecedent = antecedent, .consequent = consequent});
  const PropertyProgram always = b.Finish(
      b.Prop(
          program::RangeProperty{
              .clock = kLeadingClock,
              .quantifier = program::Quantifier::kEvery,
              .operand = implication,
              .min = 0,
              .max = kUnbounded,
              .strong = false}),
      2);
  EXPECT_EQ(
      Answers(always, host, {"a", "b", "", "a", ""}),
      (std::vector{kHolds, kHolds, kHolds, kHolds, kFails}));
  const PropertyOutcome vacuous = Final(always, host, {"", "", ""});
  EXPECT_EQ(vacuous.answer, kHolds);
  EXPECT_FALSE(vacuous.nonvacuous);
  EXPECT_TRUE(Final(always, host, {"a", "b"}).nonvacuous);
}

// `a until b`, `a s_until b`, `s_eventually b`, `nexttime[2] b` (LRM
// 16.12.10, 16.12.12, 16.12.13).
TEST(AttemptEvaluation, OperatorsOverTimeSettleOrStayOpen) {
  TraceHost host({Named('a'), Named('b')}, {});
  const auto until = [](bool strong) {
    Builder b;
    const PropertyNodeId lhs = b.Boolean(Cond(0), false);
    const PropertyNodeId rhs = b.Boolean(Cond(1), false);
    return b.Finish(
        b.Prop(
            program::UntilProperty{
                .clock = kLeadingClock,
                .lhs = lhs,
                .rhs = rhs,
                .strong = strong,
                .nonvacuous_by_lhs = false}),
        2);
  };
  EXPECT_EQ(
      Answers(until(false), host, {"a", "a", "b"}),
      (std::vector{kHolds, kHolds, kHoldsStrongly}));
  EXPECT_EQ(Answers(until(false), host, {"a", ""}).at(1), kFails);
  EXPECT_EQ(Final(until(true), host, {"a", "a"}).answer, kPending);

  // `(nexttime a) until b`: the left operand starts an instance of its own at
  // every tick, before the right one starts.
  Builder later;
  const PropertyNodeId next_a = later.Prop(
      program::NextTimeProperty{
          .clock = kLeadingClock,
          .operand = later.Boolean(Cond(0), false),
          .count = 1,
          .strong = false});
  const PropertyProgram until_later = later.Finish(
      later.Prop(
          program::UntilProperty{
              .clock = kLeadingClock,
              .lhs = next_a,
              .rhs = later.Boolean(Cond(1), false),
              .strong = true,
              .nonvacuous_by_lhs = false}),
      2);
  std::vector<Letter> run_of_a(40, "a");
  run_of_a.emplace_back("ab");
  EXPECT_EQ(Final(until_later, host, run_of_a).answer, kHoldsStrongly);

  Builder e;
  const PropertyNodeId read_b = e.Boolean(Cond(1), false);
  const PropertyProgram eventually = e.Finish(
      e.Prop(
          program::RangeProperty{
              .clock = kLeadingClock,
              .quantifier = program::Quantifier::kSome,
              .operand = read_b,
              .min = 0,
              .max = kUnbounded,
              .strong = true}),
      2);
  EXPECT_EQ(
      Answers(eventually, host, {"", "", "b"}),
      (std::vector{kPending, kPending, kHoldsStrongly}));

  Builder n;
  const PropertyNodeId later_b = n.Boolean(Cond(1), false);
  const PropertyProgram next_time = n.Finish(
      n.Prop(
          program::NextTimeProperty{
              .clock = kLeadingClock,
              .operand = later_b,
              .count = 2,
              .strong = false}),
      2);
  EXPECT_EQ(
      Answers(next_time, host, {"b", "", "b"}),
      (std::vector{kHolds, kHolds, kHoldsStrongly}));
  EXPECT_EQ(Final(next_time, host, {"b", "b", ""}).answer, kFails);
}

// `accept_on(c) strong(##3 b)`, `reject_on(c)` likewise, `not (a ##1 b)` and
// `if (a) b else c` (LRM 16.12.3, 16.12.6, 16.12.14).
TEST(AttemptEvaluation, AbortsNegationAndSelection) {
  TraceHost host({Named('a'), Named('b'), Named('c')}, {});
  const auto aborted = [](bool accept) {
    Builder b;
    const SequenceNodeId read_b = b.Seq(
        program::TestNode{
            .clock = kLeadingClock,
            .condition = Cond(1),
            .then = {Builder::Now(b.Match())}});
    const SequenceNodeId three = b.Seq(
        program::DelayNode{
            .clock = kLeadingClock,
            .min = 3,
            .max = 3,
            .then = {Builder::Now(read_b)}});
    const PropertyNodeId operand =
        b.Prop(program::SequenceProperty{.start = three, .strong = true});
    return b.Finish(
        b.Prop(
            program::AbortProperty{
                .clock = kLeadingClock,
                .condition = Cond(2),
                .operand = operand,
                .accept = accept}),
        3);
  };
  EXPECT_EQ(
      Answers(aborted(true), host, {"", "c"}),
      (std::vector{kPending, kHoldsStrongly}));
  EXPECT_EQ(Answers(aborted(false), host, {"", "c"}).at(1), kFails);
  EXPECT_EQ(
      Final(aborted(false), host, {"", "", "", "b"}).answer, kHoldsStrongly);

  Builder n;
  const SequenceNodeId read_b = n.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(n.Match())}});
  const SequenceNodeId read_a = n.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Next(read_b)}});
  const PropertyNodeId sequence =
      n.Prop(program::SequenceProperty{.start = read_a, .strong = false});
  const PropertyProgram negated =
      n.Finish(n.Prop(program::NotProperty{.operand = sequence}), 3);
  EXPECT_EQ(Final(negated, host, {"a", "b"}).answer, kFails);
  EXPECT_EQ(Final(negated, host, {"a", ""}).answer, kHoldsStrongly);

  Builder s;
  const PropertyNodeId holds_b = s.Boolean(Cond(1), false);
  const PropertyNodeId holds_c = s.Boolean(Cond(2), false);
  const PropertyProgram selection = s.Finish(
      s.Prop(
          program::IfProperty{
              .condition = Cond(0), .then = holds_b, .otherwise = holds_c}),
      3);
  EXPECT_EQ(Final(selection, host, {"a"}).answer, kFails);
  EXPECT_EQ(Final(selection, host, {"ab"}).answer, kHoldsStrongly);
  EXPECT_EQ(Final(selection, host, {"c"}).answer, kHoldsStrongly);
}

// `always ((a, v = x) |-> ##1 (x == v))` (LRM 16.10): each attempt's local
// variable holds the value its own match assigned.
TEST(AttemptEvaluation, ALocalVariableIsEachAttemptsOwn) {
  TraceHost host(
      {Named('a'),
       [](const Letter& letter, const Context& context) {
         return DigitOf(letter) == context.at(0);
       }},
      {[](const Letter& letter, Context& context, const Context&) {
        context.at(0) = DigitOf(letter);
      }});
  Builder b;
  const SequenceNodeId same = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(b.Match())}});
  const SequenceNodeId one = b.Seq(
      program::DelayNode{
          .clock = kLeadingClock,
          .min = 1,
          .max = 1,
          .then = {Builder::Now(same)}});
  const PropertyNodeId consequent =
      b.Prop(program::SequenceProperty{.start = one, .strong = false});
  const SequenceNodeId assign = b.Seq(
      program::ActionNode{.action = Act(0), .then = {Builder::Now(b.Match())}});
  const SequenceNodeId antecedent = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Now(assign)}});
  const PropertyNodeId implication = b.Prop(
      program::ImplicationProperty{
          .antecedent = antecedent, .consequent = consequent});
  const PropertyProgram always = b.Finish(
      b.Prop(
          program::RangeProperty{
              .clock = kLeadingClock,
              .quantifier = program::Quantifier::kEvery,
              .operand = implication,
              .min = 0,
              .max = kUnbounded,
              .strong = false}),
      2, true);
  EXPECT_EQ(Final(always, host, {"a1", "a1", "1", "5"}).answer, kHolds);
  EXPECT_EQ(Answers(always, host, {"a1", "a2", "2"}).at(1), kFails);
  EXPECT_EQ(Final(always, host, {"a1", "a1", "a1", "1"}).answer, kHolds);
}

// `property p(local input int k); k == 0 or (a and nexttime p(k - 1));
// endproperty`, started as `p(3)` (LRM 16.12.17): each instance sets its own
// formal on its own copy of the context it starts on.
auto CountdownProgram() -> PropertyProgram {
  Builder b;
  const PropertyNodeId p = b.Prop(program::NotProperty{.operand = PropNode(0)});
  const PropertyNodeId call =
      b.Prop(program::ActionProperty{.action = Act(1), .operand = p});
  const PropertyNodeId next = b.Prop(
      program::NextTimeProperty{
          .clock = kLeadingClock,
          .operand = call,
          .count = 1,
          .strong = false});
  const PropertyNodeId holds_a = b.Boolean(Cond(0), false);
  const PropertyNodeId step = b.Prop(
      program::ConnectiveProperty{
          .connective = program::Connective::kAnd,
          .lhs = holds_a,
          .rhs = next});
  const PropertyNodeId zero = b.Boolean(Cond(1), false);
  b.Set(
      p, program::ConnectiveProperty{
             .connective = program::Connective::kOr, .lhs = zero, .rhs = step});
  const PropertyNodeId root =
      b.Prop(program::ActionProperty{.action = Act(0), .operand = p});
  return b.Finish(root, 2, true);
}

TEST(AttemptEvaluation, ARecursivePropertyCountsDownItsFormal) {
  TraceHost host(
      {Named('a'), [](const Letter&,
                      const Context& context) { return context.at(0) == 0; }},
      {[](const Letter&, Context& context, const Context&) {
         context.at(0) = 3;
       },
       [](const Letter&, Context& context, const Context&) {
         context.at(0) -= 1;
       }});
  const PropertyProgram countdown = CountdownProgram();
  EXPECT_EQ(
      Answers(countdown, host, {"a", "a", "a", ""}),
      (std::vector{kHolds, kHolds, kHolds, kHoldsStrongly}));
  EXPECT_EQ(Answers(countdown, host, {"a", "a", ""}).at(2), kFails);
}

// `@(L) a ##0 @(S) b`, or with `##1` between the two (LRM 16.13.1).
auto HandOverProgram(bool next_step) -> PropertyProgram {
  Builder b;
  const SequenceNodeId read_b = b.Seq(
      program::TestNode{
          .clock = Clock(1),
          .condition = Cond(1),
          .then = {Builder::Now(b.Match())}});
  const SequenceNodeId read_a = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {next_step ? Builder::Next(read_b) : Builder::Now(read_b)}});
  PropertyProgram property = b.Finish(
      b.Prop(program::SequenceProperty{.start = read_a, .strong = true}), 2);
  property.clock_count = 2;
  return property;
}

TEST(AttemptEvaluation, AClockChangeWaitsForTheFirstTickItAdmits) {
  TraceHost host({Named('a'), Named('b')}, {});
  const PropertyProgram same = HandOverProgram(false);
  EXPECT_EQ(Answers(same, host, {"LSab"}), (std::vector{kHoldsStrongly}));
  EXPECT_EQ(
      Answers(same, host, {"La", "b", "Lb", "Sb"}),
      (std::vector{kPending, kPending, kPending, kHoldsStrongly}));
  const PropertyProgram next = HandOverProgram(true);
  EXPECT_EQ(
      Answers(next, host, {"LSab", "b", "S"}),
      (std::vector{kPending, kPending, kFails}));
}

// The clocks of one time step may be heard one after another, so a step is
// evaluated again where one ticks after it was (LRM 4.7).
TEST(AttemptEvaluation, AClockTickingLateInAStepIsReadAtThatStep) {
  TraceHost host({Named('a'), Named('b')}, {});
  const auto after_a_late_tick = [&](bool next_step) {
    const PropertyProgram property = HandOverProgram(next_step);
    const PreparedProperty prepared = Prepare(property);
    AttemptEvaluation evaluation(prepared);
    const ContextNumbering contexts;
    PropertyClocks clocks(property.clock_count);
    host.At("ab");
    clocks.BeginStep();
    clocks.Tick(kLeadingClock);
    evaluation.Step(host, contexts, clocks);
    clocks.Tick(Clock(1));
    evaluation.Step(host, contexts, clocks);
    return evaluation.Outcome().answer;
  };
  EXPECT_EQ(after_a_late_tick(false), kHoldsStrongly);
  EXPECT_EQ(after_a_late_tick(true), kPending);
}

// `@(L) a |=> accept_on (c) @(S) b`: the consequent begins at the next step,
// though no clock ticks there, and its asynchronous abort reads its condition
// from then on (LRM 16.12.14, Annex F.3.4.3.3).
TEST(AttemptEvaluation, AnAbortIsReadAtAStepNoClockTicksAt) {
  TraceHost host({Named('a'), Named('b'), Named('c')}, {});
  Builder b;
  const PropertyNodeId consequent = b.Prop(
      program::SequenceProperty{
          .start = b.Seq(
              program::TestNode{
                  .clock = Clock(1),
                  .condition = Cond(1),
                  .then = {Builder::Now(b.Match())}}),
          .strong = true});
  const PropertyNodeId aborted = b.Prop(
      program::AbortProperty{
          .clock = std::nullopt,
          .condition = Cond(2),
          .operand = consequent,
          .accept = true});
  const SequenceNodeId read_a = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(0),
          .then = {Builder::Next(b.Match())}});
  PropertyProgram property = b.Finish(
      b.Prop(
          program::ImplicationProperty{
              .antecedent = read_a, .consequent = aborted}),
      3);
  property.clock_count = 2;
  EXPECT_EQ(Answers(property, host, {"La", "c", "S"}).at(1), kHoldsStrongly);
  EXPECT_EQ(Answers(property, host, {"Lac", "", "S"}).at(2), kFails);

  const PreparedProperty prepared = Prepare(property);
  AttemptEvaluation evaluation(prepared);
  const ContextNumbering contexts;
  PropertyClocks clocks(property.clock_count);
  std::vector<bool> due;
  for (const Letter& letter : std::vector<Letter>{"La", ""}) {
    host.At(letter);
    Reach(clocks, property.clock_count, letter);
    evaluation.Step(host, contexts, clocks);
    due.push_back(evaluation.DueAtNextStep());
  }
  EXPECT_EQ(due, (std::vector{true, false}));
}

// A program holding a node of every kind, each node's fields values no other
// field holds, so a field read back in another's place changes the encoding.
// Its root names one of its properties, as the decoder requires.
auto EveryKindProgram() -> PropertyProgram {
  PropertyProgram every;
  every.sequences = {
      program::TestNode{
          .clock = Clock(64),
          .condition = Cond(1),
          .then = {Builder::Next(SeqNode(2))}},
      program::DelayNode{
          .clock = Clock(65),
          .min = 57,
          .max = 58,
          .then = {Builder::Next(SeqNode(59))}},
      program::CountNode{
          .clock = Clock(66),
          .kind = program::CountKind::kGoto,
          .condition = Cond(3),
          .min = 4,
          .max = 5,
          .then = {Builder::Now(SeqNode(6))}},
      program::ForkNode{
          .then = {Builder::Now(SeqNode(7)), Builder::Next(SeqNode(8))}},
      program::RepeatStartNode{
          .slot = Slot(9), .then = {Builder::Now(SeqNode(10))}},
      program::RepeatEndNode{
          .slot = Slot(11),
          .min = 12,
          .max = 13,
          .leave = {Builder::Now(SeqNode(14))},
          .again = {Builder::Next(SeqNode(15))}},
      program::ActionNode{
          .action = Act(16), .then = {Builder::Now(SeqNode(17))}},
      program::MatchNode{},
      program::IntersectNode{
          .left = SeqNode(18),
          .right = SeqNode(19),
          .join = Act(20),
          .then = {Builder::Now(SeqNode(21))}},
      program::FirstMatchNode{
          .operand = SeqNode(22), .then = {Builder::Next(SeqNode(23))}}};
  every.live_locals = {Live(24), Live(60), Live(25), std::nullopt, Live(26),
                       Live(27), Live(28), Live(29), Live(30),     Live(31)};
  every.properties = {
      program::SequenceProperty{.start = SeqNode(32), .strong = true},
      program::NotProperty{.operand = PropNode(33)},
      program::ConnectiveProperty{
          .connective = program::Connective::kIff,
          .lhs = PropNode(34),
          .rhs = PropNode(35)},
      program::ImplicationProperty{
          .antecedent = SeqNode(36), .consequent = PropNode(37)},
      program::NextTimeProperty{
          .clock = Clock(67),
          .operand = PropNode(38),
          .count = 39,
          .strong = true},
      program::RangeProperty{
          .clock = Clock(68),
          .quantifier = program::Quantifier::kEvery,
          .operand = PropNode(40),
          .min = 41,
          .max = 42,
          .strong = true},
      program::RangeProperty{
          .clock = Clock(69),
          .quantifier = program::Quantifier::kSome,
          .operand = PropNode(43),
          .min = 44,
          .max = 45,
          .strong = false},
      program::UntilProperty{
          .clock = Clock(70),
          .lhs = PropNode(46),
          .rhs = PropNode(47),
          .strong = true,
          .nonvacuous_by_lhs = false},
      program::AbortProperty{
          .clock = Clock(61),
          .condition = Cond(48),
          .operand = PropNode(49),
          .accept = false},
      program::AbortProperty{
          .clock = std::nullopt,
          .condition = Cond(62),
          .operand = PropNode(63),
          .accept = true},
      program::IfProperty{
          .condition = Cond(50),
          .then = PropNode(51),
          .otherwise = PropNode(52)},
      program::ActionProperty{.action = Act(53), .operand = PropNode(54)}};
  every.shared_conditions = {true, false};
  every.clock_count = 71;
  every.root = PropNode(10);
  every.count_slots = 56;
  every.has_context = true;
  return every;
}

TEST(PropertyProgram, EncodingRoundTrips) {
  for (const PropertyProgram& property :
       {CountdownProgram(), EveryKindProgram()}) {
    const std::vector<std::int64_t> encoded =
        program::EncodePropertyProgram(property);
    const PropertyProgram decoded = program::DecodePropertyProgram(encoded);
    EXPECT_EQ(program::EncodePropertyProgram(decoded), encoded);
    EXPECT_EQ(decoded.sequences.size(), property.sequences.size());
    EXPECT_EQ(decoded.properties.size(), property.properties.size());
    EXPECT_EQ(decoded.live_locals, property.live_locals);
    EXPECT_EQ(decoded.clock_count, property.clock_count);
    EXPECT_EQ(decoded.root, property.root);
  }
}

// One attempt as it concluded: the tick it began at, the tick it concluded at
// (the trace's length where the run ended first), whether it held, and
// whether a success was nonvacuous.
struct AttemptConcluded {
  std::size_t began = 0;
  std::size_t at = 0;
  bool holds = false;
  bool nonvacuous = false;
};

// The attempts, one line each, so two runs compare as text a reader can
// follow.
auto Described(const std::vector<AttemptConcluded>& attempts) -> std::string {
  std::string text;
  for (const AttemptConcluded& attempt : attempts) {
    text += std::format(
        "began {} at {} {} {}\n", attempt.began, attempt.at,
        attempt.holds ? "holds" : "fails",
        attempt.nonvacuous ? "nonvacuously" : "vacuously");
  }
  return text;
}

// Every attempt of `property` begun at each tick of `trace`, as the engine
// evaluates one per attempt, in the order they conclude: those in flight
// oldest first, then the one beginning, then at the run's end each still in
// flight by its answer as it stands (Annex F.5.3.1).
auto ByEngine(
    const PropertyProgram& property, TraceHost& host,
    const std::vector<Letter>& trace) -> std::vector<AttemptConcluded> {
  const PreparedProperty prepared = Prepare(property);
  const ContextNumbering contexts;
  std::vector<std::pair<std::size_t, AttemptEvaluation>> in_flight;
  std::vector<AttemptConcluded> concluded;
  const auto conclude = [&](std::size_t began, std::size_t at,
                            const AttemptEvaluation& evaluation) {
    const PropertyOutcome outcome = evaluation.Outcome();
    concluded.push_back(
        AttemptConcluded{
            .began = began,
            .at = at,
            .holds = lyra::support::HoldsAsItStands(outcome.answer),
            .nonvacuous = outcome.nonvacuous});
  };
  PropertyClocks clocks(property.clock_count);
  for (std::size_t tick = 0; tick < trace.size(); ++tick) {
    host.At(trace[tick]);
    Reach(clocks, property.clock_count, trace[tick]);
    in_flight.emplace_back(tick, AttemptEvaluation(prepared));
    std::erase_if(in_flight, [&](auto& attempt) {
      attempt.second.Step(host, contexts, clocks);
      if (!lyra::support::IsSettled(attempt.second.Outcome().answer)) {
        return false;
      }
      conclude(attempt.first, tick, attempt.second);
      return true;
    });
  }
  for (const auto& [began, evaluation] : in_flight) {
    conclude(began, trace.size(), evaluation);
  }
  return concluded;
}

// The same attempts as pending obligations evaluate them. What each attempt's
// control allowed is the tick it began at, so each conclusion names its
// attempt.
class ObligationTrace final : public lyra::runtime::ObligationHost {
 public:
  explicit ObligationTrace(const std::vector<Letter>& trace) : trace_(&trace) {
  }

  auto Run(const lyra::support::Obligation& obligation)
      -> std::vector<AttemptConcluded> {
    lyra::runtime::PendingObligations pending(obligation);
    for (tick_ = 0; tick_ < trace_->size(); ++tick_) {
      pending.Tick(*this, tick_);
    }
    pending.Finish([this](bool holds, bool nonvacuous, std::uint64_t allowed) {
      Concluded(holds, nonvacuous, allowed);
    });
    return std::move(concluded_);
  }

  auto Holds(ConditionId condition) -> bool override {
    return Has(trace_->at(tick_), condition == Cond(0) ? 'a' : 'b');
  }
  void Concluded(bool holds, bool nonvacuous, std::uint64_t allowed) override {
    concluded_.push_back(
        AttemptConcluded{
            .began = allowed,
            .at = tick_,
            .holds = holds,
            .nonvacuous = nonvacuous});
  }

 private:
  const std::vector<Letter>* trace_;
  std::size_t tick_ = 0;
  std::vector<AttemptConcluded> concluded_;
};

// The forms an obligation is written in.
enum class ObligationForm : std::uint8_t {
  // `a |-> ##[lo:hi] b`
  kImplies,
  // `a |=> ##[lo:hi] b`
  kImpliesNext,
  // `a ##[lo:hi] b`
  kSequence,
  // `##[lo:hi] b`
  kSequenceWithNoTrigger,
};

// An obligation written in `form`, with `a` and `b` conditions 0 and 1, laid
// out as the property compiler lays out a delay (LRM 16.7): `##0` the read
// now, `##1` a step to the next tick, any other window a delay node, and a
// sequence with no trigger starting at its window.
auto ObligationProgram(
    ObligationForm form, std::uint32_t lo, std::uint32_t hi, bool strong)
    -> PropertyProgram {
  Builder b;
  const SequenceNodeId read_b = b.Seq(
      program::TestNode{
          .clock = kLeadingClock,
          .condition = Cond(1),
          .then = {Builder::Now(b.Match())}});
  std::vector<program::SequenceEdge> window;
  if (lo == 0) window.push_back(Builder::Now(read_b));
  const std::uint32_t from = std::max(lo, 1U);
  if (from == 1 && hi == 1) {
    window.push_back(Builder::Next(read_b));
  } else {
    window.push_back(
        Builder::Now(b.Seq(
            program::DelayNode{
                .clock = kLeadingClock,
                .min = from,
                .max = hi,
                .then = {Builder::Now(read_b)}})));
  }
  const auto window_start = [&] {
    return window.size() == 1 && !window.front().next_step
               ? window.front().to
               : b.Seq(program::ForkNode{.then = window});
  };
  const auto implication = [&](bool next) {
    const PropertyNodeId consequent = b.Prop(
        program::SequenceProperty{.start = window_start(), .strong = strong});
    const SequenceNodeId match = b.Match();
    const SequenceNodeId read_a = b.Seq(
        program::TestNode{
            .clock = kLeadingClock,
            .condition = Cond(0),
            .then = {next ? Builder::Next(match) : Builder::Now(match)}});
    return b.Prop(
        program::ImplicationProperty{
            .antecedent = read_a, .consequent = consequent});
  };
  switch (form) {
    case ObligationForm::kImplies:
      return b.Finish(implication(false), 2);
    case ObligationForm::kImpliesNext:
      return b.Finish(implication(true), 2);
    case ObligationForm::kSequence: {
      const SequenceNodeId read_a = b.Seq(
          program::TestNode{
              .clock = kLeadingClock, .condition = Cond(0), .then = window});
      return b.Finish(
          b.Prop(program::SequenceProperty{.start = read_a, .strong = strong}),
          2);
    }
    case ObligationForm::kSequenceWithNoTrigger:
      return b.Finish(
          b.Prop(
              program::SequenceProperty{
                  .start = window_start(), .strong = strong}),
          2);
  }
  std::unreachable();
}

// Every trace of up to six ticks over `a` and `b`, an attempt begun at each
// tick: pending obligations conclude each attempt where the engine does, the
// same way, in the same order.
TEST(PendingObligations, AnswerEveryAttemptAsTheEngineDoes) {
  struct Window {
    std::uint32_t lo;
    std::uint32_t hi;
  };
  constexpr std::array<Window, 7> kWindows{
      Window{.lo = 0, .hi = 1},         Window{.lo = 1, .hi = 1},
      Window{.lo = 1, .hi = 3},         Window{.lo = 2, .hi = 2},
      Window{.lo = 0, .hi = 3},         Window{.lo = 2, .hi = kUnbounded},
      Window{.lo = 0, .hi = kUnbounded}};
  const std::array<Letter, 4> letters{"", "a", "b", "ab"};
  TraceHost host({Named('a'), Named('b')}, {});
  for (const ObligationForm form :
       {ObligationForm::kImplies, ObligationForm::kImpliesNext,
        ObligationForm::kSequence, ObligationForm::kSequenceWithNoTrigger}) {
    const bool next = form == ObligationForm::kImpliesNext;
    for (const Window window : kWindows) {
      for (const bool strong : {false, true}) {
        const PropertyProgram property =
            ObligationProgram(form, window.lo, window.hi, strong);
        const std::optional<lyra::support::Obligation> obligation =
            lyra::support::ObligationOf(property);
        ASSERT_TRUE(obligation.has_value())
            << "form " << static_cast<int>(form) << " [" << window.lo << ":"
            << window.hi << "]";
        EXPECT_EQ(obligation->min, window.lo + (next ? 1 : 0));
        for (std::size_t length = 1; length <= 6; ++length) {
          std::vector<std::size_t> digits(length, 0);
          while (true) {
            std::vector<Letter> trace;
            trace.reserve(length);
            for (const std::size_t digit : digits) {
              trace.push_back(letters.at(digit));
            }
            ASSERT_EQ(
                Described(ObligationTrace(trace).Run(*obligation)),
                Described(ByEngine(property, host, trace)))
                << "form " << static_cast<int>(form) << " [" << window.lo << ":"
                << window.hi << "] strong " << strong << " trace length "
                << length;
            std::size_t at = 0;
            while (at < length && ++digits[at] == letters.size()) {
              digits[at++] = 0;
            }
            if (at == length) break;
          }
        }
      }
    }
  }
}

// A one-tick property, a property that counts a repetition, or one that
// reads a local variable is no obligation.
TEST(PendingObligations, OnlyAnObligationIsOne) {
  Builder one_tick;
  EXPECT_FALSE(
      lyra::support::ObligationOf(
          one_tick.Finish(one_tick.Boolean(Cond(0), false), 1))
          .has_value());
  EXPECT_FALSE(
      lyra::support::ObligationOf(
          RepetitionProgram(program::CountKind::kGoto, 2, 2))
          .has_value());
  EXPECT_FALSE(lyra::support::ObligationOf(CountdownProgram()).has_value());
}

}  // namespace
