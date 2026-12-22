#include "lyra/support/property_program.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"

namespace lyra::support {

namespace {

// Every node is its alternative's index, then its fields in declaration
// order; a list is its length, then its elements; an absent value is 0 and a
// present one 1 followed by it.
class Writer {
 public:
  void Number(std::int64_t value) {
    out_.push_back(value);
  }
  void Index(std::uint32_t value) {
    Number(value);
  }
  template <typename Id>
  void Named(Id id) {
    Index(id.value);
  }
  void Flag(bool value) {
    Number(value ? 1 : 0);
  }
  template <typename Id>
  void Maybe(const std::optional<Id>& id) {
    Flag(id.has_value());
    if (id.has_value()) Named(*id);
  }
  void Edges(const std::vector<SequenceEdge>& edges) {
    Number(static_cast<std::int64_t>(edges.size()));
    for (const SequenceEdge& edge : edges) {
      Named(edge.to);
      Flag(edge.next_step);
    }
  }
  auto Take() -> std::vector<std::int64_t> {
    return std::move(out_);
  }

 private:
  std::vector<std::int64_t> out_;
};

class Reader {
 public:
  explicit Reader(std::span<const std::int64_t> in) : in_(in) {
  }

  auto Number() -> std::int64_t {
    if (at_ >= in_.size()) {
      throw InternalError(
          "DecodePropertyProgram: the program ends before what it states");
    }
    return in_[at_++];
  }
  auto Index() -> std::uint32_t {
    const std::int64_t value = Number();
    if (value < 0 || value > std::int64_t{0xFFFF'FFFF}) {
      throw InternalError(
          "DecodePropertyProgram: a number no encoding of a program writes");
    }
    return static_cast<std::uint32_t>(value);
  }
  template <typename Id>
  auto Named() -> Id {
    return Id{.value = Index()};
  }
  auto Flag() -> bool {
    return Index() != 0;
  }
  template <typename Id>
  auto Maybe() -> std::optional<Id> {
    if (!Flag()) return std::nullopt;
    return Named<Id>();
  }
  auto Edges() -> std::vector<SequenceEdge> {
    const std::uint32_t count = Index();
    std::vector<SequenceEdge> edges;
    edges.reserve(count);
    for (std::uint32_t i = 0; i < count; ++i) {
      const auto to = Named<SequenceNodeId>();
      edges.push_back(SequenceEdge{.to = to, .next_step = Flag()});
    }
    return edges;
  }
  [[nodiscard]] auto AtEnd() const -> bool {
    return at_ == in_.size();
  }
  // A node of the alternative `Node`, its fields read in the order `Write`
  // wrote them.
  template <typename Node>
  auto Read() -> Node;

 private:
  std::span<const std::int64_t> in_;
  std::size_t at_ = 0;
};

void Write(Writer& out, const SequenceNode& node) {
  out.Number(static_cast<std::int64_t>(node.index()));
  std::visit(
      Overloaded{
          [&](const TestNode& test) {
            out.Named(test.clock);
            out.Named(test.condition);
            out.Edges(test.then);
          },
          [&](const DelayNode& delay) {
            out.Named(delay.clock);
            out.Index(delay.min);
            out.Index(delay.max);
            out.Edges(delay.then);
          },
          [&](const CountNode& count) {
            out.Named(count.clock);
            out.Number(static_cast<std::int64_t>(count.kind));
            out.Named(count.condition);
            out.Index(count.min);
            out.Index(count.max);
            out.Edges(count.then);
          },
          [&](const ForkNode& fork) { out.Edges(fork.then); },
          [&](const RepeatStartNode& start) {
            out.Named(start.slot);
            out.Edges(start.then);
          },
          [&](const RepeatEndNode& end) {
            out.Named(end.slot);
            out.Index(end.min);
            out.Index(end.max);
            out.Edges(end.leave);
            out.Edges(end.again);
          },
          [&](const ActionNode& action) {
            out.Named(action.action);
            out.Edges(action.then);
          },
          [](const MatchNode&) {},
          [&](const IntersectNode& intersect) {
            out.Named(intersect.left);
            out.Named(intersect.right);
            out.Maybe(intersect.join);
            out.Edges(intersect.then);
          },
          [&](const AndNode& both) {
            out.Named(both.left);
            out.Named(both.right);
            out.Maybe(both.join);
            out.Flag(both.left_matches_empty);
            out.Flag(both.right_matches_empty);
            out.Edges(both.then);
          },
          [&](const FirstMatchNode& first) {
            out.Named(first.operand);
            out.Edges(first.then);
          }},
      node);
}

void Write(Writer& out, const PropertyNode& node) {
  out.Number(static_cast<std::int64_t>(node.index()));
  std::visit(
      Overloaded{
          [&](const SequenceProperty& sequence) {
            out.Named(sequence.start);
            out.Flag(sequence.strong);
          },
          [&](const NotProperty& negated) { out.Named(negated.operand); },
          [&](const ConnectiveProperty& connective) {
            out.Number(static_cast<std::int64_t>(connective.connective));
            out.Named(connective.lhs);
            out.Named(connective.rhs);
          },
          [&](const ImplicationProperty& implication) {
            out.Named(implication.antecedent);
            out.Named(implication.consequent);
          },
          [&](const NextTimeProperty& next) {
            out.Named(next.clock);
            out.Named(next.operand);
            out.Index(next.count);
            out.Flag(next.strong);
          },
          [&](const RangeProperty& range) {
            out.Named(range.clock);
            out.Number(static_cast<std::int64_t>(range.quantifier));
            out.Named(range.operand);
            out.Index(range.min);
            out.Index(range.max);
            out.Flag(range.strong);
          },
          [&](const UntilProperty& until) {
            out.Named(until.clock);
            out.Named(until.lhs);
            out.Named(until.rhs);
            out.Flag(until.strong);
            out.Flag(until.nonvacuous_by_lhs);
          },
          [&](const AbortProperty& abort) {
            out.Maybe(abort.clock);
            out.Named(abort.condition);
            out.Named(abort.operand);
            out.Flag(abort.accept);
          },
          [&](const IfProperty& selection) {
            out.Named(selection.condition);
            out.Named(selection.then);
            out.Maybe(selection.otherwise);
          },
          [&](const ActionProperty& action) {
            out.Named(action.action);
            out.Named(action.operand);
          }},
      node);
}

auto ReadCountKind(Reader& in) -> CountKind {
  const std::uint32_t kind = in.Index();
  switch (static_cast<CountKind>(kind)) {
    case CountKind::kConsecutive:
    case CountKind::kGoto:
    case CountKind::kNonconsecutive:
      return static_cast<CountKind>(kind);
  }
  throw InternalError("DecodePropertyProgram: a count of no kind there is");
}

auto ReadConnective(Reader& in) -> Connective {
  const std::uint32_t connective = in.Index();
  switch (static_cast<Connective>(connective)) {
    case Connective::kAnd:
    case Connective::kOr:
    case Connective::kImplies:
    case Connective::kIff:
      return static_cast<Connective>(connective);
  }
  throw InternalError("DecodePropertyProgram: a connective there is none of");
}

auto ReadQuantifier(Reader& in) -> Quantifier {
  const std::uint32_t quantifier = in.Index();
  switch (static_cast<Quantifier>(quantifier)) {
    case Quantifier::kEvery:
    case Quantifier::kSome:
      return static_cast<Quantifier>(quantifier);
  }
  throw InternalError("DecodePropertyProgram: a quantifier there is none of");
}

template <>
auto Reader::Read<TestNode>() -> TestNode {
  const auto clock = Named<ClockId>();
  const auto condition = Named<ConditionId>();
  return TestNode{.clock = clock, .condition = condition, .then = Edges()};
}
template <>
auto Reader::Read<DelayNode>() -> DelayNode {
  const auto clock = Named<ClockId>();
  const std::uint32_t min = Index();
  const std::uint32_t max = Index();
  return DelayNode{.clock = clock, .min = min, .max = max, .then = Edges()};
}
template <>
auto Reader::Read<CountNode>() -> CountNode {
  const auto clock = Named<ClockId>();
  const CountKind kind = ReadCountKind(*this);
  const auto condition = Named<ConditionId>();
  const std::uint32_t min = Index();
  const std::uint32_t max = Index();
  return CountNode{
      .clock = clock,
      .kind = kind,
      .condition = condition,
      .min = min,
      .max = max,
      .then = Edges()};
}
template <>
auto Reader::Read<ForkNode>() -> ForkNode {
  return ForkNode{.then = Edges()};
}
template <>
auto Reader::Read<RepeatStartNode>() -> RepeatStartNode {
  const auto slot = Named<CountSlotId>();
  return RepeatStartNode{.slot = slot, .then = Edges()};
}
template <>
auto Reader::Read<RepeatEndNode>() -> RepeatEndNode {
  const auto slot = Named<CountSlotId>();
  const std::uint32_t min = Index();
  const std::uint32_t max = Index();
  std::vector<SequenceEdge> leave = Edges();
  return RepeatEndNode{
      .slot = slot,
      .min = min,
      .max = max,
      .leave = std::move(leave),
      .again = Edges()};
}
template <>
auto Reader::Read<ActionNode>() -> ActionNode {
  const auto action = Named<ActionId>();
  return ActionNode{.action = action, .then = Edges()};
}
template <>
auto Reader::Read<MatchNode>() -> MatchNode {
  return MatchNode{};
}
template <>
auto Reader::Read<IntersectNode>() -> IntersectNode {
  const auto left = Named<SequenceNodeId>();
  const auto right = Named<SequenceNodeId>();
  const std::optional<ActionId> join = Maybe<ActionId>();
  return IntersectNode{
      .left = left, .right = right, .join = join, .then = Edges()};
}
template <>
auto Reader::Read<AndNode>() -> AndNode {
  const auto left = Named<SequenceNodeId>();
  const auto right = Named<SequenceNodeId>();
  const std::optional<ActionId> join = Maybe<ActionId>();
  const bool left_matches_empty = Flag();
  const bool right_matches_empty = Flag();
  return AndNode{
      .left = left,
      .right = right,
      .join = join,
      .left_matches_empty = left_matches_empty,
      .right_matches_empty = right_matches_empty,
      .then = Edges()};
}
template <>
auto Reader::Read<FirstMatchNode>() -> FirstMatchNode {
  const auto operand = Named<SequenceNodeId>();
  return FirstMatchNode{.operand = operand, .then = Edges()};
}
template <>
auto Reader::Read<SequenceProperty>() -> SequenceProperty {
  const auto start = Named<SequenceNodeId>();
  return SequenceProperty{.start = start, .strong = Flag()};
}
template <>
auto Reader::Read<NotProperty>() -> NotProperty {
  return NotProperty{.operand = Named<PropertyNodeId>()};
}
template <>
auto Reader::Read<ConnectiveProperty>() -> ConnectiveProperty {
  const Connective connective = ReadConnective(*this);
  const auto lhs = Named<PropertyNodeId>();
  return ConnectiveProperty{
      .connective = connective, .lhs = lhs, .rhs = Named<PropertyNodeId>()};
}
template <>
auto Reader::Read<ImplicationProperty>() -> ImplicationProperty {
  const auto antecedent = Named<SequenceNodeId>();
  return ImplicationProperty{
      .antecedent = antecedent, .consequent = Named<PropertyNodeId>()};
}
template <>
auto Reader::Read<NextTimeProperty>() -> NextTimeProperty {
  const auto clock = Named<ClockId>();
  const auto operand = Named<PropertyNodeId>();
  const std::uint32_t count = Index();
  return NextTimeProperty{
      .clock = clock, .operand = operand, .count = count, .strong = Flag()};
}
template <>
auto Reader::Read<RangeProperty>() -> RangeProperty {
  const auto clock = Named<ClockId>();
  const Quantifier quantifier = ReadQuantifier(*this);
  const auto operand = Named<PropertyNodeId>();
  const std::uint32_t min = Index();
  const std::uint32_t max = Index();
  return RangeProperty{
      .clock = clock,
      .quantifier = quantifier,
      .operand = operand,
      .min = min,
      .max = max,
      .strong = Flag()};
}
template <>
auto Reader::Read<UntilProperty>() -> UntilProperty {
  const auto clock = Named<ClockId>();
  const auto lhs = Named<PropertyNodeId>();
  const auto rhs = Named<PropertyNodeId>();
  const bool strong = Flag();
  return UntilProperty{
      .clock = clock,
      .lhs = lhs,
      .rhs = rhs,
      .strong = strong,
      .nonvacuous_by_lhs = Flag()};
}
template <>
auto Reader::Read<AbortProperty>() -> AbortProperty {
  const std::optional<ClockId> clock = Maybe<ClockId>();
  const auto condition = Named<ConditionId>();
  const auto operand = Named<PropertyNodeId>();
  return AbortProperty{
      .clock = clock,
      .condition = condition,
      .operand = operand,
      .accept = Flag()};
}
template <>
auto Reader::Read<IfProperty>() -> IfProperty {
  const auto condition = Named<ConditionId>();
  const auto then = Named<PropertyNodeId>();
  return IfProperty{
      .condition = condition,
      .then = then,
      .otherwise = Maybe<PropertyNodeId>()};
}
template <>
auto Reader::Read<ActionProperty>() -> ActionProperty {
  const auto action = Named<ActionId>();
  return ActionProperty{.action = action, .operand = Named<PropertyNodeId>()};
}

// A node of the variant `Node` whose alternative `Write` numbered `index`, by
// the alternative's place in the variant, tried from `kIndex` on.
template <typename Node, std::size_t kIndex = 0>
auto ReadAlternative(Reader& in, std::uint32_t index) -> Node {
  if constexpr (kIndex == std::variant_size_v<Node>) {
    throw InternalError("DecodePropertyProgram: a node of no kind there is");
  } else {
    if (index == kIndex) {
      return in.Read<std::variant_alternative_t<kIndex, Node>>();
    }
    return ReadAlternative<Node, kIndex + 1>(in, index);
  }
}

template <typename Node>
auto ReadNode(Reader& in) -> Node {
  const std::uint32_t index = in.Index();
  return ReadAlternative<Node>(in, index);
}

// Whether every match of the sequence a thread entering `node` follows ends at
// the tick it enters. The recursion ends, since a cycle among the program's
// nodes goes through a tick's advance (LRM 16.12.17), where this answers no
// before going on.
auto MatchesWhereEntered(const PropertyProgram& program, SequenceNodeId node)
    -> bool {
  const auto all_now = [&](const std::vector<SequenceEdge>& edges) {
    return std::ranges::all_of(edges, [&](const SequenceEdge& edge) {
      return !edge.next_step && MatchesWhereEntered(program, edge.to);
    });
  };
  return std::visit(
      Overloaded{
          [&](const TestNode& test) { return all_now(test.then); },
          [&](const ForkNode& fork) { return all_now(fork.then); },
          [](const MatchNode&) { return true; },
          [&](const IntersectNode& intersect) {
            return !intersect.join.has_value() &&
                   MatchesWhereEntered(program, intersect.left) &&
                   MatchesWhereEntered(program, intersect.right) &&
                   all_now(intersect.then);
          },
          [&](const AndNode& both) {
            return !both.join.has_value() &&
                   MatchesWhereEntered(program, both.left) &&
                   MatchesWhereEntered(program, both.right) &&
                   all_now(both.then);
          },
          [&](const FirstMatchNode& first) {
            return MatchesWhereEntered(program, first.operand) &&
                   all_now(first.then);
          },
          [](const DelayNode&) { return false; },
          [](const CountNode&) { return false; },
          [](const RepeatStartNode&) { return false; },
          [](const RepeatEndNode&) { return false; },
          [](const ActionNode&) { return false; }},
      program.sequences.at(node.value));
}

// The ticks from `min` to `max` after a thread takes `edges` at which it reads
// one Boolean, where every way on is only waiting -- delays, forks and steps
// to the next tick -- and then a read of that Boolean ending the sequence. The
// windows of the ways are one window where they overlap or abut, which is how
// `##[0:3] b` comes to the read of `b` now or by a delay of one to three.
struct DelayedTest {
  std::uint32_t min = 0;
  std::uint32_t max = 0;
  ConditionId condition;
};

auto DelayedTestFrom(
    const PropertyProgram& program, const std::vector<SequenceEdge>& edges)
    -> std::optional<DelayedTest> {
  // A way's window, its upper end absent where nothing bounds it.
  struct Way {
    std::uint64_t min = 0;
    std::optional<std::uint64_t> max;
  };
  const auto bound = [](std::uint32_t max) -> std::optional<std::uint64_t> {
    if (max == kUnbounded) return std::nullopt;
    return max;
  };
  const auto later = [](Way way, std::uint64_t min,
                        std::optional<std::uint64_t> max) {
    return Way{
        .min = way.min + min,
        .max = way.max.has_value() && max.has_value()
                   ? std::optional(*way.max + *max)
                   : std::nullopt};
  };
  std::vector<Way> ways;
  std::optional<ConditionId> condition;
  bool waits_only = true;
  const auto walk = [&](const auto& self, const std::vector<SequenceEdge>& from,
                        Way way) -> void {
    for (const SequenceEdge& edge : from) {
      const Way taken = edge.next_step ? later(way, 1, 1) : way;
      std::visit(
          Overloaded{
              [&](const TestNode& test) {
                waits_only =
                    waits_only && test.then.size() == 1 &&
                    !test.then.front().next_step &&
                    std::holds_alternative<MatchNode>(
                        program.sequences.at(test.then.front().to.value)) &&
                    condition.value_or(test.condition) == test.condition;
                condition = test.condition;
                ways.push_back(taken);
              },
              [&](const DelayNode& delay) {
                self(
                    self, delay.then,
                    later(taken, delay.min, bound(delay.max)));
              },
              [&](const ForkNode& fork) { self(self, fork.then, taken); },
              [&](const CountNode&) { waits_only = false; },
              [&](const RepeatStartNode&) { waits_only = false; },
              [&](const RepeatEndNode&) { waits_only = false; },
              [&](const ActionNode&) { waits_only = false; },
              [&](const MatchNode&) { waits_only = false; },
              [&](const IntersectNode&) { waits_only = false; },
              [&](const AndNode&) { waits_only = false; },
              [&](const FirstMatchNode&) { waits_only = false; }},
          program.sequences.at(edge.to.value));
    }
  };
  walk(walk, edges, Way{.min = 0, .max = 0});
  if (!waits_only || ways.empty()) return std::nullopt;
  std::ranges::sort(ways, {}, &Way::min);
  Way merged = ways.front();
  for (const Way& way : ways) {
    if (merged.max.has_value() && way.min > *merged.max + 1) {
      return std::nullopt;
    }
    merged.max = merged.max.has_value() && way.max.has_value()
                     ? std::optional(std::max(*merged.max, *way.max))
                     : std::nullopt;
  }
  // A window past what a program's bound can state is not one.
  if (merged.min >= kUnbounded || merged.max.value_or(0) >= kUnbounded) {
    return std::nullopt;
  }
  return DelayedTest{
      .min = static_cast<std::uint32_t>(merged.min),
      .max = static_cast<std::uint32_t>(merged.max.value_or(kUnbounded)),
      .condition = *condition};
}

// Whether every instance of the property `node` starting at a tick has its
// answer there.
auto SettlesWhereStarted(const PropertyProgram& program, PropertyNodeId node)
    -> bool {
  return std::visit(
      Overloaded{
          [&](const SequenceProperty& sequence) {
            return MatchesWhereEntered(program, sequence.start);
          },
          [&](const NotProperty& negated) {
            return SettlesWhereStarted(program, negated.operand);
          },
          [&](const ConnectiveProperty& connective) {
            return SettlesWhereStarted(program, connective.lhs) &&
                   SettlesWhereStarted(program, connective.rhs);
          },
          [&](const ImplicationProperty& implication) {
            return MatchesWhereEntered(program, implication.antecedent) &&
                   SettlesWhereStarted(program, implication.consequent);
          },
          [&](const IfProperty& selection) {
            return SettlesWhereStarted(program, selection.then) &&
                   (!selection.otherwise.has_value() ||
                    SettlesWhereStarted(program, *selection.otherwise));
          },
          [](const NextTimeProperty&) { return false; },
          [](const RangeProperty&) { return false; },
          [](const UntilProperty&) { return false; },
          [](const AbortProperty&) { return false; },
          [](const ActionProperty&) { return false; }},
      program.properties.at(node.value));
}

}  // namespace

auto SuccessorsOf(const SequenceNode& node) -> std::vector<SequenceEdge> {
  return std::visit(
      Overloaded{
          [](const TestNode& test) { return test.then; },
          [](const DelayNode& delay) { return delay.then; },
          [](const CountNode& count) { return count.then; },
          [](const ForkNode& fork) { return fork.then; },
          [](const RepeatStartNode& start) { return start.then; },
          [](const RepeatEndNode& end) {
            std::vector<SequenceEdge> both = end.leave;
            both.insert(both.end(), end.again.begin(), end.again.end());
            return both;
          },
          [](const ActionNode& action) { return action.then; },
          [](const MatchNode&) { return std::vector<SequenceEdge>{}; },
          [](const IntersectNode& intersect) { return intersect.then; },
          [](const AndNode& both) { return both.then; },
          [](const FirstMatchNode& first) { return first.then; }},
      node);
}

auto IsOneTickProperty(const PropertyProgram& program) -> bool {
  return program.clock_count == 1 && !program.has_context &&
         SettlesWhereStarted(program, program.root);
}

auto ObligationOf(const PropertyProgram& program) -> std::optional<Obligation> {
  if (program.clock_count != 1 || program.has_context ||
      !program.shared_disable) {
    return std::nullopt;
  }
  // A window reaching past the tick an attempt begins, on a target every
  // attempt reads alike, after `trigger`, where there is one, which every
  // attempt reads alike too.
  const auto obligation = [&](std::optional<ConditionId> trigger,
                              std::optional<DelayedTest> window, bool implied,
                              std::uint32_t antecedent_ends,
                              bool strong) -> std::optional<Obligation> {
    if (!window.has_value() || window->max == 0 ||
        (trigger.has_value() &&
         !program.shared_conditions.at(trigger->value)) ||
        !program.shared_conditions.at(window->condition.value)) {
      return std::nullopt;
    }
    return Obligation{
        .trigger = trigger,
        .target = window->condition,
        .min = window->min,
        .max = window->max,
        .implied = implied,
        .antecedent_ends = antecedent_ends,
        .strong = strong};
  };
  const auto test_at = [&](SequenceNodeId node) {
    return std::get_if<TestNode>(&program.sequences.at(node.value));
  };
  const PropertyNode& root = program.properties.at(program.root.value);
  // A sequence standing as a property: `trigger ##[m:n] target`, or with no
  // trigger, `##[m:n] target`, its window measured from the tick the attempt
  // begins (LRM 16.7).
  if (const auto* sequence = std::get_if<SequenceProperty>(&root)) {
    if (const TestNode* trigger = test_at(sequence->start)) {
      return obligation(
          trigger->condition, DelayedTestFrom(program, trigger->then), false, 0,
          sequence->strong);
    }
    return obligation(
        std::nullopt,
        DelayedTestFrom(program, {SequenceEdge{.to = sequence->start}}), false,
        0, sequence->strong);
  }
  // A trigger implying `##[m:n] target`, its window measured from where the
  // trigger's match ends -- the tick after for `|=>`.
  if (const auto* implication = std::get_if<ImplicationProperty>(&root)) {
    const auto* consequent = std::get_if<SequenceProperty>(
        &program.properties.at(implication->consequent.value));
    const TestNode* trigger = test_at(implication->antecedent);
    if (consequent == nullptr || trigger == nullptr ||
        trigger->then.size() != 1 ||
        !std::holds_alternative<MatchNode>(
            program.sequences.at(trigger->then.front().to.value))) {
      return std::nullopt;
    }
    const bool match_next_tick = trigger->then.front().next_step;
    return obligation(
        trigger->condition,
        DelayedTestFrom(
            program,
            {SequenceEdge{
                .to = consequent->start, .next_step = match_next_tick}}),
        true, match_next_tick ? 1U : 0U, consequent->strong);
  }
  return std::nullopt;
}

auto EncodePropertyProgram(const PropertyProgram& program)
    -> std::vector<std::int64_t> {
  if (program.live_locals.size() != program.sequences.size()) {
    throw InternalError(
        "EncodePropertyProgram: a sequence node with no set of live local "
        "variables, or a set for no node");
  }
  Writer out;
  out.Named(program.root);
  out.Index(program.clock_count);
  out.Index(program.count_slots);
  out.Flag(program.has_context);
  out.Number(static_cast<std::int64_t>(program.shared_conditions.size()));
  for (const bool shared : program.shared_conditions) out.Flag(shared);
  out.Flag(program.shared_disable);
  out.Number(static_cast<std::int64_t>(program.sequences.size()));
  for (const SequenceNode& node : program.sequences) Write(out, node);
  for (const std::optional<LiveLocalsId>& live : program.live_locals) {
    out.Maybe(live);
  }
  out.Number(static_cast<std::int64_t>(program.properties.size()));
  for (const PropertyNode& node : program.properties) Write(out, node);
  return out.Take();
}

auto DecodePropertyProgram(std::span<const std::int64_t> encoded)
    -> PropertyProgram {
  Reader in(encoded);
  PropertyProgram program;
  program.root = in.Named<PropertyNodeId>();
  program.clock_count = in.Index();
  program.count_slots = in.Index();
  program.has_context = in.Flag();
  const std::uint32_t conditions = in.Index();
  program.shared_conditions.reserve(conditions);
  for (std::uint32_t i = 0; i < conditions; ++i) {
    program.shared_conditions.push_back(in.Flag());
  }
  program.shared_disable = in.Flag();
  const std::uint32_t sequences = in.Index();
  program.sequences.reserve(sequences);
  for (std::uint32_t i = 0; i < sequences; ++i) {
    program.sequences.push_back(ReadNode<SequenceNode>(in));
  }
  program.live_locals.reserve(sequences);
  for (std::uint32_t i = 0; i < sequences; ++i) {
    program.live_locals.push_back(in.Maybe<LiveLocalsId>());
  }
  const std::uint32_t properties = in.Index();
  program.properties.reserve(properties);
  for (std::uint32_t i = 0; i < properties; ++i) {
    program.properties.push_back(ReadNode<PropertyNode>(in));
  }
  if (!in.AtEnd() || program.root.value >= program.properties.size()) {
    throw InternalError(
        "DecodePropertyProgram: the program states more than a program, or "
        "names a property it does not hold");
  }
  return program;
}

}  // namespace lyra::support
