#include "lyra/lowering/hir_to_mir/property_compiler.hpp"

#include <algorithm>
#include <cstdint>
#include <functional>
#include <iterator>
#include <map>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/operand_walk.hpp"
#include "lyra/support/property_program.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::ActionId;
using support::ConditionId;
using support::kUnbounded;
using support::PropertyNodeId;
using support::SequenceEdge;
using support::SequenceNodeId;
using Edges = std::vector<SequenceEdge>;

auto Now(SequenceNodeId to) -> SequenceEdge {
  return SequenceEdge{.to = to, .next_tick = false};
}

auto Append(Edges& edges, const Edges& more) -> void {
  std::ranges::copy(more, std::back_inserter(edges));
}

// The upper bound of a window, which `$` leaves unbounded.
auto BoundOf(const hir::TickRange& range) -> std::uint32_t {
  return range.max.value_or(kUnbounded);
}

// `bound` ticks fewer, where `bound` is the upper bound of a window.
auto Fewer(std::uint32_t bound, std::uint32_t ticks) -> std::uint32_t {
  return bound == kUnbounded ? kUnbounded : bound - ticks;
}

auto IsStrong(hir::Strength strength) -> bool {
  switch (strength) {
    case hir::Strength::kWeak:
      return false;
    case hir::Strength::kStrong:
      return true;
  }
  throw InternalError("CompileProperty: unknown strength");
}

auto QuantifierOf(hir::PropertyRangeOperator op) -> support::Quantifier {
  switch (op) {
    case hir::PropertyRangeOperator::kAlways:
      return support::Quantifier::kEvery;
    case hir::PropertyRangeOperator::kEventually:
      return support::Quantifier::kSome;
  }
  throw InternalError("CompileProperty: unknown range operator");
}

// What entering a sequence at a tick does: the edges a thread entering it
// takes there, and whether the sequence admits an empty match, which ends
// before the tick it is entered at and so has no edge (LRM 16.9.2.1). The
// operator holding the sequence reads that and applies the rules an empty
// match follows where it stands.
struct Entry {
  Edges edges;
  bool empty = false;
};

using Locals = std::set<hir::ProceduralVarId>;

// What one condition reads: the local variables, and whether it reads a value
// the attempt saved.
struct Reading {
  Locals locals;
  bool saved = false;
};

// What one action reads of the local variables, one it writes part of
// included, and what it sets whole.
struct LocalUse {
  Locals reads;
  Locals sets;
};

// What the conditions and actions of a property read and set of its local
// variables, those `locals` holds. Each stands inside every instance whose
// variables it names, so they are declared by the time it is compiled.
class LocalUses {
 public:
  LocalUses(
      const hir::ProceduralBody& body, const Locals& locals,
      std::span<const hir::ExprId> saved)
      : body_(&body), locals_(&locals), saved_(saved) {
  }

  [[nodiscard]] auto Of(const PropertyCondition& condition) const -> Reading {
    Reading reading;
    std::visit(
        Overloaded{
            [&](const BooleanCondition& boolean) {
              Read(boolean.expr, reading);
            },
            [&](const CaseItemCondition& item) {
              Read(item.subject, reading);
              for (const hir::ExprId label : item.labels) Read(label, reading);
            }},
        condition);
    return reading;
  }

  [[nodiscard]] auto Of(const PropertyAction& action) const -> LocalUse {
    return std::visit(
        Overloaded{
            [&](const BindsArguments& bound) { return Binding(bound); },
            [&](const RunsItems& items) { return Running(items); },
            // The join reads each variable of the right operand's context and
            // sets it in the left one's.
            [](const JoinsLocals& join) {
              const Locals joined(join.locals.begin(), join.locals.end());
              return LocalUse{.reads = joined, .sets = joined};
            }},
        action);
  }

 private:
  // Adds to `reading` each local variable `expr` reads where it stands.
  void Read(hir::ExprId expr, Reading& reading) const {
    const std::function<bool(hir::ExprId)> visit = [&](hir::ExprId id) {
      if (std::ranges::contains(saved_, id)) {
        reading.saved = true;
        return false;
      }
      const std::optional<hir::ProceduralVarId> var =
          ProceduralVarRead(body_->exprs.Get(id));
      if (var.has_value() && locals_->contains(*var)) {
        reading.locals.insert(*var);
      }
      return true;
    };
    const OperandWalk walk{.body = body_, .visit = &visit};
    walk(expr);
  }

  // Every actual is read before any formal is set (LRM 16.10).
  [[nodiscard]] auto Binding(const BindsArguments& bound) const -> LocalUse {
    Reading reading;
    LocalUse use;
    for (const hir::LocalArgument& argument : bound.arguments) {
      Read(argument.actual, reading);
      use.sets.insert(argument.formal);
    }
    use.reads = std::move(reading.locals);
    return use;
  }

  // An item assigning a whole local variable reads only its right side; any
  // other reads all it names, the variable it writes part of included.
  [[nodiscard]] auto Running(const RunsItems& items) const -> LocalUse {
    Reading reading;
    LocalUse use;
    for (const hir::MatchItem& item : items.items) {
      const std::optional<hir::ProceduralVarId> whole =
          WholeLocalAssigned(item.expr);
      if (!whole.has_value()) {
        Read(item.expr, reading);
        continue;
      }
      Read(
          std::get<hir::AssignExpr>(body_->exprs.Get(item.expr).data).rhs,
          reading);
      use.sets.insert(*whole);
    }
    use.reads = std::move(reading.locals);
    return use;
  }

  // The local variable `item` sets whole, where it is a plain assignment to
  // one.
  [[nodiscard]] auto WholeLocalAssigned(hir::ExprId item) const
      -> std::optional<hir::ProceduralVarId> {
    const auto* assign =
        std::get_if<hir::AssignExpr>(&body_->exprs.Get(item).data);
    if (assign == nullptr || assign->compound.has_value()) return std::nullopt;
    const hir::Place place = hir::PlaceOf(body_->exprs, assign->lhs);
    if (!place.projections.empty()) return std::nullopt;
    const std::optional<hir::ProceduralVarId> var =
        ProceduralVarRead(body_->exprs.Get(place.base));
    if (!var.has_value() || !locals_->contains(*var)) return std::nullopt;
    return var;
  }

  const hir::ProceduralBody* body_;
  const Locals* locals_;
  std::span<const hir::ExprId> saved_;
};

class Compiler {
 public:
  Compiler(const hir::ProceduralBody& body, std::span<const hir::ExprId> saved)
      : body_(&body), uses_(body, declared_locals_, saved) {
  }

  // The program lays its nodes out in the order their identities were handed
  // out, which is what each identity names in it.
  auto Compile(const hir::PropertySpec& spec) -> CompiledProperty {
    compiled_.program.shared_disable =
        !spec.disable.has_value() ||
        !uses_.Of(BooleanCondition{.expr = spec.disable->condition}).saved;
    compiled_.program.root = Property(spec.body);
    while (!stands_for_.empty()) Resolve(stands_for_.begin()->first);
    for (const SequenceNodeId node : sequences_.Ids()) {
      compiled_.program.sequences.push_back(sequences_.Get(node));
    }
    for (const PropertyNodeId node : properties_.Ids()) {
      compiled_.program.properties.push_back(properties_.Get(node));
    }
    return std::move(compiled_);
  }

 private:
  auto AddSequence(support::SequenceNode node) -> SequenceNodeId {
    return sequences_.Add(std::move(node));
  }
  auto AddProperty(support::PropertyNode node) -> PropertyNodeId {
    return properties_.Add(std::move(node));
  }
  // A condition reading nothing an attempt holds of its own -- no value it
  // saved and no local variable -- is one every attempt reads alike.
  auto AddCondition(PropertyCondition condition) -> ConditionId {
    const Reading reading = uses_.Of(condition);
    compiled_.program.shared_conditions.push_back(
        !reading.saved && reading.locals.empty());
    return compiled_.conditions.Add(
        CompiledCondition{
            .test = std::move(condition),
            .reads = {reading.locals.begin(), reading.locals.end()}});
  }
  auto AddAction(PropertyAction action) -> ActionId {
    const LocalUse use = uses_.Of(action);
    return compiled_.actions.Add(
        CompiledAction{
            .run = std::move(action),
            .reads = {use.reads.begin(), use.reads.end()},
            .sets = {use.sets.begin(), use.sets.end()}});
  }

  // The local variables an instance declares join every context.
  auto DeclareLocals(const std::vector<hir::ProceduralVarId>& locals) -> void {
    for (const hir::ProceduralVarId local : locals) {
      if (declared_locals_.insert(local).second) {
        compiled_.locals.push_back(local);
      }
    }
    compiled_.program.has_context = !compiled_.locals.empty();
  }

  // The local variable an item assigns, where it assigns one: the variable the
  // place it writes begins from.
  [[nodiscard]] auto AssignedLocal(hir::ExprId item) const
      -> std::optional<hir::ProceduralVarId> {
    const base::Arena<hir::Expr, hir::ExprId>& exprs = body_->exprs;
    const auto* assign = std::get_if<hir::AssignExpr>(&exprs.Get(item).data);
    const auto* step = std::get_if<hir::IncDecExpr>(&exprs.Get(item).data);
    if (assign == nullptr && step == nullptr) return std::nullopt;
    const hir::Place place =
        hir::PlaceOf(exprs, assign != nullptr ? assign->lhs : step->target);
    return ProceduralVarRead(exprs.Get(place.base));
  }

  // What a thread matching `right` as the right operand of an `intersect` or
  // an `and` brings to the thread going on: the local variables it assigns.
  auto JoinOf(hir::SequenceExprId right) -> std::optional<ActionId> {
    std::vector<hir::ProceduralVarId> assigned;
    hir::ForEachSequenceOperand(
        *body_->Trees().properties, right, [&](hir::ExprId operand) {
          const std::optional<hir::ProceduralVarId> local =
              AssignedLocal(operand);
          if (local.has_value() && !std::ranges::contains(assigned, *local)) {
            assigned.push_back(*local);
          }
        });
    if (assigned.empty()) return std::nullopt;
    return AddAction(JoinsLocals{.locals = std::move(assigned)});
  }

  // `then`, taken once `action` has run on the thread's context.
  auto AfterAction(std::optional<PropertyAction> action, const Edges& then)
      -> Edges {
    if (!action.has_value()) return then;
    return {Now(AddSequence(
        support::ActionNode{
            .action = AddAction(*std::move(action)), .then = then}))};
  }

  // The property `operand`, evaluated once `action` has run on the context it
  // is evaluated on.
  auto AfterAction(std::optional<PropertyAction> action, PropertyNodeId operand)
      -> PropertyNodeId {
    if (!action.has_value()) return operand;
    return AddProperty(
        support::ActionProperty{
            .action = AddAction(*std::move(action)), .operand = operand});
  }

  static auto ArgumentsAction(const std::vector<hir::LocalArgument>& arguments)
      -> std::optional<PropertyAction> {
    if (arguments.empty()) return std::nullopt;
    return BindsArguments{.arguments = arguments};
  }

  static auto ItemsAction(const std::vector<hir::MatchItem>& items)
      -> std::optional<PropertyAction> {
    if (items.empty()) return std::nullopt;
    return RunsItems{.items = items};
  }

  // Declaration assignments, each run as the match item `(1, v = e)` it is
  // rewritten to (LRM F.4.3). A task call is never one (LRM 13.3), so none
  // stops.
  static auto AssignmentsAction(const std::vector<hir::ExprId>& assignments)
      -> std::optional<PropertyAction> {
    std::vector<hir::MatchItem> items;
    items.reserve(assignments.size());
    for (const hir::ExprId assignment : assignments) {
      items.push_back(hir::MatchItem{.expr = assignment, .can_stop = false});
    }
    return ItemsAction(items);
  }

  // Where a thread that has matched goes: the sequence it follows has
  // matched at that tick. Each is a node of its own, so which local variables
  // a later read sees from there is the one operator's taking the match.
  auto Match() -> Edges {
    return {Now(AddSequence(support::MatchNode{}))};
  }

  // `edges` taken from `lo` to `hi` ticks after the tick a thread arrives.
  auto Wait(Edges edges, std::uint32_t lo, std::uint32_t hi) -> Edges {
    if (edges.empty() || (lo == 0 && hi == 0)) return edges;
    if (lo == 1 && hi == 1 &&
        std::ranges::none_of(
            edges, [](const SequenceEdge& edge) { return edge.next_tick; })) {
      for (SequenceEdge& edge : edges) edge.next_tick = true;
      return edges;
    }
    return {Now(AddSequence(
        support::DelayNode{.min = lo, .max = hi, .then = std::move(edges)}))};
  }

  // A node a thread entering the sequence starts at.
  auto StartOf(Edges edges) -> SequenceNodeId {
    if (edges.size() == 1 && !edges.front().next_tick) {
      return edges.front().to;
    }
    return AddSequence(support::ForkNode{.then = std::move(edges)});
  }

  // A count of a Boolean's matches, one node whatever the bounds.
  auto Counted(
      support::CountKind kind, hir::ExprId condition, std::uint32_t min,
      std::uint32_t max, const Edges& then, bool empty) -> Entry {
    return Entry{
        .edges = {Now(AddSequence(
            support::CountNode{
                .kind = kind,
                .condition = AddCondition(BooleanCondition{.expr = condition}),
                .min = min,
                .max = max,
                .then = then}))},
        .empty = empty};
  }

  // The sequence `id`, a thread leaving through `then` at the tick each
  // nonempty match of it ends.
  auto Sequence(hir::SequenceExprId id, const Edges& then) -> Entry {
    const hir::SequenceExpr& expr = body_->sequence_exprs.Get(id);
    const diag::FailureContext at(expr.span);
    return std::visit(
        Overloaded{
            [&](const hir::SequenceBoolean& boolean) {
              return Entry{
                  .edges = {Now(AddSequence(
                      support::TestNode{
                          .condition = AddCondition(
                              BooleanCondition{.expr = boolean.condition}),
                          .then = then}))},
                  .empty = false};
            },
            [&](const hir::SequenceDelay& delay) {
              return Concatenation(
                  delay.head, delay.delay.min, BoundOf(delay.delay), delay.tail,
                  then);
            },
            [&](const hir::SequenceRepetition& repetition) {
              return Repetition(
                  repetition.body, repetition.count.min,
                  BoundOf(repetition.count), then);
            },
            [&](const hir::SequenceBooleanRepetition& repetition) {
              return BooleanRepetition(repetition, then);
            },
            [&](const hir::SequenceBinary& binary) {
              return Binary(binary, then);
            },
            // `b throughout s` is `(b[*0:$]) intersect s` (Annex F.3.4.2.4).
            [&](const hir::SequenceThroughout& throughout) {
              return Intersect(
                  Counted(
                      support::CountKind::kConsecutive, throughout.condition, 1,
                      kUnbounded, Match(), true),
                  Sequence(throughout.sequence, Match()),
                  JoinOf(throughout.sequence), then);
            },
            [&](const hir::SequenceFirstMatch& first) {
              return FirstMatch(first.sequence, then);
            },
            // The front end refuses items attached to a sequence admitting an
            // empty match (LRM 16.11), which would end without running them.
            [&](const hir::SequenceMatchItems& attached) {
              Entry entry = Sequence(
                  attached.sequence,
                  AfterAction(ItemsAction(attached.items), then));
              if (entry.empty) {
                throw InternalError(
                    "CompileProperty: items attached to a sequence that "
                    "admits an empty match");
              }
              return entry;
            },
            // The instantiation is compiled where the instance stands, since
            // its nodes go on to what follows the instance. The formals and
            // then the declarations are set where a thread enters it, before
            // anything of its body is read (LRM 16.10), and the front end
            // refuses an `inout` or `output` formal of a sequence admitting
            // an empty match, which would end without handing it back (LRM
            // 16.8.2).
            [&](const hir::SequenceInstance& instance) {
              const hir::SequenceInstantiation& entered =
                  body_->sequence_instantiations.Get(instance.instantiation);
              DeclareLocals(entered.locals);
              Entry entry = Sequence(
                  entered.body,
                  AfterAction(AssignmentsAction(instance.outputs), then));
              if (entry.empty && !instance.outputs.empty()) {
                throw InternalError(
                    "CompileProperty: a formal handed back from a sequence "
                    "that admits an empty match");
              }
              entry.edges = AfterAction(
                  ArgumentsAction(instance.arguments),
                  AfterAction(
                      AssignmentsAction(entered.initializers), entry.edges));
              return entry;
            }},
        expr.data);
  }

  // `head ##[min:max] tail` (LRM 16.7): the tail starts from `min` to `max`
  // ticks after the head's match ends, `##0` at that same tick. An empty match
  // of either operand follows LRM 16.9.2.1: `empty ##0 s` and `s ##0 empty`
  // never match, `empty ##n s` is `##(n-1) s`, and `s ##n empty` is
  // `s ##(n-1) 1`. With no head, `##[min:max] tail` is `1[*min:max] ##1 tail`
  // (Annex F.3.4.2.2): the delay counts from the tick the sequence is entered
  // at, as though a head had matched there, and it matches empty where `min`
  // is 0 and the tail does.
  auto Concatenation(
      std::optional<hir::SequenceExprId> head, std::uint32_t min,
      std::uint32_t max, hir::SequenceExprId tail, const Edges& then) -> Entry {
    const Entry tail_entry = Sequence(tail, then);
    const std::uint32_t at_least_one = std::max(min, 1U);
    Edges after_head;
    if (min == 0) Append(after_head, tail_entry.edges);
    if (max >= 1) {
      Append(after_head, Wait(tail_entry.edges, at_least_one, max));
      if (tail_entry.empty) {
        Append(after_head, Wait(then, at_least_one - 1, Fewer(max, 1)));
      }
    }
    if (!head.has_value()) {
      return Entry{
          .edges = std::move(after_head),
          .empty = min == 0 && tail_entry.empty};
    }
    const Entry head_entry = Sequence(*head, after_head);
    Edges edges = head_entry.edges;
    if (head_entry.empty && max >= 1) {
      Append(edges, Wait(tail_entry.edges, at_least_one - 1, Fewer(max, 1)));
      if (tail_entry.empty && max >= 2) {
        Append(edges, Wait(then, std::max(min, 2U) - 2, Fewer(max, 2)));
      }
    }
    return Entry{.edges = std::move(edges), .empty = false};
  }

  // `body[*min:max]` (LRM 16.9.2): iterations end to start a tick apart. A
  // Boolean's count is one node whatever the bounds; a longer operand keeps
  // its count in a slot of its own. An operand that admits an empty match
  // repeats as its nonempty matches do, since an empty iteration beside a
  // nonempty one adds no tick (LRM 16.9.2.1), and the repetition admits an
  // empty match only where fewer than two iterations may be all there is.
  auto Repetition(
      hir::SequenceExprId operand, std::uint32_t min, std::uint32_t max,
      const Edges& then) -> Entry {
    if (max == 0) return Entry{.edges = {}, .empty = true};
    if (min == 1 && max == 1) return Sequence(operand, then);
    const hir::SequenceExpr& expr = body_->sequence_exprs.Get(operand);
    if (const auto* boolean = std::get_if<hir::SequenceBoolean>(&expr.data)) {
      return Counted(
          support::CountKind::kConsecutive, boolean->condition,
          std::max(min, 1U), max, then, min == 0);
    }
    const support::CountSlotId slot{.value = compiled_.program.count_slots++};
    const SequenceNodeId end = sequences_.Declare();
    const Entry iteration = Sequence(operand, {Now(end)});
    sequences_.Define(
        end, support::RepeatEndNode{
                 .slot = slot,
                 .min = iteration.empty ? 1 : std::max(min, 1U),
                 .max = max,
                 .leave = then,
                 .again = Wait(iteration.edges, 1, 1)});
    const SequenceNodeId start = AddSequence(
        support::RepeatStartNode{.slot = slot, .then = iteration.edges});
    return Entry{
        .edges = {Now(start)}, .empty = iteration.empty ? min <= 1 : min == 0};
  }

  // `b[->m:n]` and `b[=m:n]` (LRM 16.9.2). `b[->0]` is the empty match alone,
  // and `b[=0:n]` admits it, since it is `b[->0:n] ##1 !b[*0:$]`.
  auto BooleanRepetition(
      const hir::SequenceBooleanRepetition& repetition, const Edges& then)
      -> Entry {
    const std::uint32_t min = repetition.count.min;
    const std::uint32_t max = BoundOf(repetition.count);
    switch (repetition.kind) {
      case hir::BooleanRepetition::kGoto:
        if (max == 0) return Entry{.edges = {}, .empty = true};
        return Counted(
            support::CountKind::kGoto, repetition.condition, std::max(min, 1U),
            max, then, min == 0);
      case hir::BooleanRepetition::kNonconsecutive:
        return Counted(
            support::CountKind::kNonconsecutive, repetition.condition, min, max,
            then, min == 0);
    }
    throw InternalError("CompileProperty: unknown Boolean repetition");
  }

  // `s ##1 1[*0:$]`: a match of `s` at the tick it ends and at every tick
  // after, since `s ##1 empty` is `s ##0 1` (LRM 16.9.2.1); an empty match of
  // `s` leaves `1[*0:$]`, which matches at every tick from the one entered at.
  auto Extended(hir::SequenceExprId operand, const Edges& then) -> Entry {
    Edges continued = then;
    Append(continued, Wait(then, 1, kUnbounded));
    Entry entry = Sequence(operand, continued);
    if (entry.empty) Append(entry.edges, Wait(then, 0, kUnbounded));
    return entry;
  }

  // `s1 intersect s2` (LRM 16.9.6): both start where it is entered, each
  // ending at a match, and each pair of their matches at one tick is a match,
  // going on with what `join` brings from the right one. An empty match of one
  // pairs only with an empty match of the other.
  auto Intersect(
      const Entry& left, const Entry& right, std::optional<ActionId> join,
      const Edges& then) -> Entry {
    Entry entry{.edges = {}, .empty = left.empty && right.empty};
    if (!left.edges.empty() && !right.edges.empty()) {
      entry.edges = {Now(AddSequence(
          support::IntersectNode{
              .left = StartOf(left.edges),
              .right = StartOf(right.edges),
              .join = join,
              .then = then}))};
    }
    return entry;
  }

  // `s1 and s2` (LRM 16.9.5): both start where it is entered, and a match of
  // one waits for the other's, so each pair of their matches is a match ending
  // where the later one does, going on with what `join` brings from the right
  // one. An empty match of one stands matched from the start, pairing with
  // every match of the other, and with an empty one of the other is an empty
  // match. This is what Annex F.3.4.2.4's `((s1 ##1 1[*0:$]) intersect s2) or
  // (s1 intersect (s2 ##1 1[*0:$]))` matches, with each operand run once.
  auto Both(
      const Entry& left, const Entry& right, std::optional<ActionId> join,
      const Edges& then) -> Entry {
    Entry entry{.edges = {}, .empty = left.empty && right.empty};
    if (!left.edges.empty() || !right.edges.empty()) {
      entry.edges = {Now(AddSequence(
          support::AndNode{
              .left = StartOf(left.edges),
              .right = StartOf(right.edges),
              .join = join,
              .left_matches_empty = left.empty,
              .right_matches_empty = right.empty,
              .then = then}))};
    }
    return entry;
  }

  static auto Either(Entry first, const Entry& second) -> Entry {
    Append(first.edges, second.edges);
    first.empty = first.empty || second.empty;
    return first;
  }

  // The composition of two sequences started where it is entered (LRM 16.9.5,
  // 16.9.6, 16.9.7, 16.9.10), `within` through `intersect` as Annex F.3.4.2.4
  // defines it.
  auto Binary(const hir::SequenceBinary& binary, const Edges& then) -> Entry {
    switch (binary.op) {
      case hir::SequenceOperator::kIntersect:
        return Intersect(
            Sequence(binary.lhs, Match()), Sequence(binary.rhs, Match()),
            JoinOf(binary.rhs), then);
      case hir::SequenceOperator::kOr:
        return Either(Sequence(binary.lhs, then), Sequence(binary.rhs, then));
      case hir::SequenceOperator::kAnd:
        return Both(
            Sequence(binary.lhs, Match()), Sequence(binary.rhs, Match()),
            JoinOf(binary.rhs), then);
      // `(1[*0:$] ##1 s1 ##1 1[*0:$]) intersect s2`: the left operand is the
      // extended `s1` started at any tick from the one entered at.
      case hir::SequenceOperator::kWithin: {
        const Entry inner = Extended(binary.lhs, Match());
        return Intersect(
            Entry{.edges = Wait(inner.edges, 0, kUnbounded), .empty = false},
            Sequence(binary.rhs, Match()), JoinOf(binary.rhs), then);
      }
    }
    throw InternalError("CompileProperty: unknown sequence operator");
  }

  // `first_match(s)` (LRM 16.9.8). An empty match of `s` ends before any
  // other, so it is the only one.
  auto FirstMatch(hir::SequenceExprId operand, const Edges& then) -> Entry {
    const Entry entry = Sequence(operand, Match());
    if (entry.empty || entry.edges.empty()) {
      return Entry{.edges = {}, .empty = entry.empty};
    }
    return Entry{
        .edges = {Now(AddSequence(
            support::FirstMatchNode{
                .operand = StartOf(entry.edges), .then = then}))},
        .empty = false};
  }

  // The nonempty matches of `id`, as the node a thread entering it starts
  // at, each match ending at a match node. An empty match is no match of an
  // antecedent (LRM 16.12.7) and admits none where a sequence stands as a
  // property (LRM 16.12.2).
  auto Matches(hir::SequenceExprId id, bool one_tick_later) -> SequenceNodeId {
    if (!one_tick_later) return StartOf(Sequence(id, Match()).edges);
    // `s |=> p` is `(s ##1 1) |-> p` (Annex F.3.4.3.3).
    const Entry entry = Sequence(id, Wait(Match(), 1, 1));
    Edges edges = entry.edges;
    if (entry.empty) Append(edges, Match());
    return StartOf(std::move(edges));
  }

  // The node an instance enters the instantiation `id` at, past the setting of
  // its formals, which each instance entering it does with its own actuals:
  // the declaration assignments, run on the context it is evaluated on, then
  // the body, so each instance runs them on its own (LRM 16.10). The first
  // instance reaching it compiles it. An instance within its own body enters it
  // again (LRM 16.12.17), so its node is named before the body is compiled, and
  // stands for the body's outermost node, as a forward reference does for the
  // value it names. That node may be another instantiation's entry still being
  // compiled, where the body is an instance and the advance in time lies in
  // the one enclosing it, so what it stands for is taken once every body is.
  auto EntryOf(hir::PropertyInstantiationId id) -> PropertyNodeId {
    if (const auto found = entries_.find(id); found != entries_.end()) {
      return found->second;
    }
    const hir::PropertyInstantiation& entered =
        body_->property_instantiations.Get(id);
    DeclareLocals(entered.locals);
    const PropertyNodeId entry = properties_.Declare();
    entries_.emplace(id, entry);
    stands_for_.emplace(
        entry,
        AfterAction(
            AssignmentsAction(entered.initializers), Property(entered.body)));
    return entry;
  }

  // Gives `entry` the node it stands for, taking that node's own first where
  // it is an entry too. A chain of entries that comes back to `entry` has no
  // advance in time anywhere along it, which LRM 16.12.17 forbids.
  void Resolve(PropertyNodeId entry) {
    if (properties_.IsDefined(entry)) return;
    const auto found = stands_for_.find(entry);
    if (found == stands_for_.end()) {
      throw InternalError(
          "CompileProperty: property instantiations enter one another with no "
          "advance in time, which LRM 16.12.17 forbids");
    }
    const PropertyNodeId target = found->second;
    stands_for_.erase(found);
    Resolve(target);
    support::PropertyNode stood_for = properties_.Get(target);
    properties_.Define(entry, std::move(stood_for));
  }

  // The property `id` states.
  auto Property(hir::PropertyExprId id) -> PropertyNodeId {
    const hir::PropertyExpr& expr = body_->property_exprs.Get(id);
    const diag::FailureContext at(expr.span);
    return std::visit(
        Overloaded{
            [&](const hir::PropertySequence& sequence) {
              return AddProperty(
                  support::SequenceProperty{
                      .start = Matches(sequence.sequence, false),
                      .strong = IsStrong(sequence.strength)});
            },
            [&](const hir::PropertyImplication& implication) {
              return Implication(
                  implication.antecedent, implication.start,
                  Property(implication.consequent));
            },
            // `s #-# p` is `not (s |-> not p)` (Annex F.3.4.3.3).
            [&](const hir::PropertyFollowedBy& followed) {
              const PropertyNodeId negated = AddProperty(
                  support::NotProperty{
                      .operand = Property(followed.consequent)});
              return AddProperty(
                  support::NotProperty{
                      .operand = Implication(
                          followed.antecedent, followed.start, negated)});
            },
            [&](const hir::PropertyNot& negation) {
              return AddProperty(
                  support::NotProperty{.operand = Property(negation.operand)});
            },
            [&](const hir::PropertyBinary& binary) {
              const PropertyNodeId lhs = Property(binary.lhs);
              const PropertyNodeId rhs = Property(binary.rhs);
              return AddProperty(
                  support::ConnectiveProperty{
                      .connective = ConnectiveOf(binary.connective),
                      .lhs = lhs,
                      .rhs = rhs});
            },
            [&](const hir::PropertyConditional& conditional) {
              const ConditionId condition =
                  AddCondition(BooleanCondition{.expr = conditional.condition});
              const PropertyNodeId then_property =
                  Property(conditional.then_property);
              std::optional<PropertyNodeId> otherwise;
              if (conditional.else_property.has_value()) {
                otherwise = Property(*conditional.else_property);
              }
              return AddProperty(
                  support::IfProperty{
                      .condition = condition,
                      .then = then_property,
                      .otherwise = otherwise});
            },
            [&](const hir::PropertyCase& selection) { return Case(selection); },
            [&](const hir::PropertyNextTime& next) {
              return AddProperty(
                  support::NextTimeProperty{
                      .operand = Property(next.operand),
                      .count = next.count,
                      .strong = IsStrong(next.strength)});
            },
            [&](const hir::PropertyRange& range) {
              return AddProperty(
                  support::RangeProperty{
                      .quantifier = QuantifierOf(range.op),
                      .operand = Property(range.operand),
                      .min = range.range.min,
                      .max = BoundOf(range.range),
                      .strong = IsStrong(range.strength)});
            },
            // `p until_with q` is `p until (p and q)` (Annex F.3.4.3.4).
            [&](const hir::PropertyUntil& until) {
              const PropertyNodeId lhs = Property(until.lhs);
              PropertyNodeId rhs = Property(until.rhs);
              if (until.overlapping) {
                rhs = AddProperty(
                    support::ConnectiveProperty{
                        .connective = support::Connective::kAnd,
                        .lhs = lhs,
                        .rhs = rhs});
              }
              return AddProperty(
                  support::UntilProperty{
                      .lhs = lhs,
                      .rhs = rhs,
                      .strong = IsStrong(until.strength),
                      .nonvacuous_by_lhs = until.overlapping});
            },
            [&](const hir::PropertyAbort& abort) {
              const ConditionId condition =
                  AddCondition(BooleanCondition{.expr = abort.condition});
              std::ranges::copy(
                  abort.sensitivity,
                  std::back_inserter(compiled_.abort_sensitivity));
              const PropertyNodeId operand = Property(abort.operand);
              return AddProperty(
                  support::AbortProperty{
                      .condition = condition,
                      .operand = operand,
                      .accept = AcceptsOnAbort(abort.outcome),
                      .sync = abort.synchronous});
            },
            // The formals are set where the instance starts, before anything
            // of what it enters is read (LRM 16.10).
            [&](const hir::PropertyInstance& instance) {
              return AfterAction(
                  ArgumentsAction(instance.arguments),
                  EntryOf(instance.instantiation));
            }},
        expr.data);
  }

  auto Implication(
      hir::SequenceExprId antecedent, hir::ConsequentStart start,
      PropertyNodeId consequent) -> PropertyNodeId {
    return AddProperty(
        support::ImplicationProperty{
            .antecedent = Matches(antecedent, StartsNextTick(start)),
            .consequent = consequent});
  }

  static auto StartsNextTick(hir::ConsequentStart start) -> bool {
    switch (start) {
      case hir::ConsequentStart::kSameTick:
        return false;
      case hir::ConsequentStart::kNextTick:
        return true;
    }
    throw InternalError("CompileProperty: unknown consequent start");
  }

  // A `case` property is a chain of selections, one per item, the default at
  // its end; with no default and no item taken it holds vacuously (LRM
  // 16.12.16, 16.14.8 af).
  auto Case(const hir::PropertyCase& selection) -> PropertyNodeId {
    std::optional<PropertyNodeId> otherwise;
    if (selection.default_property.has_value()) {
      otherwise = Property(*selection.default_property);
    }
    for (const hir::PropertyCaseItem& item :
         selection.items | std::views::reverse) {
      const ConditionId condition = AddCondition(
          CaseItemCondition{
              .subject = selection.subject, .labels = item.labels});
      const PropertyNodeId then_property = Property(item.property);
      otherwise = AddProperty(
          support::IfProperty{
              .condition = condition,
              .then = then_property,
              .otherwise = otherwise});
    }
    if (!otherwise.has_value()) {
      throw InternalError(
          "CompileProperty: a case property with neither an item nor a "
          "default, which the grammar does not admit (LRM 16.12.16)");
    }
    return *otherwise;
  }

  static auto AcceptsOnAbort(hir::AbortOutcome outcome) -> bool {
    switch (outcome) {
      case hir::AbortOutcome::kAccept:
        return true;
      case hir::AbortOutcome::kReject:
        return false;
    }
    throw InternalError("CompileProperty: unknown abort outcome");
  }

  static auto ConnectiveOf(hir::PropertyConnective connective)
      -> support::Connective {
    switch (connective) {
      case hir::PropertyConnective::kAnd:
        return support::Connective::kAnd;
      case hir::PropertyConnective::kOr:
        return support::Connective::kOr;
      case hir::PropertyConnective::kImplies:
        return support::Connective::kImplies;
      case hir::PropertyConnective::kIff:
        return support::Connective::kIff;
    }
    throw InternalError("CompileProperty: unknown property connective");
  }

  const hir::ProceduralBody* body_;
  CompiledProperty compiled_;
  // The program's nodes as they are compiled. A repetition's end and a
  // property instantiation's entry are named before what they hold is known.
  base::Registry<support::SequenceNode, SequenceNodeId> sequences_;
  base::Registry<support::PropertyNode, PropertyNodeId> properties_;
  Locals declared_locals_;
  LocalUses uses_;
  // The node each property instantiation is entered at, once it has one.
  std::map<hir::PropertyInstantiationId, PropertyNodeId> entries_;
  // Each entry not yet given its node, and the node its body built.
  std::map<PropertyNodeId, PropertyNodeId> stands_for_;
};

// The local variables a later read may still see at each node of the
// program's sequences, found backwards from the reads to a fixed point, as a
// compiler finds the variables live at each point of a function. Partial
// matches at one node agreeing on these have one future (Annex F.5.2), so the
// engine compares contexts on them alone.
class MaybeLiveLocals {
 public:
  explicit MaybeLiveLocals(const CompiledProperty& compiled)
      : compiled_(&compiled),
        live_(compiled.program.sequences.size()),
        after_match_(compiled.program.sequences.size()) {
    // A sequence standing as a property reads nothing past its match; an
    // antecedent's match starts the consequent on its context.
    for (const support::PropertyNode& node : compiled_->program.properties) {
      std::visit(
          Overloaded{
              [&](const support::SequenceProperty& sequence) {
                AfterMatches(sequence.start, {}, {});
              },
              [&](const support::ImplicationProperty& implication) {
                Locals read;
                std::set<PropertyNodeId> seen;
                PropertyReads(implication.consequent, read, seen);
                AfterMatches(implication.antecedent, {}, read);
              },
              [](const support::NotProperty&) {},
              [](const support::ConnectiveProperty&) {},
              [](const support::NextTimeProperty&) {},
              [](const support::RangeProperty&) {},
              [](const support::UntilProperty&) {},
              [](const support::AbortProperty&) {},
              [](const support::IfProperty&) {},
              [](const support::ActionProperty&) {}},
          node);
    }
    // The left operand's match of an `intersect` or an `and` goes on past it,
    // taking from the right one's what the join reads; a `first_match` goes on
    // with its operand's.
    for (const support::SequenceNode& node : compiled_->program.sequences) {
      std::visit(
          Overloaded{
              [&](const support::IntersectNode& intersect) {
                AfterMatches(intersect.left, intersect.then, {});
                AfterMatches(intersect.right, {}, JoinReads(intersect.join));
              },
              [&](const support::AndNode& both) {
                AfterMatches(both.left, both.then, {});
                AfterMatches(both.right, {}, JoinReads(both.join));
              },
              [&](const support::FirstMatchNode& first) {
                AfterMatches(first.operand, first.then, {});
              },
              [](const support::TestNode&) {}, [](const support::DelayNode&) {},
              [](const support::CountNode&) {}, [](const support::ForkNode&) {},
              [](const support::RepeatStartNode&) {},
              [](const support::RepeatEndNode&) {},
              [](const support::ActionNode&) {},
              [](const support::MatchNode&) {}},
          node);
    }
    bool changed = true;
    while (changed) {
      changed = false;
      for (const SequenceNodeId node : compiled_->program.SequenceIds()) {
        Locals in = LiveIn(node);
        if (in == Live(node)) continue;
        live_[node.value] = std::move(in);
        changed = true;
      }
    }
  }

  // Into `compiled`: each node's set, and the sets by the number each node
  // names its set under.
  void Into(CompiledProperty& compiled) const {
    std::map<Locals, support::LiveLocalsId> numbered;
    compiled.program.live_locals.clear();
    compiled.live_sets = {};
    for (const Locals& live : live_) {
      if (live.empty()) {
        compiled.program.live_locals.emplace_back(std::nullopt);
        continue;
      }
      auto at = numbered.find(live);
      if (at == numbered.end()) {
        at = numbered
                 .emplace(
                     live, compiled.live_sets.Add(
                               std::vector(live.begin(), live.end())))
                 .first;
      }
      compiled.program.live_locals.emplace_back(at->second);
    }
  }

 private:
  // What follows a match node: the nodes the operator taking the match goes
  // on to with the matching thread's context, and what it reads besides.
  struct AfterMatch {
    Edges then;
    Locals reads;
  };

  [[nodiscard]] auto At(SequenceNodeId node) const
      -> const support::SequenceNode& {
    return compiled_->program.sequences.at(node.value);
  }

  // What a join reads of the right operand's match, where there is one.
  [[nodiscard]] auto JoinReads(const std::optional<ActionId>& join) const
      -> Locals {
    if (!join.has_value()) return {};
    const std::vector<hir::ProceduralVarId>& reads =
        compiled_->actions.Get(*join).reads;
    return {reads.begin(), reads.end()};
  }

  [[nodiscard]] auto ReadsOf(ConditionId condition) const
      -> const std::vector<hir::ProceduralVarId>& {
    return compiled_->conditions.Get(condition).reads;
  }

  // Every match node the sequence entered at `start` reaches learns what
  // follows it.
  void AfterMatches(
      SequenceNodeId start, const Edges& then, const Locals& reads) {
    std::set<SequenceNodeId> seen;
    std::vector<SequenceNodeId> pending = {start};
    while (!pending.empty()) {
      const SequenceNodeId node = pending.back();
      pending.pop_back();
      if (!seen.insert(node).second) continue;
      const auto learns = [&] {
        AfterMatch& after = after_match_[node.value];
        Append(after.then, then);
        after.reads.insert(reads.begin(), reads.end());
      };
      const auto goes_on = [&] {
        for (const SequenceEdge& edge : support::SuccessorsOf(At(node))) {
          pending.push_back(edge.to);
        }
      };
      std::visit(
          Overloaded{
              [&](const support::MatchNode&) { learns(); },
              [&](const support::TestNode&) { goes_on(); },
              [&](const support::DelayNode&) { goes_on(); },
              [&](const support::CountNode&) { goes_on(); },
              [&](const support::ForkNode&) { goes_on(); },
              [&](const support::RepeatStartNode&) { goes_on(); },
              [&](const support::RepeatEndNode&) { goes_on(); },
              [&](const support::ActionNode&) { goes_on(); },
              [&](const support::IntersectNode&) { goes_on(); },
              [&](const support::AndNode&) { goes_on(); },
              [&](const support::FirstMatchNode&) { goes_on(); }},
          At(node));
    }
  }

  // Every local variable some condition or action of the sequence entered at
  // `start` reads, its operators' operands included.
  void SequenceReads(
      SequenceNodeId start, Locals& reads,
      std::set<SequenceNodeId>& seen) const {
    std::vector<SequenceNodeId> pending = {start};
    while (!pending.empty()) {
      const SequenceNodeId node = pending.back();
      pending.pop_back();
      if (!seen.insert(node).second) continue;
      const auto add = [&](const std::vector<hir::ProceduralVarId>& read) {
        reads.insert(read.begin(), read.end());
      };
      std::visit(
          Overloaded{
              [&](const support::TestNode& test) {
                add(ReadsOf(test.condition));
              },
              [](const support::DelayNode&) {},
              [&](const support::CountNode& count) {
                add(ReadsOf(count.condition));
              },
              [](const support::ForkNode&) {},
              [](const support::RepeatStartNode&) {},
              [](const support::RepeatEndNode&) {},
              [&](const support::ActionNode& action) {
                add(compiled_->actions.Get(action.action).reads);
              },
              [](const support::MatchNode&) {},
              [&](const support::IntersectNode& intersect) {
                pending.push_back(intersect.left);
                pending.push_back(intersect.right);
              },
              [&](const support::AndNode& both) {
                pending.push_back(both.left);
                pending.push_back(both.right);
              },
              [&](const support::FirstMatchNode& first) {
                pending.push_back(first.operand);
              }},
          At(node));
      for (const SequenceEdge& edge : support::SuccessorsOf(At(node))) {
        pending.push_back(edge.to);
      }
    }
  }

  // Every local variable some condition or action of the property `property`
  // reads, the instances it starts included.
  void PropertyReads(
      PropertyNodeId property, Locals& reads,
      std::set<PropertyNodeId>& seen) const {
    std::set<SequenceNodeId> seen_sequences;
    std::vector<PropertyNodeId> pending = {property};
    while (!pending.empty()) {
      const PropertyNodeId node = pending.back();
      pending.pop_back();
      if (!seen.insert(node).second) continue;
      const auto add = [&](const std::vector<hir::ProceduralVarId>& read) {
        reads.insert(read.begin(), read.end());
      };
      std::visit(
          Overloaded{
              [&](const support::SequenceProperty& sequence) {
                SequenceReads(sequence.start, reads, seen_sequences);
              },
              [&](const support::NotProperty& negated) {
                pending.push_back(negated.operand);
              },
              [&](const support::ConnectiveProperty& connective) {
                pending.push_back(connective.lhs);
                pending.push_back(connective.rhs);
              },
              [&](const support::ImplicationProperty& implication) {
                SequenceReads(implication.antecedent, reads, seen_sequences);
                pending.push_back(implication.consequent);
              },
              [&](const support::NextTimeProperty& next) {
                pending.push_back(next.operand);
              },
              [&](const support::RangeProperty& range) {
                pending.push_back(range.operand);
              },
              [&](const support::UntilProperty& until) {
                pending.push_back(until.lhs);
                pending.push_back(until.rhs);
              },
              [&](const support::AbortProperty& abort) {
                add(ReadsOf(abort.condition));
                pending.push_back(abort.operand);
              },
              [&](const support::IfProperty& selection) {
                add(ReadsOf(selection.condition));
                pending.push_back(selection.then);
                if (selection.otherwise.has_value()) {
                  pending.push_back(*selection.otherwise);
                }
              },
              [&](const support::ActionProperty& action) {
                add(compiled_->actions.Get(action.action).reads);
                pending.push_back(action.operand);
              }},
          compiled_->program.properties.at(node.value));
    }
  }

  [[nodiscard]] auto Live(SequenceNodeId node) const -> const Locals& {
    return live_[node.value];
  }

  [[nodiscard]] auto LiveOut(const Edges& edges) const -> Locals {
    Locals out;
    for (const SequenceEdge& edge : edges) {
      out.insert(Live(edge.to).begin(), Live(edge.to).end());
    }
    return out;
  }

  // What a thread entering `node` may later read: what the node reads, and
  // what is read after it that it does not set.
  [[nodiscard]] auto LiveIn(SequenceNodeId node) const -> Locals {
    const auto reading = [](const std::vector<hir::ProceduralVarId>& reads,
                            const std::vector<hir::ProceduralVarId>& sets,
                            Locals out) {
      for (const hir::ProceduralVarId set : sets) out.erase(set);
      out.insert(reads.begin(), reads.end());
      return out;
    };
    return std::visit(
        Overloaded{
            [&](const support::TestNode& test) {
              return reading(ReadsOf(test.condition), {}, LiveOut(test.then));
            },
            [&](const support::DelayNode& delay) {
              return LiveOut(delay.then);
            },
            [&](const support::CountNode& count) {
              return reading(ReadsOf(count.condition), {}, LiveOut(count.then));
            },
            [&](const support::ForkNode& fork) { return LiveOut(fork.then); },
            [&](const support::RepeatStartNode& start) {
              return LiveOut(start.then);
            },
            [&](const support::RepeatEndNode&) {
              return LiveOut(support::SuccessorsOf(At(node)));
            },
            [&](const support::ActionNode& action) {
              const CompiledAction& run = compiled_->actions.Get(action.action);
              return reading(run.reads, run.sets, LiveOut(action.then));
            },
            [&](const support::MatchNode&) {
              const AfterMatch& after = after_match_[node.value];
              Locals out = LiveOut(after.then);
              out.insert(after.reads.begin(), after.reads.end());
              return out;
            },
            [&](const support::IntersectNode& intersect) {
              Locals in = Live(intersect.left);
              in.insert(
                  Live(intersect.right).begin(), Live(intersect.right).end());
              return in;
            },
            // The left operand's empty match is the entering context going on.
            // The right one's is read only by the join, for what the right
            // operand assigns; a variable read past the `and` that the right
            // operand assigns, the left one does not (LRM 16.10 d), so the
            // left one's match already keeps it.
            [&](const support::AndNode& both) {
              Locals in = Live(both.left);
              in.insert(Live(both.right).begin(), Live(both.right).end());
              if (both.left_matches_empty) {
                const Locals after = LiveOut(both.then);
                in.insert(after.begin(), after.end());
              }
              return in;
            },
            [&](const support::FirstMatchNode& first) {
              return Live(first.operand);
            }},
        At(node));
  }

  const CompiledProperty* compiled_;
  std::vector<Locals> live_;
  std::vector<AfterMatch> after_match_;
};

}  // namespace

auto CompileProperty(
    const hir::ProceduralBody& body, const hir::PropertySpec& spec,
    std::span<const hir::ExprId> saved) -> CompiledProperty {
  CompiledProperty compiled = Compiler(body, saved).Compile(spec);
  MaybeLiveLocals(compiled).Into(compiled);
  return compiled;
}

}  // namespace lyra::lowering::hir_to_mir
