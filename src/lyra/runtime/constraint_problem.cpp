#include "lyra/runtime/constraint_problem.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iterator>
#include <map>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/runtime/constraint_answers.hpp"
#include "lyra/runtime/constraint_cycle.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/equivalence_classes.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/randomize_text.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_options.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;

// How many bytes the entries of `held` take, beside what each points at.
template <class T>
auto BytesIn(const std::vector<T>& held) -> std::size_t {
  return held.size() * sizeof(T);
}

// Calls `visit` on each number a distribution weighs by, in the order of its
// items: the bounds of each, where it has some, and its weight.
template <class Weighing, class Visit>
void VisitNumbers(Weighing& weighing, const Visit& visit) {
  for (auto& item : weighing.items) {
    if (item.range.has_value()) {
      visit(item.range->low);
      visit(item.range->high);
    }
    visit(item.weight);
  }
}

// Calls `visit` on every term a distribution states.
template <class Weighing, class Visit>
void VisitTermsOfWeighing(Weighing& weighing, const Visit& visit) {
  visit(weighing.subject);
  visit(weighing.guard);
  for (auto& item : weighing.items) {
    visit(item.member);
  }
  VisitNumbers(weighing, visit);
}

// Calls `visit` on every term a constraint states: its condition, and those of
// its distribution, where it is one.
template <class Constraint, class Visit>
void VisitTermsOfConstraint(Constraint& constraint, const Visit& visit) {
  visit(constraint.condition);
  if (constraint.weighing.has_value()) {
    VisitTermsOfWeighing(*constraint.weighing, visit);
  }
}

// The items of `items` that `taken` marks, in order. Each is moved into a new
// list, since moving one onto itself would leave it empty.
template <class T>
void Keep(std::vector<T>& items, const std::vector<bool>& taken) {
  std::vector<T> kept;
  for (std::size_t i = 0; i < items.size(); ++i) {
    if (taken[i]) {
      kept.push_back(std::move(items[i]));
    }
  }
  items = std::move(kept);
}

// Every value of `to` is at least `by` above the highest value of `from`.
struct Raise {
  std::span<const LeafId> from;
  std::span<const LeafId> to;
  std::size_t by;
};

// Raises the values `at` until every one of `raises` holds, which leaves each
// at the longest path that leads to it; false where they cannot all hold. A
// path takes each raise at most once, so a value still growing once every one
// has had a round is on a circle of them.
auto RaiseAlong(std::span<const Raise> raises, std::vector<std::size_t>& at)
    -> bool {
  for (std::size_t round = 0;; ++round) {
    bool grew = false;
    for (const Raise& raise : raises) {
      std::optional<std::size_t> least;
      for (const LeafId leaf : raise.from) {
        least = std::max(least.value_or(0), at[leaf.at] + raise.by);
      }
      for (const LeafId leaf : raise.to) {
        if (least.has_value() && at[leaf.at] < *least) {
          at[leaf.at] = *least;
          grew = true;
        }
      }
    }
    if (!grew) {
      return true;
    }
    if (round == raises.size()) {
      return false;
    }
  }
}

void JoinAll(EquivalenceClasses& classes, std::span<const LeafId> leaves) {
  for (const LeafId leaf : leaves) {
    classes.Join(leaves.front().at, leaf.at);
  }
}

}  // namespace

CallDraws::CallDraws(RuntimeEffects& runtime, DrawRng& generator)
    : runtime_(&runtime),
      handed_(&generator),
      work_(runtime.Randomize().WorkOfACall()) {
}

auto CallDraws::Generator() -> DrawRng& {
  if (!generator_.has_value()) {
    generator_ = handed_->Split();
  }
  return *generator_;
}

void CallDraws::ReportUnequalChances() {
  const RandomizeSettings& settings = runtime_->Randomize();
  if (settings.UniformOnly()) {
    throw SimulationError::LimitOfTheTool(
        "'randomize' cannot give every solution of its constraints an equal "
        "chance within the work a call may do");
  }
  const std::array notes{
      base::DiagMessage(
          "every value it gives meets the constraints, though some solutions "
          "may be rare or never chosen"),
      base::DiagMessage(
          "to stop here instead, run with '+{}'",
          SpellingOf(RunOption::kRandomizeUniform))};
  runtime_->Diagnostic().ReportOnce(
      Severity::kWarning,
      base::DiagMessage(
          "'randomize' cannot give every solution of its constraints an equal "
          "chance within the work a call may do"),
      notes);
}

void ConstraintProblem::Substitute(const LeafTerms& by) {
  std::vector<TermId*> terms;
  for (StatedTerm& stated : stated_) {
    if (auto* value = std::get_if<TermId>(&stated)) {
      terms.push_back(value);
    }
  }
  const auto add = [&](TermId& term) { terms.push_back(&term); };
  for (Hard& hard : hard_) {
    VisitTermsOfConstraint(hard.asks, add);
  }
  for (Soft& soft : soft_) {
    VisitTermsOfConstraint(soft.asks, add);
    add(soft.dropped);
  }
  terms_.Substitute(terms, by);
}

auto ConstraintProblem::LeavesOf(const Variable& variable)
    -> std::vector<LeafId> {
  std::vector<LeafId> leaves;
  leaves.reserve(variable.parts.size());
  for (const ChosenPart& part : variable.parts) {
    leaves.push_back(part.leaf);
  }
  return leaves;
}

auto ConstraintProblem::LeavesOf(const Primary& primary) const
    -> std::vector<LeafId> {
  return std::visit(
      Overloaded{
          [&](const BitsOfStorage& s) -> std::vector<LeafId> {
            const auto v = VariableAt(s.storage);
            if (!v.has_value()) {
              return {};
            }
            std::vector<LeafId> leaves;
            for (const ChosenPart& part : variables_[*v].parts) {
              if (part.first >= s.bits.first &&
                  part.first < s.bits.first + s.bits.width) {
                leaves.push_back(part.leaf);
              }
            }
            return leaves;
          },
          [&](const SizeOfArray& s) -> std::vector<LeafId> {
            const auto a = ArrayAt(s.array);
            if (!a.has_value() || !arrays_[*a].size.has_value()) {
              return {};
            }
            return LeavesOf(variables_[*arrays_[*a].size]);
          },
          [&](const ElementsOfArray& s) -> std::vector<LeafId> {
            const auto a = ArrayAt(s.array);
            if (!a.has_value()) {
              return {};
            }
            return LeavesHeldBy(*a);
          },
          [](const EveryPartOfVariable&) -> std::vector<LeafId> {
            throw InternalError(
                "ConstraintProblem: an ordering names a whole variable that is "
                "not integral -- please report this as a bug");
          },
          [](const PartPlacedByCall&) -> std::vector<LeafId> {
            throw InternalError(
                "ConstraintProblem: an ordering names a part the call places "
                "-- please report this as a bug");
          },
          [](const NoPart&) -> std::vector<LeafId> { return {}; }},
      primary);
}

auto ConstraintProblem::LeavesHeldBy(std::size_t array) const
    -> std::vector<LeafId> {
  std::vector<LeafId> leaves;
  const auto take = [&](std::size_t v) {
    std::ranges::copy(LeavesOf(variables_[v]), std::back_inserter(leaves));
  };
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    if (!LiesWithin(a, array)) {
      continue;
    }
    if (a != array && arrays_[a].size.has_value()) {
      take(*arrays_[a].size);
    }
    for (const std::size_t v : arrays_[a].elements) {
      take(v);
    }
  }
  return leaves;
}

auto ConstraintProblem::Asked(const Soft& soft) -> Constraint {
  Constraint asked = soft.asks;
  asked.condition = terms_.Or(asked.condition, soft.dropped);
  if (asked.weighing.has_value()) {
    asked.weighing->guard =
        terms_.And(asked.weighing->guard, terms_.Not(soft.dropped));
  }
  return asked;
}

auto ConstraintProblem::NumbersOf(const Weighing& weighing)
    -> std::vector<TermId> {
  std::vector<TermId> numbers;
  VisitNumbers(weighing, [&](TermId number) { numbers.push_back(number); });
  return numbers;
}

auto ConstraintProblem::TermsOf(const Constraint& constraint)
    -> std::vector<TermId> {
  std::vector<TermId> terms;
  VisitTermsOfConstraint(
      constraint, [&](TermId term) { terms.push_back(term); });
  return terms;
}

auto ConstraintProblem::EveryLeafRead() -> LeavesOfConstraints {
  LeavesOfConstraints read;
  read.hard.reserve(hard_.size());
  for (const Hard& hard : hard_) {
    read.hard.push_back(terms_.LeavesRead(TermsOf(hard.asks)));
  }
  read.soft.reserve(soft_.size());
  for (const Soft& soft : soft_) {
    read.soft.push_back(terms_.LeavesRead(TermsOf(Asked(soft))));
  }
  return read;
}

auto ConstraintProblem::Awaited() const -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> awaited;
  for (const StatedComputation& computation : computations_) {
    awaited.insert(computation.reads.begin(), computation.reads.end());
  }
  for (const RandomArray& array : arrays_) {
    if (array.awaited && array.size.has_value()) {
      awaited.insert(*array.size);
    }
  }
  return awaited;
}

auto ConstraintProblem::AwaitedByTheUnstated() const
    -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> awaited;
  for (const LeafMeaning& meaning : meanings_) {
    const auto* unknown = std::get_if<AwaitedValue>(&meaning);
    if (unknown != nullptr && unknown->unnamed) {
      awaited.insert(unknown->awaits.begin(), unknown->awaits.end());
    }
  }
  for (const RandomArray& array : arrays_) {
    if (array.awaited && array.size.has_value()) {
      awaited.insert(*array.size);
    }
  }
  // A name the call places has its part once a step holds what its position
  // reads, which it does only where something waits for that.
  for (const std::size_t v : Awaited()) {
    if (placing_.contains(v)) {
      awaited.insert(v);
    }
  }
  return awaited;
}

auto ConstraintProblem::GroupsTiedByHard(
    std::span<const std::vector<LeafId>> read) const
    -> std::vector<std::uint32_t> {
  EquivalenceClasses classes(static_cast<std::uint32_t>(meanings_.size()));
  for (const std::vector<LeafId>& leaves : read) {
    JoinAll(classes, leaves);
  }
  for (const Variable& variable : variables_) {
    JoinAll(classes, LeavesOf(variable));
  }
  return classes.Leaders();
}

auto ConstraintProblem::CountsToGrowTo()
    -> std::vector<std::pair<Place, std::uint64_t>> {
  if (std::ranges::none_of(arrays_, &RandomArray::read_past_storage)) {
    return {};
  }
  // A name whose part is not known yet may name any size.
  if (std::ranges::any_of(meanings_, [](const LeafMeaning& meaning) {
        const auto* unknown = std::get_if<AwaitedValue>(&meaning);
        return unknown != nullptr && unknown->unnamed;
      })) {
    return {};
  }
  std::vector<std::vector<LeafId>> read;
  read.reserve(hard_.size());
  for (const Hard& hard : hard_) {
    read.push_back(terms_.LeavesRead(TermsOf(hard.asks)));
  }
  const std::vector<std::uint32_t> group = GroupsTiedByHard(read);
  // A size a value not known yet bears on has no largest until that value is
  // known.
  std::unordered_set<std::uint32_t> awaited;
  for (std::size_t leaf = 0; leaf < meanings_.size(); ++leaf) {
    if (std::holds_alternative<AwaitedValue>(meanings_[leaf])) {
      awaited.insert(group[leaf]);
    }
  }
  // How large a size can be follows from the hard constraints it is tied to
  // alone, so the sizes of each group are asked about beside its constraints.
  struct SizesOfGroup {
    std::vector<TermId> conditions;
    std::vector<std::size_t> arrays;
    std::vector<TermId> sizes;
  };
  std::map<std::uint32_t, SizesOfGroup> asked;
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    const RandomArray& array = arrays_[a];
    if (!array.read_past_storage) {
      continue;
    }
    const std::uint32_t leader =
        group[variables_[*array.size].parts.front().leaf.at];
    if (awaited.contains(leader)) {
      continue;
    }
    SizesOfGroup& of = asked[leader];
    of.arrays.push_back(a);
    of.sizes.push_back(SizeOf(array));
  }
  for (std::size_t i = 0; i < hard_.size(); ++i) {
    if (read[i].empty()) {
      continue;
    }
    if (const auto it = asked.find(group[read[i].front().at]);
        it != asked.end()) {
      it->second.conditions.push_back(hard_[i].asks.condition);
    }
  }
  // The largest size the hard constraints allow is what an array is grown to:
  // the answer's size is at most that, and every position below it is then an
  // element the constraints read.
  std::vector<std::pair<Place, std::uint64_t>> grown;
  for (const auto& [leader, of] : asked) {
    const std::optional<std::vector<std::uint64_t>> largest =
        LargestOfEach(terms_, of.conditions, of.sizes, work_);
    if (!largest.has_value()) {
      continue;
    }
    for (std::size_t i = 0; i < of.arrays.size(); ++i) {
      const RandomArray& array = arrays_[of.arrays[i]];
      if ((*largest)[i] > array.count) {
        grown.emplace_back(array.place, (*largest)[i]);
      }
    }
  }
  return grown;
}

auto ConstraintProblem::Orderings() const -> std::vector<Precedence> {
  std::vector<Precedence> orderings;
  for (const auto& [before, after] : order_) {
    orderings.push_back(
        Precedence{.first = LeavesOf(before), .after = LeavesOf(after)});
  }
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    if (arrays_[a].size.has_value()) {
      orderings.push_back(
          Precedence{
              .first = LeavesOf(variables_[*arrays_[a].size]),
              .after = LeavesHeldBy(a)});
    }
  }
  return orderings;
}

auto ConstraintProblem::Groups(const LeavesOfConstraints& read) const
    -> std::vector<std::uint32_t> {
  EquivalenceClasses classes(static_cast<std::uint32_t>(meanings_.size()));
  // The parts of a variable are drawn together, those no constraint reads
  // among them.
  for (const Variable& variable : variables_) {
    JoinAll(classes, LeavesOf(variable));
  }
  for (const auto* constraints : {&read.hard, &read.soft}) {
    for (const std::vector<LeafId>& leaves : *constraints) {
      JoinAll(classes, leaves);
    }
  }
  // An ordering's two sides are drawn together.
  for (const Precedence& ordering : Orderings()) {
    std::vector<LeafId> both = ordering.first;
    both.insert(both.end(), ordering.after.begin(), ordering.after.end());
    JoinAll(classes, both);
  }
  return classes.Leaders();
}

auto ConstraintProblem::Heights() const
    -> std::optional<std::vector<std::size_t>> {
  const std::vector<Precedence> orderings = Orderings();
  std::vector<Raise> above;
  above.reserve(orderings.size());
  for (const Precedence& ordering : orderings) {
    above.push_back(
        Raise{.from = ordering.after, .to = ordering.first, .by = 1});
  }
  std::vector<std::size_t> height(meanings_.size(), 0);
  const auto above_the_last = [&](std::size_t v) {
    for (const LeafId leaf : LeavesOf(variables_[v])) {
      height[leaf.at] = 1;
    }
  };
  for (const RandomArray& array : arrays_) {
    if (array.size.has_value()) {
      above_the_last(*array.size);
    }
  }
  for (const std::size_t v : Awaited()) {
    above_the_last(v);
  }
  if (!RaiseAlong(above, height)) {
    return std::nullopt;
  }
  return height;
}

auto ConstraintProblem::Precedences(const LeavesOfConstraints& read) const
    -> std::vector<Precedence> {
  std::vector<Precedence> precedences = Orderings();
  // Each other random variable of a constraint reading a value not yet known
  // is chosen a step after the variables the value waits for, which are state
  // variables to the constraint once held (LRM 18.5.11).
  for (const auto* constraints : {&read.hard, &read.soft}) {
    for (const std::vector<LeafId>& leaves : *constraints) {
      std::unordered_set<std::size_t> awaited;
      for (const LeafId leaf : leaves) {
        if (const AwaitedValue* unknown = AwaitedAt(leaf)) {
          awaited.insert(unknown->awaits.begin(), unknown->awaits.end());
        }
      }
      if (awaited.empty()) {
        continue;
      }
      std::vector<LeafId> first;
      for (const std::size_t v : awaited) {
        std::ranges::copy(LeavesOf(variables_[v]), std::back_inserter(first));
      }
      std::vector<LeafId> after;
      for (const LeafId leaf : leaves) {
        const auto* part = std::get_if<PartOfVariable>(&meanings_[leaf.at]);
        if (part != nullptr && !awaited.contains(part->variable)) {
          after.push_back(leaf);
        }
      }
      precedences.push_back(
          Precedence{
              .first = std::move(first),
              .after = std::move(after),
              .steps = 1});
    }
  }
  return precedences;
}

auto ConstraintProblem::Depths(std::span<const Precedence> precedences) const
    -> std::optional<std::vector<std::size_t>> {
  std::vector<Raise> behind;
  behind.reserve(precedences.size());
  for (const Precedence& each : precedences) {
    behind.push_back(
        Raise{.from = each.first, .to = each.after, .by = each.steps});
  }
  std::vector<std::size_t> depth(meanings_.size(), 0);
  if (!RaiseAlong(behind, depth)) {
    return std::nullopt;
  }
  return depth;
}

auto ConstraintProblem::CircleOfOrderings() -> std::optional<OrderedInACircle> {
  if (!Awaited().empty() && !Depths(Precedences(EveryLeafRead())).has_value()) {
    return OrderedInACircle{
        "the orderings in force order a random variable before itself; a "
        "variable handed to a function, or read by any value the program "
        "computes, is chosen before the other variables of the constraint "
        "reading the result"};
  }
  if (Heights().has_value()) {
    return std::nullopt;
  }
  // Where the orderings the text states close none alone, a size closes it,
  // which is chosen before its elements.
  const std::vector<Precedence> orderings = Orderings();
  std::vector<Raise> stated;
  for (const Precedence& ordering : std::span(orderings).first(order_.size())) {
    stated.push_back(
        Raise{.from = ordering.after, .to = ordering.first, .by = 1});
  }
  std::vector<std::size_t> height(meanings_.size(), 0);
  if (!RaiseAlong(stated, height)) {
    return OrderedInACircle{
        "the 'solve ... before' orderings in force order a random variable "
        "before itself"};
  }
  return OrderedInACircle{
      "the 'solve ... before' orderings in force order an element of an array "
      "before the array's size, which is chosen before the elements it holds"};
}

auto ConstraintProblem::Settle() -> SettledStatement {
  PinSizesTheAnswerDrops();
  // A handle array whose objects wait to join has its size held: chosen with
  // the awaited sizes where a constraint reads it, and kept otherwise, once
  // no part of the description still to be stated could read it.
  for (RandomArray& array : arrays_) {
    if (array.joins_later && array.size.has_value()) {
      array.awaited = true;
    }
  }
  if (std::ranges::any_of(arrays_, &RandomArray::joins_later) &&
      AwaitedByTheUnstated().empty()) {
    return HoldJoiningSizes{};
  }
  if (auto counts = CountsToGrowTo(); !counts.empty()) {
    return GrowArrays{.counts = std::move(counts)};
  }
  // What is awaited is chosen, a step, before an error is one of the call.
  const bool awaits = !Awaited().empty();
  if (!awaits && error_.has_value()) {
    return *error_;
  }
  if (!awaits && unplaced_.has_value()) {
    return PartIsUnplaced{.construct = *unplaced_};
  }
  auto signatures = CycleSignatures();
  PartAtOrderings();
  if (const auto circle = CircleOfOrderings()) {
    return *circle;
  }
  if (awaits) {
    return DependentDraws{.cycle_signatures = std::move(signatures)};
  }
  // A cycle's next value, an ordering and an item picked by weight are each
  // drawn before what follows them.
  const auto weighs = [&](const Constraint& constraint) {
    return constraint.weighing.has_value() &&
           !terms_.ConstantOf(constraint.weighing->subject).has_value();
  };
  if (!order_.empty() || std::ranges::any_of(variables_, &Variable::cyclic) ||
      std::ranges::any_of(hard_, weighs, &Hard::asks) ||
      std::ranges::any_of(soft_, weighs, &Soft::asks)) {
    return DependentDraws{.cycle_signatures = std::move(signatures)};
  }
  auto tied = Tie();
  if (!tied.has_value()) {
    return NoAnswer{};
  }
  IndependentDraws draws;
  const std::vector<std::size_t> height = Heights().value();
  for (TiedVariables& group : *tied) {
    if (!KeepSoftAndLengths(group)) {
      return NoAnswer{};
    }
    const std::vector<LeafId> left = LeavesLeft(group);
    if (std::ranges::any_of(
            left, [&](LeafId leaf) { return height[leaf.at] > 0; })) {
      return DependentDraws{};
    }
    std::vector<TermId> asked;
    asked.reserve(left.size());
    for (const LeafId leaf : left) {
      asked.push_back(terms_.TermOf(leaf));
    }
    draws.draws.push_back(
        BitsDrawnTogether{
            .first = group.variables.empty()
                         ? Place{}
                         : variables_[group.variables.front()].place,
            .values = ValuesToDraw(terms_, group.conditions, asked, work_),
            .bits = BitsOf(left)});
  }
  for (const auto& [leaf, term] : answer_) {
    const auto [place, bits] = BitsOf(std::span(&leaf, 1)).front();
    const auto words = terms_.ConstantOf(term).value();
    draws.settled.push_back(
        ChosenBits{
            .variable = place,
            .bits = bits,
            .value = TermValue(words.begin(), words.end())});
  }
  return draws;
}

auto ConstraintProblem::CycleSignatures()
    -> std::vector<std::pair<Place, std::size_t>> {
  // The constraints on a cyclic variable are every hard or soft constraint
  // reading some of it, and they are the last call's where their text is.
  struct ConstraintsOnIt {
    std::vector<TermId> hard;
    std::vector<TermId> soft;
  };
  std::map<std::size_t, ConstraintsOnIt> compared;
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    if (variables_[v].cyclic) {
      const TermId value = Value(variables_[v].place);
      compared.emplace(v, ConstraintsOnIt{.hard = {value}, .soft = {value}});
    }
  }
  if (compared.empty()) {
    return {};
  }
  const auto add_where_read = [&](TermId condition,
                                  std::vector<TermId> ConstraintsOnIt::* side) {
    std::set<std::size_t> variables;
    for (const LeafId leaf : terms_.LeavesRead(std::span(&condition, 1))) {
      if (const auto* part = std::get_if<PartOfVariable>(&meanings_[leaf.at])) {
        variables.insert(part->variable);
      }
    }
    for (const std::size_t v : variables) {
      if (const auto it = compared.find(v); it != compared.end()) {
        (it->second.*side).push_back(condition);
      }
    }
  };
  for (const Hard& hard : hard_) {
    add_where_read(hard.asks.condition, &ConstraintsOnIt::hard);
  }
  for (const Soft& soft : soft_) {
    add_where_read(Asked(soft).condition, &ConstraintsOnIt::soft);
  }
  std::vector<std::pair<Place, std::size_t>> signatures;
  for (const auto& [v, on_it] : compared) {
    std::size_t signature = NumberedTerms::Hash{}(terms_.Numbered(on_it.hard));
    base::HashCombine(
        signature, NumberedTerms::Hash{}(terms_.Numbered(on_it.soft)));
    signatures.emplace_back(variables_[v].place, signature);
  }
  return signatures;
}

auto ConstraintProblem::Draw(CallDraws& draws, CyclesByPlace cycles)
    -> StatementOutcome {
  work_ = draws.Work();
  cycles_ = std::move(cycles);
  const auto drawn = [&] -> StatementOutcome {
    if (!Awaited().empty()) {
      return ChooseAwaited(draws);
    }
    if (!Solve(draws)) {
      return NoAnswer{};
    }
    std::vector<std::size_t> every;
    for (std::size_t v = 0; v < variables_.size(); ++v) {
      every.push_back(v);
    }
    return Answered{.values = Chosen(every)};
  };
  StatementOutcome outcome = drawn();
  draws.Work() = work_;
  return outcome;
}

auto ConstraintProblem::HeldBytes() const -> std::size_t {
  std::size_t bytes =
      sizeof(ConstraintProblem) + terms_.HeldBytes() + BytesIn(meanings_) +
      BytesIn(stated_) + BytesIn(variables_) + BytesIn(arrays_) +
      BytesIn(primaries_) + BytesIn(distributions_) + BytesIn(unique_) +
      BytesIn(memberships_) + BytesIn(computations_) + BytesIn(hard_) +
      BytesIn(soft_) + BytesIn(order_);
  for (const Variable& variable : variables_) {
    bytes += BytesIn(variable.parts);
  }
  for (const RandomArray& array : arrays_) {
    bytes += BytesIn(array.elements);
  }
  for (const StatedDistribution& distribution : distributions_) {
    bytes += BytesIn(distribution.items);
  }
  for (const StatedUniqueSet& set : unique_) {
    bytes += BytesIn(set.members);
  }
  for (const StatedMembership& membership : memberships_) {
    bytes += BytesIn(membership.numbers);
  }
  const auto weighed = [](const Constraint& constraint) {
    return constraint.weighing.has_value() ? BytesIn(constraint.weighing->items)
                                           : 0;
  };
  for (const Hard& hard : hard_) {
    bytes += weighed(hard.asks);
  }
  for (const Soft& soft : soft_) {
    bytes += weighed(soft.asks) + BytesIn(soft.named);
  }
  return bytes;
}

auto ConstraintProblem::BitsOf(std::span<const LeafId> leaves) const
    -> std::vector<std::pair<Place, BitRun>> {
  std::vector<std::pair<Place, BitRun>> bits;
  bits.reserve(leaves.size());
  for (const LeafId leaf : leaves) {
    const Variable& variable =
        variables_[std::get<PartOfVariable>(meanings_[leaf.at]).variable];
    const auto part =
        std::ranges::find(variable.parts, leaf, &ChosenPart::leaf);
    bits.emplace_back(
        variable.size_of.has_value() ? arrays_[*variable.size_of].place
                                     : variable.place,
        BitRun{.first = part->first, .width = part->width});
  }
  return bits;
}

auto ConstraintProblem::Chosen(std::span<const std::size_t> taken) const
    -> ChosenValues {
  ChosenValues chosen;
  for (const std::size_t v : taken) {
    const std::vector<LeafId> leaves = LeavesOf(variables_[v]);
    const std::vector<std::pair<Place, BitRun>> bits = BitsOf(leaves);
    for (std::size_t i = 0; i < leaves.size(); ++i) {
      const auto words = terms_.ConstantOf(answer_.at(leaves[i])).value();
      chosen.bits.push_back(
          ChosenBits{
              .variable = bits[i].first,
              .bits = bits[i].second,
              .value = TermValue(words.begin(), words.end())});
    }
    for (const CycleTaken& cycled : cycled_) {
      if (cycled.variable == variables_[v].place) {
        chosen.cycles.push_back(cycled);
      }
    }
  }
  return chosen;
}

auto ConstraintProblem::ChooseAwaited(CallDraws& draws) -> StatementOutcome {
  PartAtOrderings();
  const LeavesOfConstraints read = EveryLeafRead();
  const std::vector<Precedence> precedences = Precedences(read);
  const std::vector<std::size_t> depth = Depths(precedences).value();
  // A constraint reading a value not yet known, or a variable chosen a step
  // later, is split off from this step (LRM 18.5.11); every other one is
  // solved, so what is held here leaves the rest an answer wherever one is
  // left at all.
  const auto now = [&](const std::vector<std::vector<LeafId>>& constraints) {
    std::vector<bool> solved;
    solved.reserve(constraints.size());
    for (const std::vector<LeafId>& leaves : constraints) {
      solved.push_back(std::ranges::none_of(leaves, [&](LeafId leaf) {
        return AwaitedAt(leaf) != nullptr || depth[leaf.at] > 0;
      }));
    }
    return solved;
  };
  Keep(hard_, now(read.hard));
  Keep(soft_, now(read.soft));

  if (!Solve(draws)) {
    return NoAnswer{};
  }
  const std::vector<std::uint32_t> group = Groups(EveryLeafRead());
  const std::vector<std::size_t> height = Heights().value();
  const std::unordered_set<std::size_t> awaited = Awaited();
  // While a part of the description is not stated, which any variable may turn
  // out to stand in, only what it waits for is held, and what an order puts
  // before that.
  const std::unordered_set<std::size_t> unstated = AwaitedByTheUnstated();
  std::vector<bool> needed(meanings_.size(), false);
  const auto is_needed = [&](LeafId leaf) { return needed[leaf.at]; };
  for (const std::size_t v : unstated) {
    for (const LeafId leaf : LeavesOf(variables_[v])) {
      needed[leaf.at] = true;
    }
  }
  for (bool grew = true; grew;) {
    grew = false;
    for (const Precedence& each : precedences) {
      if (std::ranges::any_of(each.after, is_needed) &&
          !std::ranges::all_of(each.first, is_needed)) {
        for (const LeafId leaf : each.first) {
          needed[leaf.at] = true;
        }
        grew = true;
      }
    }
  }
  const auto chosen_in_this_step = [&](std::size_t v) {
    return std::ranges::all_of(LeavesOf(variables_[v]), [&](LeafId leaf) {
      return depth[leaf.at] == 0;
    });
  };
  const auto needed_now = [&](std::size_t v) {
    return unstated.empty() ||
           std::ranges::any_of(LeavesOf(variables_[v]), is_needed);
  };
  // What the rest waits for is held where nothing it waits for comes first,
  // and with it whatever is chosen before it: a `randc` variable, which is
  // solved before the others even where a part not yet stated then fails the
  // call for it (LRM 18.4.2), and one in a set before the lowest it is chosen
  // in (LRM 18.5.9). What shares a set with it is chosen again once it is held,
  // since only it is a state variable to what waits (LRM 18.5.7.1, 18.5.11).
  std::unordered_map<std::uint32_t, std::size_t> lowest;
  std::vector<std::size_t> held;
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    if (!awaited.contains(v) || !chosen_in_this_step(v) || !needed_now(v)) {
      continue;
    }
    held.push_back(v);
    for (const LeafId leaf : LeavesOf(variables_[v])) {
      const auto [at, fresh] =
          lowest.try_emplace(group[leaf.at], height[leaf.at]);
      if (!fresh) {
        at->second = std::min(at->second, height[leaf.at]);
      }
    }
  }
  if (held.empty()) {
    throw InternalError(
        "ConstraintProblem: nothing the description waits for can be chosen "
        "first -- please report this as a bug");
  }
  std::vector<Place> drawn_ahead;
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    const Variable& variable = variables_[v];
    if (awaited.contains(v) || !chosen_in_this_step(v)) {
      continue;
    }
    const std::vector<LeafId> leaves = LeavesOf(variable);
    if (std::ranges::any_of(leaves, [&](LeafId leaf) {
          const auto at = lowest.find(group[leaf.at]);
          return at != lowest.end() &&
                 (variable.cyclic ||
                  (needed_now(v) && height[leaf.at] > at->second));
        })) {
      held.push_back(v);
      // A `randc` variable is state to every other, so its value stays.
      if (!variable.cyclic) {
        drawn_ahead.push_back(BitsOf(leaves).front().first);
      }
    }
  }
  return HoldValues{
      .values = Chosen(held), .drawn_ahead = std::move(drawn_ahead)};
}

auto ConstraintProblem::ValueWith(TermId term, const LeafTerms& chosen)
    -> TermValue {
  const std::array restated{&term};
  terms_.Substitute(restated, chosen);
  const auto words = terms_.ConstantOf(term);
  if (!words.has_value()) {
    throw InternalError(
        "ConstraintProblem: a value is read before all of it is chosen -- "
        "please report this as a bug");
  }
  return {words->begin(), words->end()};
}

auto ConstraintProblem::ChooseCycles(CallDraws& draws, TiedVariables& tied)
    -> bool {
  for (const std::size_t v : tied.variables) {
    const Variable& variable = variables_[v];
    if (!variable.cyclic) {
      continue;
    }
    const auto kept = std::ranges::find(
        cycles_, variable.place, &std::pair<Place, ConstraintCycle*>::first);
    if (kept == cycles_.end()) {
      throw InternalError(
          "ConstraintProblem: a 'randc' variable has no cycle -- please report "
          "this as a bug");
    }
    ConstraintCycle* cycle = kept->second;
    const TermId value = Value(variable.place);
    const std::uint32_t width = terms_.WidthOf(value);
    // The value at a position of the cycle: the member at that position for a
    // variable of an enumerated type, which runs through its members, and the
    // position itself for any other. A member holding x or z, which no
    // constraint gives a variable (LRM 18.3), is no value.
    const auto value_at = [&](std::uint64_t position) -> std::optional<TermId> {
      if (!variable.members.has_value()) {
        return terms_.Number(position, width);
      }
      const value::ConstIntegralView member =
          variable.members->MemberAt(position);
      if (value::HasUnknown(member)) {
        return std::nullopt;
      }
      return terms_.Constant(member.value, width);
    };
    const auto position_of = [&](const TermValue& drawn) -> std::uint64_t {
      if (!variable.members.has_value()) {
        return drawn.front();
      }
      return variable.members
          ->PositionOf({.value = drawn, .unknown = {}, .width = width})
          .value();
    };
    // A variable no constraint reaches takes the permutation's next position.
    // One a constraint reaches, or some of which is held, takes a position
    // drawn uniformly among those that allows and this permutation has not yet
    // taken, which is a random permutation of the allowed values (LRM 18.4.2).
    const ChosenPart& first = variable.parts.front();
    const bool constrained =
        first.width != width ||
        std::ranges::binary_search(
            terms_.LeavesRead(tied.conditions), first.leaf);
    const auto choose = [&] -> std::optional<LeafTerms> {
      if (!constrained) {
        return LeafTerms{
            {first.leaf, value_at(cycle->ValueAt(cycle->Cursor())).value()}};
      }
      std::vector<TermId> untaken = tied.conditions;
      for (const std::uint64_t taken :
           std::set(cycle->Taken().begin(), cycle->Taken().end())) {
        if (const std::optional<TermId> at = value_at(taken)) {
          untaken.push_back(terms_.Not(terms_.Equal(value, *at)));
        }
      }
      return DrawLeaves(draws, untaken, LeavesOf(variable));
    };
    std::optional<LeafTerms> chosen = choose();
    if (!chosen.has_value()) {
      // None left in this permutation meets the constraints, so another is
      // begun (LRM 18.4.2).
      cycle->Restart(draws.Generator());
      chosen = choose();
    }
    if (!chosen.has_value()) {
      return false;
    }
    cycled_.push_back(
        CycleTaken{
            .variable = variable.place,
            .position = position_of(ValueWith(value, *chosen))});
    Choose(tied, *chosen);
  }
  return true;
}

auto ConstraintProblem::Tie() -> std::optional<std::vector<TiedVariables>> {
  const LeavesOfConstraints read = EveryLeafRead();
  const std::vector<std::uint32_t> group = Groups(read);
  std::map<std::uint32_t, TiedVariables> tied;
  for (std::size_t i = 0; i < hard_.size(); ++i) {
    const Hard& hard = hard_[i];
    // A constraint reading nothing the call chooses is a check of the values
    // held (LRM 18.11.1).
    if (read.hard[i].empty()) {
      if (terms_.IsHeld(hard.asks.condition, false)) {
        return std::nullopt;
      }
      continue;
    }
    TiedVariables& at = tied[group[read.hard[i].front().at]];
    at.conditions.push_back(hard.asks.condition);
    if (hard.asks.weighing.has_value()) {
      at.weighings.push_back(*hard.asks.weighing);
    }
    if (hard.from_program) {
      std::ranges::copy(
          terms_.LeavesNamed(TermsOf(hard.asks)), std::back_inserter(at.named));
    }
  }
  // A soft constraint stated later outranks one stated earlier (LRM
  // 18.5.13.1).
  for (std::size_t i = soft_.size(); i-- > 0;) {
    if (!read.soft[i].empty()) {
      const Constraint asks = Asked(soft_[i]);
      tied[group[read.soft[i].front().at]].soft.push_back(
          SoftOfGroup{
              .asks = asks, .named = terms_.LeavesNamed(TermsOf(asks))});
    }
  }
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    if (!variables_[v].parts.empty()) {
      tied[group[variables_[v].parts.front().leaf.at]].variables.push_back(v);
    }
  }
  std::vector<TiedVariables> groups;
  groups.reserve(tied.size());
  for (auto& [leader, one] : tied) {
    groups.push_back(std::move(one));
  }
  return groups;
}

void ConstraintProblem::Choose(TiedVariables& tied, const LeafTerms& chosen) {
  answer_.insert(chosen.begin(), chosen.end());
  std::vector<TermId*> terms;
  const auto add = [&](TermId& term) { terms.push_back(&term); };
  std::ranges::for_each(tied.conditions, add);
  for (Weighing& weighing : tied.weighings) {
    VisitTermsOfWeighing(weighing, add);
  }
  for (SoftOfGroup& soft : tied.soft) {
    VisitTermsOfConstraint(soft.asks, add);
  }
  terms_.Substitute(terms, chosen);
}

auto ConstraintProblem::KeepSoftAndLengths(TiedVariables& tied) -> bool {
  // The soft constraints are kept where they can be, the first ranked first.
  // One not kept is as though it were never stated (LRM 18.5.13), so it weighs
  // nothing either.
  if (!tied.soft.empty()) {
    std::vector<TermId> ranked;
    ranked.reserve(tied.soft.size());
    for (const SoftOfGroup& soft : tied.soft) {
      ranked.push_back(soft.asks.condition);
    }
    const std::optional<std::vector<bool>> kept =
        KeptAmong(terms_, tied.conditions, ranked, work_);
    if (!kept.has_value()) {
      return false;
    }
    Keep(tied.soft, *kept);
    for (const SoftOfGroup& soft : tied.soft) {
      tied.conditions.push_back(soft.asks.condition);
      if (soft.asks.weighing.has_value()) {
        tied.weighings.push_back(*soft.asks.weighing);
      }
      std::ranges::copy(soft.named, std::back_inserter(tied.named));
    }
    tied.soft.clear();
  }

  // A size no hard constraint of the program names, and no soft one the
  // answer keeps, keeps the length the array had (LRM 18.4).
  LeafTerms kept_lengths;
  for (const std::size_t v : tied.variables) {
    const Variable& variable = variables_[v];
    if (!variable.size_of.has_value()) {
      continue;
    }
    const LeafId size = variable.parts.front().leaf;
    if (!std::ranges::contains(tied.named, size)) {
      kept_lengths.emplace(
          size,
          terms_.Number(arrays_[*variable.size_of].count_before, kSizeWidth));
    }
  }
  if (!kept_lengths.empty()) {
    Choose(tied, kept_lengths);
  }
  return true;
}

auto ConstraintProblem::LeavesLeft(const TiedVariables& tied) const
    -> std::vector<LeafId> {
  std::vector<LeafId> left;
  for (const std::size_t v : tied.variables) {
    for (const LeafId leaf : LeavesOf(variables_[v])) {
      if (!answer_.contains(leaf)) {
        left.push_back(leaf);
      }
    }
  }
  return left;
}

auto ConstraintProblem::Solve(CallDraws& draws) -> bool {
  PartAtOrderings();
  answer_.clear();
  cycled_.clear();
  const std::vector<std::size_t> height = Heights().value();
  auto tied = Tie();
  return tied.has_value() &&
         std::ranges::all_of(*tied, [&](TiedVariables& each) {
           return SolveTied(draws, std::move(each), height);
         });
}

auto ConstraintProblem::SolveTied(
    CallDraws& draws, TiedVariables tied, std::span<const std::size_t> height)
    -> bool {
  if (!ChooseCycles(draws, tied) || !KeepSoftAndLengths(tied)) {
    return false;
  }

  // A subject the call does not choose has nothing left to weigh.
  std::erase_if(tied.weighings, [&](const Weighing& weighing) {
    return terms_.ConstantOf(weighing.subject).has_value();
  });
  std::ranges::sort(tied.weighings, {}, &Weighing::distribution);

  // The sets are drawn from the highest parts to those of height zero. That
  // last one is drawn whatever is left in it, since only then is every
  // distribution's subject complete and every constraint decided.
  std::map<std::size_t, std::vector<LeafId>, std::greater<>> sets;
  sets.try_emplace(0);
  for (const LeafId leaf : LeavesLeft(tied)) {
    sets[height[leaf.at]].push_back(leaf);
  }
  for (const auto& [set, leaves] : sets) {
    // Every distribution of a value complete once this set is drawn weighs it
    // first (LRM 18.5.3).
    std::vector<Weighing> due;
    std::vector<Weighing> later;
    for (Weighing& weighing : tied.weighings) {
      const bool complete = std::ranges::all_of(
          terms_.LeavesRead(std::span(&weighing.subject, 1)),
          [&](LeafId leaf) { return height[leaf.at] >= set; });
      (complete ? due : later).push_back(std::move(weighing));
    }
    tied.weighings = std::move(later);
    if (!WeighAll(draws, tied.conditions, std::move(due), leaves)) {
      return false;
    }
    const std::optional<LeafTerms> drawn =
        DrawLeaves(draws, tied.conditions, leaves);
    if (!drawn.has_value()) {
      return false;
    }
    // Only a set still to be drawn reads what this one came to.
    if (set == 0) {
      answer_.insert(drawn->begin(), drawn->end());
    } else {
      Choose(tied, *drawn);
    }
  }
  return true;
}

auto ConstraintProblem::WeighAll(
    CallDraws& draws, std::vector<TermId>& conditions,
    std::vector<Weighing> due, std::span<const LeafId> set) -> bool {
  while (!due.empty()) {
    // An item picked can be what settles the numbers of another distribution,
    // so they are gone through until none is.
    HeldConditions held(terms_, conditions, ItemsOf(due), work_);
    for (bool picked = true; picked && !due.empty();) {
      std::vector<Weighing> unknown;
      for (Weighing& weighing : due) {
        if (auto candidates = Candidates(conditions, weighing)) {
          Pick(draws, conditions, held, *std::move(candidates));
        } else {
          unknown.push_back(std::move(weighing));
        }
      }
      picked = unknown.size() < due.size();
      due = std::move(unknown);
    }
    if (due.empty()) {
      break;
    }

    // The distributions taking no item from another by what their numbers come
    // to have them settled first, so each picks among every item it could.
    // Where each takes one, no order keeps the weights of all, and the first
    // stated is settled alone, which keeps its own.
    std::vector<std::size_t> first;
    for (std::size_t at = 0; at < due.size(); ++at) {
      if (!TakesAnItem(conditions, due, at)) {
        first.push_back(at);
      }
    }
    if (first.empty()) {
      first.push_back(0);
    }
    std::vector<TermId> read;
    for (const std::size_t at : first) {
      read.push_back(due[at].guard);
      std::ranges::copy(NumbersOf(due[at]), std::back_inserter(read));
    }
    std::vector<LeafId> asked = terms_.LeavesRead(read);
    asked.insert(asked.end(), set.begin(), set.end());
    std::ranges::sort(asked);
    const auto repeated = std::ranges::unique(asked);
    asked.erase(repeated.begin(), repeated.end());
    const std::optional<LeafTerms> drawn = DrawLeaves(draws, conditions, asked);
    if (!drawn.has_value()) {
      return false;
    }
    for (const std::size_t at : first) {
      // Numbers that take no item alone can take one beside those just held.
      if (at != first.front() && TakesAnItem(conditions, due, at)) {
        continue;
      }
      Weighing& weighing = due[at];
      Weighing settled = weighing;
      std::vector<TermId*> terms{&settled.guard};
      VisitNumbers(settled, [&](TermId& number) { terms.push_back(&number); });
      terms_.Substitute(terms, *drawn);
      conditions.push_back(terms_.Equal(weighing.guard, settled.guard));
      // The weights of a distribution that is not asked for weigh nothing, so
      // they are left as they are.
      if (terms_.IsHeld(settled.guard, true)) {
        const std::vector<TermId> numbers = NumbersOf(weighing);
        const std::vector<TermId> values = NumbersOf(settled);
        for (std::size_t i = 0; i < numbers.size(); ++i) {
          conditions.push_back(terms_.Equal(numbers[i], values[i]));
        }
      }
      weighing = std::move(settled);
    }
  }
  return true;
}

auto ConstraintProblem::ItemsOf(std::span<const Weighing> due)
    -> std::vector<TermId> {
  std::size_t count = 0;
  for (const Weighing& weighing : due) {
    count += weighing.items.size();
  }
  std::vector<TermId> members;
  members.reserve(count);
  for (const Weighing& weighing : due) {
    for (const WeighedItem& item : weighing.items) {
      members.push_back(item.member);
    }
  }
  return members;
}

auto ConstraintProblem::TakesAnItem(
    std::span<const TermId> conditions, std::span<const Weighing> due,
    std::size_t at) -> bool {
  if (due.size() == 1) {
    return false;
  }
  std::vector<std::vector<TermId>> items;
  std::size_t most_items = 0;
  for (const Weighing& weighing : due) {
    items.push_back(ItemsLeft(conditions, weighing));
    most_items = std::max(most_items, items.back().size());
  }
  const std::optional<std::vector<TermId>> ways =
      WaysToSettle(conditions, due[at]);
  if (!ways.has_value()) {
    return LeavesFewerValues(conditions, due, items, at);
  }
  std::vector<std::size_t> others;
  std::vector<TermId> guards;
  for (std::size_t other = 0; other < due.size(); ++other) {
    if (other != at) {
      others.push_back(other);
      guards.push_back(due[other].guard);
    }
  }
  return std::ranges::any_of(*ways, [&](TermId numbers) {
    std::vector<TermId> beside(conditions.begin(), conditions.end());
    beside.push_back(numbers);
    const std::vector<bool> asked =
        PossibleAmong(terms_, beside, guards, work_);
    // One answer holding an item of each shows at once that none of these is
    // taken; only where there is none is each asked about.
    std::vector<TermId> together;
    std::vector<std::vector<TermId>> apart;
    for (std::size_t nth = 0; nth < most_items; ++nth) {
      TermId all = terms_.Bool(true);
      std::vector<TermId>& each = apart.emplace_back();
      for (std::size_t i = 0; i < others.size(); ++i) {
        if (asked[i] && nth < items[others[i]].size()) {
          each.push_back(items[others[i]][nth]);
          all = terms_.And(all, each.back());
        }
      }
      together.push_back(all);
    }
    const std::vector<bool> held =
        PossibleAmong(terms_, beside, together, work_);
    std::vector<TermId> doubtful;
    for (std::size_t nth = 0; nth < most_items; ++nth) {
      if (!held[nth]) {
        std::ranges::copy(apart[nth], std::back_inserter(doubtful));
      }
    }
    return std::ranges::contains(
        PossibleAmong(terms_, beside, doubtful, work_), false);
  });
}

auto ConstraintProblem::LeavesFewerValues(
    std::span<const TermId> conditions, std::span<const Weighing> due,
    std::span<const std::vector<TermId>> items, std::size_t at) -> bool {
  // Where the distribution is not asked for, its bounds and weights come to
  // one thing.
  const Weighing& weighing = due[at];
  std::vector<TermId> counted{weighing.guard};
  for (const TermId number : NumbersOf(weighing)) {
    counted.push_back(terms_.Select(
        weighing.guard, number, terms_.Number(0, terms_.WidthOf(number))));
  }
  const auto values_beside = [&](TermId more) {
    std::vector<TermId> beside(conditions.begin(), conditions.end());
    beside.push_back(more);
    return CountValues(terms_, beside, counted, work_);
  };
  for (std::size_t other = 0; other < due.size(); ++other) {
    if (other == at) {
      continue;
    }
    const std::optional<Natural> asked = values_beside(due[other].guard);
    // An item is picked only where its distribution is asked for, so the
    // values beside it are among those beside the guard, and all of them where
    // there are as many.
    if (!asked.has_value() ||
        std::ranges::any_of(items[other], [&](TermId item) {
          return values_beside(item) != asked;
        })) {
      return true;
    }
  }
  return false;
}

auto ConstraintProblem::ItemsLeft(
    std::span<const TermId> conditions, const Weighing& weighing)
    -> std::vector<TermId> {
  std::vector<TermId> items;
  items.reserve(weighing.items.size());
  for (const WeighedItem& item : weighing.items) {
    items.push_back(terms_.And(
        weighing.guard, terms_.And(item.member, terms_.AnyBit(item.weight))));
  }
  Keep(items, PossibleAmong(terms_, conditions, items, work_));
  return items;
}

auto ConstraintProblem::WaysToSettle(
    std::span<const TermId> conditions, const Weighing& weighing)
    -> std::optional<std::vector<TermId>> {
  // Enough for a weight of a few bits; past it, counting costs less than asking
  // about each.
  constexpr std::size_t kMostValues = 16;
  const std::vector<TermId> numbers = NumbersOf(weighing);
  std::vector<TermId> asked(conditions.begin(), conditions.end());
  asked.push_back(weighing.guard);
  const auto values = ValuesUpTo(terms_, asked, numbers, kMostValues, work_);
  if (!values.has_value()) {
    return std::nullopt;
  }
  std::vector<TermId> ways;
  const TermId not_asked = terms_.Not(weighing.guard);
  if (PossibleAmong(terms_, conditions, std::span(&not_asked, 1), work_)
          .front()) {
    ways.push_back(not_asked);
  }
  for (const std::vector<TermValue>& each : *values) {
    TermId way = weighing.guard;
    for (std::size_t i = 0; i < numbers.size(); ++i) {
      const TermId value = terms_.Constant(each[i], terms_.WidthOf(numbers[i]));
      way = terms_.And(way, terms_.Equal(numbers[i], value));
    }
    ways.push_back(way);
  }
  return ways;
}

auto ConstraintProblem::KnownValues(
    std::span<const TermId> conditions, std::span<const TermId> numbers)
    -> std::optional<std::vector<TermValue>> {
  std::vector<TermValue> held;
  for (const TermId number : numbers) {
    if (const auto words = terms_.ConstantOf(number)) {
      held.emplace_back(words->begin(), words->end());
    } else {
      held.emplace_back(value::WordCountForBits(terms_.WidthOf(number)), 0);
    }
  }
  if (std::ranges::all_of(numbers, [&](TermId number) {
        return terms_.ConstantOf(number).has_value();
      })) {
    return held;
  }
  auto values = ValuesUpTo(terms_, conditions, numbers, 1, work_);
  if (!values.has_value()) {
    return std::nullopt;
  }
  return values->empty() ? held : std::move(values->front());
}

auto ConstraintProblem::Candidates(
    std::span<const TermId> conditions, const Weighing& weighing)
    -> std::optional<std::vector<WeightedValues>> {
  std::vector<WeightedValues> candidates;
  const auto asked = KnownValues(conditions, std::span(&weighing.guard, 1));
  if (!asked.has_value()) {
    return std::nullopt;
  }
  if (asked->front().front() == 0) {
    return candidates;
  }
  const auto numbers = KnownValues(conditions, NumbersOf(weighing));
  if (!numbers.has_value()) {
    return std::nullopt;
  }
  // A range's bounds in the order it compares them: a signed bound has its
  // sign bit turned over, which orders two's complement values as unsigned
  // ones.
  const std::uint32_t sign = terms_.WidthOf(weighing.subject) - 1;
  const auto ordered = [&](TermValue bound) {
    if (weighing.is_signed) {
      bound[sign / kWordBits] ^= std::uint64_t{1} << (sign % kWordBits);
    }
    return Natural::FromWords(bound);
  };
  auto next = numbers->begin();
  for (const WeighedItem& item : weighing.items) {
    Natural count{1};
    if (item.range.has_value()) {
      const Natural first = ordered(*next++);
      const Natural last = ordered(*next++);
      if (item.range->per_value) {
        count = last < first ? Natural{} : last - first + Natural{1};
      }
    }
    Natural weight = Natural::FromWords(*next++) * count;
    if (!weight.IsZero()) {
      candidates.push_back(
          WeightedValues{.member = item.member, .weight = std::move(weight)});
    }
  }
  return candidates;
}

void ConstraintProblem::Pick(
    CallDraws& draws, std::vector<TermId>& conditions, HeldConditions& held,
    std::vector<WeightedValues> candidates) {
  // An item the constraints leave no value of is out of the weighing. The
  // distribution is itself one of them, so they leave some value of the last
  // item standing wherever they leave the call an answer.
  while (candidates.size() > 1) {
    Natural total;
    for (const WeightedValues& candidate : candidates) {
      total = total + candidate.weight;
    }
    Natural point = Natural::DrawBelow(draws.Generator(), total);
    std::size_t picked = 0;
    while (!(point < candidates[picked].weight)) {
      point = point - candidates[picked].weight;
      ++picked;
    }
    const TermId member = candidates[picked].member;
    if (held.Take(member)) {
      conditions.push_back(member);
      return;
    }
    candidates.erase(candidates.begin() + static_cast<std::ptrdiff_t>(picked));
  }
  for (const WeightedValues& last : candidates) {
    conditions.push_back(last.member);
    held.Require(last.member);
  }
}

auto ConstraintProblem::DrawLeaves(
    CallDraws& draws, std::span<const TermId> conditions,
    std::span<const LeafId> leaves) -> std::optional<LeafTerms> {
  std::vector<TermId> asked;
  asked.reserve(leaves.size());
  for (const LeafId leaf : leaves) {
    asked.push_back(terms_.TermOf(leaf));
  }
  DrawRng& generator = draws.Generator();
  const std::optional<DrawnValues> drawn =
      ValuesToDraw(terms_, conditions, asked, work_).Draw(generator, work_);
  if (!drawn.has_value()) {
    return std::nullopt;
  }
  if (!drawn->uniform) {
    draws.ReportUnequalChances();
  }
  LeafTerms chosen;
  for (std::size_t i = 0; i < leaves.size(); ++i) {
    chosen.emplace(
        leaves[i], terms_.Constant(drawn->values[i], terms_.WidthOf(asked[i])));
  }
  return chosen;
}

}  // namespace lyra::runtime
