#include "lyra/runtime/constraint_answers.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <list>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <span>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_bits.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_division.hpp"
#include "lyra/runtime/constraint_sat.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/counted_solutions.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

// How many bytes the answers kept and the questions keying them hold together,
// past which the one asked for longest ago is let go.
constexpr std::size_t kKeptBytes = std::size_t{64} << 20U;

// What a question asks of the terms after its conditions.
struct AskDistribution {
  QuestionBudget budget;

  auto operator==(const AskDistribution&) const -> bool = default;
};
// The same of one part of such a question, worked out without asking about
// parts of its own. Each term is at most a word wide.
struct AskPartDistribution {
  QuestionBudget budget;

  auto operator==(const AskPartDistribution&) const -> bool = default;
};
struct AskCount {
  QuestionBudget budget;

  auto operator==(const AskCount&) const -> bool = default;
};
struct AskValues {
  std::size_t limit;

  auto operator==(const AskValues&) const -> bool = default;
};
struct AskPossible {
  auto operator==(const AskPossible&) const -> bool = default;
};
struct AskKept {
  auto operator==(const AskKept&) const -> bool = default;
};
// What the conditions leave, to take the terms asked about one at a time from.
struct AskHeld {
  auto operator==(const AskHeld&) const -> bool = default;
};
struct AskLargest {
  auto operator==(const AskLargest&) const -> bool = default;
};
using Ask = std::variant<
    AskDistribution, AskPartDistribution, AskCount, AskValues, AskPossible,
    AskKept, AskHeld, AskLargest>;

struct Question {
  ConditionedTerms stated;
  Ask ask;

  auto operator==(const Question&) const -> bool = default;

  struct Hash {
    auto operator()(const Question& question) const -> std::size_t {
      std::size_t seed = ConditionedTerms::Hash{}(question.stated);
      base::HashCombine(seed, question.ask.index());
      const auto combine = [&](const QuestionBudget& budget) {
        base::HashCombine(seed, budget.nodes);
        base::HashCombine(seed, budget.work);
      };
      std::visit(
          Overloaded{
              [&](const AskDistribution& of) { combine(of.budget); },
              [&](const AskPartDistribution& of) { combine(of.budget); },
              [&](const AskCount& of) { combine(of.budget); },
              [&](const AskValues& of) { base::HashCombine(seed, of.limit); },
              [](const AskPossible&) {}, [](const AskKept&) {},
              [](const AskHeld&) {}, [](const AskLargest&) {}},
          question.ask);
      return seed;
    }
  };
};

// The bits of some values, as inputs of a circuit: a bit that is one is itself,
// and any other is an input of its own tied to be equal to it, so that the
// values are given by the inputs, a value of the inputs to each of theirs.
class AskedBits {
 public:
  AskedBits(ConstraintCircuit& circuit, std::span<const CircuitBits> values) {
    std::unordered_map<std::uint32_t, std::size_t> place_of;
    for (const CircuitBits& value : values) {
      widths_.push_back(value.size());
      for (const CircuitLiteral bit : value) {
        if (bit.IsConstant()) {
          bits_.push_back(
              {.place = std::nullopt, .inverted = bit == kTrueLiteral});
          continue;
        }
        const auto [found, added] =
            place_of.try_emplace(bit.Node(), inputs_.size());
        if (added) {
          CircuitLiteral input = CircuitLiteral::Of(bit.Node());
          if (!circuit.IsInput(bit.Node())) {
            const CircuitLiteral computed = input;
            input = circuit.Input();
            tie_ = circuit.And(tie_, circuit.Xor(input, computed).Negated());
          }
          inputs_.push_back(circuit.InputIndex(input.Node()));
        }
        bits_.push_back({.place = found->second, .inverted = bit.IsNegated()});
      }
    }
  }

  [[nodiscard]] auto Inputs() const -> std::span<const std::uint32_t> {
    return inputs_;
  }
  // What holds where each input of its own is the bit it stands for.
  [[nodiscard]] auto Tie() const -> CircuitLiteral {
    return tie_;
  }
  // The values where the inputs hold `held`.
  [[nodiscard]] auto ValuesOf(const std::vector<bool>& held) const
      -> std::vector<TermValue> {
    constexpr std::size_t kWordBits = 64;
    std::vector<TermValue> values;
    values.reserve(widths_.size());
    std::size_t next = 0;
    for (const std::size_t width : widths_) {
      TermValue& words = values.emplace_back(value::WordCountForBits(width), 0);
      for (std::size_t i = 0; i < width; ++i) {
        const Bit& bit = bits_[next++];
        const bool input = bit.place.has_value() && held[*bit.place];
        if (input != bit.inverted) {
          words[i / kWordBits] |= std::uint64_t{1} << (i % kWordBits);
        }
      }
    }
    return values;
  }

 private:
  // The input at a place, or false where it is none's, read inverted or not.
  struct Bit {
    std::optional<std::size_t> place;
    bool inverted;
  };

  std::vector<std::uint32_t> inputs_;
  CircuitLiteral tie_ = kTrueLiteral;
  std::vector<std::size_t> widths_;
  std::vector<Bit> bits_;
};

// The bits of a question's conditions and of the terms it asks about.
struct QuestionInBits {
  ConstraintCircuit circuit;
  std::vector<CircuitLiteral> conditions;
  std::vector<CircuitBits> asked;

  QuestionInBits(const ConditionedTerms& stated, RandomizeWork& work) {
    const std::vector<CircuitBits> bits =
        BitsOf(stated.text.list, circuit, work);
    for (std::size_t i = 0; i < stated.text.roots.size(); ++i) {
      const CircuitBits& root = bits[stated.text.roots[i].at];
      if (i < stated.conditions) {
        conditions.push_back(root.front());
      } else {
        asked.push_back(root);
      }
    }
  }

  void RequireConditions(ConstraintSat& sat) const {
    for (const CircuitLiteral condition : conditions) {
      sat.Require(condition);
    }
  }
};

// A solver over the bits of a question, told its conditions.
struct SolverOverBits {
  QuestionInBits bits;
  ConstraintSat sat;

  SolverOverBits(const ConditionedTerms& stated, RandomizeWork& work)
      : bits(stated, work), sat(bits.circuit, work) {
    bits.RequireConditions(sat);
  }
};

// The conditions of a question, and some of the terms it asks about taken with
// them, each a condition itself. What can hold beside them is asked of a search
// over whole values, and what that does not settle of one solver over their
// bits, made then, and told each condition once.
class ConditionsTaken {
 public:
  ConditionsTaken(ConditionedTerms stated, RandomizeWork& work)
      : stated_(std::make_shared<const ConditionedTerms>(std::move(stated))),
        search_(*stated_, work),
        work_(&work) {
    const std::optional<bool> found = search_.Hold();
    hold_ = found.has_value() ? *found : Solver().Satisfiable({});
  }
  // What `other` holds, for a call that goes on from it with work of its own. A
  // solver `other` made is left to it.
  ConditionsTaken(const ConditionsTaken& other, RandomizeWork& work)
      : stated_(other.stated_),
        search_(other.search_, work),
        work_(&work),
        hold_(other.hold_),
        taken_(other.taken_) {
  }

  // Whether the conditions can hold together.
  [[nodiscard]] auto Hold() const -> bool {
    return hold_;
  }
  [[nodiscard]] auto Satisfiable(std::size_t asked) -> bool {
    if (!hold_) {
      return false;
    }
    if (const std::optional<bool> found = search_.Satisfiable(asked)) {
      return *found;
    }
    ConstraintSat& solver = Solver();
    return solver.Satisfiable(solver_->bits.asked[asked]);
  }
  // Takes the term at `asked` where it can hold beside every one taken, and
  // answers whether it can.
  auto Take(std::size_t asked) -> bool {
    if (!Satisfiable(asked)) {
      return false;
    }
    search_.Require(asked);
    taken_.push_back(asked);
    if (solver_ != nullptr) {
      solver_->sat.Require(solver_->bits.asked[asked].front());
    }
    return true;
  }

  [[nodiscard]] auto HeldBytes() const -> std::size_t {
    return sizeof(ConditionsTaken) + stated_->text.HeldBytes() +
           search_.HeldBytes();
  }

 private:
  // The solver, told everything taken.
  [[nodiscard]] auto Solver() -> ConstraintSat& {
    if (solver_ == nullptr) {
      solver_ = std::make_unique<SolverOverBits>(*stated_, *work_);
      for (const std::size_t asked : taken_) {
        solver_->sat.Require(solver_->bits.asked[asked].front());
      }
    }
    return solver_->sat;
  }

  std::shared_ptr<const ConditionedTerms> stated_;
  SearchedConditions search_;
  RandomizeWork* work_;
  bool hold_ = false;
  // The places of those taken.
  std::vector<std::size_t> taken_;
  std::unique_ptr<SolverOverBits> solver_;
};

// What taking one term after another was found to do, from the conditions
// alone on: a step is one term, taken or refused, and leads to where the next
// one begins. They are worked out as they are met (as RE2 builds the states of
// its automaton while it matches), so what was once asked is not worked out
// again, and how many are kept is bounded.
class KnownSteps {
 public:
  using Place = std::uint32_t;
  static constexpr Place kStart = 0;

  struct Step {
    bool taken = false;
    // What working it out spent, which one that is known spends too.
    std::size_t cost = 0;
    Place next = kStart;
  };

  [[nodiscard]] auto Find(Place from, std::size_t asked) const
      -> std::optional<Step> {
    const std::scoped_lock lock(mutex_);
    const auto it = steps_.find({from, asked});
    return it != steps_.end() ? std::optional(it->second) : std::nullopt;
  }

  // Keeps what asking for `asked` was found to do, and answers where it leads;
  // none where no more are kept.
  auto Add(Place from, std::size_t asked, bool taken, std::size_t cost)
      -> std::optional<Place> {
    const std::scoped_lock lock(mutex_);
    if (steps_.size() == kMostSteps) {
      return std::nullopt;
    }
    const auto [it, added] = steps_.try_emplace(
        std::pair{from, asked},
        Step{
            .taken = taken,
            .cost = cost,
            .next = static_cast<Place>(steps_.size() + 1)});
    return it->second.next;
  }

  // The most it comes to hold.
  static constexpr auto MostBytes() -> std::size_t {
    // What a node of the map holds beside its entry.
    constexpr std::size_t kNodeBytes = 4 * sizeof(void*);
    return kMostSteps * (sizeof(decltype(steps_)::value_type) + kNodeBytes);
  }

 private:
  static constexpr std::size_t kMostSteps = 512;

  mutable std::mutex mutex_;
  std::map<std::pair<Place, std::size_t>, Step> steps_;
};

struct DistributionAnswer {
  CountedSolutions solutions;
};
struct CountAnswer {
  std::optional<Natural> count;
};
struct ValuesAnswer {
  std::optional<std::vector<std::vector<TermValue>>> values;
};
struct PossibleAnswer {
  std::vector<bool> possible;
};
struct KeptAnswer {
  std::optional<std::vector<bool>> kept;
};
struct HeldAnswer {
  std::unique_ptr<const ConditionsTaken> conditions;
  // What the calls that went on from the conditions found.
  std::unique_ptr<KnownSteps> steps;
};
struct LargestAnswer {
  std::optional<std::vector<std::uint64_t>> largest;
};
using Answer = std::variant<
    DistributionAnswer, CountAnswer, ValuesAnswer, PossibleAnswer, KeptAnswer,
    HeldAnswer, LargestAnswer>;

// The solutions a distribution holds, which live as long as the answer does.
auto SolutionsOf(std::shared_ptr<const Answer> answer)
    -> std::shared_ptr<const CountedSolutions> {
  const CountedSolutions& solutions =
      std::get<DistributionAnswer>(*answer).solutions;
  return {std::move(answer), &solutions};
}

auto BytesOf(const std::vector<TermValue>& values) -> std::size_t {
  std::size_t bytes = sizeof(std::vector<TermValue>);
  for (const TermValue& value : values) {
    bytes += sizeof(TermValue) + (value.size() * sizeof(std::uint64_t));
  }
  return bytes;
}

auto BytesOf(const Answer& answer) -> std::size_t {
  return sizeof(Answer) +
         std::visit(
             Overloaded{
                 [](const DistributionAnswer& of) {
                   return of.solutions.HeldBytes();
                 },
                 [](const CountAnswer& of) {
                   return of.count.has_value() ? of.count->HeldBytes() : 0;
                 },
                 [](const ValuesAnswer& of) {
                   std::size_t bytes = 0;
                   if (of.values.has_value()) {
                     for (const std::vector<TermValue>& values : *of.values) {
                       bytes += BytesOf(values);
                     }
                   }
                   return bytes;
                 },
                 [](const PossibleAnswer& of) {
                   return of.possible.size() / 8;
                 },
                 [](const KeptAnswer& of) {
                   return of.kept.has_value() ? of.kept->size() / 8 : 0;
                 },
                 [](const HeldAnswer& of) {
                   return of.conditions->HeldBytes() + KnownSteps::MostBytes();
                 },
                 [](const LargestAnswer& of) {
                   return of.largest.has_value()
                              ? of.largest->size() * sizeof(std::uint64_t)
                              : 0;
                 }},
             answer);
}

auto BytesOf(const Question& question) -> std::size_t {
  return sizeof(Question) + question.stated.text.HeldBytes();
}

// The answer to `question`, each part of a distribution being what `parts`
// answers. It follows from the text of the question alone, and so does what
// working it out spends of `work`.
auto ComputeAnswer(
    const Question& question, const PartAnswers& parts, RandomizeWork& work)
    -> Answer {
  const ConditionedTerms stated{
      .text = DivisionsSimplified(
          question.stated.text, question.stated.conditions, work),
      .conditions = question.stated.conditions};
  const std::size_t asked = stated.text.roots.size() - stated.conditions;
  return std::visit(
      Overloaded{
          [&](const AskDistribution& of) -> Answer {
            return DistributionAnswer{
                .solutions = CountedSolutions(stated, of.budget, parts, work)};
          },
          [&](const AskPartDistribution& of) -> Answer {
            return DistributionAnswer{
                .solutions = CountedSolutions(stated, of.budget, work)};
          },
          [&](const AskCount& of) -> Answer {
            return CountAnswer{
                .count = CountWithinBudget(stated, of.budget, work)};
          },
          [&](const AskValues& of) -> Answer {
            QuestionInBits in_bits(stated, work);
            const AskedBits inputs(in_bits.circuit, in_bits.asked);
            ConstraintSat sat(in_bits.circuit, work);
            in_bits.RequireConditions(sat);
            sat.Require(inputs.Tie());
            const std::optional<std::vector<std::vector<bool>>> listed =
                std::move(sat).Answers(inputs.Inputs(), of.limit, work.Left());
            if (!listed.has_value()) {
              return ValuesAnswer{.values = std::nullopt};
            }
            std::vector<std::vector<TermValue>> values;
            values.reserve(listed->size());
            for (const std::vector<bool>& held : *listed) {
              values.push_back(inputs.ValuesOf(held));
            }
            return ValuesAnswer{.values = std::move(values)};
          },
          [&](const AskPossible&) -> Answer {
            ConditionsTaken taken(stated, work);
            std::vector<bool> possible;
            possible.reserve(asked);
            for (std::size_t i = 0; i < asked; ++i) {
              possible.push_back(taken.Satisfiable(i));
            }
            return PossibleAnswer{.possible = std::move(possible)};
          },
          [&](const AskKept&) -> Answer {
            ConditionsTaken taken(stated, work);
            if (!taken.Hold()) {
              return KeptAnswer{.kept = std::nullopt};
            }
            std::vector<bool> kept;
            kept.reserve(asked);
            for (std::size_t i = 0; i < asked; ++i) {
              kept.push_back(taken.Take(i));
            }
            return KeptAnswer{.kept = std::move(kept)};
          },
          [&](const AskHeld&) -> Answer {
            // A solver it needed is no part of what each call goes on from.
            return HeldAnswer{
                .conditions = std::make_unique<const ConditionsTaken>(
                    ConditionsTaken(stated, work), work),
                .steps = std::make_unique<KnownSteps>()};
          },
          [&](const AskLargest&) -> Answer {
            if (auto found = LargestBySearch(stated, work)) {
              return LargestAnswer{.largest = std::move(found->each)};
            }
            SolverOverBits solver(stated, work);
            ConstraintSat& sat = solver.sat;
            if (!sat.Satisfiable({})) {
              return LargestAnswer{.largest = std::nullopt};
            }
            std::vector<std::uint64_t> largest;
            largest.reserve(solver.bits.asked.size());
            for (const CircuitBits& number : solver.bits.asked) {
              // Each bit from the highest down is one where it can be beside
              // those above it.
              std::vector<CircuitLiteral> held;
              std::uint64_t value = 0;
              for (std::size_t i = number.size(); i-- > 0;) {
                held.push_back(number[i]);
                if (sat.Satisfiable(held)) {
                  value |= std::uint64_t{1} << i;
                } else {
                  held.back() = number[i].Negated();
                }
              }
              largest.push_back(value);
            }
            return LargestAnswer{.largest = std::move(largest)};
          }},
      question.ask);
}

// Counts `visits` of work as spent on finding what the calls asked.
void CountFinding(std::size_t visits) {
  if constexpr (kKeepsStatistics) {
    TheKeptWork().Randomizing().finding += visits;
  }
}

// The answers worked out so far, by their questions. Whether one is kept never
// changes what a call does, since working it out again gives the same, and one
// that is kept spends what working it out did.
class AnswerStore {
 public:
  auto Find(Question question, RandomizeWork& work)
      -> std::shared_ptr<const Answer> {
    {
      const std::scoped_lock lock(mutex_);
      if (const auto it = entries_.find(question); it != entries_.end()) {
        work.Spend(it->second.cost);
        recency_.splice(recency_.begin(), recency_, it->second.recency);
        return it->second.answer;
      }
    }
    const std::size_t before = work.Spent();
    // A part is a question of its own, so that one that stands in many is
    // worked out once.
    std::size_t of_parts = 0;
    const PartAnswers parts = [&](const ConditionedTerms& part,
                                  const QuestionBudget& budget) {
      const std::size_t before_part = work.Spent();
      auto found = SolutionsOf(
          Find({.stated = part, .ask = AskPartDistribution{budget}}, work));
      of_parts += work.Spent() - before_part;
      return found;
    };
    auto answer =
        std::make_shared<const Answer>(ComputeAnswer(question, parts, work));
    const std::size_t cost = work.Spent() - before;
    CountFinding(cost - of_parts);
    const std::size_t bytes = BytesOf(question) + BytesOf(*answer);
    const std::scoped_lock lock(mutex_);
    const auto [entry, added] = entries_.try_emplace(
        std::move(question),
        Entry{.answer = answer, .cost = cost, .bytes = bytes, .recency = {}});
    if (!added) {
      return entry->second.answer;
    }
    recency_.push_front(&entry->first);
    entry->second.recency = recency_.begin();
    kept_ += bytes;
    while (kept_ > kKeptBytes && recency_.size() > 1) {
      const auto oldest = entries_.find(*recency_.back());
      kept_ -= oldest->second.bytes;
      recency_.pop_back();
      entries_.erase(oldest);
    }
    return answer;
  }

 private:
  struct Entry {
    std::shared_ptr<const Answer> answer;
    // What working it out spent.
    std::size_t cost;
    std::size_t bytes;
    std::list<const Question*>::iterator recency;
  };

  std::mutex mutex_;
  std::unordered_map<Question, Entry, Question::Hash> entries_;
  // The keys of `entries_`, the one asked for last first.
  std::list<const Question*> recency_;
  std::size_t kept_ = 0;
};

// What `ask` asks about `asked` where every one of `conditions` holds.
auto QuestionOf(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, Ask ask) -> Question {
  // A condition that holds whatever is chosen is no part of what is asked.
  std::vector<TermId> roots;
  roots.reserve(conditions.size() + asked.size());
  for (const TermId condition : conditions) {
    if (!terms.IsHeld(condition, true)) {
      roots.push_back(condition);
    }
  }
  const std::size_t stated = roots.size();
  roots.insert(roots.end(), asked.begin(), asked.end());
  return Question{
      .stated = {.text = terms.Numbered(roots), .conditions = stated},
      .ask = ask};
}

auto AnswerTo(Question question, RandomizeWork& work)
    -> std::shared_ptr<const Answer> {
  static AnswerStore& store = *new AnswerStore();
  work.Spend(1 + question.stated.text.list.terms.size());
  return store.Find(std::move(question), work);
}

auto NameOf(UnaryOperator op) -> std::string_view {
  switch (op) {
    case UnaryOperator::kNegate:
      return "negate";
    case UnaryOperator::kNot:
      return "not";
    case UnaryOperator::kAnyBit:
      return "any bit";
    case UnaryOperator::kSignExtend:
      return "sign extend";
  }
  std::unreachable();
}

auto NameOf(BinaryOperator op) -> std::string_view {
  switch (op) {
    case BinaryOperator::kAdd:
      return "add";
    case BinaryOperator::kSubtract:
      return "subtract";
    case BinaryOperator::kMultiply:
      return "multiply";
    case BinaryOperator::kDivide:
      return "divide";
    case BinaryOperator::kDivideSigned:
      return "divide signed";
    case BinaryOperator::kRemainder:
      return "remainder";
    case BinaryOperator::kRemainderSigned:
      return "remainder signed";
    case BinaryOperator::kAnd:
      return "bitwise and";
    case BinaryOperator::kOr:
      return "bitwise or";
    case BinaryOperator::kXor:
      return "bitwise xor";
    case BinaryOperator::kShiftLeft:
      return "shift left";
    case BinaryOperator::kShiftRight:
      return "shift right";
    case BinaryOperator::kShiftRightSigned:
      return "shift right signed";
    case BinaryOperator::kEqual:
      return "equal";
    case BinaryOperator::kLess:
      return "less";
    case BinaryOperator::kLessSigned:
      return "less signed";
    case BinaryOperator::kLogicalAnd:
      return "and";
    case BinaryOperator::kLogicalOr:
      return "or";
    case BinaryOperator::kConcatenate:
      return "concatenate";
  }
  std::unreachable();
}

auto KindOf(const ConditionedTerms& stated) -> DrawKind {
  DrawKind kind;
  const TermList& list = stated.text.list;
  for (const TermId value :
       std::span(stated.text.roots).subspan(stated.conditions)) {
    ++kind.widths[list[value].width];
  }
  for (const WideTerm& wide : list.terms) {
    const auto count = [&](std::string_view name) {
      bool of_constant = false;
      list.VisitOperands(wide.term, [&](TermId read) {
        of_constant = of_constant || list.ConstantOf(read).has_value();
      });
      ++kind.operations[{.name = name, .of_constant = of_constant}];
    };
    std::visit(
        Overloaded{
            [](const ConstantTerm&) {}, [](const LeafTerm&) {},
            [&](const UnaryTerm& of) { count(NameOf(of.op)); },
            [&](const BinaryTerm& of) { count(NameOf(of.op)); },
            [&](const SelectTerm&) { count("select"); },
            [&](const SliceTerm&) { count("slice"); },
            [&](const HoldsPositionTerm&) { count("holds a position"); },
            [&](const AmongTerm&) { count("is among numbers"); },
            [&](const AllDifferentTerm&) { count("all differ"); }},
        wide.term);
  }
  return kind;
}

// Adds a draw of `kind`, which took `work`, to what the run says of itself. No
// kind is kept where it says nothing.
void KeepDraw(const DrawKind* kind, bool uneven, std::uint64_t work) {
  if constexpr (kKeepsStatistics) {
    DrawsOfAKind& drawn = TheKeptWork().Randomizing().drawn[*kind];
    ++drawn.draws;
    drawn.uneven += uneven ? 1 : 0;
    drawn.drawing += work;
  }
}

}  // namespace

ValuesToDraw::ValuesToDraw(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, RandomizeWork& work) {
  Question question = QuestionOf(
      terms, conditions, asked, AskDistribution{.budget = work.NextQuestion()});
  DrawsOfAKind* drawn = nullptr;
  if (kKeepsStatistics) {
    kind_ = std::allocate_shared<const DrawKind>(
        UncountedAllocator<DrawKind>(), KindOf(question.stated));
    drawn = &TheKeptWork().Randomizing().drawn[*kind_];
  }
  const std::size_t before = work.Spent();
  solutions_ = SolutionsOf(AnswerTo(std::move(question), work));
  if (drawn != nullptr) {
    drawn->most_finding =
        std::max<std::uint64_t>(drawn->most_finding, work.Spent() - before);
  }
}

auto ValuesToDraw::Draw(DrawRng& rng, RandomizeWork& work) const
    -> std::optional<DrawnValues> {
  const std::size_t before = work.Spent();
  std::optional<std::vector<TermValue>> values = solutions_->Draw(rng, work);
  KeepDraw(
      kind_.get(), values.has_value() && !solutions_->Uniform(),
      work.Spent() - before);
  if (!values.has_value()) {
    return std::nullopt;
  }
  return DrawnValues{
      .values = *std::move(values), .uniform = solutions_->Uniform()};
}

auto ValuesToDraw::HeldBytes() const -> std::size_t {
  return solutions_->HeldBytes();
}

auto CountValues(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, RandomizeWork& work)
    -> std::optional<Natural> {
  const std::shared_ptr<const Answer> answer = AnswerTo(
      QuestionOf(
          terms, conditions, asked, AskCount{.budget = work.NextQuestion()}),
      work);
  return std::get<CountAnswer>(*answer).count;
}

auto ValuesUpTo(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, std::size_t limit, RandomizeWork& work)
    -> std::optional<std::vector<std::vector<TermValue>>> {
  const std::shared_ptr<const Answer> answer = AnswerTo(
      QuestionOf(terms, conditions, asked, AskValues{.limit = limit}), work);
  return std::get<ValuesAnswer>(*answer).values;
}

auto PossibleAmong(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> candidates, RandomizeWork& work)
    -> std::vector<bool> {
  const std::shared_ptr<const Answer> answer =
      AnswerTo(QuestionOf(terms, conditions, candidates, AskPossible{}), work);
  return std::get<PossibleAnswer>(*answer).possible;
}

auto KeptAmong(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> ranked, RandomizeWork& work)
    -> std::optional<std::vector<bool>> {
  const std::shared_ptr<const Answer> answer =
      AnswerTo(QuestionOf(terms, conditions, ranked, AskKept{}), work);
  return std::get<KeptAnswer>(*answer).kept;
}

struct HeldConditions::State {
  ConstraintTerms* terms;
  std::vector<TermId> conditions;
  // In increasing order.
  std::vector<TermId> candidates;
  RandomizeWork* work;
  // What the conditions and the first candidate taken leave, from then on.
  std::shared_ptr<const Answer> answer;
  // The places of the candidates asked for since, what they spent, and where
  // they lead among the steps known; none past those kept.
  std::vector<std::size_t> asked;
  std::size_t spent = 0;
  std::optional<KnownSteps::Place> at = KnownSteps::kStart;
  // The conditions gone through every candidate asked for, from the first step
  // that was not known. What this spends is counted apart, since the steps
  // before that one are gone through again and were spent as they were asked.
  RandomizeWork going_through;
  std::unique_ptr<ConditionsTaken> taken;

  State(
      ConstraintTerms& of, std::span<const TermId> stated,
      std::vector<TermId> asked_about, RandomizeWork& call)
      : terms(&of),
        candidates(std::move(asked_about)),
        work(&call),
        going_through(call.EachPlanning(call.NextQuestion())) {
    conditions.reserve(stated.size() + 1);
    conditions.assign(stated.begin(), stated.end());
    std::ranges::sort(candidates, {}, &TermId::at);
    const auto repeated = std::ranges::unique(candidates);
    candidates.erase(repeated.begin(), repeated.end());
  }

  [[nodiscard]] auto PlaceOf(TermId candidate) const -> std::size_t {
    return static_cast<std::size_t>(
        std::ranges::lower_bound(candidates, candidate.at, {}, &TermId::at) -
        candidates.begin());
  }

  // Takes the first candidate that can hold. It is asked about as one of the
  // conditions, so that one solution is found of them all and not one of the
  // conditions before it.
  auto TakeFirst(TermId candidate) -> bool {
    conditions.push_back(candidate);
    std::shared_ptr<const Answer> found =
        AnswerTo(QuestionOf(*terms, conditions, candidates, AskHeld{}), *work);
    if (!std::get<HeldAnswer>(*found).conditions->Hold()) {
      conditions.pop_back();
      return false;
    }
    answer = std::move(found);
    return true;
  }

  // Goes through `asked`, the last of which is a step not known.
  auto WorkOut() -> KnownSteps::Step {
    if (taken == nullptr) {
      taken = std::make_unique<ConditionsTaken>(
          *std::get<HeldAnswer>(*answer).conditions, going_through);
      for (std::size_t i = 0; i + 1 < asked.size(); ++i) {
        taken->Take(asked[i]);
      }
    }
    const bool can = taken->Take(asked.back());
    return {.taken = can, .cost = going_through.Spent() - spent};
  }

  auto Take(TermId candidate) -> bool {
    if (answer == nullptr) {
      return TakeFirst(candidate);
    }
    KnownSteps& steps = *std::get<HeldAnswer>(*answer).steps;
    const std::size_t place = PlaceOf(candidate);
    asked.push_back(place);
    // Once something is held here every step is gone through here, since what
    // is held would otherwise miss the ones only looked up.
    std::optional<KnownSteps::Step> step;
    if (taken == nullptr && at.has_value()) {
      step = steps.Find(*at, place);
    }
    if (step.has_value()) {
      at = step->next;
    } else {
      step = WorkOut();
      CountFinding(step->cost);
      if (at.has_value()) {
        at = steps.Add(*at, place, step->taken, step->cost);
      }
    }
    spent += step->cost;
    work->Spend(step->cost);
    return step->taken;
  }

  void Require(TermId candidate) {
    if (answer == nullptr) {
      conditions.push_back(candidate);
    } else {
      Take(candidate);
    }
  }
};

HeldConditions::HeldConditions(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::vector<TermId> candidates, RandomizeWork& work)
    : state_(
          std::make_unique<State>(
              terms, conditions, std::move(candidates), work)) {
}
HeldConditions::~HeldConditions() = default;

auto HeldConditions::Take(TermId candidate) -> bool {
  return state_->Take(candidate);
}

void HeldConditions::Require(TermId candidate) {
  state_->Require(candidate);
}

auto LargestOfEach(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> numbers, RandomizeWork& work)
    -> std::optional<std::vector<std::uint64_t>> {
  const std::shared_ptr<const Answer> answer =
      AnswerTo(QuestionOf(terms, conditions, numbers, AskLargest{}), work);
  return std::get<LargestAnswer>(*answer).largest;
}

}  // namespace lyra::runtime
