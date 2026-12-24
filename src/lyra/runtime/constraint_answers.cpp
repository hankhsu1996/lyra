#include "lyra/runtime/constraint_answers.hpp"

#include <cstddef>
#include <cstdint>
#include <list>
#include <memory>
#include <mutex>
#include <optional>
#include <span>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_bits.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_sampler.hpp"
#include "lyra/runtime/constraint_sat.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

// How many bytes the answers kept and the questions keying them hold together,
// past which the one asked for longest ago is let go.
constexpr std::size_t kKeptBytes = std::size_t{64} << 20U;

// What a question asks of the terms after its conditions.
struct AskDistribution {
  std::size_t node_budget;

  auto operator==(const AskDistribution&) const -> bool = default;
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
struct AskLargest {
  auto operator==(const AskLargest&) const -> bool = default;
};
using Ask =
    std::variant<AskDistribution, AskValues, AskPossible, AskKept, AskLargest>;

struct Question {
  // The conditions, then what is asked about.
  NumberedTerms text;
  std::size_t conditions;
  Ask ask;

  auto operator==(const Question&) const -> bool = default;

  struct Hash {
    auto operator()(const Question& question) const -> std::size_t {
      std::size_t seed = NumberedTerms::Hash{}(question.text);
      base::HashCombine(seed, question.conditions);
      base::HashCombine(seed, question.ask.index());
      std::visit(
          Overloaded{
              [&](const AskDistribution& of) {
                base::HashCombine(seed, of.node_budget);
              },
              [&](const AskValues& of) { base::HashCombine(seed, of.limit); },
              [](const AskPossible&) {}, [](const AskKept&) {},
              [](const AskLargest&) {}},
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
  [[nodiscard]] auto HeldBytes() const -> std::size_t {
    return (inputs_.size() * sizeof(std::uint32_t)) +
           (widths_.size() * sizeof(std::size_t)) +
           (bits_.size() * sizeof(Bit));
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

struct DistributionAnswer {
  AskedBits asked;
  ConstraintSampler sampler;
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
struct LargestAnswer {
  std::optional<std::vector<std::uint64_t>> largest;
};
using Answer = std::variant<
    DistributionAnswer, ValuesAnswer, PossibleAnswer, KeptAnswer,
    LargestAnswer>;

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
                   return of.asked.HeldBytes() + of.sampler.HeldBytes();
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
                 [](const LargestAnswer& of) {
                   return of.largest.has_value()
                              ? of.largest->size() * sizeof(std::uint64_t)
                              : 0;
                 }},
             answer);
}

auto BytesOf(const Question& question) -> std::size_t {
  const NumberedTerms& text = question.text;
  return sizeof(Question) + (text.list.terms.size() * sizeof(WideTerm)) +
         (text.list.words.size() * sizeof(std::uint64_t)) +
         (text.roots.size() * sizeof(TermId));
}

// The answer to `question`, which follows from its text alone.
auto ComputeAnswer(const Question& question) -> Answer {
  ConstraintCircuit circuit;
  const std::vector<CircuitBits> bits = BitsOf(question.text.list, circuit);
  std::vector<CircuitLiteral> conditions;
  std::vector<CircuitBits> asked;
  for (std::size_t i = 0; i < question.text.roots.size(); ++i) {
    const CircuitBits& root = bits[question.text.roots[i].at];
    if (i < question.conditions) {
      conditions.push_back(root.front());
    } else {
      asked.push_back(root);
    }
  }
  const auto require_conditions = [&](ConstraintSat& sat) {
    for (const CircuitLiteral condition : conditions) {
      sat.Require(condition);
    }
  };
  return std::visit(
      Overloaded{
          [&](const AskDistribution& of) -> Answer {
            AskedBits inputs(circuit, asked);
            CircuitLiteral all = kTrueLiteral;
            for (const CircuitLiteral condition : conditions) {
              all = circuit.And(all, condition);
            }
            ConstraintSampler sampler(
                circuit, circuit.And(all, inputs.Tie()), inputs.Inputs(),
                of.node_budget);
            return DistributionAnswer{
                .asked = std::move(inputs), .sampler = std::move(sampler)};
          },
          [&](const AskValues& of) -> Answer {
            const AskedBits inputs(circuit, asked);
            ConstraintSat sat(circuit);
            require_conditions(sat);
            sat.Require(inputs.Tie());
            const std::optional<std::vector<std::vector<bool>>> listed =
                std::move(sat).Answers(inputs.Inputs(), of.limit);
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
            ConstraintSat sat(circuit);
            require_conditions(sat);
            std::vector<bool> possible;
            possible.reserve(asked.size());
            for (const CircuitBits& candidate : asked) {
              possible.push_back(sat.Satisfiable(candidate));
            }
            return PossibleAnswer{.possible = std::move(possible)};
          },
          [&](const AskKept&) -> Answer {
            ConstraintSat sat(circuit);
            require_conditions(sat);
            if (!sat.Satisfiable({})) {
              return KeptAnswer{.kept = std::nullopt};
            }
            std::vector<bool> kept;
            kept.reserve(asked.size());
            for (const CircuitBits& candidate : asked) {
              kept.push_back(sat.Satisfiable(candidate));
              if (kept.back()) {
                sat.Require(candidate.front());
              }
            }
            return KeptAnswer{.kept = std::move(kept)};
          },
          [&](const AskLargest&) -> Answer {
            ConstraintSat sat(circuit);
            require_conditions(sat);
            if (!sat.Satisfiable({})) {
              return LargestAnswer{.largest = std::nullopt};
            }
            std::vector<std::uint64_t> largest;
            largest.reserve(asked.size());
            for (const CircuitBits& number : asked) {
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

// The answers worked out so far, by their questions. Whether one is kept never
// changes what a call does, since working it out again gives the same.
class AnswerStore {
 public:
  auto Find(Question question) -> std::shared_ptr<const Answer> {
    {
      const std::scoped_lock lock(mutex_);
      if (const auto it = entries_.find(question); it != entries_.end()) {
        recency_.splice(recency_.begin(), recency_, it->second.recency);
        return it->second.answer;
      }
    }
    auto answer = std::make_shared<const Answer>(ComputeAnswer(question));
    const std::size_t bytes = BytesOf(question) + BytesOf(*answer);
    const std::scoped_lock lock(mutex_);
    const auto [entry, added] = entries_.try_emplace(
        std::move(question),
        Entry{.answer = answer, .bytes = bytes, .recency = {}});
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
    std::size_t bytes;
    std::list<const Question*>::iterator recency;
  };

  std::mutex mutex_;
  std::unordered_map<Question, Entry, Question::Hash> entries_;
  // The keys of `entries_`, the one asked for last first.
  std::list<const Question*> recency_;
  std::size_t kept_ = 0;
};

// The answer to `ask` about `asked` where every one of `conditions` holds.
auto AnswerTo(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, Ask ask) -> std::shared_ptr<const Answer> {
  static AnswerStore& store = *new AnswerStore();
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
  return store.Find(
      {.text = terms.Numbered(roots), .conditions = stated, .ask = ask});
}

}  // namespace

auto DrawValues(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, std::size_t node_budget, DrawRng& rng)
    -> std::optional<std::vector<TermValue>> {
  const std::shared_ptr<const Answer> answer = AnswerTo(
      terms, conditions, asked, AskDistribution{.node_budget = node_budget});
  const auto& distribution = std::get<DistributionAnswer>(*answer);
  return distribution.sampler.Draw(rng).transform(
      [&](const std::vector<bool>& held) {
        return distribution.asked.ValuesOf(held);
      });
}

auto CountValues(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, std::size_t node_budget)
    -> std::optional<Natural> {
  const std::shared_ptr<const Answer> answer = AnswerTo(
      terms, conditions, asked, AskDistribution{.node_budget = node_budget});
  return std::get<DistributionAnswer>(*answer).sampler.Count();
}

auto ValuesUpTo(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, std::size_t limit)
    -> std::optional<std::vector<std::vector<TermValue>>> {
  const std::shared_ptr<const Answer> answer =
      AnswerTo(terms, conditions, asked, AskValues{.limit = limit});
  return std::get<ValuesAnswer>(*answer).values;
}

auto PossibleAmong(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> candidates) -> std::vector<bool> {
  const std::shared_ptr<const Answer> answer =
      AnswerTo(terms, conditions, candidates, AskPossible{});
  return std::get<PossibleAnswer>(*answer).possible;
}

auto KeptAmong(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> ranked) -> std::optional<std::vector<bool>> {
  const std::shared_ptr<const Answer> answer =
      AnswerTo(terms, conditions, ranked, AskKept{});
  return std::get<KeptAnswer>(*answer).kept;
}

auto LargestOfEach(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> numbers)
    -> std::optional<std::vector<std::uint64_t>> {
  const std::shared_ptr<const Answer> answer =
      AnswerTo(terms, conditions, numbers, AskLargest{});
  return std::get<LargestAnswer>(*answer).largest;
}

}  // namespace lyra::runtime
