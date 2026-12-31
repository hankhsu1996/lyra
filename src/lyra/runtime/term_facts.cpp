#include "lyra/runtime/term_facts.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <initializer_list>
#include <iterator>
#include <map>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;

// How long the text of a relation's form may be before the relation is taken
// whole instead, which reads a term again for each place it stands in.
constexpr std::size_t kLongestForm = 4096;

// How many times over the numbers of a set are repeated, one for each number
// the bits left out above them may be, before the set is not worked out.
constexpr std::uint64_t kMostRepeats = 256;

// Each number of `set` with its `width` bits inverted.
auto Inverted(const ValueSet& set, std::uint32_t width) -> ValueSet {
  const std::uint64_t greatest = value::LowBits(width);
  std::vector<ValueRange> out;
  out.reserve(set.Ranges().size());
  for (const ValueRange& range : set.Ranges()) {
    out.push_back({.low = greatest - range.high, .high = greatest - range.low});
  }
  return ValueSet(std::move(out));
}

// What the bits from `first` up are in each number of `set` whose bits below
// `first` are `below`.
auto WithBitsBelow(
    const ValueSet& set, std::uint64_t below, std::uint32_t first) -> ValueSet {
  std::vector<ValueRange> out;
  const std::uint64_t mask = value::LowBits(first);
  for (const ValueRange& range : set.Ranges()) {
    const std::uint64_t low_part = range.low & mask;
    const std::uint64_t high_part = range.high & mask;
    std::uint64_t low = range.low >> first;
    std::uint64_t high = range.high >> first;
    if (low_part > below) {
      if (low == high) {
        continue;
      }
      ++low;
    }
    if (high_part < below) {
      if (high == low) {
        continue;
      }
      --high;
    }
    if (low <= high) {
      out.push_back({.low = low, .high = high});
    }
  }
  return ValueSet(std::move(out));
}

// The numbers of `width` bits whose quotient by `by`, which is not zero, is one
// of `quotients`.
auto WithQuotientIn(
    const ValueSet& quotients, std::uint64_t by, std::uint32_t width)
    -> ValueSet {
  const std::uint64_t greatest = value::LowBits(width);
  const ValueSet reached =
      quotients & ValueSet::Of({.low = 0, .high = greatest / by});
  std::vector<ValueRange> out;
  out.reserve(reached.Ranges().size());
  for (const ValueRange& range : reached.Ranges()) {
    const std::uint64_t last = range.high * by;
    out.push_back(
        {.low = range.low * by,
         .high = last + std::min(by - 1, greatest - last)});
  }
  return ValueSet(std::move(out));
}

}  // namespace

auto TermFacts::ReadsOf(TermId term) -> Reads {
  // Terms are made after those they read.
  while (reads_.size() < terms_->Size()) {
    const TermId next{static_cast<std::uint32_t>(reads_.size())};
    Reads reads;
    if (const auto* leaf = std::get_if<LeafTerm>(&(*terms_)[next])) {
      reads = {.how_many = Reads::HowMany::kOne, .leaf = leaf->leaf};
    }
    terms_->VisitOperands(next, [&](TermId operand) {
      const Reads& of = reads_[operand.at];
      switch (of.how_many) {
        case Reads::HowMany::kNone:
          return;
        case Reads::HowMany::kSeveral:
          reads.how_many = Reads::HowMany::kSeveral;
          return;
        case Reads::HowMany::kOne:
          if (reads.how_many == Reads::HowMany::kNone) {
            reads = of;
          } else if (reads.leaf != of.leaf) {
            reads.how_many = Reads::HowMany::kSeveral;
          }
          return;
      }
    });
    reads_.push_back(reads);
  }
  return reads_[term.at];
}

auto TermFacts::OnlyLeafOf(TermId term) -> std::optional<LeafId> {
  const Reads reads = ReadsOf(term);
  return reads.how_many == Reads::HowMany::kOne ? std::optional(reads.leaf)
                                                : std::nullopt;
}

auto TermFacts::LeafWidthOf(TermId term) const -> std::uint32_t {
  return terms_->WidthOf(terms_->TermOf(reads_[term.at].leaf));
}

auto TermFacts::NumbersWhere(TermId condition)
    -> const std::optional<ValueSet>& {
  if (const auto found = holds_.find(condition.at); found != holds_.end()) {
    return found->second;
  }
  std::optional<ValueSet> numbers;
  if (OnlyLeafOf(condition).has_value()) {
    numbers = NumbersHolding(condition);
  }
  return holds_.emplace(condition.at, std::move(numbers)).first->second;
}

auto TermFacts::TriedOf(TermId condition) -> Tried& {
  if (const auto known = tried_of_term_.find(condition.at);
      known != tried_of_term_.end()) {
    return tried_[known->second];
  }
  const auto [entry, added] = tried_of_text_.try_emplace(
      terms_->Numbered(std::span(&condition, 1)), tried_.size());
  if (added) {
    tried_.emplace_back();
  }
  tried_of_term_.emplace(condition.at, entry->second);
  return tried_[entry->second];
}

auto TermFacts::NumbersTried(
    TermId condition, LeafId leaf, const ValueSet& among) -> ValueSet {
  const std::uint32_t width = terms_->WidthOf(terms_->TermOf(leaf));
  Tried& known = TriedOf(condition);
  const ValueSet open = among & known.all.Complement(width);
  std::vector<ValueRange> holding;
  for (const ValueRange& range : open.Ranges()) {
    for (std::uint64_t number = range.low;; ++number) {
      TermId tried = condition;
      TermId* const place = &tried;
      terms_->Substitute(
          std::span(&place, 1), {{leaf, terms_->Number(number, width)}});
      if (terms_->IsHeld(tried, true)) {
        holding.push_back({.low = number, .high = number});
      }
      if (number == range.high) {
        break;
      }
    }
  }
  if (!open.Empty()) {
    known.all = known.all | open;
    known.holding = known.holding | ValueSet(std::move(holding));
  }
  return known.holding & among;
}

auto TermFacts::NumbersOfAny(TermId run, BinaryOperator op) const
    -> std::optional<ValueSet> {
  const std::uint32_t width = LeafWidthOf(run);
  const bool of_ands = op == BinaryOperator::kLogicalAnd;
  std::vector<ValueRange> all;
  std::vector<TermId> open{run};
  while (!open.empty()) {
    const TermId part = open.back();
    open.pop_back();
    const auto* joined = std::get_if<BinaryTerm>(&(*terms_)[part]);
    if (joined != nullptr && joined->op == op) {
      open.push_back(joined->a);
      open.push_back(joined->b);
      continue;
    }
    auto holding = NumbersGiving(part, ValueSet::Of(of_ands ? 0 : 1));
    if (!holding.has_value()) {
      return std::nullopt;
    }
    // A part that is a number reads no value, so it is every value's or none's.
    all.insert(all.end(), holding->Ranges().begin(), holding->Ranges().end());
  }
  for (ValueRange& range : all) {
    range.high = std::min(range.high, value::LowBits(width));
  }
  return ValueSet(std::move(all));
}

auto TermFacts::NumbersComparing(const BinaryTerm& compared) const
    -> std::optional<ValueSet> {
  const std::uint32_t width = terms_->WidthOf(compared.a);
  if (width > kWordBits) {
    return std::nullopt;
  }
  const std::uint64_t greatest = value::LowBits(width);
  const auto a = terms_->ConstantOf(compared.a);
  const auto b = terms_->ConstantOf(compared.b);
  if (a.has_value() == b.has_value()) {
    return std::nullopt;
  }
  const std::uint64_t number = a.has_value() ? a->front() : b->front();
  const TermId other = a.has_value() ? compared.b : compared.a;
  if (compared.op == BinaryOperator::kEqual) {
    return NumbersGiving(other, ValueSet::Of(number));
  }
  // Read as two's complement, numbers are in the order they are in once the
  // top bit of each is inverted.
  const std::uint64_t top = compared.op == BinaryOperator::kLessSigned
                                ? std::uint64_t{1} << (width - 1)
                                : 0;
  const std::uint64_t placed = number ^ top;
  ValueSet wanted;
  if (a.has_value()) {
    if (placed < greatest) {
      wanted = ValueSet::Of({.low = placed + 1, .high = greatest});
    }
  } else if (placed > 0) {
    wanted = ValueSet::Of({.low = 0, .high = placed - 1});
  }
  return NumbersGiving(other, wanted.Shifted(top, width));
}

auto TermFacts::NumbersHolding(TermId condition) const
    -> std::optional<ValueSet> {
  const std::uint32_t leaf_width = LeafWidthOf(condition);
  const auto negated = [&](TermId of) {
    return NumbersGiving(of, ValueSet::Of(0));
  };
  return std::visit(
      Overloaded{
          [](const ConstantTerm&) -> std::optional<ValueSet> {
            return std::nullopt;
          },
          [](const LeafTerm&) -> std::optional<ValueSet> {
            return ValueSet::Of(1);
          },
          [&](const UnaryTerm& of) -> std::optional<ValueSet> {
            switch (of.op) {
              case UnaryOperator::kNot:
                return negated(of.a);
              case UnaryOperator::kAnyBit: {
                const auto zero = NumbersGiving(of.a, ValueSet::Of(0));
                return zero.has_value()
                           ? std::optional(zero->Complement(leaf_width))
                           : std::nullopt;
              }
              case UnaryOperator::kNegate:
              case UnaryOperator::kSignExtend:
                return NumbersGiving(of.a, ValueSet::Of(1));
            }
            return std::nullopt;
          },
          [&](const BinaryTerm& of) -> std::optional<ValueSet> {
            switch (of.op) {
              case BinaryOperator::kLogicalOr:
                return NumbersOfAny(condition, of.op);
              case BinaryOperator::kLogicalAnd: {
                const auto false_where = NumbersOfAny(condition, of.op);
                return false_where.has_value()
                           ? std::optional(false_where->Complement(leaf_width))
                           : std::nullopt;
              }
              case BinaryOperator::kEqual:
              case BinaryOperator::kLess:
              case BinaryOperator::kLessSigned:
                return NumbersComparing(of);
              case BinaryOperator::kAdd:
              case BinaryOperator::kSubtract:
              case BinaryOperator::kMultiply:
              case BinaryOperator::kDivide:
              case BinaryOperator::kDivideSigned:
              case BinaryOperator::kRemainder:
              case BinaryOperator::kRemainderSigned:
              case BinaryOperator::kAnd:
              case BinaryOperator::kOr:
              case BinaryOperator::kXor:
              case BinaryOperator::kShiftLeft:
              case BinaryOperator::kShiftRight:
              case BinaryOperator::kShiftRightSigned:
              case BinaryOperator::kConcatenate:
                return std::nullopt;
            }
            return std::nullopt;
          },
          [&](const SelectTerm&) {
            return NumbersGiving(condition, ValueSet::Of(1));
          },
          [&](const SliceTerm&) {
            return NumbersGiving(condition, ValueSet::Of(1));
          },
          [&](const HoldsPositionTerm& of) -> std::optional<ValueSet> {
            const std::uint32_t width = terms_->WidthOf(of.size);
            if (width > kWordBits) {
              return std::nullopt;
            }
            const std::uint64_t greatest = value::LowBits(width);
            const std::uint64_t position = of.position;
            return NumbersGiving(
                of.size,
                position < greatest
                    ? ValueSet::Of({.low = position + 1, .high = greatest})
                    : ValueSet{});
          },
          [&](const AmongTerm& of) {
            return NumbersGiving(of.of, terms_->NumbersOf(of));
          },
          [&](const AllDifferentTerm& of) -> std::optional<ValueSet> {
            // Held numbers differ, or it would be held itself, so all that is
            // left is that the one term that is not held is none of them.
            const std::uint32_t width =
                terms_->WidthOf(terms_->OperandsOf(of).front());
            if (width > kWordBits) {
              return std::nullopt;
            }
            std::optional<TermId> open;
            std::vector<ValueRange> held;
            for (const TermId operand : terms_->OperandsOf(of)) {
              if (const auto number = terms_->ConstantOf(operand)) {
                held.push_back(
                    {.low = number->front(), .high = number->front()});
              } else if (open.has_value()) {
                return std::nullopt;
              } else {
                open = operand;
              }
            }
            return NumbersGiving(
                *open, ValueSet(std::move(held)).Complement(width));
          }},
      (*terms_)[condition]);
}

auto TermFacts::NumbersChoosing(TermId run, const ValueSet& wanted) const
    -> std::optional<ValueSet> {
  // The numbers none of the conditions so far chooses, each range by its least.
  // A run is as long as the table it reads, so each condition takes its own
  // numbers out rather than have all that are left gone through again.
  std::map<std::uint64_t, std::uint64_t> open{
      {0, value::LowBits(LeafWidthOf(run))}};
  const auto take = [&](const ValueRange& range,
                        std::vector<ValueRange>& taken) {
    auto next = open.upper_bound(range.high);
    while (next != open.begin()) {
      const auto at = std::prev(next);
      const auto [low, high] = *at;
      if (high < range.low) {
        return;
      }
      next = open.erase(at);
      if (high > range.high) {
        next = open.emplace_hint(next, range.high + 1, high);
      }
      if (low < range.low) {
        next = open.emplace_hint(next, low, range.low - 1);
      }
      taken.push_back(
          {.low = std::max(low, range.low),
           .high = std::min(high, range.high)});
      if (low <= range.low) {
        return;
      }
    }
  };
  std::vector<ValueRange> out;
  const auto keep = [&](std::vector<ValueRange> numbers, TermId given) {
    const auto gives = NumbersGiving(given, wanted);
    if (gives.has_value()) {
      const ValueSet kept = ValueSet(std::move(numbers)) & *gives;
      out.insert(out.end(), kept.Ranges().begin(), kept.Ranges().end());
    }
    return gives.has_value();
  };
  TermId rest = run;
  while (const auto* select = std::get_if<SelectTerm>(&(*terms_)[rest])) {
    const auto chosen = NumbersGiving(select->condition, ValueSet::Of(1));
    if (!chosen.has_value()) {
      return std::nullopt;
    }
    std::vector<ValueRange> taken;
    for (const ValueRange& range : chosen->Ranges()) {
      take(range, taken);
    }
    if (!keep(std::move(taken), select->then_term)) {
      return std::nullopt;
    }
    rest = select->else_term;
  }
  std::vector<ValueRange> left;
  left.reserve(open.size());
  for (const auto& [low, high] : open) {
    left.push_back({.low = low, .high = high});
  }
  if (!keep(std::move(left), rest)) {
    return std::nullopt;
  }
  return ValueSet(std::move(out));
}

auto TermFacts::NumbersGiving(TermId term, const ValueSet& wanted) const
    -> std::optional<ValueSet> {
  const std::uint32_t width = terms_->WidthOf(term);
  if (width > kWordBits) {
    return std::nullopt;
  }
  if (const auto constant = terms_->ConstantOf(term)) {
    return wanted.Contains(constant->front()) ? ValueSet::All(kWordBits)
                                              : ValueSet{};
  }
  if (std::holds_alternative<LeafTerm>((*terms_)[term])) {
    return wanted;
  }
  const std::uint32_t leaf_width = LeafWidthOf(term);
  if (wanted.Empty()) {
    return ValueSet{};
  }
  const auto by_truth = [&] -> std::optional<ValueSet> {
    const auto holds = NumbersHolding(term);
    if (!holds.has_value()) {
      return std::nullopt;
    }
    const ValueSet all = ValueSet::All(leaf_width);
    const ValueSet where_true = *holds & all;
    ValueSet out;
    if (wanted.Contains(1)) {
      out = where_true;
    }
    if (wanted.Contains(0)) {
      out = out | where_true.Complement(leaf_width);
    }
    return out;
  };
  return std::visit(
      Overloaded{
          [](const ConstantTerm&) -> std::optional<ValueSet> {
            return std::nullopt;
          },
          [&](const LeafTerm&) -> std::optional<ValueSet> { return wanted; },
          [&](const UnaryTerm& of) -> std::optional<ValueSet> {
            switch (of.op) {
              case UnaryOperator::kNot:
                return NumbersGiving(of.a, Inverted(wanted, width));
              case UnaryOperator::kNegate:
                // A negation is one more than the complement.
                return NumbersGiving(
                    of.a, Inverted(wanted, width).Shifted(1, width));
              case UnaryOperator::kAnyBit:
                return by_truth();
              case UnaryOperator::kSignExtend: {
                const std::uint32_t from = terms_->WidthOf(of.a);
                const std::uint64_t top = std::uint64_t{1} << (from - 1);
                // Moved up by half of what the narrow width holds, the numbers
                // a sign extension gives are the least ones.
                const ValueSet narrow =
                    wanted.Shifted(top, width) & ValueSet::All(from);
                return NumbersGiving(of.a, narrow.Shifted(top, from));
              }
            }
            return std::nullopt;
          },
          [&](const BinaryTerm& of) -> std::optional<ValueSet> {
            const auto a = terms_->ConstantOf(of.a);
            const auto b = terms_->ConstantOf(of.b);
            switch (of.op) {
              case BinaryOperator::kAdd:
                if (a.has_value()) {
                  return NumbersGiving(
                      of.b, wanted.Shifted(~a->front() + 1, width));
                }
                if (b.has_value()) {
                  return NumbersGiving(
                      of.a, wanted.Shifted(~b->front() + 1, width));
                }
                return std::nullopt;
              case BinaryOperator::kSubtract:
                if (b.has_value()) {
                  return NumbersGiving(of.a, wanted.Shifted(b->front(), width));
                }
                if (a.has_value()) {
                  return NumbersGiving(
                      of.b,
                      Inverted(wanted, width).Shifted(a->front() + 1, width));
                }
                return std::nullopt;
              case BinaryOperator::kConcatenate: {
                const std::uint32_t below = terms_->WidthOf(of.b);
                if (a.has_value()) {
                  const std::uint64_t base = a->front() << below;
                  const ValueSet within =
                      wanted &
                      ValueSet::Of(
                          {.low = base, .high = base | value::LowBits(below)});
                  return NumbersGiving(
                      of.b,
                      within.Shifted(~base + 1, width) & ValueSet::All(below));
                }
                if (b.has_value()) {
                  return NumbersGiving(
                      of.a, WithBitsBelow(wanted, b->front(), below));
                }
                return std::nullopt;
              }
              case BinaryOperator::kEqual:
              case BinaryOperator::kLess:
              case BinaryOperator::kLessSigned:
              case BinaryOperator::kLogicalAnd:
              case BinaryOperator::kLogicalOr:
                return by_truth();
              case BinaryOperator::kDivide:
                // By zero, a division gives zero whatever is divided.
                return b.has_value() && b->front() > 0
                           ? NumbersGiving(
                                 of.a,
                                 WithQuotientIn(wanted, b->front(), width))
                           : std::nullopt;
              case BinaryOperator::kShiftRight:
              case BinaryOperator::kShiftRightSigned: {
                if (!b.has_value() || b->front() >= width ||
                    terms_->WidthOf(of.b) > kWordBits) {
                  return std::nullopt;
                }
                const std::uint64_t by = std::uint64_t{1} << b->front();
                if (of.op == BinaryOperator::kShiftRight) {
                  return NumbersGiving(of.a, WithQuotientIn(wanted, by, width));
                }
                // Moved up by half of what the width holds, the numbers are in
                // order from zero, and what they give is moved up by as much
                // less.
                const std::uint64_t top = std::uint64_t{1} << (width - 1);
                return NumbersGiving(
                    of.a,
                    WithQuotientIn(
                        wanted.Shifted(top >> b->front(), width), by, width)
                        .Shifted(top, width));
              }
              case BinaryOperator::kMultiply:
              case BinaryOperator::kDivideSigned:
              case BinaryOperator::kRemainder:
              case BinaryOperator::kRemainderSigned:
              case BinaryOperator::kAnd:
              case BinaryOperator::kOr:
              case BinaryOperator::kXor:
              case BinaryOperator::kShiftLeft:
                return std::nullopt;
            }
            return std::nullopt;
          },
          [&](const SelectTerm&) { return NumbersChoosing(term, wanted); },
          [&](const SliceTerm& of) -> std::optional<ValueSet> {
            const std::uint32_t whole = terms_->WidthOf(of.of);
            if (whole > kWordBits) {
              return std::nullopt;
            }
            const std::uint32_t above = whole - of.first - width;
            if (above >= kWordBits ||
                (std::uint64_t{1} << above) > kMostRepeats) {
              return std::nullopt;
            }
            std::vector<ValueRange> out;
            for (std::uint64_t top = 0; top < (std::uint64_t{1} << above);
                 ++top) {
              const std::uint64_t base =
                  above == 0 ? 0 : top << (of.first + width);
              for (const ValueRange& range : wanted.Ranges()) {
                out.push_back(
                    {.low = base | (range.low << of.first),
                     .high = base | (range.high << of.first) |
                             value::LowBits(of.first)});
              }
            }
            return NumbersGiving(of.of, ValueSet(std::move(out)));
          },
          [&](const HoldsPositionTerm&) { return by_truth(); },
          [&](const AmongTerm&) { return by_truth(); },
          [&](const AllDifferentTerm&) { return by_truth(); }},
      (*terms_)[term]);
}

// Reads one relation as its shape, writing its form as numbers.
class TermFacts::ShapeReader {
 public:
  ShapeReader(TermFacts& facts, RelationShape& shape)
      : facts_(&facts), terms_(facts.terms_), shape_(&shape) {
  }

  // Whether the form of the relation `term` is no longer than one may be.
  auto Read(TermId term) -> bool {
    if (form_.size() > kLongestForm) {
      return false;
    }
    const std::optional<LeafId> only = facts_->OnlyLeafOf(term);
    if (terms_->WidthOf(term) == 1 && only.has_value()) {
      ReadConditionOnOne(term, *only);
      return true;
    }
    if (terms_->ConstantOf(term).has_value()) {
      Write(kTerm, {term.at});
      return true;
    }
    if (const auto* leaf = std::get_if<LeafTerm>(&(*terms_)[term])) {
      Write(kTerm, {term.at});
      shape_->read_otherwise.push_back(leaf->leaf);
      return true;
    }
    if (const auto pair = PairOf(term)) {
      Write(kPair, {pair->a.at, pair->b.at});
      shape_->pairs.push_back(*pair);
      return true;
    }
    if (auto leaves = DifferingLeavesOf(term); !leaves.empty()) {
      Write(kAllDifferent, {leaves.size()});
      for (const LeafId leaf : leaves) {
        form_.push_back(leaf.at);
      }
      shape_->all_different.push_back(std::move(leaves));
      return true;
    }
    WriteOperation(term);
    bool short_enough = true;
    terms_->VisitOperands(term, [&](TermId operand) {
      short_enough = short_enough && Read(operand);
    });
    return short_enough;
  }

  [[nodiscard]] auto TakeForm() && -> std::vector<std::uint64_t> {
    return std::move(form_);
  }

  static auto WholeForm(TermId relation) -> std::vector<std::uint64_t> {
    return {kTerm, relation.at};
  }

 private:
  // What begins each thing a form says. A form is only ever compared whole, so
  // all that is asked of them is that each differs from the others.
  static constexpr std::uint64_t kTerm = 0;
  static constexpr std::uint64_t kNumberNamed = 1;
  static constexpr std::uint64_t kNumberExcluded = 2;
  static constexpr std::uint64_t kConditionKept = 3;
  static constexpr std::uint64_t kPair = 4;
  static constexpr std::uint64_t kAllDifferent = 5;
  static constexpr std::uint64_t kOperation = 6;

  void Write(std::uint64_t mark, std::initializer_list<std::uint64_t> numbers) {
    form_.push_back(mark);
    form_.insert(form_.end(), numbers);
  }

  void ReadConditionOnOne(TermId term, LeafId leaf) {
    const ConditionOnOne read{.condition = term, .leaf = leaf};
    shape_->on_one.push_back(read);
    const std::optional<ValueSet>& holds = facts_->NumbersWhere(term);
    if (!holds.has_value()) {
      Write(kTerm, {term.at});
      shape_->read_otherwise.push_back(leaf);
      return;
    }
    if (holds->Single()) {
      Write(kNumberNamed, {leaf.at});
      shape_->numbers.push_back({.leaf = leaf, .number = holds->Least()});
      return;
    }
    if (holds->Ranges().size() <= 2) {
      const ValueSet excluded =
          holds->Complement(terms_->WidthOf(terms_->TermOf(leaf)));
      if (excluded.Single()) {
        Write(kNumberExcluded, {leaf.at});
        shape_->numbers.push_back({.leaf = leaf, .number = excluded.Least()});
        return;
      }
    }
    Write(kConditionKept, {term.at});
    shape_->kept_whole.push_back(read);
  }

  [[nodiscard]] auto PairOf(TermId term) const -> std::optional<ComparedPair> {
    const auto* compared = std::get_if<BinaryTerm>(&(*terms_)[term]);
    if (compared == nullptr || compared->op != BinaryOperator::kEqual) {
      return std::nullopt;
    }
    const auto* a = std::get_if<LeafTerm>(&(*terms_)[compared->a]);
    const auto* b = std::get_if<LeafTerm>(&(*terms_)[compared->b]);
    if (a == nullptr || b == nullptr) {
      return std::nullopt;
    }
    return ComparedPair{
        .comparison = term,
        .a = std::min(a->leaf, b->leaf),
        .b = std::max(a->leaf, b->leaf)};
  }

  // The values `term` says all differ, in increasing order; none where it says
  // something else, or says it of more than values themselves.
  [[nodiscard]] auto DifferingLeavesOf(TermId term) const
      -> std::vector<LeafId> {
    const auto* all = std::get_if<AllDifferentTerm>(&(*terms_)[term]);
    if (all == nullptr) {
      return {};
    }
    std::vector<LeafId> leaves;
    for (const TermId operand : terms_->OperandsOf(*all)) {
      const auto* leaf = std::get_if<LeafTerm>(&(*terms_)[operand]);
      if (leaf == nullptr) {
        return {};
      }
      leaves.push_back(leaf->leaf);
    }
    std::ranges::sort(leaves);
    return leaves;
  }

  void WriteOperation(TermId term) {
    const Term& of = (*terms_)[term];
    Write(kOperation, {of.index(), terms_->WidthOf(term)});
    std::visit(
        Overloaded{
            [](const ConstantTerm&) {}, [](const LeafTerm&) {},
            [&](const UnaryTerm& unary) {
              form_.push_back(static_cast<std::uint64_t>(unary.op));
            },
            [&](const BinaryTerm& binary) {
              form_.push_back(static_cast<std::uint64_t>(binary.op));
            },
            [](const SelectTerm&) {},
            [&](const SliceTerm& slice) { form_.push_back(slice.first); },
            [&](const HoldsPositionTerm& holds) {
              form_.push_back(holds.position);
            },
            [&](const AmongTerm& among) {
              form_.push_back(among.ranges);
              const ValueSet numbers = terms_->NumbersOf(among);
              for (const ValueRange& range : numbers.Ranges()) {
                form_.push_back(range.low);
                form_.push_back(range.high);
              }
            },
            [&](const AllDifferentTerm& all) { form_.push_back(all.count); }},
        of);
  }

  TermFacts* facts_;
  const ConstraintTerms* terms_;
  RelationShape* shape_;
  std::vector<std::uint64_t> form_;
};

auto TermFacts::ShapeOf(TermId relation) -> const RelationShape& {
  if (const auto found = shapes_.find(relation.at); found != shapes_.end()) {
    return found->second;
  }
  RelationShape shape;
  ShapeReader reader(*this, shape);
  const bool short_enough = reader.Read(relation);
  std::vector<std::uint64_t> form = std::move(reader).TakeForm();
  shape.leaves = terms_->LeavesRead(std::span(&relation, 1));
  if (!short_enough) {
    form = ShapeReader::WholeForm(relation);
    shape = RelationShape{
        .leaves = shape.leaves,
        .on_one = {},
        .pairs = {},
        .all_different = {},
        .form = 0,
        .numbers = {},
        .kept_whole = {},
        .read_otherwise = shape.leaves};
  }
  shape.form =
      forms_
          .try_emplace(
              std::move(form), static_cast<std::uint32_t>(forms_.size()))
          .first->second;
  return shapes_.emplace(relation.at, std::move(shape)).first->second;
}

auto TermFacts::OnlySaysTwoDiffer(TermId relation) -> bool {
  const auto* negated = std::get_if<UnaryTerm>(&(*terms_)[relation]);
  if (negated == nullptr || negated->op != UnaryOperator::kNot) {
    return false;
  }
  const std::vector<ComparedPair>& pairs = ShapeOf(relation).pairs;
  return pairs.size() == 1 && pairs.front().comparison == negated->a;
}

auto TermFacts::OnlySaysAllDiffer(TermId relation)
    -> const std::vector<LeafId>* {
  if (!std::holds_alternative<AllDifferentTerm>((*terms_)[relation])) {
    return nullptr;
  }
  const std::vector<std::vector<LeafId>>& all = ShapeOf(relation).all_different;
  return all.empty() ? nullptr : &all.front();
}

auto TermFacts::HeldBytes() const -> std::size_t {
  std::size_t bytes = reads_.capacity() * sizeof(Reads);
  for (const auto& [condition, numbers] : holds_) {
    bytes += sizeof(condition) + sizeof(numbers) +
             (numbers.has_value() ? numbers->HeldBytes() : 0);
  }
  for (const Tried& tried : tried_) {
    bytes += sizeof(tried) + tried.all.HeldBytes() + tried.holding.HeldBytes();
  }
  bytes += tried_of_term_.size() * sizeof(decltype(tried_of_term_)::value_type);
  for (const auto& [text, place] : tried_of_text_) {
    bytes += sizeof(text) + sizeof(place) + text.HeldBytes();
  }
  for (const auto& [relation, shape] : shapes_) {
    bytes += sizeof(relation) + sizeof(shape) +
             (shape.leaves.capacity() * sizeof(LeafId)) +
             (shape.on_one.capacity() * sizeof(ConditionOnOne)) +
             (shape.pairs.capacity() * sizeof(ComparedPair)) +
             (shape.numbers.capacity() * sizeof(NamedNumber)) +
             (shape.kept_whole.capacity() * sizeof(ConditionOnOne)) +
             (shape.read_otherwise.capacity() * sizeof(LeafId));
    for (const std::vector<LeafId>& leaves : shape.all_different) {
      bytes +=
          sizeof(std::vector<LeafId>) + (leaves.capacity() * sizeof(LeafId));
    }
  }
  for (const auto& [form, number] : forms_) {
    bytes += sizeof(std::vector<std::uint64_t>) + sizeof(number) +
             (form.capacity() * sizeof(std::uint64_t));
  }
  return bytes;
}

}  // namespace lyra::runtime
