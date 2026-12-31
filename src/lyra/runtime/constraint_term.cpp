#include "lyra/runtime/constraint_term.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

using value::ConstIntegralView;
using value::IntegralView;
using value::Signedness;

// How many places a list's table of terms starts with, a power of two.
constexpr std::size_t kFirstTableSize = 64;

constexpr std::uint32_t kWordBits = 64;

auto HashOf(const WideTerm& wide) -> std::size_t {
  std::size_t seed = wide.term.index();
  base::HashCombine(seed, wide.width);
  std::visit(
      Overloaded{
          [&](const ConstantTerm& of) { base::HashCombine(seed, of.words); },
          [&](const LeafTerm& of) { base::HashCombine(seed, of.leaf.at); },
          [&](const UnaryTerm& of) {
            base::HashCombine(seed, static_cast<std::size_t>(of.op));
            base::HashCombine(seed, of.a.at);
          },
          [&](const BinaryTerm& of) {
            base::HashCombine(seed, static_cast<std::size_t>(of.op));
            base::HashCombine(seed, of.a.at);
            base::HashCombine(seed, of.b.at);
          },
          [&](const SelectTerm& of) {
            base::HashCombine(seed, of.condition.at);
            base::HashCombine(seed, of.then_term.at);
            base::HashCombine(seed, of.else_term.at);
          },
          [&](const SliceTerm& of) {
            base::HashCombine(seed, of.of.at);
            base::HashCombine(seed, of.first);
          },
          [&](const HoldsPositionTerm& of) {
            base::HashCombine(seed, of.size.at);
            base::HashCombine(seed, of.position);
          },
          [&](const AmongTerm& of) {
            base::HashCombine(seed, of.of.at);
            base::HashCombine(seed, of.words);
            base::HashCombine(seed, of.ranges);
          },
          [&](const AllDifferentTerm& of) {
            base::HashCombine(seed, of.operands);
            base::HashCombine(seed, of.count);
          }},
      wide.term);
  return seed;
}

auto HashOfOperands(std::span<const TermId> operands) -> std::size_t {
  std::size_t seed = operands.size();
  for (const TermId operand : operands) {
    base::HashCombine(seed, operand.at);
  }
  return seed;
}

auto HashOfRanges(TermId of, std::span<const std::uint64_t> bounds)
    -> std::size_t {
  std::size_t seed = of.at;
  base::HashCombine(seed, bounds.size());
  for (const std::uint64_t bound : bounds) {
    base::HashCombine(seed, bound);
  }
  return seed;
}

auto HashOfWords(std::span<const std::uint64_t> words, std::uint32_t width)
    -> std::size_t {
  std::size_t seed = width;
  for (const std::uint64_t word : words) {
    base::HashCombine(seed, word);
  }
  return seed;
}

void RequireOneWidth(std::uint32_t a, std::uint32_t b) {
  if (a != b) {
    throw InternalError(
        "ConstraintTerms: an operation takes values of different widths -- "
        "please report this as a bug");
  }
}

// How wide `op` over operands of these widths is.
auto WidthOver(BinaryOperator op, std::uint32_t a, std::uint32_t b)
    -> std::uint32_t {
  switch (op) {
    case BinaryOperator::kEqual:
    case BinaryOperator::kLess:
    case BinaryOperator::kLessSigned:
      RequireOneWidth(a, b);
      return 1;
    case BinaryOperator::kLogicalAnd:
    case BinaryOperator::kLogicalOr:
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
      RequireOneWidth(a, b);
      return a;
    case BinaryOperator::kShiftLeft:
    case BinaryOperator::kShiftRight:
    case BinaryOperator::kShiftRightSigned:
      return a;
    case BinaryOperator::kConcatenate:
      return a + b;
  }
  throw InternalError("WidthOver: unknown operator");
}

auto Read(
    std::span<const std::uint64_t> words, std::uint32_t width,
    Signedness signedness = Signedness::kUnsigned) -> ConstIntegralView {
  return {
      .value = words, .unknown = {}, .width = width, .signedness = signedness};
}

auto TruthWord(value::FourStateBit bit) -> std::uint64_t {
  return value::ValueBitOf(bit) ? 1 : 0;
}

// `op` over the values of two constants, into `out`, which is clear. A
// division or a remainder by zero is zero, which a two-state solver has to pick
// some value for where LRM 11.4.3 answers x.
void Apply(
    BinaryOperator op, std::span<const std::uint64_t> a, std::uint32_t a_width,
    std::span<const std::uint64_t> b, std::uint32_t b_width, IntegralView out) {
  const ConstIntegralView ua = Read(a, a_width);
  const ConstIntegralView ub = Read(b, b_width);
  const ConstIntegralView sa = Read(a, a_width, Signedness::kSigned);
  const ConstIntegralView sb = Read(b, b_width, Signedness::kSigned);
  const bool by_zero =
      std::ranges::all_of(b, [](std::uint64_t word) { return word == 0; });
  switch (op) {
    case BinaryOperator::kAdd:
      value::Add(out, ua, ub);
      return;
    case BinaryOperator::kSubtract:
      value::Subtract(out, ua, ub);
      return;
    case BinaryOperator::kMultiply:
      value::Multiply(out, ua, ub);
      return;
    case BinaryOperator::kDivide:
      if (!by_zero) {
        value::Divide(out, ua, ub);
      }
      return;
    case BinaryOperator::kDivideSigned:
      if (!by_zero) {
        value::Divide(out, sa, sb);
      }
      return;
    case BinaryOperator::kRemainder:
      if (!by_zero) {
        value::Modulo(out, ua, ub);
      }
      return;
    case BinaryOperator::kRemainderSigned:
      if (!by_zero) {
        value::Modulo(out, sa, sb);
      }
      return;
    case BinaryOperator::kAnd:
    case BinaryOperator::kLogicalAnd:
      value::BitwiseAnd(out, ua, ub);
      return;
    case BinaryOperator::kOr:
    case BinaryOperator::kLogicalOr:
      value::BitwiseOr(out, ua, ub);
      return;
    case BinaryOperator::kXor:
      value::BitwiseXor(out, ua, ub);
      return;
    case BinaryOperator::kShiftLeft:
      value::ShiftLeft(out, ua, ub);
      return;
    case BinaryOperator::kShiftRight:
      value::LogicalShiftRight(out, ua, ub);
      return;
    case BinaryOperator::kShiftRightSigned:
      value::ArithmeticShiftRight(out, sa, ub);
      return;
    case BinaryOperator::kEqual:
      out.value[0] = TruthWord(value::Equal(ua, ub));
      return;
    case BinaryOperator::kLess:
      out.value[0] = TruthWord(value::Less(ua, ub));
      return;
    case BinaryOperator::kLessSigned:
      out.value[0] = TruthWord(value::Less(sa, sb));
      return;
    case BinaryOperator::kConcatenate:
      value::Insert(out, ub, 0);
      value::Insert(out, ua, b_width);
      return;
  }
}

[[noreturn]] void FailNoOperand() {
  throw InternalError(
      "ConstraintTerms: a term that reads no other is restated -- please "
      "report this as a bug");
}

}  // namespace

auto TermList::Add(const WideTerm& term) -> TermId {
  const TermId id{static_cast<std::uint32_t>(terms.size())};
  terms.push_back(term);
  return id;
}

auto TermList::ConstantOf(const WideTerm& term) const
    -> std::optional<std::span<const std::uint64_t>> {
  const auto* constant = std::get_if<ConstantTerm>(&term.term);
  if (constant == nullptr) {
    return std::nullopt;
  }
  return std::span(words).subspan(
      constant->words, value::WordCountForBits(term.width));
}

auto NumberedTerms::Hash::operator()(const NumberedTerms& numbered) const
    -> std::size_t {
  std::size_t seed = numbered.roots.size();
  for (const WideTerm& term : numbered.list.terms) {
    base::HashCombine(seed, HashOf(term));
  }
  for (const std::uint64_t word : numbered.list.words) {
    base::HashCombine(seed, word);
  }
  base::HashCombine(seed, HashOfOperands(numbered.list.operands));
  for (const TermId root : numbered.roots) {
    base::HashCombine(seed, root.at);
  }
  return seed;
}

template <class Same>
auto ConstraintTerms::Find(std::size_t hash, const Same& same) const
    -> std::optional<TermId> {
  if (table_.empty()) {
    return std::nullopt;
  }
  const std::size_t mask = table_.size() - 1;
  for (std::size_t at = base::FirstPlaceOf(hash, table_.size());
       table_[at] != 0; at = (at + 1) & mask) {
    const TermId id{table_[at] - 1};
    if (records_[id.at].hash == hash && same(id)) {
      return id;
    }
  }
  return std::nullopt;
}

void ConstraintTerms::Place(std::size_t hash, std::uint32_t entry) {
  const std::size_t mask = table_.size() - 1;
  std::size_t at = base::FirstPlaceOf(hash, table_.size());
  while (table_[at] != 0) {
    at = (at + 1) & mask;
  }
  table_[at] = entry;
}

ConstraintTerms::ConstraintTerms(TermList list) : list_(std::move(list)) {
  for (std::uint32_t at = 0; at < list_.terms.size(); ++at) {
    const TermId id{at};
    // Entering a term may move the list, so what is entered is read first.
    const WideTerm wide = list_[id];
    // What names numbers, or any number of terms, is looked for by those,
    // wherever the list has them.
    if (const auto constant = list_.ConstantOf(wide)) {
      Enter(HashOfWords(*constant, wide.width), id);
    } else if (const auto* among = std::get_if<AmongTerm>(&wide.term)) {
      Enter(HashOfRanges(among->of, list_.RangeWordsOf(*among)), id);
    } else if (const auto* differ = std::get_if<AllDifferentTerm>(&wide.term)) {
      Enter(HashOfOperands(list_.OperandsOf(*differ)), id);
    } else {
      Enter(HashOf(wide), id);
    }
    if (std::holds_alternative<LeafTerm>(wide.term)) {
      leaves_.push_back(id);
    }
  }
}

auto ConstraintTerms::Add(std::size_t hash, const WideTerm& term) -> TermId {
  const TermId id = list_.Add(term);
  Enter(hash, id);
  return id;
}

void ConstraintTerms::Enter(std::size_t hash, TermId id) {
  records_.push_back({.hash = hash, .finished_by = 0, .made = id});
  if (2 * records_.size() > table_.size()) {
    table_.assign(std::max(kFirstTableSize, 2 * table_.size()), 0);
    // As many terms as the table takes before it grows again.
    const std::size_t taken = table_.size() / 2;
    list_.terms.reserve(taken);
    records_.reserve(taken);
    for (std::size_t i = 0; i < records_.size(); ++i) {
      Place(records_[i].hash, static_cast<std::uint32_t>(i + 1));
    }
  } else {
    Place(hash, id.at + 1);
  }
}

auto ConstraintTerms::Intern(const WideTerm& term) -> TermId {
  const std::size_t hash = HashOf(term);
  if (const auto found =
          Find(hash, [&](TermId id) { return list_[id] == term; })) {
    return *found;
  }
  return Add(hash, term);
}

auto ConstraintTerms::Leaf(std::uint32_t width) -> LeafId {
  const LeafId leaf{static_cast<std::uint32_t>(leaves_.size())};
  leaves_.push_back(Intern({.term = LeafTerm{.leaf = leaf}, .width = width}));
  return leaf;
}

auto ConstraintTerms::Constant(
    std::span<const std::uint64_t> words, std::uint32_t width) -> TermId {
  const std::size_t hash = HashOfWords(words, width);
  if (const auto found = Find(hash, [&](TermId id) {
        const auto constant = list_.ConstantOf(id);
        return constant.has_value() && list_[id].width == width &&
               std::ranges::equal(*constant, words);
      })) {
    return *found;
  }
  const auto at = static_cast<std::uint32_t>(list_.words.size());
  list_.words.insert(list_.words.end(), words.begin(), words.end());
  return Add(hash, {.term = ConstantTerm{.words = at}, .width = width});
}

auto ConstraintTerms::Number(std::uint64_t value, std::uint32_t width)
    -> TermId {
  const std::span<std::uint64_t> words = ResultOf(width);
  words.front() = value & value::LowBits(width);
  return Constant(words, width);
}

auto ConstraintTerms::ResultOf(std::uint32_t width)
    -> std::span<std::uint64_t> {
  result_.assign(value::WordCountForBits(width), 0);
  return result_;
}

auto ConstraintTerms::Negate(TermId a) -> TermId {
  const std::uint32_t width = WidthOf(a);
  if (const auto constant = ConstantOf(a)) {
    const std::span<std::uint64_t> out = ResultOf(width);
    value::Negate(
        IntegralView{.value = out, .unknown = {}, .width = width},
        Read(*constant, width));
    return Constant(out, width);
  }
  return Intern(
      {.term = UnaryTerm{.op = UnaryOperator::kNegate, .a = a},
       .width = width});
}

auto ConstraintTerms::Not(TermId a) -> TermId {
  const std::uint32_t width = WidthOf(a);
  if (const auto constant = ConstantOf(a)) {
    const std::span<std::uint64_t> out = ResultOf(width);
    value::BitwiseNot(
        IntegralView{.value = out, .unknown = {}, .width = width},
        Read(*constant, width));
    return Constant(out, width);
  }
  return Intern(
      {.term = UnaryTerm{.op = UnaryOperator::kNot, .a = a}, .width = width});
}

auto ConstraintTerms::AnyBit(TermId a) -> TermId {
  if (WidthOf(a) == 1) {
    return a;
  }
  if (const auto constant = ConstantOf(a)) {
    return Bool(std::ranges::any_of(*constant, [](std::uint64_t word) {
      return word != 0;
    }));
  }
  return Intern(
      {.term = UnaryTerm{.op = UnaryOperator::kAnyBit, .a = a}, .width = 1});
}

auto ConstraintTerms::SignExtend(TermId a, std::uint32_t width) -> TermId {
  if (WidthOf(a) == width) {
    return a;
  }
  if (const auto constant = ConstantOf(a)) {
    const std::span<std::uint64_t> out = ResultOf(width);
    value::Convert(
        IntegralView{.value = out, .unknown = {}, .width = width},
        Read(*constant, WidthOf(a), Signedness::kSigned));
    return Constant(out, width);
  }
  return Intern(
      {.term = UnaryTerm{.op = UnaryOperator::kSignExtend, .a = a},
       .width = width});
}

auto ConstraintTerms::ZeroExtend(TermId a, std::uint32_t width) -> TermId {
  const std::uint32_t from = WidthOf(a);
  return from == width ? a : Concatenate(Number(0, width - from), a);
}

auto ConstraintTerms::IsHeld(TermId id, bool truth) const -> bool {
  const auto constant = ConstantOf(id);
  return constant.has_value() && (constant->front() != 0) == truth;
}

auto ConstraintTerms::Binary(BinaryOperator op, TermId a, TermId b) -> TermId {
  // Over single bits the two forms of an operation are one, stated one way, but
  // a held operand decides only the logical one (LRM 18.5.12).
  if (WidthOf(a) == 1 && WidthOf(b) == 1 && !ConstantOf(a).has_value() &&
      !ConstantOf(b).has_value()) {
    if (op == BinaryOperator::kAnd) {
      return And(a, b);
    }
    if (op == BinaryOperator::kOr) {
      return Or(a, b);
    }
  }
  // A held operand decides the operation, or leaves it to the other.
  if (op == BinaryOperator::kLogicalAnd || op == BinaryOperator::kLogicalOr) {
    const bool deciding = op == BinaryOperator::kLogicalOr;
    if (IsHeld(a, deciding) || IsHeld(b, !deciding)) {
      return a;
    }
    if (IsHeld(b, deciding) || IsHeld(a, !deciding)) {
      return b;
    }
  }
  const std::uint32_t a_width = WidthOf(a);
  const std::uint32_t b_width = WidthOf(b);
  const std::uint32_t width = WidthOver(op, a_width, b_width);
  const auto a_words = ConstantOf(a);
  const auto b_words = ConstantOf(b);
  if (a_words.has_value() && b_words.has_value()) {
    const std::span<std::uint64_t> out = ResultOf(width);
    Apply(
        op, *a_words, a_width, *b_words, b_width,
        IntegralView{.value = out, .unknown = {}, .width = width});
    return Constant(out, width);
  }
  return Intern({.term = BinaryTerm{.op = op, .a = a, .b = b}, .width = width});
}

auto ConstraintTerms::Join(std::span<const TermId> parts) -> TermId {
  if (parts.size() == 1) {
    return parts.front();
  }
  // Joined by halves, a part lies as few steps below the whole as it can.
  const std::size_t half = parts.size() / 2;
  const TermId low = Join(parts.first(half));
  const TermId high = Join(parts.subspan(half));
  return Concatenate(high, low);
}

auto ConstraintTerms::Select(
    TermId condition, TermId then_term, TermId else_term) -> TermId {
  if (const auto constant = ConstantOf(condition)) {
    return constant->front() != 0 ? then_term : else_term;
  }
  RequireOneWidth(WidthOf(then_term), WidthOf(else_term));
  return Intern(
      {.term =
           SelectTerm{
               .condition = condition,
               .then_term = then_term,
               .else_term = else_term},
       .width = WidthOf(then_term)});
}

auto ConstraintTerms::Slice(TermId of, std::uint32_t first, std::uint32_t width)
    -> TermId {
  if (first == 0 && width == WidthOf(of)) {
    return of;
  }
  if (const auto constant = ConstantOf(of)) {
    const std::span<std::uint64_t> out = ResultOf(width);
    value::Extract(
        IntegralView{.value = out, .unknown = {}, .width = width},
        Read(*constant, WidthOf(of)), first);
    return Constant(out, width);
  }
  const Term term = list_[of].term;
  if (const auto* slice = std::get_if<SliceTerm>(&term)) {
    return Slice(slice->of, slice->first + first, width);
  }
  if (const auto* joined = std::get_if<BinaryTerm>(&term);
      joined != nullptr && joined->op == BinaryOperator::kConcatenate) {
    const std::uint32_t below = WidthOf(joined->b);
    if (first >= below) {
      return Slice(joined->a, first - below, width);
    }
    if (first + width <= below) {
      return Slice(joined->b, first, width);
    }
    const TermId low = Slice(joined->b, first, below - first);
    const TermId high = Slice(joined->a, 0, first + width - below);
    return Concatenate(high, low);
  }
  if (const auto* bitwise = std::get_if<BinaryTerm>(&term);
      bitwise != nullptr && (bitwise->op == BinaryOperator::kAnd ||
                             bitwise->op == BinaryOperator::kOr ||
                             bitwise->op == BinaryOperator::kXor)) {
    const TermId a = Slice(bitwise->a, first, width);
    const TermId b = Slice(bitwise->b, first, width);
    return Binary(bitwise->op, a, b);
  }
  if (const auto* complement = std::get_if<UnaryTerm>(&term);
      complement != nullptr && complement->op == UnaryOperator::kNot) {
    return Not(Slice(complement->a, first, width));
  }
  return Intern({.term = SliceTerm{.of = of, .first = first}, .width = width});
}

auto ConstraintTerms::HoldsPosition(TermId size, std::uint32_t position)
    -> TermId {
  if (const auto constant = ConstantOf(size)) {
    return Bool(position < constant->front());
  }
  return Intern(
      {.term = HoldsPositionTerm{.size = size, .position = position},
       .width = 1});
}

auto ConstraintTerms::IsAmong(TermId of, const ValueSet& numbers) -> TermId {
  const std::uint32_t width = WidthOf(of);
  if (const auto constant = ConstantOf(of)) {
    return Bool(numbers.Contains(constant->front()));
  }
  if (numbers.Single()) {
    return Equal(of, Number(numbers.Least(), width));
  }
  std::vector<std::uint64_t> bounds;
  bounds.reserve(2 * numbers.Ranges().size());
  for (const ValueRange& range : numbers.Ranges()) {
    bounds.push_back(range.low);
    bounds.push_back(range.high);
  }
  const std::size_t hash = HashOfRanges(of, bounds);
  if (const auto found = Find(hash, [&](TermId id) {
        const auto* among = std::get_if<AmongTerm>(&list_[id].term);
        return among != nullptr && among->of == of &&
               std::ranges::equal(list_.RangeWordsOf(*among), bounds);
      })) {
    return *found;
  }
  const AmongTerm among{
      .of = of,
      .words = static_cast<std::uint32_t>(list_.words.size()),
      .ranges = static_cast<std::uint32_t>(numbers.Ranges().size())};
  list_.words.insert(list_.words.end(), bounds.begin(), bounds.end());
  return Add(hash, {.term = among, .width = 1});
}

auto ConstraintTerms::AllDifferent(std::span<const TermId> of) -> TermId {
  if (of.size() < 2) {
    return Bool(true);
  }
  for (const TermId operand : of) {
    RequireOneWidth(WidthOf(of.front()), WidthOf(operand));
  }
  if (of.size() == 2) {
    return Not(Equal(of[0], of[1]));
  }
  // One number is one term, so numbers that are the same stand twice.
  std::vector<TermId> in_order(of.begin(), of.end());
  std::ranges::sort(in_order, {}, &TermId::at);
  std::optional<TermId> twice;
  for (std::size_t i = 1; i < in_order.size(); ++i) {
    if (in_order[i] != in_order[i - 1]) {
      continue;
    }
    twice = in_order[i];
    if (ConstantOf(*twice).has_value()) {
      return Bool(false);
    }
  }
  // False whatever the value is, but a term over a value nothing holds is no
  // constant.
  if (twice.has_value()) {
    return Not(Equal(*twice, *twice));
  }
  if (std::ranges::all_of(of, [&](TermId operand) {
        return ConstantOf(operand).has_value();
      })) {
    return Bool(true);
  }
  const std::size_t hash = HashOfOperands(of);
  if (const auto found = Find(hash, [&](TermId id) {
        const auto* differ = std::get_if<AllDifferentTerm>(&list_[id].term);
        return differ != nullptr &&
               std::ranges::equal(list_.OperandsOf(*differ), of);
      })) {
    return *found;
  }
  const AllDifferentTerm differ{
      .operands = static_cast<std::uint32_t>(list_.operands.size()),
      .count = static_cast<std::uint32_t>(of.size())};
  list_.operands.insert(list_.operands.end(), of.begin(), of.end());
  return Add(hash, {.term = differ, .width = 1});
}

auto ConstraintTerms::NumbersOf(const AmongTerm& term) const -> ValueSet {
  const std::span<const std::uint64_t> bounds = list_.RangeWordsOf(term);
  std::vector<ValueRange> ranges;
  ranges.reserve(term.ranges);
  for (std::size_t i = 0; i < bounds.size(); i += 2) {
    ranges.push_back({.low = bounds[i], .high = bounds[i + 1]});
  }
  return ValueSet(std::move(ranges));
}

auto ConstraintTerms::ComparisonsGathered(TermId condition) -> TermId {
  std::unordered_map<std::uint32_t, TermId> gathered;
  return ComparisonsGathered(condition, gathered);
}

auto ConstraintTerms::ComparisonsGathered(
    TermId condition, std::unordered_map<std::uint32_t, TermId>& gathered)
    -> TermId {
  const Term& term = list_[condition].term;
  if (const auto* negation = std::get_if<UnaryTerm>(&term);
      negation != nullptr && negation->op == UnaryOperator::kNot &&
      WidthOf(condition) == 1) {
    return Not(ComparisonsGathered(negation->a, gathered));
  }
  const auto* joined = std::get_if<BinaryTerm>(&term);
  if (joined == nullptr || (joined->op != BinaryOperator::kLogicalAnd &&
                            joined->op != BinaryOperator::kLogicalOr)) {
    return condition;
  }
  if (const auto known = gathered.find(condition.at); known != gathered.end()) {
    return known->second;
  }
  const TermId out = RunGathered(condition, joined->op, gathered);
  gathered.emplace(condition.at, out);
  return out;
}

auto ConstraintTerms::RunGathered(
    TermId run, BinaryOperator op,
    std::unordered_map<std::uint32_t, TermId>& gathered) -> TermId {
  // What the run joins, in the order it names them, each once.
  ++walk_;
  std::vector<TermId> joined;
  std::vector<TermId> open{run};
  while (!open.empty()) {
    const TermId id = open.back();
    open.pop_back();
    if (records_[id.at].finished_by == walk_) {
      continue;
    }
    records_[id.at].finished_by = walk_;
    const auto* inner = std::get_if<BinaryTerm>(&list_[id].term);
    if (inner != nullptr && inner->op == op) {
      open.push_back(inner->b);
      open.push_back(inner->a);
    } else {
      joined.push_back(id);
    }
  }

  // One of the parts of the run made of them: a condition, or a value and the
  // numbers it is compared with, which may be none.
  struct Part {
    TermId of;
    std::optional<std::vector<ValueRange>> numbers;
  };
  std::vector<Part> parts;
  std::unordered_map<std::uint32_t, std::size_t> part_of_value;
  bool changed = false;
  for (const TermId id : joined) {
    const auto compared =
        op == BinaryOperator::kLogicalOr ? NumbersCompared(id) : std::nullopt;
    if (!compared.has_value()) {
      const TermId condition = ComparisonsGathered(id, gathered);
      changed = changed || condition != id;
      parts.push_back({.of = condition, .numbers = std::nullopt});
      continue;
    }
    const auto [at, added] =
        part_of_value.try_emplace(compared->value.at, parts.size());
    if (added) {
      parts.push_back({.of = compared->value, .numbers = std::nullopt});
    } else {
      changed = true;
    }
    std::optional<std::vector<ValueRange>>& held = parts[at->second].numbers;
    std::vector<ValueRange>& numbers =
        held.has_value() ? *held : held.emplace();
    const std::span<const ValueRange> more = compared->numbers.Ranges();
    numbers.insert(numbers.end(), more.begin(), more.end());
  }
  if (!changed) {
    return run;
  }
  TermId out = Bool(op == BinaryOperator::kLogicalAnd);
  for (Part& part : parts) {
    out = Binary(
        op, out,
        part.numbers.has_value()
            ? IsAmong(part.of, ValueSet(*std::move(part.numbers)))
            : part.of);
  }
  return out;
}

auto ConstraintTerms::NumbersCompared(TermId condition) const
    -> std::optional<ComparedNumbers> {
  if (const auto* among = std::get_if<AmongTerm>(&list_[condition].term)) {
    return ComparedNumbers{.value = among->of, .numbers = NumbersOf(*among)};
  }
  const auto* compared = std::get_if<BinaryTerm>(&list_[condition].term);
  if (compared == nullptr || compared->op != BinaryOperator::kEqual ||
      WidthOf(compared->a) > kWordBits) {
    return std::nullopt;
  }
  if (const auto number = ConstantOf(compared->b)) {
    return ComparedNumbers{
        .value = compared->a, .numbers = ValueSet::Of(number->front())};
  }
  if (const auto number = ConstantOf(compared->a)) {
    return ComparedNumbers{
        .value = compared->b, .numbers = ValueSet::Of(number->front())};
  }
  return std::nullopt;
}

template <class Finish>
void ConstraintTerms::Walk(
    std::span<const TermId> roots, bool through_positions,
    const Finish& finish) {
  ++walk_;
  std::vector<TermId>& open = open_;
  open.clear();
  for (const TermId root : roots) {
    open.push_back(root);
    while (!open.empty()) {
      const TermId id = open.back();
      if (records_[id.at].finished_by == walk_) {
        open.pop_back();
        continue;
      }
      const std::size_t below = open.size();
      if (through_positions ||
          !std::holds_alternative<HoldsPositionTerm>(list_[id].term)) {
        VisitOperands(id, [&](TermId operand) {
          if (records_[operand.at].finished_by != walk_) {
            open.push_back(operand);
          }
        });
      }
      if (open.size() == below) {
        open.pop_back();
        records_[id.at].finished_by = walk_;
        ++visited_;
        finish(id);
      } else {
        // The operand named first is the next taken.
        std::ranges::reverse(std::span(open).subspan(below));
      }
    }
  }
}

auto ConstraintTerms::LeavesMet(
    std::span<const TermId> roots, bool through_positions)
    -> std::vector<LeafId> {
  std::vector<LeafId> leaves;
  leaves.reserve(roots.size());
  Walk(roots, through_positions, [&](TermId id) {
    if (const auto* leaf = std::get_if<LeafTerm>(&list_[id].term)) {
      leaves.push_back(leaf->leaf);
    }
  });
  std::ranges::sort(leaves);
  return leaves;
}

auto ConstraintTerms::LeavesRead(std::span<const TermId> roots)
    -> std::vector<LeafId> {
  return LeavesMet(roots, true);
}

auto ConstraintTerms::LeavesNamed(std::span<const TermId> roots)
    -> std::vector<LeafId> {
  return LeavesMet(roots, false);
}

auto ConstraintTerms::EdgesRead(std::span<const TermId> roots)
    -> std::vector<LeafEdges> {
  std::vector<LeafEdges> read;
  std::vector<std::pair<LeafId, std::uint32_t>> edges;
  std::vector<bool> as_itself(leaves_.size(), false);
  // What joins values reads each as what reads the whole does.
  std::unordered_set<std::uint32_t> joined_read;
  std::vector<TermId> open;
  const auto read_as_itself = [&](TermId operand) {
    open.push_back(operand);
    while (!open.empty()) {
      const TermId id = open.back();
      open.pop_back();
      const Term& term = list_[id].term;
      if (const auto* leaf = std::get_if<LeafTerm>(&term)) {
        as_itself[leaf->leaf.at] = true;
      } else if (const auto* joined = std::get_if<BinaryTerm>(&term);
                 joined != nullptr &&
                 joined->op == BinaryOperator::kConcatenate &&
                 joined_read.insert(id.at).second) {
        open.push_back(joined->a);
        open.push_back(joined->b);
      }
    }
  };
  Walk(roots, true, [&](TermId id) {
    const Term& term = list_[id].term;
    if (const auto* leaf = std::get_if<LeafTerm>(&term)) {
      read.push_back({.leaf = leaf->leaf, .edges = {}});
      return;
    }
    if (const auto* slice = std::get_if<SliceTerm>(&term)) {
      if (const auto* leaf = std::get_if<LeafTerm>(&list_[slice->of].term)) {
        edges.emplace_back(leaf->leaf, slice->first);
        edges.emplace_back(leaf->leaf, slice->first + list_[id].width);
        return;
      }
    }
    if (const auto* joined = std::get_if<BinaryTerm>(&term);
        joined != nullptr && joined->op == BinaryOperator::kConcatenate) {
      return;
    }
    VisitOperands(id, read_as_itself);
  });
  std::ranges::sort(read, {}, &LeafEdges::leaf);
  std::ranges::sort(edges);
  const auto repeated = std::ranges::unique(edges);
  edges.erase(repeated.begin(), repeated.end());
  auto of = read.begin();
  for (const auto& [leaf, edge] : edges) {
    if (as_itself[leaf.at]) {
      continue;
    }
    while (of->leaf != leaf) {
      ++of;
    }
    of->edges.push_back(edge);
  }
  return read;
}

auto ConstraintTerms::Restated(const WideTerm& term) -> TermId {
  const auto made = [&](TermId id) { return records_[id.at].made; };
  return std::visit(
      Overloaded{
          [](const ConstantTerm&) -> TermId { FailNoOperand(); },
          [](const LeafTerm&) -> TermId { FailNoOperand(); },
          [&](const UnaryTerm& of) {
            switch (of.op) {
              case UnaryOperator::kNegate:
                return Negate(made(of.a));
              case UnaryOperator::kNot:
                return Not(made(of.a));
              case UnaryOperator::kAnyBit:
                return AnyBit(made(of.a));
              case UnaryOperator::kSignExtend:
                return SignExtend(made(of.a), term.width);
            }
            throw InternalError("ConstraintTerms: unknown operator");
          },
          [&](const BinaryTerm& of) {
            return Binary(of.op, made(of.a), made(of.b));
          },
          [&](const SelectTerm& of) {
            return Select(
                made(of.condition), made(of.then_term), made(of.else_term));
          },
          [&](const SliceTerm& of) {
            return Slice(made(of.of), of.first, term.width);
          },
          [&](const HoldsPositionTerm& of) {
            return HoldsPosition(made(of.size), of.position);
          },
          [&](const AmongTerm& of) {
            return IsAmong(made(of.of), NumbersOf(of));
          },
          [&](const AllDifferentTerm& of) {
            std::vector<TermId> operands;
            operands.reserve(of.count);
            for (const TermId operand : OperandsOf(of)) {
              operands.push_back(made(operand));
            }
            return AllDifferent(operands);
          }},
      term.term);
}

template <class By>
void ConstraintTerms::Restate(std::span<const TermId> roots, const By& by) {
  Walk(roots, true, [&](TermId id) {
    const WideTerm wide = list_[id];
    bool same = true;
    VisitOperands(id, [&](TermId operand) {
      same = same && records_[operand.at].made == operand;
    });
    const TermId made = by(id, same ? id : Restated(wide));
    records_[id.at].made = made;
  });
}

void ConstraintTerms::Substitute(
    std::span<TermId* const> terms, const LeafTerms& by) {
  std::vector<TermId> roots;
  roots.reserve(terms.size());
  for (const TermId* term : terms) {
    roots.push_back(*term);
  }
  Restate(roots, [&](TermId was, TermId restated) {
    const auto* leaf = std::get_if<LeafTerm>(&list_[was].term);
    if (leaf == nullptr) {
      return restated;
    }
    const auto it = by.find(leaf->leaf);
    return it == by.end() ? restated : it->second;
  });
  for (TermId* term : terms) {
    *term = records_[term->at].made;
  }
}

auto ConstraintTerms::Rewritten(
    std::span<const TermId> roots,
    const std::function<TermId(TermId was, TermId restated)>& by)
    -> std::vector<TermId> {
  Restate(roots, by);
  std::vector<TermId> out;
  out.reserve(roots.size());
  for (const TermId root : roots) {
    out.push_back(records_[root.at].made);
  }
  return out;
}

auto ConstraintTerms::Numbered(std::span<const TermId> roots) -> NumberedTerms {
  NumberedTerms numbered;
  std::uint32_t leaves = 0;
  const auto made = [&](TermId id) { return records_[id.at].made; };
  Walk(roots, true, [&](TermId id) {
    const WideTerm& wide = list_[id];
    const Term term = std::visit(
        Overloaded{
            [&](const ConstantTerm&) -> Term {
              const std::span<const std::uint64_t> words =
                  *list_.ConstantOf(id);
              const ConstantTerm constant{
                  .words =
                      static_cast<std::uint32_t>(numbered.list.words.size())};
              numbered.list.words.insert(
                  numbered.list.words.end(), words.begin(), words.end());
              return constant;
            },
            [&](const LeafTerm&) -> Term {
              return LeafTerm{.leaf = LeafId{leaves++}};
            },
            [&](const UnaryTerm& of) -> Term {
              return UnaryTerm{.op = of.op, .a = made(of.a)};
            },
            [&](const BinaryTerm& of) -> Term {
              return BinaryTerm{.op = of.op, .a = made(of.a), .b = made(of.b)};
            },
            [&](const SelectTerm& of) -> Term {
              return SelectTerm{
                  .condition = made(of.condition),
                  .then_term = made(of.then_term),
                  .else_term = made(of.else_term)};
            },
            [&](const SliceTerm& of) -> Term {
              return SliceTerm{.of = made(of.of), .first = of.first};
            },
            [&](const HoldsPositionTerm& of) -> Term {
              return HoldsPositionTerm{
                  .size = made(of.size), .position = of.position};
            },
            [&](const AmongTerm& of) -> Term {
              const std::span<const std::uint64_t> bounds =
                  list_.RangeWordsOf(of);
              const AmongTerm among{
                  .of = made(of.of),
                  .words =
                      static_cast<std::uint32_t>(numbered.list.words.size()),
                  .ranges = of.ranges};
              numbered.list.words.insert(
                  numbered.list.words.end(), bounds.begin(), bounds.end());
              return among;
            },
            [&](const AllDifferentTerm& of) -> Term {
              std::vector<TermId>& operands = numbered.list.operands;
              const AllDifferentTerm differ{
                  .operands = static_cast<std::uint32_t>(operands.size()),
                  .count = of.count};
              for (const TermId operand : OperandsOf(of)) {
                operands.push_back(made(operand));
              }
              return differ;
            }},
        wide.term);
    records_[id.at].made =
        numbered.list.Add({.term = term, .width = wide.width});
  });
  numbered.roots.reserve(roots.size());
  for (const TermId root : roots) {
    numbered.roots.push_back(made(root));
  }
  return numbered;
}

}  // namespace lyra::runtime
