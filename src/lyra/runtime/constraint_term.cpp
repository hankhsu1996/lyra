#include "lyra/runtime/constraint_term.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

using value::ConstIntegralView;
using value::IntegralView;
using value::Signedness;

// How many places a list's table of terms starts with, a power of two.
constexpr std::size_t kFirstTableSize = 64;

// The place a hash is looked for from in a table of `size` places, a power of
// two. The terms of a run are alike but for numbers that follow each other, and
// a hash of such leaves neighbours in its low bits, where the runs of places in
// use would join, so it is spread over the word and read from the top (Knuth,
// The Art of Computer Programming, volume 3, section 6.4).
auto FirstPlaceOf(std::size_t hash, std::size_t size) -> std::size_t {
  constexpr std::uint64_t kGoldenRatio = 0x9e3779b97f4a7c15ULL;
  return (hash * kGoldenRatio) >> (64 - std::countr_zero(size));
}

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
          }},
      wide.term);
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

// Calls `visit` on each term `term` reads, in the order it names them.
template <class Visit>
void VisitOperands(const Term& term, const Visit& visit) {
  std::visit(
      Overloaded{
          [](const ConstantTerm&) {}, [](const LeafTerm&) {},
          [&](const UnaryTerm& of) { visit(of.a); },
          [&](const BinaryTerm& of) {
            visit(of.a);
            visit(of.b);
          },
          [&](const SelectTerm& of) {
            visit(of.condition);
            visit(of.then_term);
            visit(of.else_term);
          },
          [&](const SliceTerm& of) { visit(of.of); },
          [&](const HoldsPositionTerm& of) { visit(of.size); }},
      term);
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
  for (std::size_t at = FirstPlaceOf(hash, table_.size()); table_[at] != 0;
       at = (at + 1) & mask) {
    const TermId id{table_[at] - 1};
    if (hashes_[id.at] == hash && same(id)) {
      return id;
    }
  }
  return std::nullopt;
}

void ConstraintTerms::Place(std::size_t hash, std::uint32_t entry) {
  const std::size_t mask = table_.size() - 1;
  std::size_t at = FirstPlaceOf(hash, table_.size());
  while (table_[at] != 0) {
    at = (at + 1) & mask;
  }
  table_[at] = entry;
}

auto ConstraintTerms::Add(std::size_t hash, const WideTerm& term) -> TermId {
  const TermId id = list_.Add(term);
  hashes_.push_back(hash);
  finished_by_.push_back(0);
  made_of_.push_back(id);
  if (2 * hashes_.size() > table_.size()) {
    table_.assign(std::max(kFirstTableSize, 2 * table_.size()), 0);
    for (std::size_t i = 0; i < hashes_.size(); ++i) {
      Place(hashes_[i], static_cast<std::uint32_t>(i + 1));
    }
  } else {
    Place(hash, id.at + 1);
  }
  return id;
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
  std::vector<std::uint64_t> words(value::WordCountForBits(width), 0);
  words.front() = value & value::LowBits(width);
  return Constant(words, width);
}

auto ConstraintTerms::Negate(TermId a) -> TermId {
  const std::uint32_t width = WidthOf(a);
  if (const auto constant = ConstantOf(a)) {
    std::vector<std::uint64_t> out(constant->size(), 0);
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
    std::vector<std::uint64_t> out(constant->size(), 0);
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
    std::vector<std::uint64_t> out(value::WordCountForBits(width), 0);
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
    std::vector<std::uint64_t> out(value::WordCountForBits(width), 0);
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
    std::vector<std::uint64_t> out(value::WordCountForBits(width), 0);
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

template <class Finish>
void ConstraintTerms::Walk(
    std::span<const TermId> roots, bool through_positions,
    const Finish& finish) {
  ++walk_;
  std::vector<TermId> open;
  std::vector<TermId> read;
  for (const TermId root : roots) {
    open.push_back(root);
    while (!open.empty()) {
      const TermId id = open.back();
      if (finished_by_[id.at] == walk_) {
        open.pop_back();
        continue;
      }
      read.clear();
      if (through_positions ||
          !std::holds_alternative<HoldsPositionTerm>(list_[id].term)) {
        VisitOperands(list_[id].term, [&](TermId operand) {
          if (finished_by_[operand.at] != walk_) {
            read.push_back(operand);
          }
        });
      }
      if (read.empty()) {
        open.pop_back();
        finished_by_[id.at] = walk_;
        finish(id);
      } else {
        open.insert(open.end(), read.rbegin(), read.rend());
      }
    }
  }
}

auto ConstraintTerms::LeavesMet(
    std::span<const TermId> roots, bool through_positions)
    -> std::vector<LeafId> {
  std::vector<LeafId> leaves;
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

auto ConstraintTerms::Restated(const WideTerm& term) -> TermId {
  const auto made = [&](TermId id) { return made_of_[id.at]; };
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
          }},
      term.term);
}

void ConstraintTerms::Substitute(
    std::span<TermId* const> terms, const LeafTerms& by) {
  std::vector<TermId> roots;
  roots.reserve(terms.size());
  for (const TermId* term : terms) {
    roots.push_back(*term);
  }
  Walk(roots, true, [&](TermId id) {
    const WideTerm wide = list_[id];
    if (const auto* leaf = std::get_if<LeafTerm>(&wide.term)) {
      const auto it = by.find(leaf->leaf);
      made_of_[id.at] = it == by.end() ? id : it->second;
      return;
    }
    bool same = true;
    VisitOperands(wide.term, [&](TermId operand) {
      same = same && made_of_[operand.at] == operand;
    });
    made_of_[id.at] = same ? id : Restated(wide);
  });
  for (TermId* term : terms) {
    *term = made_of_[term->at];
  }
}

auto ConstraintTerms::Numbered(std::span<const TermId> roots) -> NumberedTerms {
  NumberedTerms numbered;
  std::uint32_t leaves = 0;
  const auto made = [&](TermId id) { return made_of_[id.at]; };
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
            }},
        wide.term);
    made_of_[id.at] = numbered.list.Add({.term = term, .width = wide.width});
  });
  numbered.roots.reserve(roots.size());
  for (const TermId root : roots) {
    numbered.roots.push_back(made(root));
  }
  return numbered;
}

}  // namespace lyra::runtime
