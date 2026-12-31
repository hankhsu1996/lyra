#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <unordered_map>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

// The words of a value, the least significant first, clear above its width.
using TermValue = std::vector<std::uint64_t>;

// A term of a list of terms, by its place in the list.
struct TermId {
  std::uint32_t at = 0;

  auto operator==(const TermId&) const -> bool = default;
};

// A value nothing holds yet, by the order such values are made.
struct LeafId {
  std::uint32_t at = 0;

  auto operator<=>(const LeafId&) const = default;

  struct Hash {
    auto operator()(LeafId leaf) const -> std::size_t {
      return std::hash<std::uint32_t>{}(leaf.at);
    }
  };
};

enum class UnaryOperator : std::uint8_t {
  kNegate,
  kNot,
  // One bit: whether any bit of the operand is set.
  kAnyBit,
  kSignExtend,
};

enum class BinaryOperator : std::uint8_t {
  kAdd,
  kSubtract,
  kMultiply,
  kDivide,
  kDivideSigned,
  kRemainder,
  kRemainderSigned,
  kAnd,
  kOr,
  kXor,
  // The second operand, of any width, says how far.
  kShiftLeft,
  kShiftRight,
  kShiftRightSigned,
  kEqual,
  kLess,
  kLessSigned,
  // Over single bits, one of which may decide the operation whatever the other
  // is (LRM 18.5.12, Figure 18-3).
  kLogicalAnd,
  kLogicalOr,
  // The first operand's bits above the second's (LRM 11.4.12).
  kConcatenate,
};

// What a term is. A constant's words start at `words` in its list's.
struct ConstantTerm {
  std::uint32_t words = 0;

  auto operator==(const ConstantTerm&) const -> bool = default;
};
struct LeafTerm {
  LeafId leaf;

  auto operator==(const LeafTerm&) const -> bool = default;
};
struct UnaryTerm {
  UnaryOperator op;
  TermId a;

  auto operator==(const UnaryTerm&) const -> bool = default;
};
struct BinaryTerm {
  BinaryOperator op;
  TermId a;
  TermId b;

  auto operator==(const BinaryTerm&) const -> bool = default;
};
struct SelectTerm {
  TermId condition;
  TermId then_term;
  TermId else_term;

  auto operator==(const SelectTerm&) const -> bool = default;
};
// The bits of a term from bit `first` up.
struct SliceTerm {
  TermId of;
  std::uint32_t first = 0;

  auto operator==(const SliceTerm&) const -> bool = default;
};
// One bit: whether an array of `size` elements holds the position `position`.
// It is no comparison the text of a constraint makes, so a constraint reading
// an element is told from one naming the array's size (LRM 18.4).
struct HoldsPositionTerm {
  TermId size;
  std::uint32_t position = 0;

  auto operator==(const HoldsPositionTerm&) const -> bool = default;
};
// One bit: whether a term of at most a word is one of some numbers, read as
// unsigned. They are `ranges` ranges, in increasing order and none touching the
// next, the least and the greatest of each in turn from `words` on in the
// list's words.
struct AmongTerm {
  TermId of;
  std::uint32_t words = 0;
  std::uint32_t ranges = 0;

  auto operator==(const AmongTerm&) const -> bool = default;
};
// One bit: whether no two of some terms, all of one width, are the same number
// (as SMT-LIB's `distinct` is one relation over any number of terms). They are
// `count` of the list's operands from `operands` on.
struct AllDifferentTerm {
  std::uint32_t operands = 0;
  std::uint32_t count = 0;

  auto operator==(const AllDifferentTerm&) const -> bool = default;
};
using Term = std::variant<
    ConstantTerm, LeafTerm, UnaryTerm, BinaryTerm, SelectTerm, SliceTerm,
    HoldsPositionTerm, AmongTerm, AllDifferentTerm>;

struct WideTerm {
  Term term;
  std::uint32_t width = 0;

  auto operator==(const WideTerm&) const -> bool = default;
};

// Terms, each after those it reads, the words of the numbers they name, the
// least significant word of each first, and the terms read by those that read
// any number of them.
struct TermList {
  std::vector<WideTerm> terms;
  std::vector<std::uint64_t> words;
  std::vector<TermId> operands;

  [[nodiscard]] auto operator[](TermId id) const -> const WideTerm& {
    return terms[id.at];
  }
  auto Add(const WideTerm& term) -> TermId;
  // The words of the constant `term`, one of these, or none where it is no
  // constant.
  [[nodiscard]] auto ConstantOf(const WideTerm& term) const
      -> std::optional<std::span<const std::uint64_t>>;
  [[nodiscard]] auto ConstantOf(TermId id) const
      -> std::optional<std::span<const std::uint64_t>> {
    return ConstantOf(terms[id.at]);
  }
  // The least and the greatest number of each range of `term`, one of these.
  [[nodiscard]] auto RangeWordsOf(const AmongTerm& term) const
      -> std::span<const std::uint64_t> {
    return std::span(words).subspan(term.words, 2 * std::size_t{term.ranges});
  }
  // The terms `term`, one of these, says all differ.
  [[nodiscard]] auto OperandsOf(const AllDifferentTerm& term) const
      -> std::span<const TermId> {
    return std::span(operands).subspan(term.operands, term.count);
  }
  // Calls `visit` on each term `term`, one of these, reads, in the order it
  // names them.
  template <class Visit>
  void VisitOperands(const Term& term, const Visit& visit) const {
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
            [&](const HoldsPositionTerm& of) { visit(of.size); },
            [&](const AmongTerm& of) { visit(of.of); },
            [&](const AllDifferentTerm& of) {
              for (const TermId operand : OperandsOf(of)) {
                visit(operand);
              }
            }},
        term);
  }

  auto operator==(const TermList&) const -> bool = default;
};

// Terms numbered by themselves alone: each term as the walks from `roots` in
// turn finish it, and each value nothing holds by when they first meet it. Two
// problems that ask the same thing the same way are equal so, whatever else
// each of them states.
struct NumberedTerms {
  TermList list;
  std::vector<TermId> roots;

  // About how many bytes it holds beside itself.
  [[nodiscard]] auto HeldBytes() const -> std::size_t {
    return (list.terms.size() * sizeof(WideTerm)) +
           (list.words.size() * sizeof(std::uint64_t)) +
           ((list.operands.size() + roots.size()) * sizeof(TermId));
  }

  auto operator==(const NumberedTerms&) const -> bool = default;

  struct Hash {
    auto operator()(const NumberedTerms& numbered) const -> std::size_t;
  };
};

// What each value nothing holds is replaced by.
using LeafTerms = std::unordered_map<LeafId, TermId, LeafId::Hash>;

// What the constraints of one call state: operations over whole two-state
// values (LRM 18.3), the same operation over the same operands made once (as a
// bit-vector solver keeps its terms; Niemetz and Preiner, CAV 2023).
//
// A term is a constant exactly where the standard has a value before anything
// is chosen: every operand of it is one, or one that is decides it
// (LRM 11.4.11, 18.5.12). Nothing else is worked out, `x & 0` least of all,
// since whether a guard reads a random variable is a question about its text
// (LRM 18.5.12). Bits picked out of a concatenation are bits of what it joins,
// and those of a bitwise operation are the operation of the bits there, so a
// part of a value reads only what lies there.
class ConstraintTerms {
 public:
  ConstraintTerms() = default;
  // The terms of `list` under the ids they have there: terms numbered by
  // themselves alone, no two of them equal.
  explicit ConstraintTerms(TermList list);

  // A value of `width` bits that nothing holds yet.
  [[nodiscard]] auto Leaf(std::uint32_t width) -> LeafId;
  [[nodiscard]] auto TermOf(LeafId leaf) const -> TermId {
    return leaves_[leaf.at];
  }
  // The number whose words these are, clear above `width`.
  [[nodiscard]] auto Constant(
      std::span<const std::uint64_t> words, std::uint32_t width) -> TermId;
  [[nodiscard]] auto Number(std::uint64_t value, std::uint32_t width) -> TermId;
  [[nodiscard]] auto Bool(bool value) -> TermId {
    return Number(value ? 1 : 0, 1);
  }

  [[nodiscard]] auto Negate(TermId a) -> TermId;
  [[nodiscard]] auto Not(TermId a) -> TermId;
  // One bit: whether `a` is not zero.
  [[nodiscard]] auto AnyBit(TermId a) -> TermId;
  [[nodiscard]] auto SignExtend(TermId a, std::uint32_t width) -> TermId;
  [[nodiscard]] auto ZeroExtend(TermId a, std::uint32_t width) -> TermId;
  // Over operands of one width, but for how far a shift goes and what a
  // concatenation joins. As wide as the first of them, but for a comparison,
  // which is one bit, and a concatenation, which is as wide as both together.
  [[nodiscard]] auto Binary(BinaryOperator op, TermId a, TermId b) -> TermId;
  [[nodiscard]] auto Equal(TermId a, TermId b) -> TermId {
    return Binary(BinaryOperator::kEqual, a, b);
  }
  [[nodiscard]] auto And(TermId a, TermId b) -> TermId {
    return Binary(BinaryOperator::kLogicalAnd, a, b);
  }
  [[nodiscard]] auto Or(TermId a, TermId b) -> TermId {
    return Binary(BinaryOperator::kLogicalOr, a, b);
  }
  [[nodiscard]] auto Concatenate(TermId high, TermId low) -> TermId {
    return Binary(BinaryOperator::kConcatenate, high, low);
  }
  // `parts` side by side, the first the least significant.
  [[nodiscard]] auto Join(std::span<const TermId> parts) -> TermId;
  [[nodiscard]] auto Select(
      TermId condition, TermId then_term, TermId else_term) -> TermId;
  // `width` bits of `of` from bit `first` up, all of which it has.
  [[nodiscard]] auto Slice(TermId of, std::uint32_t first, std::uint32_t width)
      -> TermId;
  [[nodiscard]] auto HoldsPosition(TermId size, std::uint32_t position)
      -> TermId;
  // Whether `of`, at most a word wide, is one of `numbers`: a comparison where
  // that is one number.
  [[nodiscard]] auto IsAmong(TermId of, const ValueSet& numbers) -> TermId;
  // Whether no two of `of`, all of one width, are the same number: the
  // complement of a comparison where they are two, and true where they are
  // fewer.
  [[nodiscard]] auto AllDifferent(std::span<const TermId> of) -> TermId;
  // `condition` with every run of ORs in it that compares a value with several
  // numbers asking once whether the value is one of them (as LLVM gathers such
  // a run into the cases of one switch, SimplifyCFG's
  // ConstantComparesGatherer).
  [[nodiscard]] auto ComparisonsGathered(TermId condition) -> TermId;

  // The term `id` names, until another is made.
  [[nodiscard]] auto operator[](TermId id) const -> const Term& {
    return list_[id].term;
  }
  // How many terms have been made.
  [[nodiscard]] auto Size() const -> std::size_t {
    return list_.terms.size();
  }
  // About how many bytes it holds beside itself.
  [[nodiscard]] auto HeldBytes() const -> std::size_t {
    return (list_.terms.size() * (sizeof(WideTerm) + sizeof(TermRecord))) +
           (list_.words.size() * sizeof(std::uint64_t)) +
           ((list_.operands.size() + leaves_.size()) * sizeof(TermId)) +
           (table_.size() * sizeof(std::uint32_t));
  }
  // How many terms every reading of what others read has visited so far: what
  // restating them has cost, the same on every run.
  [[nodiscard]] auto Visited() const -> std::size_t {
    return visited_;
  }
  [[nodiscard]] auto WidthOf(TermId id) const -> std::uint32_t {
    return list_[id].width;
  }
  [[nodiscard]] auto ConstantOf(TermId id) const
      -> std::optional<std::span<const std::uint64_t>> {
    return list_.ConstantOf(id);
  }
  // The numbers `term`, one of these, asks about.
  [[nodiscard]] auto NumbersOf(const AmongTerm& term) const -> ValueSet;
  // The terms `term`, one of these, says all differ, until another is made.
  [[nodiscard]] auto OperandsOf(const AllDifferentTerm& term) const
      -> std::span<const TermId> {
    return list_.OperandsOf(term);
  }
  // Calls `visit`, which makes no term, on each term `id` reads, in the order
  // it names them.
  template <class Visit>
  void VisitOperands(TermId id, const Visit& visit) const {
    list_.VisitOperands(list_[id].term, visit);
  }
  // Whether the single bit `id` is a constant of the truth `truth`.
  [[nodiscard]] auto IsHeld(TermId id, bool truth) const -> bool;

  // The values nothing holds that `roots` read, each once, in increasing order.
  [[nodiscard]] auto LeavesRead(std::span<const TermId> roots)
      -> std::vector<LeafId>;
  // Those the text of `roots` names: a size read only for whether it holds a
  // position is none of them.
  [[nodiscard]] auto LeavesNamed(std::span<const TermId> roots)
      -> std::vector<LeafId>;

  // Each value nothing holds that `roots` read, in increasing order, with the
  // positions, in increasing order, where a run of its bits read by itself
  // begins or ends. A value some operation reads whole has none; a root that
  // only joins it to others does not read it whole.
  struct LeafEdges {
    LeafId leaf;
    std::vector<std::uint32_t> edges;
  };
  [[nodiscard]] auto EdgesRead(std::span<const TermId> roots)
      -> std::vector<LeafEdges>;

  // Restates each term `terms` points at with every value `by` names replaced,
  // whatever that leaves constant being one. It costs the terms they read.
  void Substitute(std::span<TermId* const> terms, const LeafTerms& by);
  // Restates each of `roots` from the terms it reads up: `by` is handed each
  // term as it was and as what became of its operands makes it, and answers
  // what stands for it, which it may make but not by a walk of its own.
  [[nodiscard]] auto Rewritten(
      std::span<const TermId> roots,
      const std::function<TermId(TermId was, TermId restated)>& by)
      -> std::vector<TermId>;

  [[nodiscard]] auto Numbered(std::span<const TermId> roots) -> NumberedTerms;

 private:
  // A value of at most a word and the numbers a condition asks whether it is
  // one of.
  struct ComparedNumbers {
    TermId value;
    ValueSet numbers;
  };
  // What `condition` asks of a value, where that is all it does.
  [[nodiscard]] auto NumbersCompared(TermId condition) const
      -> std::optional<ComparedNumbers>;
  // The same as for one condition, `gathered` being what became of each one
  // already asked about.
  [[nodiscard]] auto ComparisonsGathered(
      TermId condition, std::unordered_map<std::uint32_t, TermId>& gathered)
      -> TermId;
  // The same of `run`, the conditions `op`, one of the logical operators,
  // joins.
  [[nodiscard]] auto RunGathered(
      TermId run, BinaryOperator op,
      std::unordered_map<std::uint32_t, TermId>& gathered) -> TermId;

  // Clear words to work out a constant of `width` bits in, until the next is.
  [[nodiscard]] auto ResultOf(std::uint32_t width) -> std::span<std::uint64_t>;
  // The one term equal to `term`, added where there is none yet.
  [[nodiscard]] auto Intern(const WideTerm& term) -> TermId;
  // The term of hash `hash` that `same` tells is the one asked for, if any.
  template <class Same>
  [[nodiscard]] auto Find(std::size_t hash, const Same& same) const
      -> std::optional<TermId>;
  auto Add(std::size_t hash, const WideTerm& term) -> TermId;
  // Enters `id`, the last of the list, in the table by its hash.
  void Enter(std::size_t hash, TermId id);
  void Place(std::size_t hash, std::uint32_t entry);
  // The operation `term`, some operand of which the walk under way replaced,
  // over what it made of each.
  [[nodiscard]] auto Restated(const WideTerm& term) -> TermId;
  // Walks from `roots`, what the walk makes of each term being what `by`
  // answers of the term and its restatement.
  template <class By>
  void Restate(std::span<const TermId> roots, const By& by);
  // The values nothing holds that a walk from `roots` meets, each once, in
  // increasing order.
  [[nodiscard]] auto LeavesMet(
      std::span<const TermId> roots, bool through_positions)
      -> std::vector<LeafId>;
  // Calls `finish` on each term `roots` read, itself among them, after those it
  // reads; past a term answering whether an array holds a position only where
  // `through_positions` is set.
  template <class Finish>
  void Walk(
      std::span<const TermId> roots, bool through_positions,
      const Finish& finish);

  TermList list_;
  std::vector<TermId> leaves_;
  // The terms by their hash, each one more than its place in the list, and 0
  // where there is none; the next free place is taken where one is in use.
  std::vector<std::uint32_t> table_;
  // What is kept of each term beside the list: its hash, and the walk it was
  // last finished by with what that walk made of it, so that a walk costs the
  // terms it visits.
  struct TermRecord {
    std::size_t hash = 0;
    std::uint32_t finished_by = 0;
    TermId made;
  };
  std::vector<TermRecord> records_;
  std::uint32_t walk_ = 0;
  std::size_t visited_ = 0;
  // Storage kept between uses, since a call walks its terms and works out
  // constants many times over: the terms a walk has still to finish, and the
  // words of the constant being worked out.
  std::vector<TermId> open_;
  std::vector<std::uint64_t> result_;
};

}  // namespace lyra::runtime
