#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <unordered_map>
#include <variant>
#include <vector>

namespace lyra::runtime {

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
using Term = std::variant<
    ConstantTerm, LeafTerm, UnaryTerm, BinaryTerm, SelectTerm, SliceTerm,
    HoldsPositionTerm>;

struct WideTerm {
  Term term;
  std::uint32_t width = 0;

  auto operator==(const WideTerm&) const -> bool = default;
};

// Terms, each after those it reads, and the words of the constants among them,
// the least significant word of each first.
struct TermList {
  std::vector<WideTerm> terms;
  std::vector<std::uint64_t> words;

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

  auto operator==(const TermList&) const -> bool = default;
};

// Terms numbered by themselves alone: each term as the walks from `roots` in
// turn finish it, and each value nothing holds by when they first meet it. Two
// problems that ask the same thing the same way are equal so, whatever else
// each of them states.
struct NumberedTerms {
  TermList list;
  std::vector<TermId> roots;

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
// so a part of a value reads only what lies there.
class ConstraintTerms {
 public:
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

  [[nodiscard]] auto WidthOf(TermId id) const -> std::uint32_t {
    return list_[id].width;
  }
  [[nodiscard]] auto ConstantOf(TermId id) const
      -> std::optional<std::span<const std::uint64_t>> {
    return list_.ConstantOf(id);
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

  // Restates each term `terms` points at with every value `by` names replaced,
  // whatever that leaves constant being one. It costs the terms they read.
  void Substitute(std::span<TermId* const> terms, const LeafTerms& by);

  [[nodiscard]] auto Numbered(std::span<const TermId> roots) -> NumberedTerms;

 private:
  // The one term equal to `term`, added where there is none yet.
  [[nodiscard]] auto Intern(const WideTerm& term) -> TermId;
  // The term of hash `hash` that `same` tells is the one asked for, if any.
  template <class Same>
  [[nodiscard]] auto Find(std::size_t hash, const Same& same) const
      -> std::optional<TermId>;
  auto Add(std::size_t hash, const WideTerm& term) -> TermId;
  void Place(std::size_t hash, std::uint32_t entry);
  // The operation `term`, some operand of which the walk under way replaced,
  // over what it made of each.
  [[nodiscard]] auto Restated(const WideTerm& term) -> TermId;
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
  std::vector<std::size_t> hashes_;
  // The walk each term was last finished by, and what that walk made of it, so
  // that a walk costs the terms it visits.
  std::uint32_t walk_ = 0;
  std::vector<std::uint32_t> finished_by_;
  std::vector<TermId> made_of_;
};

}  // namespace lyra::runtime
