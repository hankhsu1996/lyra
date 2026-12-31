#pragma once

#include <cstddef>
#include <cstdint>
#include <map>
#include <optional>
#include <unordered_map>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

// A single bit of a relation that reads one value and no other.
struct ConditionOnOne {
  TermId condition;
  LeafId leaf;
};

// Two values a relation compares for equality, the lesser first.
struct ComparedPair {
  TermId comparison;
  LeafId a;
  LeafId b;
};

// A number a relation compares a value with, for equality.
struct NamedNumber {
  LeafId leaf;
  std::uint64_t number = 0;
};

// What a relation asks of the values it reads, taken apart as far as renaming
// the numbers they may be needs: told from any other relation but for the
// numbers it names, two relations of one form ask the same of numbers standing
// in the same places.
struct RelationShape {
  // In increasing order.
  std::vector<LeafId> leaves;
  // The widest parts of it that are conditions on one value.
  std::vector<ConditionOnOne> on_one;
  std::vector<ComparedPair> pairs;
  // The values each part of it that says so says all differ, in increasing
  // order.
  std::vector<std::vector<LeafId>> all_different;
  // The same for relations equal but for `numbers`.
  std::uint32_t form = 0;
  std::vector<NamedNumber> numbers;
  // Of `on_one`, those whose numbers `form` tells apart.
  std::vector<ConditionOnOne> kept_whole;
  // The values it reads in any other way, some perhaps more than once.
  std::vector<LeafId> read_otherwise;
};

// What is asked again and again of the terms of one pool, each answer worked
// out once: which values a term reads, and which numbers make a condition on
// one of them true. Values are at most a word wide.
class TermFacts {
 public:
  explicit TermFacts(ConstraintTerms& terms) : terms_(&terms) {
  }
  // What `other` worked out of the terms `terms` was copied from.
  TermFacts(TermFacts other, ConstraintTerms& terms)
      : TermFacts(std::move(other)) {
    terms_ = &terms;
  }

  // About how many bytes what was worked out takes.
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

  // The one value `term` reads, or none where it reads none or several.
  [[nodiscard]] auto OnlyLeafOf(TermId term) -> std::optional<LeafId>;
  [[nodiscard]] auto ShapeOf(TermId relation) -> const RelationShape&;
  // Whether the one pair `relation` compares differs, and nothing more.
  [[nodiscard]] auto OnlySaysTwoDiffer(TermId relation) -> bool;
  // The values `relation` says all differ, in increasing order, or none where
  // it is not that alone.
  [[nodiscard]] auto OnlySaysAllDiffer(TermId relation)
      -> const std::vector<LeafId>*;

  // The numbers its only value may be for the single bit `condition` to be
  // true, or none where its text does not tell without trying them.
  [[nodiscard]] auto NumbersWhere(TermId condition)
      -> const std::optional<ValueSet>&;
  // Those of `among`, each of them tried.
  [[nodiscard]] auto NumbersTried(
      TermId condition, LeafId leaf, const ValueSet& among) -> ValueSet;

 private:
  // How many values a term reads, and which where it is one.
  struct Reads {
    enum class HowMany : std::uint8_t { kNone, kOne, kSeveral };
    HowMany how_many = HowMany::kNone;
    LeafId leaf;
  };

  class ShapeReader;

  [[nodiscard]] auto ReadsOf(TermId term) -> Reads;
  // The numbers of the only value `term` reads for which `term` is one of
  // `wanted`.
  [[nodiscard]] auto NumbersGiving(TermId term, const ValueSet& wanted) const
      -> std::optional<ValueSet>;
  [[nodiscard]] auto NumbersHolding(TermId condition) const
      -> std::optional<ValueSet>;
  [[nodiscard]] auto NumbersComparing(const BinaryTerm& compared) const
      -> std::optional<ValueSet>;
  // The union of what makes each part of a run of ORs true, or false where the
  // run is of ANDs.
  [[nodiscard]] auto NumbersOfAny(TermId run, BinaryOperator op) const
      -> std::optional<ValueSet>;
  // The same as `NumbersGiving` of a run of selects, each the else of the one
  // before it, as a table read at a chosen position is.
  [[nodiscard]] auto NumbersChoosing(TermId run, const ValueSet& wanted) const
      -> std::optional<ValueSet>;
  // The width of the only value `term` reads.
  [[nodiscard]] auto LeafWidthOf(TermId term) const -> std::uint32_t;

  // The numbers a condition was tried with, and those that made it true.
  struct Tried {
    ValueSet all;
    ValueSet holding;
  };

  // What `condition` was tried with, one for all that say the same of the one
  // value each reads, as of the elements of an array.
  [[nodiscard]] auto TriedOf(TermId condition) -> Tried&;

  ConstraintTerms* terms_;
  // By term.
  std::vector<Reads> reads_;
  std::unordered_map<std::uint32_t, std::optional<ValueSet>> holds_;
  std::vector<Tried> tried_;
  // The place in `tried_` of each condition, by term and by what it says.
  std::unordered_map<std::uint32_t, std::size_t> tried_of_term_;
  std::unordered_map<NumberedTerms, std::size_t, NumberedTerms::Hash>
      tried_of_text_;
  std::unordered_map<std::uint32_t, RelationShape> shapes_;
  std::map<std::vector<std::uint64_t>, std::uint32_t> forms_;
};

}  // namespace lyra::runtime
