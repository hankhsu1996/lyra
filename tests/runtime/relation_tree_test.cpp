#include "lyra/runtime/relation_tree.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <gtest/gtest.h>
#include <map>
#include <string>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/ways_by_number.hpp"
#include "tests/framework/chi_squared.hpp"

namespace {

using lyra::runtime::BinaryOperator;
using lyra::runtime::Component;
using lyra::runtime::ConstraintTerms;
using lyra::runtime::CountingBudget;
using lyra::runtime::DrawRng;
using lyra::runtime::Holds;
using lyra::runtime::LeafId;
using lyra::runtime::Natural;
using lyra::runtime::RandomSeed;
using lyra::runtime::RelationTree;
using lyra::runtime::TermFacts;
using lyra::runtime::TermId;
using lyra::runtime::ValueRange;
using lyra::runtime::ValueSet;
using lyra::test::Cell;
using lyra::test::ChiSquaredDeviate;

using List = std::vector<std::uint64_t>;

// What ties some values, the first of which is given.
struct Tied {
  std::vector<std::uint32_t> widths;
  std::function<std::vector<TermId>(ConstraintTerms&)> state;
  std::function<bool(const List&)> holds;
  // Whether the one given is read as signed.
  bool is_signed = false;
};

// The integer the bits `number` of a value are, read as `is_signed` says.
auto IntegerOf(std::uint64_t number, std::uint32_t width, bool is_signed)
    -> std::int64_t {
  const auto integer = static_cast<std::int64_t>(number);
  const std::int64_t count = std::int64_t{1} << width;
  return is_signed && integer >= count / 2 ? integer - count : integer;
}

// A value given leads to others by a relation of each kind a tree reads: one
// over the two alone, one that asks of it or of the other only whether it is
// among some numbers, a product, and a chain past the first of them.
auto TiedByHow() -> std::map<std::string, Tied> {
  const auto wide = [](ConstraintTerms& terms, TermId of) {
    return terms.ZeroExtend(of, 16);
  };
  const auto at_most = [](ConstraintTerms& terms, TermId low, TermId high) {
    return terms.Not(terms.Binary(BinaryOperator::kLess, high, low));
  };
  return {
      {"no less",
       {.widths = {5, 5},
        .state =
            [=](ConstraintTerms& terms) {
              return std::vector{at_most(
                  terms, terms.TermOf(LeafId{0}), terms.TermOf(LeafId{1}))};
            },
        .holds = [](const List& of) { return of[0] <= of[1]; }}},
      {"no less, below zero too",
       {.widths = {5, 5},
        .state =
            [](ConstraintTerms& terms) {
              return std::vector{terms.Not(terms.Binary(
                  BinaryOperator::kLessSigned, terms.TermOf(LeafId{1}),
                  terms.TermOf(LeafId{0})))};
            },
        .holds =
            [](const List& of) {
              return IntegerOf(of[0], 5, true) <= IntegerOf(of[1], 5, true);
            },
        .is_signed = true}},
      {"small where a bit says so",
       {.widths = {5, 1},
        .state =
            [](ConstraintTerms& terms) {
              return std::vector{terms.Or(
                  terms.Equal(terms.TermOf(LeafId{1}), terms.Number(0, 1)),
                  terms.Binary(
                      BinaryOperator::kLess, terms.TermOf(LeafId{0}),
                      terms.Number(9, 5)))};
            },
        .holds = [](const List& of) { return of[1] == 0 || of[0] < 9; }}},
      {"a product",
       {.widths = {5, 5},
        .state =
            [=](ConstraintTerms& terms) {
              return std::vector{at_most(
                  terms,
                  terms.Binary(
                      BinaryOperator::kMultiply,
                      wide(terms, terms.TermOf(LeafId{0})),
                      wide(terms, terms.TermOf(LeafId{1}))),
                  terms.Number(60, 16))};
            },
        .holds = [](const List& of) { return of[0] * of[1] <= 60; }}},
      {"a chain and a bit",
       {.widths = {5, 4, 4, 1},
        .state =
            [=](ConstraintTerms& terms) {
              return std::vector{
                  at_most(
                      terms, wide(terms, terms.TermOf(LeafId{0})),
                      wide(terms, terms.TermOf(LeafId{1}))),
                  at_most(
                      terms, terms.TermOf(LeafId{2}), terms.TermOf(LeafId{1})),
                  terms.Or(
                      terms.Equal(terms.TermOf(LeafId{3}), terms.Number(0, 1)),
                      terms.IsAmong(
                          terms.TermOf(LeafId{0}),
                          ValueSet::Of(ValueRange{.low = 3, .high = 11})))};
            },
        .holds =
            [](const List& of) {
              return of[0] <= of[1] && of[2] <= of[1] &&
                     (of[3] == 0 || (3 <= of[0] && of[0] <= 11));
            }}},
  };
}

// The lists that hold with `given` first.
auto ListsPast(const Tied& tied, std::uint64_t given) -> std::vector<List> {
  std::vector<List> out;
  List list(tied.widths.size(), 0);
  list.front() = given;
  const auto go = [&](const auto& self, std::size_t at) -> void {
    if (at == list.size()) {
      if (tied.holds(list)) {
        out.push_back(list);
      }
      return;
    }
    for (std::uint64_t i = 0; i < std::uint64_t{1} << tied.widths[at]; ++i) {
      list[at] = i;
      self(self, at + 1);
    }
  };
  go(go, 1);
  return out;
}

// What hangs from a value drawn elsewhere has as many ways at each number of it
// as solutions have that number, never more than what is said of a range it
// lies in, and each of them is drawn as often as any other.
TEST(RelationTreeTest, WhatHangsFromAValueIsCountedAndDrawnByItsNumber) {
  constexpr std::size_t kRoomy = std::size_t{1} << 24U;
  constexpr double kDrawsOfEach = 60;
  for (const auto& [name, tied] : TiedByHow()) {
    SCOPED_TRACE(name);
    ConstraintTerms terms;
    TermFacts facts(terms);
    Component component;
    for (const std::uint32_t width : tied.widths) {
      component.leaves.push_back(terms.Leaf(width));
      component.domains.push_back(ValueSet::All(width));
    }
    component.relations = tied.state(terms);
    CountingBudget budget{.kept = kRoomy, .read = kRoomy};
    const auto tree = RelationTree::PastValue(
        terms, facts, component, 0, tied.is_signed, budget);
    ASSERT_TRUE(tree.has_value());
    const auto integer_of = [&](std::uint64_t given) {
      return IntegerOf(given, tied.widths.front(), tied.is_signed);
    };
    // By the integer given.
    std::map<std::int64_t, std::size_t> ways;
    for (std::uint64_t given = 0;
         given < std::uint64_t{1} << tied.widths.front(); ++given) {
      const std::int64_t integer = integer_of(given);
      const std::size_t count = ListsPast(tied, given).size();
      ways[integer] = count;
      if (Holds(tree->GivenNumbers(), integer)) {
        EXPECT_EQ(tree->WaysPast(integer), Natural{count}) << integer;
      } else {
        EXPECT_EQ(count, 0U) << integer;
      }
    }
    for (auto low = ways.begin(); low != ways.end(); ++low) {
      std::size_t most = 0;
      for (auto high = low; high != ways.end(); ++high) {
        most = std::max(most, high->second);
        EXPECT_FALSE(
            tree->MostWaysPast({.low = low->first, .high = high->first}) <
            Natural{most})
            << low->first << " to " << high->first;
      }
    }
    DrawRng rng{RandomSeed{11}};
    std::vector<Cell> cells;
    for (const std::uint64_t given : {0U, 5U, 27U}) {
      std::map<List, Cell> seen;
      for (const List& list : ListsPast(tied, given)) {
        seen[list].expected = kDrawsOfEach;
      }
      const auto draws = static_cast<std::size_t>(kDrawsOfEach) * seen.size();
      for (std::size_t i = 0; i < draws; ++i) {
        std::vector<std::pair<LeafId, std::uint64_t>> drawn;
        tree->DrawPast(integer_of(given), rng, drawn);
        ASSERT_EQ(drawn.size() + 1, component.leaves.size());
        List list(component.leaves.size(), given);
        for (const auto& [leaf, number] : drawn) {
          list[component.PlaceOf(leaf)] = number;
        }
        const auto found = seen.find(list);
        ASSERT_NE(found, seen.end());
        found->second.seen += 1;
      }
      for (const auto& [list, cell] : seen) {
        cells.push_back(cell);
      }
    }
    EXPECT_LT(ChiSquaredDeviate(cells), 5);
  }
}

}  // namespace
