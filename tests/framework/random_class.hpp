#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

namespace lyra::test {

// A set of a class's variables, bit `v` standing for variable `v`.
using VariableSet = std::uint32_t;

// A random variable of a class: a packed vector of bits (LRM 18.4).
struct RandomVariable {
  int width = 1;
  bool is_signed = false;
  // Declared `randc` (LRM 18.4.2) rather than `rand`.
  bool cyclic = false;
};

// The random dynamic array a class may hold, of at most two elements.
struct RandomArray {
  int width = 1;
  bool is_signed = false;
};

// An expression a constraint asks to hold, written so that the same text reads
// as a constraint and as a statement. `loop` is what ranges it over an array,
// or nothing where it is asked once.
struct Condition {
  std::string loop;
  std::string expression;
  // The variables the text names.
  VariableSet reads = 0;
  // The text calls a function the class's own module declares.
  bool calls = false;
  // Which bit of what the class's code answers says whether it holds.
  int index = 0;
};

// One item of a distribution (LRM 18.5.3): a value or a range of them, and a
// weight each value has (`:=`) or all of them share (`:/`): a number, or, where
// `weighed_by` names a variable, the bits that variable holds read as unsigned.
struct WeightedRange {
  int low = 0;
  int high = 0;
  int weight = 0;
  std::optional<int> weighed_by = std::nullopt;
  bool per_value = false;
};
struct Distribution {
  int subject = 0;
  std::vector<WeightedRange> items;
  // The weight of `default`, which every value no item names shares; none
  // where the distribution has no such item.
  int default_weight = 0;
};

// The variables, all of one type, differ from each other (LRM 18.5.4).
struct AllDifferent {
  std::vector<int> variables;
};

// One variable is solved before another (LRM 18.5.9).
struct SolvedBefore {
  int first = 0;
  int after = 0;
};

// Every soft constraint stated before it whose own text names a variable is
// dropped (LRM 18.5.13.2).
struct DisableSoft {
  int variable = 0;
};

// What makes a constraint be asked for: that a condition holds, or, in the
// `else` of one, that it does not (LRM 18.5.5, 18.5.6).
struct Guard {
  Condition condition;
  bool negated = false;
};

struct Constraint {
  std::variant<Condition, Distribution, AllDifferent, SolvedBefore, DisableSoft>
      body;
  bool soft = false;
  std::optional<Guard> guard = std::nullopt;
};

// The variables a later `disable soft` drops the constraint by naming: those
// its own text names, its guard's aside, where it is soft, and none where it is
// not (LRM 18.5.13.2).
auto NamedBySoft(const Constraint& constraint) -> VariableSet;

// A class whose every answer can be listed: variables of a few bits, and
// constraints over them, a soft one ranking above those before it (LRM
// 18.5.13.1).
struct RandomClass {
  std::vector<RandomVariable> variables;
  std::optional<RandomArray> array;
  std::vector<Constraint> constraints;
};

// The class `number` stands for, the same one wherever and whenever it is
// asked for.
auto RandomClassOf(std::uint64_t number) -> RandomClass;

// Every class that asks for one thing less than `drawn` does: a constraint, a
// guard, a weight that a variable holds, or that a variable is cyclic.
auto Reductions(const RandomClass& drawn) -> std::vector<RandomClass>;

// How many bits hold one assignment of everything the class draws.
auto AssignmentBits(const RandomClass& drawn) -> int;

// What variable `v` holds in an assignment, as SystemVerilog reads it.
auto ValueIn(const RandomClass& drawn, std::uint32_t assignment, std::size_t v)
    -> int;

// The kinds of constraint the class has, in words, which classes that fail for
// one reason have in common.
auto KindsOf(const RandomClass& drawn) -> std::string;

// The class as SystemVerilog, called `name`.
auto TextOf(const RandomClass& drawn, std::string_view name) -> std::string;

// The same class made to be checked: it extends `Drawn`, whose methods it
// gives. `put` sets everything it draws from one assignment, `now` answers the
// assignment it holds, and `holds` answers, by running each condition as
// ordinary code, which of them hold. Only an assignment the class can hold is
// what `now` answers once `put` has set it.
auto CheckedTextOf(const RandomClass& drawn, std::string_view name)
    -> std::string;

// What a module declares before any such class: `Drawn`, and the functions
// their conditions call.
auto DeclarationsOfDrawnClasses() -> std::string_view;

}  // namespace lyra::test
