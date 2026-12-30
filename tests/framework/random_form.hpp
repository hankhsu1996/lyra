#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <ostream>
#include <random>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace lyra::test {

// How large one instance of a form is: how many elements each of its arrays
// has, and how many bits a variable with no width of its own has. `state` is
// what the variable its constraints read and do not choose holds, 0 to 7.
struct FormSize {
  std::size_t elements = 0;
  unsigned width = 0;
  std::uint64_t state = 0;
};

// A random variable of a form.
struct FormVariable {
  std::string_view name;
  // How many bits a value of it has, or nothing where that is the form's.
  std::optional<unsigned> bits;
  enum class Shape : std::uint8_t {
    kOneValue,
    kArray,
    // One vector of the elements side by side (LRM 7.4.1), which an ordering
    // may name where it may not name an array.
    kPackedArray,
  } shape = Shape::kArray;
};

// What a form's variables hold, each variable's values in the order of its
// elements.
using FormValues = std::vector<std::vector<std::uint64_t>>;

// Where the numbers of a draw come from. A library's distributions are free to
// differ from one implementation to the next, so each is made here from the
// engine's own numbers, which the standard fixes ([rand.predef]).
class NumberSource {
 public:
  explicit NumberSource(std::uint64_t seed) : engine_(seed) {
  }

  // From 0 up to but not including `end`, which is not 0.
  auto Below(std::uint64_t end) -> std::uint64_t;
  // From 0 up to the largest number of `bits` bits.
  auto Bits(unsigned bits) -> std::uint64_t {
    return engine_() >> (64 - bits);
  }
  // From 0 up to but not including 1.
  auto Fraction() -> double;

 private:
  std::mt19937_64 engine_;
};

// One way of constraining variables, at any size: what a program writes, and
// the same said again as ordinary C++, which shares nothing with the solver.
struct RandomForm {
  std::string name;
  std::vector<FormVariable> variables;
  // The constraints as SystemVerilog, over the variables, the parameters `N`
  // and `W` and the state `s`.
  std::string constraints;
  // The variables solved before the array `x` (LRM 18.5.9): the one value of
  // each before every element, or each of its elements before the one at the
  // same place. An ordering names single elements, so its text is of one size.
  std::vector<std::string_view> solved_before_x = {};
  // Whether values meet the constraints, the soft ones that can be kept among
  // them (LRM 18.5.13).
  std::function<bool(const FormValues& values, const FormSize& size)> legal;
  // Values drawn as a person would write the draw for this form alone, each as
  // often as the standard has it, or Lyra's own rule where that leaves it to
  // the tool. It holds for two elements of 8 bits and any number of 16 to 32;
  // none is written where it is null.
  FormValues (*draw)(NumberSource& from, const FormSize& size) = nullptr;
  // Whether anything meets the constraints.
  bool (*possible)(const FormSize& size) = [](const FormSize&) { return true; };
  // Whether the standard has some legal values drawn more often than others,
  // or leaves how often to the tool: a distribution (LRM 18.5.3), an ordering
  // (LRM 18.5.9).
  bool weighed = false;
  // What else the class declares, where its constraints read any more.
  std::string_view declares = {};

  friend auto PrintTo(const RandomForm& form, std::ostream* out) -> void {
    *out << form.name;
  }
};

// The forms a constraint takes: each operation a constraint may use, by itself,
// and several relations over the same variables, by how they meet.
auto RandomForms() -> std::span<const RandomForm>;

// Ordinary relations meeting over the same variables, and the form they make,
// which is named by them. How often each value of one is due is not said, so
// its draws are held to being legal and not to a sampler's.
struct RandomMixture {
  std::set<std::string> relations;
  RandomForm form;
};

// Every mixture of up to three relations. The same values meet every relation,
// so each mixture has an answer.
auto RandomMixtures() -> std::vector<RandomMixture>;

// The class of a form at one number of elements, named `Form` and that number,
// with the parameter `W`. Its method `show` prints what the variables hold on
// one line, each value in hexadecimal, after the word `drew` and the state.
auto TextOf(const RandomForm& form, std::size_t elements) -> std::string;

// How many values the form's variables hold together.
auto ValueCountOf(const RandomForm& form, const FormSize& size) -> std::size_t;

// How many bits those values have together.
auto BitCountOf(const RandomForm& form, const FormSize& size) -> std::size_t;

// `flat` as the values of each variable, being those of all of them in turn.
auto ByVariable(
    const RandomForm& form, const FormSize& size,
    std::span<const std::uint64_t> flat) -> FormValues;

// Draws every legal value of a form as often as any other, by what is legal
// alone: from a list of them all, or, where there are too many values to try
// each, by picking freely until some are legal, which only a small size is
// worth. Null where all were tried and none is legal.
auto EvenDrawOf(const RandomForm& form, const FormSize& size)
    -> std::function<FormValues(NumberSource&)>;

}  // namespace lyra::test
