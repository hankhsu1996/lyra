#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <functional>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#include "tests/framework/random_form.hpp"

namespace lyra::test {

// How one size of a form misses what `randomize()` promises of it.
enum class FormMiss : std::uint8_t {
  // What it drew does not meet the constraints.
  kIllegal,
  // It returned 0 where something meets them.
  kFailedWithAnswer,
  // It could not tell within its work whether anything meets them, and said so.
  kNoAnswer,
  // It could not give each legal value its chance within its work, and said so,
  // and what it draws all the same is legal.
  kUneven,
  // It gave each its chance, by more work than a form is promised to take.
  kTooMuchWork,
  // It gave each legal value its chance, it said, and the draws do not.
  kWrongShares,
};
auto NameOf(FormMiss miss) -> std::string_view;

// The sizes every form is held to: its arrays' elements, one count of them no
// power of two, and how wide a value is, up to the word a value is kept in.
inline constexpr std::array<std::size_t, 4> kListedElements{2, 8, 13, 32};
inline constexpr std::array<unsigned, 4> kListedWidths{8, 16, 32, 64};
// Every count of elements up to the last of those, which a scheduled run asks.
auto EveryElementCount() -> std::vector<std::size_t>;

auto SizeName(std::size_t elements, unsigned width) -> std::string;

// Every size of those elements and widths.
auto SizeNames(
    std::span<const std::size_t> elements, std::span<const unsigned> widths)
    -> std::set<std::string>;

// The sizes of one form that fall short of the promise, by name, and how: with
// no answer, not even, or at too much work. Which of them is kept, so that a
// size known to be dear is still held to being even, and one that is not even
// to answering.
using MissBySize = std::map<std::string, FormMiss>;

// The sizes that fall short, by the form's name, as the record at `path` in the
// repository lists them.
auto SizesRecorded(std::string_view path) -> std::map<std::string, MissBySize>;
inline constexpr std::string_view kFormsRecord =
    "tests/paths/llvm.randomize_forms.yaml";

// What was found of one size, and what shows it.
struct FormFinding {
  FormMiss miss = FormMiss::kIllegal;
  std::string shown;
};

// One form as a program Lyra built, which holds a class of each of some sizes
// and draws from the one a run names.
class FormProgram {
 public:
  // Builds the program in `directory`.
  FormProgram(
      const std::filesystem::path& lyra, const std::filesystem::path& directory,
      const RandomForm& form, std::span<const std::size_t> elements,
      std::span<const unsigned> widths);

  // Holds one size to the promise for a form that is listed: every value legal,
  // and each as likely as the standard has it by the run's own word, with a
  // sixteenth of the node budget a run has and within the work a form is
  // promised to take. One call is made by itself, and then several of one
  // object, the first two alike and each after them reading another state. A
  // run that stops for any other reason is an error of the check.
  [[nodiscard]] auto MissAt(std::size_t elements, unsigned width) const
      -> std::optional<FormFinding>;

  // Holds every size it was built for, but for those in `left_out`, to exactly
  // what `recorded` says of it: the promise, or falling short of it in that
  // way. Answers each departure in words.
  [[nodiscard]] auto DeparturesFrom(
      const MissBySize& recorded,
      const std::set<std::string>& left_out = {}) const
      -> std::vector<std::string>;

  // Holds `draws` draws of one size, made as `MissAt` has them made, to as many
  // of `reference`, which draws each value as often as the standard has it.
  [[nodiscard]] auto DifferenceAt(
      const FormSize& size, std::size_t draws,
      const std::function<FormValues(NumberSource&)>& reference) const
      -> std::optional<FormFinding>;

 private:
  // One call: the state it read, and what it drew, or nothing where it failed.
  struct Call {
    std::uint64_t state = 0;
    std::optional<std::vector<std::uint64_t>> drew;
  };
  // How a run ended: with every call made, or saying one thing. The work is
  // told only of a run that made every call: how many draws said they were not
  // even, what all the draws took, what all the calls found, and the most that
  // finding what one draw is made from took.
  struct RunResult {
    std::vector<Call> calls;
    std::string stopped;
    std::uint64_t uneven = 0;
    std::uint64_t drawing = 0;
    std::uint64_t finding = 0;
    std::uint64_t most_finding = 0;
  };
  [[nodiscard]] auto Run(
      const FormSize& size, std::size_t calls, bool state_changes,
      bool only_even) const -> RunResult;
  [[nodiscard]] auto Judge(const FormSize& size, const std::vector<Call>& calls)
      const -> std::optional<FormFinding>;

  const RandomForm* form_;
  std::vector<std::size_t> elements_;
  std::vector<unsigned> widths_;
  std::filesystem::path directory_;
};

// All the numbers of a form's values, those of each variable in turn.
auto Flat(const FormValues& values) -> std::vector<std::uint64_t>;

}  // namespace lyra::test
