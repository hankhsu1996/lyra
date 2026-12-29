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
  // It could not give each legal value its chance within its work, and said so.
  kNotEven,
  // It gave each legal value its chance, it said, and the draws do not.
  kWrongShares,
};
auto NameOf(FormMiss miss) -> std::string_view;

// The sizes every form is held to: its arrays' elements, one count of them no
// power of two, and how wide a value is, up to the word a value is kept in.
inline constexpr std::array<std::size_t, 4> kListedElements{2, 8, 13, 32};
inline constexpr std::array<unsigned, 4> kListedWidths{8, 16, 32, 64};

auto SizeName(std::size_t elements, unsigned width) -> std::string;

// The names of the sizes the record has drawn not evenly, by the form's name.
auto SizesRecordedNotEven() -> std::map<std::string, std::set<std::string>>;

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
  // sixteenth of the node budget a run has. The calls are of one object, the
  // first two alike and each after them reading another state. A run that stops
  // for any other reason is an error of the check.
  [[nodiscard]] auto MissAt(std::size_t elements, unsigned width) const
      -> std::optional<FormFinding>;

  // Holds one size that is not drawn evenly to what is still promised of it: a
  // call that answers is right.
  [[nodiscard]] auto WrongAnswerAt(std::size_t elements, unsigned width) const
      -> std::optional<FormFinding>;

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
  // How a run ended: with every call made, or saying one thing.
  struct RunResult {
    std::vector<Call> calls;
    std::string stopped;
  };
  [[nodiscard]] auto Run(
      const FormSize& size, std::size_t calls, bool state_changes,
      bool only_even) const -> RunResult;
  [[nodiscard]] auto Judge(const FormSize& size, const std::vector<Call>& calls)
      const -> std::optional<FormFinding>;

  const RandomForm* form_;
  std::filesystem::path directory_;
};

// All the numbers of a form's values, those of each variable in turn.
auto Flat(const FormValues& values) -> std::vector<std::uint64_t>;

}  // namespace lyra::test
