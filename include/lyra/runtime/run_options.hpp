#pragma once

#include <array>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/base/diag_message.hpp"

namespace lyra::runtime {

// An option of a run's own command line. Each is a plusarg, so a built program
// needs nothing beside its argument list, and opens with `+lyra+`, which marks
// it as the tool's to read where every other plusarg is the design's (LRM
// 21.6).
enum class RunOption : std::uint8_t {
  kDumpFile,
  kDumpForce,
  kDumpNone,
  kDumpScope,
  kDumpWindow,
  kEventLimit,
  kLicenses,
  kOptimize,
  kRandomizeNodes,
  kRandomizeUniform,
  kStatistics,
  kVpiCompatibility,
  kWarningRepeatLimit,
};

inline constexpr std::array kEveryRunOption{
    RunOption::kDumpFile,          RunOption::kDumpForce,
    RunOption::kDumpNone,          RunOption::kDumpScope,
    RunOption::kDumpWindow,        RunOption::kEventLimit,
    RunOption::kLicenses,          RunOption::kOptimize,
    RunOption::kRandomizeNodes,    RunOption::kRandomizeUniform,
    RunOption::kStatistics,        RunOption::kVpiCompatibility,
    RunOption::kWarningRepeatLimit};

// How `option` is written, up to its value: an option that takes one ends with
// the `=` before it, and one that takes none is the whole plusarg.
[[nodiscard]] auto SpellingOf(RunOption option) -> std::string_view;

// What `plusarg`, its leading `+` removed, gives `option`: the value, empty
// for an option that takes none; nothing where it is not that option.
[[nodiscard]] auto GivenTo(std::string_view plusarg, RunOption option)
    -> std::optional<std::string_view>;

// Whether one of `plusargs` is `option`.
[[nodiscard]] auto IsGiven(
    std::span<const std::string> plusargs, RunOption option) -> bool;

// What an option that takes a count in decimal was given: the last count, and
// what was given last where it is no count, which leaves the option as it
// stood.
struct CountOption {
  std::optional<std::uint64_t> count;
  std::optional<std::string> unread;
};
[[nodiscard]] auto ReadCountOption(
    std::span<const std::string> plusargs, RunOption option) -> CountOption;

// One message for each of `plusargs` that is written as the tool's own and is
// no option as options are written: it names none, or it leaves out the value
// its option takes, or gives one to an option that takes none. What a value
// means is for whoever reads the option to say.
[[nodiscard]] auto MiswrittenRunOptions(std::span<const std::string> plusargs)
    -> std::vector<base::DiagMessage>;

}  // namespace lyra::runtime
