#include "lyra/runtime/run_options.hpp"

#include <algorithm>
#include <charconv>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"

namespace lyra::runtime {

namespace {

constexpr std::string_view kPrefix = "lyra+";

auto TakesAValue(RunOption option) -> bool {
  return SpellingOf(option).ends_with('=');
}

// The whole of `text` read as a whole number in decimal; none where any of it
// is not.
auto NumberIn(std::string_view text) -> std::optional<std::uint64_t> {
  std::uint64_t number = 0;
  const char* const last = std::to_address(text.end());
  const auto [end, error] =
      std::from_chars(std::to_address(text.begin()), last, number);
  if (error != std::errc{} || end != last) {
    return std::nullopt;
  }
  return number;
}

// What is wrong with how `plusarg`, one of the tool's own, is written.
auto MiswrittenAs(std::string_view plusarg)
    -> std::optional<base::DiagMessage> {
  for (const RunOption option : kEveryRunOption) {
    if (GivenTo(plusarg, option).has_value()) {
      return std::nullopt;
    }
    const std::string_view spelling = SpellingOf(option);
    if (TakesAValue(option)) {
      if (plusarg == spelling.substr(0, spelling.size() - 1)) {
        return base::DiagMessage(
            "'+{}' is given no value; it is ignored", plusarg);
      }
    } else if (
        plusarg.starts_with(spelling) &&
        plusarg.substr(spelling.size()).starts_with('=')) {
      return base::DiagMessage(
          "'+{}' gives a value to an option that takes none; it is ignored",
          plusarg);
    }
  }
  return base::DiagMessage(
      "'+{}' names no option of the run; it is ignored", plusarg);
}

}  // namespace

auto SpellingOf(RunOption option) -> std::string_view {
  switch (option) {
    case RunOption::kDumpFile:
      return "lyra+dump=";
    case RunOption::kDumpForce:
      return "lyra+dump+force";
    case RunOption::kDumpNone:
      return "lyra+dump+none";
    case RunOption::kDumpScope:
      return "lyra+dump+scope=";
    case RunOption::kDumpWindow:
      return "lyra+dump+window=";
    case RunOption::kEventLimit:
      return "lyra+event+limit=";
    case RunOption::kLicenses:
      return "lyra+licenses";
    case RunOption::kOptimize:
      return "lyra+optimize=";
    case RunOption::kRandomizeNodes:
      return "lyra+randomize+nodes=";
    case RunOption::kRandomizeUniform:
      return "lyra+randomize+uniform";
    case RunOption::kSeed:
      return "lyra+seed=";
    case RunOption::kStatistics:
      return "lyra+stats=";
    case RunOption::kVpiCompatibility:
      return "lyra+vpi+compatibility=";
    case RunOption::kWarningRepeatLimit:
      return "lyra+warning+repeat+limit=";
  }
  throw InternalError("SpellingOf: unknown run option");
}

auto GivenTo(std::string_view plusarg, RunOption option)
    -> std::optional<std::string_view> {
  const std::string_view spelling = SpellingOf(option);
  const bool written =
      TakesAValue(option) ? plusarg.starts_with(spelling) : plusarg == spelling;
  if (!written) {
    return std::nullopt;
  }
  return plusarg.substr(spelling.size());
}

auto IsGiven(std::span<const std::string> plusargs, RunOption option) -> bool {
  return std::ranges::any_of(plusargs, [&](const std::string& plusarg) {
    return GivenTo(plusarg, option).has_value();
  });
}

auto ReadNumberOption(std::span<const std::string> plusargs, RunOption option)
    -> NumberOption {
  NumberOption read;
  for (const std::string& plusarg : plusargs) {
    const std::optional<std::string_view> given = GivenTo(plusarg, option);
    if (!given.has_value()) {
      continue;
    }
    if (const std::optional<std::uint64_t> number = NumberIn(*given)) {
      read = {.number = number, .unread = std::nullopt};
    } else {
      read.unread = std::string(*given);
    }
  }
  return read;
}

auto MiswrittenRunOptions(std::span<const std::string> plusargs)
    -> std::vector<base::DiagMessage> {
  std::vector<base::DiagMessage> messages;
  for (const std::string& plusarg : plusargs) {
    if (!plusarg.starts_with(kPrefix)) {
      continue;
    }
    if (std::optional<base::DiagMessage> message = MiswrittenAs(plusarg)) {
      messages.push_back(*std::move(message));
    }
  }
  return messages;
}

}  // namespace lyra::runtime
