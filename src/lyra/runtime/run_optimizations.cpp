#include "lyra/runtime/run_optimizations.hpp"

#include <cstddef>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>

#include "lyra/base/internal_error.hpp"

namespace lyra::runtime {

namespace {

constexpr std::string_view kOption = "lyra+optimize=";
constexpr std::string_view kNone = "none";

auto Named(std::string_view name) -> std::optional<RunOptimization> {
  for (const RunOptimization optimization : kEveryRunOptimization) {
    if (RunOptimizations::NameOf(optimization) == name) {
      return optimization;
    }
  }
  return std::nullopt;
}

}  // namespace

RunOptimizations::RunOptimizations(std::span<const std::string> plusargs) {
  enabled_.set();
  for (const std::string& argument : plusargs) {
    const std::string_view text(argument);
    if (!text.starts_with(kOption)) {
      continue;
    }
    const std::string_view list = text.substr(kOption.size());
    if (list == kNone) {
      enabled_.reset();
      continue;
    }
    for (const auto word : std::views::split(list, ',')) {
      const std::string_view asked(word.begin(), word.end());
      const std::optional<RunOptimization> named =
          asked.starts_with('+') || asked.starts_with('-')
              ? Named(asked.substr(1))
              : std::nullopt;
      if (!named.has_value()) {
        unrecognized_.emplace_back(asked);
        continue;
      }
      enabled_.set(static_cast<std::size_t>(*named), asked.starts_with('+'));
    }
  }
}

auto RunOptimizations::NameOf(RunOptimization optimization)
    -> std::string_view {
  switch (optimization) {
    case RunOptimization::kOrderWakeups:
      return "OrderWakeups";
    case RunOptimization::kSkipIdleProcesses:
      return "SkipIdleProcesses";
  }
  throw InternalError("RunOptimizations::NameOf: unknown optimization");
}

}  // namespace lyra::runtime
