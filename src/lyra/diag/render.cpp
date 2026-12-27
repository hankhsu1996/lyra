#include "lyra/diag/render.hpp"

#include <cstdint>
#include <format>
#include <string>

#include "lyra/base/internal_error.hpp"

namespace lyra::diag {

auto RenderSummary(const MessageCounts& counts) -> std::string {
  std::string out;
  const std::uint32_t error_count = counts.errors;
  const std::uint32_t warning_count = counts.warnings;
  if (error_count == 0 && warning_count == 0) {
    return out;
  }
  std::string summary;
  if (warning_count > 0) {
    summary += std::format(
        "{} warning{}", warning_count, warning_count == 1 ? "" : "s");
  }
  if (warning_count > 0 && error_count > 0) {
    summary += " and ";
  }
  if (error_count > 0) {
    summary +=
        std::format("{} error{}", error_count, error_count == 1 ? "" : "s");
  }
  out += std::format("{} generated.\n", summary);
  // Asked once for the run, however many of its failures were the compiler's
  // own.
  if (counts.internal_errors) {
    out += std::format("{}\n", BugReportRequest());
  }
  return out;
}

}  // namespace lyra::diag
