#include "lyra/base/peak_memory.hpp"

#include <cstdint>
#include <fstream>
#include <optional>
#include <string>

namespace lyra::base {

auto PeakResidentSize() -> std::optional<std::uint64_t> {
  std::ifstream status("/proc/self/status");
  for (std::string field; status >> field;) {
    if (field == "VmHWM:") {
      std::uint64_t kib = 0;
      return status >> kib ? std::optional{kib * 1024} : std::nullopt;
    }
  }
  return std::nullopt;
}

}  // namespace lyra::base
