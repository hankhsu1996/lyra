#pragma once

#include <cstdint>
#include <optional>

namespace lyra::base {

// The most memory this process has held resident at once, in bytes, since its
// program began or the mark was last lowered, or nothing where the system does
// not say. `getrusage` would also count the process that started this one, so
// a simulation run by the command that compiled it would be charged the
// compiler's memory.
[[nodiscard]] auto PeakResidentSize() -> std::optional<std::uint64_t>;

}  // namespace lyra::base
