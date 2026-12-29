#pragma once

#include <cstdint>
#include <string_view>

namespace lyra::support {

// The direction data flows across a port (LRM 23.2.2.3).
enum class PortDirection : std::uint8_t { kInput, kOutput, kInOut, kRef };

// The keywords the source declares a port of `direction` by.
[[nodiscard]] auto PortDirectionKeyword(PortDirection direction)
    -> std::string_view;

}  // namespace lyra::support
