#pragma once

#include <cstdint>

namespace lyra::diag {

// What a message is by its code. A note has no code, so it is none of these.
enum class DiagKind : std::uint8_t {
  kError,
  kUnsupported,
  kHostError,
  // The compiler failed through a fault of its own. Nothing about the source
  // is wrong, and the reader's next step is to report it.
  kInternalError,
  kWarning,
};

}  // namespace lyra::diag
