#pragma once

#include <cstdint>

namespace lyra::support {

// The write capability a reference or a borrow grants its holder (the
// generic-language `&T` vs `&mut T`, a method's `const` vs non-const receiver).
// Mutability lives on references and borrows, never as a qualifier on an
// ordinary value type; a place's or binding's mutability is a separate axis
// carried where that place or binding lives. A reference the library declares
// is named with it as an argument, as a queue is with its bound, so every IR
// names it the same way.
enum class Mutability : std::uint8_t {
  kMutable,
  kReadOnly,
};

}  // namespace lyra::support
