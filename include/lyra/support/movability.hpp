#pragma once

#include <cstdint>

namespace lyra::support {

// Whether a value an evaluation made can be held in a temporary that then
// stands in its place, and how it leaves that temporary: a fact of its type, as
// whether a type is `Copy` is in Rust, whatever a value of it is made for. MIR
// answers it for the types it owns, and a library type's declaration states it
// for that type. They are listed from the freest to the most bound, so a value
// holding parts of its own has the greatest of theirs.
enum class Movability : std::uint8_t {
  // A copy holds the whole of it, so it is read out of the temporary.
  kCopyable,
  // Its type has no copy, which would be a second owner of what one owns, so
  // it is moved into the temporary and moved out where it is used.
  kMovable,
  // No temporary stands in for it: it is formed where it is used, and what
  // inside it has to run first is taken ahead instead, as rustc calls a
  // value that may not be moved once made immovable.
  kImmovable,
};

}  // namespace lyra::support
