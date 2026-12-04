#pragma once

#include <cstddef>
#include <span>
#include <system_error>

namespace lyra::base {

// What a write of several bytes did: what the descriptor refused, or nothing,
// and how many bytes it took before it refused or the writer left.
struct WriteOutcome {
  std::error_code refused;
  std::size_t taken = 0;
};

// Writes `bytes` to the descriptor `fd` until every byte is taken, retrying a
// write a signal interrupted, and asks `leave` before each write, leaving with
// the rest untaken where it answers true; so a write that may wait without end
// is left once a signal interrupts it. A write that takes no byte is refused as
// an I/O error, as it would otherwise never end.
auto WriteAllUnless(
    int fd, std::span<const char> bytes, bool (*leave)() noexcept) noexcept
    -> WriteOutcome;

// Writes as much of `bytes` to `fd` as the descriptor takes, for a writer with
// nobody to tell what it refused: an ending, from a signal handler or wherever
// else nothing may be called, and a byte that only wakes a reader. Nothing
// here is beyond what a signal handler may call.
void WriteAsMuchAsTaken(int fd, std::span<const char> bytes) noexcept;

}  // namespace lyra::base
