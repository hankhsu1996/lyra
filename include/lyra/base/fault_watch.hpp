#pragma once

#include <cstddef>
#include <span>

namespace lyra::base {

// How large the alternate stack a thread handles a fault on is.
inline constexpr std::size_t kAltStackSize = std::size_t{64} << 10;

// What the process does before an ending it did not choose, as a whole: what
// is owed is delivered, and why it ends is said, as Rust's allocation error
// hook owns the whole report of a refusal. A fault runs it inside a signal
// handler, so what it calls there is only what a signal handler may call; a
// refused request for memory runs it in ordinary code.
using EndingHook = void (*)() noexcept;

// A fault ends the process where it stands: a stack that ran out, a read of
// an address that is not mapped, an instruction the machine refuses, a
// division by zero, an abort. Once the handler is installed, every such fault
// runs `on_fault` and, where that returns, ends the process as the fault
// would have.
//
// A thread that overflows its stack faults at an address just past the
// stack's end, and the fault says nothing of why, so such a fault on a
// registered thread runs `on_overflow` in its place, which says it. The
// handler is installed once for the process.
void InstallFaultHandler(EndingHook on_fault, EndingHook on_overflow);

// Registers the calling thread with the handler: notes where its stack ends,
// and gives it `alt_stack` to handle a fault on, which cannot be the stack
// that overflowed and has to outlive the thread. A thread that already has an
// alternate stack keeps it.
void RegisterThreadStack(std::span<std::byte> alt_stack);

}  // namespace lyra::base
