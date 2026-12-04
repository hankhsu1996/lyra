#pragma once

namespace lyra::runtime {

// What the run had finished reaches where it was going, which is what a crash
// does before it ends the process: a fault of an instruction, the checker's
// report, a refused request for memory. Each file's finished bytes, and each
// dump's recorded time steps, the file ended where the run was, wherever its
// writer can still end it. Nothing is delivered where a stop's ending or the
// run's own end already holds it, a crash on another thread waits for the
// first's ending, and one on the thread already delivering delivers nothing.
// Called from a signal handler, so nothing here is beyond what a signal
// handler may call; work that is, a dump's thread does.
void DeliverFinishedOutput() noexcept;

}  // namespace lyra::runtime
