#pragma once

namespace lyra::runtime {

// What the run had finished reaches where it was going, which is what a crash
// does before it ends the process: a fault of an instruction, and the
// checker's report. Each file's finished bytes, and each dump's recorded time
// steps, the file ended where the run was. Nothing is delivered where a stop's
// ending, another crash's, or the run's own end already holds it. Called from
// a signal handler, so nothing here is beyond what a signal handler may call;
// work that is, a dump's thread does.
void DeliverFinishedOutput() noexcept;

// The same before a refused request for memory ends the process, which
// delivers what the design wrote alone: finishing a dump is encoding, which
// needs the memory the run has just been refused.
void DeliverWhatTheDesignWrote() noexcept;

}  // namespace lyra::runtime
