#pragma once

#include <cstdint>

namespace lyra::support {

// The kinds of static process an instance starts at time zero (LRM 9.2, 10.3,
// Annex P). Shared vocabulary: the compiler states the kind of each process it
// hands the run, and the runtime reads it for when the process starts and for
// what created its thread, which decides whether process control may act on it
// (LRM 9.7). The runtime owns the order they start in.
enum class StartKind : std::uint8_t {
  // An `always` or `always_ff` procedure whose first action is to wait for a
  // change, by an event control (LRM 9.4.2), or what watches, as one does, the
  // conditions a concurrent assertion tests between the ticks of its clock.
  kAlwaysWaitingFirst,
  // An execution of the scope that is no procedure and runs inside each
  // occurrence of what it waits for: a clocking block's sampling (LRM 14.13).
  kObserver,
  // An execution of the scope that is no procedure and runs what a clocking
  // event has evaluated -- its concurrent assertions, the histories of its
  // sampled value functions -- at each tick, in the Observed region of the slot
  // the tick happens in (LRM 4.4.2.5, 16.5, 16.9.3).
  kClockingEventEvaluator,
  kContinuousDriver,
  kInitialProcedure,
  // An `always` or `always_ff` procedure whose first action is anything but a
  // wait for a change: a statement that executes, a delay or a cycle delay,
  // whose length it reads, or a level-sensitive wait, whose condition it tests.
  kAlwaysExecutingFirst,
  // An `always_comb` or `always_latch` (LRM 9.2.2.2, 9.2.2.3).
  kTriggeredProcedure,
};

// Whether a process of `kind` runs what a clocking event has evaluated.
[[nodiscard]] constexpr auto EvaluatesAClockingEvent(StartKind kind) -> bool {
  switch (kind) {
    case StartKind::kClockingEventEvaluator:
      return true;
    case StartKind::kAlwaysWaitingFirst:
    case StartKind::kObserver:
    case StartKind::kContinuousDriver:
    case StartKind::kInitialProcedure:
    case StartKind::kAlwaysExecutingFirst:
    case StartKind::kTriggeredProcedure:
      return false;
  }
  return false;
}

// How the run calls the parts of a static process whose body runs to its end
// each time it is triggered. Running its loop's statements and then stopping,
// it runs a pass as it starts (a continuous assignment, LRM 10.3); stopping and
// then running them, it waits first (an `always` whose event control opens its
// statement, LRM 9.4.2); a body that never stops runs once and ends.
enum class ReactionForm : std::uint8_t {
  kRunThenStop,
  kStopThenRun,
  kRunsOnce,
};

// The waits built from the record of what a body accesses, which says all they
// watch: a continuous process's, on what its expression reads (LRM 4.9.1), and
// the implicit list of an `always_comb` or `always_latch` (LRM 9.2.2.2.1), told
// each change or the net change of an interval.
enum class RecordedWait : std::uint8_t {
  kContinuous,
  kImplicitListPerChange,
  kImplicitListPerInterval,
};

}  // namespace lyra::support
