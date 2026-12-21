#pragma once

#include <cstdint>
#include <utility>

namespace lyra::support {

// What a property has come to on the trace so far, under the names Annex
// F.5.3.2 gives the four answers a finished trace admits, in order. The two
// ends are settled: no continuation of the trace can change a property that
// fails or holds strongly, so an attempt reports there. The two between are
// what the trace as it stands says, read as F.5.3.1 reads a finished trace,
// which is what an attempt the run ends in the middle of comes to. Negation
// reverses the order; a conjunction is the least of its operands' answers and a
// disjunction the greatest.
enum class PropertyAnswer : std::uint8_t {
  // No continuation of the trace can satisfy it.
  kFails,
  // The trace as it stands does not satisfy it, and a continuation may.
  kPending,
  // The trace as it stands satisfies it, and a continuation may not.
  kHolds,
  // No continuation of the trace can fail it.
  kHoldsStrongly,
};

// Whether no continuation of the trace can change `answer`.
constexpr auto IsSettled(PropertyAnswer answer) -> bool {
  switch (answer) {
    case PropertyAnswer::kFails:
    case PropertyAnswer::kHoldsStrongly:
      return true;
    case PropertyAnswer::kPending:
    case PropertyAnswer::kHolds:
      return false;
  }
  std::unreachable();
}

// Whether the trace as it stands satisfies a property answering `answer`,
// which is what a finished trace says of it (Annex F.5.3.1).
constexpr auto HoldsAsItStands(PropertyAnswer answer) -> bool {
  switch (answer) {
    case PropertyAnswer::kFails:
    case PropertyAnswer::kPending:
      return false;
    case PropertyAnswer::kHolds:
    case PropertyAnswer::kHoldsStrongly:
      return true;
  }
  std::unreachable();
}

// What one attempt as a whole has come to so far: pending until its answer
// reaches either end of the order, or disabled, which is neither a success nor
// a failure (LRM 16.12). An expect statement's process reads it to learn
// whether to go on and which arm to run, and is never woken by a disabled one
// (LRM 16.17).
enum class AttemptAnswer : std::uint8_t {
  kPending,
  kHolds,
  kFails,
  kDisabled,
};

// What an attempt of a one-tick property comes to at the tick it starts: a
// failure, or a success that is vacuous or not (LRM 16.14.8), which decides
// whether its pass statement runs (LRM 20.11). Whether a failure is vacuous
// decides nothing an attempt does.
enum class OneTickOutcome : std::uint8_t {
  kFails,
  kHoldsVacuously,
  kHoldsNonvacuously,
};

// What the closure of one attempt of a concurrent assertion is called for
// (LRM 16.14.6). The closure is the code of the attempt bound to the values it
// was made with -- those a procedural assertion saved where it was queued (LRM
// 16.14.6.1) -- and the holder of the attempt's local variable contexts (LRM
// 16.10), so whatever reads either is asked of it: a Boolean of the property,
// a match item's assignment, the contexts the evaluation starts, copies and
// compares, a test of the disable condition (LRM 16.12), and the statement
// the attempt's answer selects (LRM 16.14.1). Each call is handed, beside the
// event, what the event asks of (a condition, an action or a set of
// variables), the context that acts on, and the second context the event
// names.
enum class AttemptEvent : std::uint8_t {
  // Answers 1 where the disable condition holds.
  kDisableTest,
  // The attempt succeeded, and its pass statement may run: start it.
  kSucceeded,
  // The attempt failed, and its fail statement may run: start it.
  kFailed,
  // Answers 1 where the condition asked holds at this tick, as the sampled
  // values read it (LRM 16.5.1), on the context asked.
  kCondition,
  // Runs the action asked on the context asked, reading the other context
  // where it joins two or binds a recursive instance from its caller.
  kAction,
  // The context asked starts with every local variable unassigned.
  kContextStart,
  // The context asked becomes a copy of the other.
  kContextCopy,
  // Answers 1 where the context and the other hold the same value of each
  // variable in the set asked, the variables a later read can still see.
  kContextSame,
  // Answers what the attempt comes to at the tick it starts, as a
  // `OneTickOutcome`, where its property is a one-tick property
  // (`IsOneTickProperty`): the property's own test, reading each Boolean only
  // where the operators reaching it call for its value.
  kOneTickOutcome,
};

}  // namespace lyra::support
