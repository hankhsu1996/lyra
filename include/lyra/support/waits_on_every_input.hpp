#pragma once

#include <cstdint>
#include <string_view>

#include "lyra/base/internal_error.hpp"

namespace lyra::support {

// Why a process waits on every input throughout the run, where the run never
// asks it which of them its result rests on. The compiler finds most in the
// text, and the run finds the last two as the process first waits, where the
// text does not already say them. Each is the first one met, so a process may
// have others behind it.
enum class WaitsOnEveryInput : std::uint8_t {
  // Its text is run once, waits for time alone, or stops at waits inside it.
  kHasNoSingleList,
  // It waits for occurrences -- an edge, a named event, a condition, a change
  // of a value worked out -- and not for any change of what it names, so which
  // of them ran it may decide the result.
  kWaitsForOccurrences,
  // The build was asked to state none of it.
  kNotStated,
  kCallsAFunction,
  // A nonblocking assignment or a delay, whose target does not yet hold the
  // value as the process stops.
  kAssignsLater,
  kHoldsANamedBlock,
  kMayDoMoreThanAssign,
  kLoops,
  // A form there is no rule for telling the inputs of apart.
  kHoldsAnUnreadForm,
  // No operator or branch in it settles its answer by less than all it reads.
  kEveryInputCounts,
  // No input of it is the whole of a variable, as its text says or as what its
  // ports are connected to does.
  kWaitsOnPartsAlone,
  // A change queues it in the reactive region set (LRM 24.3.1), and only a wait
  // that queues in the active one is ever left.
  kRunsInReactiveRegions,
};

// What a report says of a process for `why`, after the process it names.
[[nodiscard]] inline auto TextOf(WaitsOnEveryInput why) -> std::string_view {
  switch (why) {
    case WaitsOnEveryInput::kHasNoSingleList:
      return "it does not run its text once for each change of one list of "
             "inputs";
    case WaitsOnEveryInput::kWaitsForOccurrences:
      return "each occurrence it waits for runs it, as an edge or an event "
             "does";
    case WaitsOnEveryInput::kNotStated:
      return "the program was built to state nothing of it";
    case WaitsOnEveryInput::kCallsAFunction:
      return "it calls a function";
    case WaitsOnEveryInput::kAssignsLater:
      return "it assigns after it has run, by a nonblocking assignment or a "
             "delay";
    case WaitsOnEveryInput::kHoldsANamedBlock:
      return "it holds a named block, which a 'disable' may end";
    case WaitsOnEveryInput::kMayDoMoreThanAssign:
      return "a run of it may do more than assign variables";
    case WaitsOnEveryInput::kLoops:
      return "it holds a loop";
    case WaitsOnEveryInput::kHoldsAnUnreadForm:
      return "it holds a form whose inputs are not yet told apart";
    case WaitsOnEveryInput::kEveryInputCounts:
      return "every input of it counts at any value";
    case WaitsOnEveryInput::kWaitsOnPartsAlone:
      return "it waits on parts of variables alone";
    case WaitsOnEveryInput::kRunsInReactiveRegions:
      return "it runs in the reactive regions, as what a program holds does";
  }
  throw InternalError("TextOf: unknown WaitsOnEveryInput");
}

}  // namespace lyra::support
