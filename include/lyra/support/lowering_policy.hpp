#pragma once

#include "lyra/support/assertion_policy.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/covergroup_policy.hpp"
#include "lyra/support/force_targets.hpp"
#include "lyra/support/parameter_propagation.hpp"
#include "lyra/support/process_hints.hpp"

namespace lyra::support {

// Choices about how to lower that the design does not make for itself: what
// is done with its assertions and its covergroups, what a force takes over,
// which the front end's reading of the standard decides, what triggers each
// library's combinational procedures, whether a parameter its unit's objects
// agree on is read as its value, and which hints the run is told of each static
// process.
struct LoweringPolicy {
  AssertionPolicy assertions = AssertionPolicy::kCheck;
  CovergroupPolicy covergroups = CovergroupPolicy::kSample;
  ForceTargets force_targets = ForceTargets::kWholeVariables;
  CombinationalUpdatesByLibrary combinational_updates{};
  ParameterPropagation parameters = ParameterPropagation::kNone;
  ProcessHints process_hints = ProcessHints::Every();
};

}  // namespace lyra::support
