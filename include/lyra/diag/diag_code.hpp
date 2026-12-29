#pragma once

#include <cstdint>
#include <string_view>
#include <vector>

#include "lyra/diag/kind.hpp"

namespace lyra::diag {

// Stable identity for primary diagnostics. Notes have no code. Nothing branches
// per code -- each is looked up by identity for what it registers -- so it is
// not a dispatch set. What every code does need is an entry in that registry: a
// code without one is a lookup that fails while reporting something else, in
// front of a user.
enum class DiagCode : std::uint32_t {
  kUnsupportedTypeKind,

  kUnsupportedStructuralMember,
  kUnsupportedStatementForm,
  kUnsupportedExpressionForm,
  kUnsupportedTimingControlKind,
  kUnsupportedEventTriggerForm,
  kUnsupportedContinuousAssignForm,
  kUnsupportedPortConnectionForm,
  kUnsupportedAssignmentPatternKind,
  kUnsupportedSubroutineArgument,
  kUnsupportedClassFeature,
  kUnsupportedConversionForm,

  kErrorTopLevelPortMustBeConnected,
  // The front end accepted the text, a diagnostic it gives having been
  // relaxed, and built nothing there to carry out. Which deviations are
  // tolerated and what can be simulated are separate questions, so this is an
  // error and never a gap the compiler has left.
  kErrorInvalidFrontendSemantics,
  // The front end accepted a cross bin selecting `binsof` a coverpoint the
  // cross does not cross, which the standard gives no meaning (LRM 19.6.1).
  kErrorBinsofOutsideItsCross,
  // The front end accepted an alias between a net of an unpacked aggregate and
  // a net of another type, whose bits the standard overlays only as a packed
  // union's members, which no unpacked aggregate can be (LRM 10.11).
  kErrorAliasAcrossTypes,
  // The front end accepted an input left unconnected under `unconnected_drive
  // whose type has a position that is no bit, where the pull places a logic
  // value on each bit and the standard gives the rest no value (LRM 22.9,
  // 28.10).
  kErrorPullOfAValueWithoutBits,
  // The front end accepted a sampled value function reading a `ref static`
  // formal, which names a static variable and is declared in an automatic
  // subroutine, and the standard does not say whether its sampled value is the
  // variable's or that of an automatic, the value it has now (LRM 13.5.2,
  // 16.5.1).
  kErrorSampledValueOfARefStaticArgument,
  // The front end accepted a `$dumpports` that names no module in code no
  // module contains, a package's or the compilation-unit scope's, where the
  // standard dumps the module the call is made from (LRM 21.7.3.1).
  kErrorDumpPortsOfNoModule,
  // The front end accepted `$inferred_clock` in a sequence or property
  // instantiated where no clocking event is in force, which the standard makes
  // an error (LRM 16.14.7).
  kErrorInferredClockOfNoClock,
  // The front end accepted a member of an untagged union whose value is no
  // bits, which the standard admits only in a tagged union (LRM 7.3).
  kErrorUnionMemberWithoutBits,
  // The front end accepted a `$timeformat` with some of its arguments, which
  // the standard gives all four or none (LRM 20.4.3).
  kErrorTimeFormatArguments,
  // The front end accepted `$rose` or `$fell` over a value that has no least
  // significant bit, whose change is what each reports (LRM 16.9.3).
  kErrorEdgeOfAValueWithoutBits,

  kHostInvalidCliArgs,
  kHostInvalidManifest,
  kHostNoInputFiles,
  kHostIoError,
  kHostBuildFailed,

  kInternalFailure,

  // A port with a `uwire` net on either side whose nets are not merged into
  // one, which the standard asks a tool to warn of (LRM 23.3.3.6).
  kWarningUwirePortNotMerged,
  // An immediate assertion the build skips has a condition that changes the
  // design, a change the design then runs without (LRM 16.3, 20.11).
  kWarningAssertSideEffect,
};

struct DiagCodeInfo {
  DiagKind kind;
  // The name a warning's level is set by, as `-W<option>` sets it, spelled as
  // the front end spells its own. Every warning has one, so its reader can
  // turn it off or make it an error; nothing else does, since nothing else can
  // be turned off.
  std::string_view option;
};

auto Info(DiagCode code) -> const DiagCodeInfo&;
auto DiagCodeKind(DiagCode code) -> DiagKind;
auto EveryDiagCode() -> std::vector<DiagCode>;

}  // namespace lyra::diag
