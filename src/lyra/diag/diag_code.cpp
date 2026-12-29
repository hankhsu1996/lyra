#include "lyra/diag/diag_code.hpp"

#include <array>
#include <ranges>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/kind.hpp"

namespace lyra::diag {
namespace {

constexpr auto Unsupported(DiagCode code) -> std::pair<DiagCode, DiagCodeInfo> {
  return {code, {.kind = DiagKind::kUnsupported, .option = {}}};
}

constexpr auto Error(DiagCode code) -> std::pair<DiagCode, DiagCodeInfo> {
  return {code, {.kind = DiagKind::kError, .option = {}}};
}

constexpr auto HostError(DiagCode code) -> std::pair<DiagCode, DiagCodeInfo> {
  return {code, {.kind = DiagKind::kHostError, .option = {}}};
}

constexpr std::array kEntries{
    Unsupported(DiagCode::kUnsupportedTypeKind),
    Unsupported(DiagCode::kUnsupportedNonStaticVariableLifetime),
    Unsupported(DiagCode::kUnsupportedStructuralMember),
    Unsupported(DiagCode::kUnsupportedStatementForm),
    Unsupported(DiagCode::kUnsupportedExpressionForm),
    Unsupported(DiagCode::kUnsupportedStructuralExpressionForm),
    Unsupported(DiagCode::kUnsupportedNonVariableNamedReference),
    Unsupported(DiagCode::kUnsupportedTimingControlKind),
    Unsupported(DiagCode::kUnsupportedEventTriggerForm),
    Unsupported(DiagCode::kUnsupportedContinuousAssignForm),
    Unsupported(DiagCode::kUnsupportedPortConnectionForm),
    Unsupported(DiagCode::kUnsupportedAssignmentPatternKind),
    Unsupported(DiagCode::kUnsupportedSubroutineArgument),
    Unsupported(DiagCode::kUnsupportedClassFeature),
    Unsupported(DiagCode::kUnsupportedConversionForm),
    Unsupported(DiagCode::kUnsupportedAssignmentPatternText),

    Error(DiagCode::kErrorTopLevelPortMustBeConnected),
    Error(DiagCode::kErrorInvalidFrontendSemantics),
    Error(DiagCode::kErrorBinsofOutsideItsCross),
    Error(DiagCode::kErrorAliasAcrossTypes),
    Error(DiagCode::kErrorPullOfAValueWithoutBits),
    Error(DiagCode::kErrorSampledValueOfARefStaticArgument),
    Error(DiagCode::kErrorDumpPortsOfNoModule),

    HostError(DiagCode::kHostInvalidCliArgs),
    HostError(DiagCode::kHostInvalidManifest),
    HostError(DiagCode::kHostNoInputFiles),
    HostError(DiagCode::kHostIoError),
    HostError(DiagCode::kHostBuildFailed),

    std::pair{
        DiagCode::kInternalFailure,
        DiagCodeInfo{.kind = DiagKind::kInternalError, .option = {}}},

    std::pair{
        DiagCode::kWarningUwirePortNotMerged,
        DiagCodeInfo{
            .kind = DiagKind::kWarning, .option = "uwire-port-not-merged"}},
    std::pair{
        DiagCode::kWarningAssertSideEffect,
        DiagCodeInfo{
            .kind = DiagKind::kWarning, .option = "assert-side-effect"}},
};

}  // namespace

auto Info(DiagCode code) -> const DiagCodeInfo& {
  for (const auto& [c, info] : kEntries) {
    if (c == code) return info;
  }
  throw InternalError("diag::Info: unknown DiagCode value");
}

auto DiagCodeKind(DiagCode code) -> DiagKind {
  return Info(code).kind;
}

auto EveryDiagCode() -> std::vector<DiagCode> {
  const auto codes = kEntries | std::views::keys;
  return {codes.begin(), codes.end()};
}

}  // namespace lyra::diag
