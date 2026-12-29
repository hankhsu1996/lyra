#include "lyra/runtime/dpi_context.hpp"

#include <cstdint>
#include <optional>
#include <variant>

#include "lyra/abi/records.hpp"
#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/ambient_run_context.hpp"
#include "lyra/runtime/application_routine_calls.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/dpi_scope_handles.hpp"
#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/finish.hpp"
#include "lyra/runtime/foreign_execution.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/scope_holder.hpp"
#include "lyra/runtime/vpi_time.hpp"
#include "lyra/value/string.hpp"
#include "svdpi.h"

namespace lyra::runtime {

void EnterDpiScope(
    RuntimeEffects& effects, Scope* decl_scope, bool is_task,
    base::SourceLocation at) {
  effects.Running().application_calls.EnterImport(decl_scope, is_task, at);
}

void EnterNamespaceDpiScope(
    RuntimeEffects& effects, const abi::ScopeDeclarations* declarations,
    bool is_task, base::SourceLocation at) {
  effects.Running().application_calls.EnterImport(
      NamespaceObject{.scope_declarations = declarations}, is_task, at);
}

void LeaveDpiScope(RuntimeEffects& effects) {
  // The extent is left on every way out of it, and one of those ways runs with
  // nothing of the design executing: the frame of an execution still suspended
  // when the run ends is released where it stands, which runs the cleanups it
  // was holding open. The chain that entry belonged to is going with it.
  if (RunningState* running = effects.TryRunning(); running != nullptr) {
    running->application_calls.Leave();
  }
}

auto CurrentDpiScope() -> CurrentDpiHandle {
  RunningState* running = AmbientRunContext::Current().Effects().TryRunning();
  if (running == nullptr) {
    return NoDpiScope{};
  }
  return running->application_calls.Current();
}

auto ReplaceDpiScope(CurrentDpiHandle handle) -> CurrentDpiHandle {
  RunningState* running = AmbientRunContext::Current().Effects().TryRunning();
  if (running == nullptr) {
    return NoDpiScope{};
  }
  return running->application_calls.Replace(handle);
}

auto HandStringToForeignCaller(
    RuntimeEffects& effects, const value::String& text) -> const char* {
  return effects.Running().application_calls.HandToForeignCaller(text);
}

auto DisableIsActive(RuntimeEffects& effects) -> std::int32_t {
  return RunningIsDisabled(effects) ? 1 : 0;
}

auto ExportedTaskReturnValue(RuntimeEffects& effects) -> std::int32_t {
  if (const RunningState* running = effects.TryRunning();
      running != nullptr && running->ended_the_run &&
      ForeignExecutionIsRunning()) {
    for (;;) {
      YieldForeignExecution();
    }
  }
  return DisableIsActive(effects);
}

void AcknowledgeStop(RuntimeEffects& effects) {
  if (RunningState* running = effects.TryRunning(); running != nullptr) {
    running->application_calls.AcknowledgeStop();
  }
}

namespace {

// What foreign code asked of the run while the call returning now was the
// innermost, done now that it returns (LRM 38.4), as the design's own task
// would be done where the call is written. A task import returns on a stack of
// its own, so nothing is raised here: the execution leaves at the boundary the
// call returns through, as it does for a departure an export's body owed.
void ActOnRequestedControl(RuntimeEffects& effects, base::SourceLocation at) {
  RunningState* running = effects.TryRunning();
  if (running == nullptr) {
    return;
  }
  const std::optional<ForeignControl> requested =
      running->application_calls.TakeRequestedControl();
  if (!requested.has_value()) {
    return;
  }
  switch (requested->task) {
    case ForeignControl::Task::kFinish:
      FinishWithoutRaising(effects, requested->finish_number, at);
      return;
    case ForeignControl::Task::kStop:
      StopWithoutRaising(effects, requested->finish_number, at);
      return;
  }
  throw InternalError("a requested control names no task");
}

// LRM 35.9: a breach of the disable protocol is a fatal error, reported at the
// import call written at `at`. The execution is recorded as having ended the
// run, since a disable by itself would have it go on past the disabled block,
// and an execution nothing disabled would not leave at all.
void FailOnProtocolBreach(
    RuntimeEffects& effects, base::SourceLocation at,
    const base::DiagMessage& breach) {
  const base::SourceLocationScope bound(at);
  effects.ReportDesignFailure(breach);
  RecordRunningEndedTheRun(effects);
}

}  // namespace

void ImportTaskReturned(
    RuntimeEffects& effects, std::int32_t returned, base::SourceLocation at) {
  // LRM 35.9 item b.
  const bool disabled = RunningIsDisabled(effects);
  if (returned == (disabled ? 1 : 0)) {
    return;
  }
  FailOnProtocolBreach(
      effects, at,
      disabled ? base::DiagMessage(
                     "an imported task returned while its execution thread was "
                     "in the disabled state without returning 1")
               : base::DiagMessage(
                     "an imported task returned {} while its execution thread "
                     "was not in the disabled state",
                     returned));
}

void ContextImportTaskReturned(
    RuntimeEffects& effects, std::int32_t returned, base::SourceLocation at) {
  ImportTaskReturned(effects, returned, at);
  ActOnRequestedControl(effects, at);
}

void ContextImportFunctionReturned(
    RuntimeEffects& effects, base::SourceLocation at) {
  RunningState* running = effects.TryRunning();
  if (RunningIsDisabled(effects) &&
      (running == nullptr ||
       !running->application_calls.InnermostAcknowledgedStop())) {
    // LRM 35.9 item c.
    FailOnProtocolBreach(
        effects, at,
        base::DiagMessage(
            "an imported function returned while its execution thread was in "
            "the disabled state without calling 'svAckDisabledState'"));
  }
  ActOnRequestedControl(effects, at);
}

void CallbackReturned(RuntimeEffects& effects) {
  ActOnRequestedControl(effects, base::SourceLocation{base::kNoSourceLocation});
}

auto RequestControl(RuntimeEffects& effects, ForeignControl control) -> bool {
  RunningState* running = effects.TryRunning();
  return running != nullptr &&
         running->application_calls.RequestControl(control);
}

void CheckExportReachable(RuntimeEffects& effects, bool is_task) {
  RequireAContextImportCall(effects);
  if (is_task &&
      !effects.Running().application_calls.InsideAnImportedTasksCall()) {
    // LRM 35.8.
    FailOnProtocolBreach(
        effects, ImportCallWrittenAt(effects),
        base::DiagMessage(
            "foreign code called an exported task from an imported function"));
    return;
  }
  if (!RunningIsDisabled(effects)) {
    return;
  }
  // LRM 35.9 item d.
  FailOnProtocolBreach(
      effects, ImportCallWrittenAt(effects),
      base::DiagMessage(
          "foreign code called an exported subroutine after its execution "
          "thread entered the disabled state"));
}

void BeforeForeignCodeRuns(RuntimeEffects& effects) {
  effects.Files().BeforeForeignCodeRuns();
}

auto ImportCallWrittenAt(RuntimeEffects& effects) -> base::SourceLocation {
  return effects.Running().application_calls.WrittenAt();
}

void RequireAContextImportCall(RuntimeEffects& effects) {
  const RunningState* running = effects.TryRunning();
  if (running != nullptr && running->application_calls.InsideAnImportCall()) {
    return;
  }
  // LRM 35.5.3, Annex H.9.
  if (running != nullptr && running->application_calls.InsideACallbackCall()) {
    throw SimulationError(
        base::kNoSourceLocation,
        "foreign code called an exported subroutine from a VPI callback, "
        "which is no 'context' import's call");
  }
  throw SimulationError(
      base::kNoSourceLocation,
      "foreign code called an exported subroutine from an imported "
      "subroutine that is not declared 'context'");
}

}  // namespace lyra::runtime

namespace {

// The scope handles this run has given foreign code, which answer the name and
// user-data queries.
auto Handles() -> lyra::runtime::DpiScopeHandles& {
  return lyra::runtime::AmbientRunContext::Current().ScopeHandles();
}

// What foreign code is given for the handle an import call has current: none, a
// scope, which it may pass back from then on, or the address it set, which
// stays no scope.
auto HandOut(const lyra::runtime::CurrentDpiHandle& handle) -> void* {
  return std::visit(
      lyra::Overloaded{
          [](const lyra::runtime::NoDpiScope&) -> void* { return nullptr; },
          [](const lyra::runtime::ScopeHolder& scope) -> void* {
            return Handles().Issue(scope);
          },
          [](const lyra::runtime::UnissuedHandle& unissued) {
            return unissued.address;
          }},
      handle);
}

// The run a time query reads its clock and its precision from.
auto Effects() -> lyra::runtime::RuntimeEffects& {
  return lyra::runtime::AmbientRunContext::Current().Effects();
}

// The unit and the precision a time query about `scope` answers with: those of
// the definition it is, or the simulation's for a null handle (LRM Annex H.13).
// None for an address that is no handle, which the query reports as an error.
auto TimeResolutionAsked(svScope scope) -> std::optional<lyra::TimeResolution> {
  if (scope == nullptr) {
    return lyra::runtime::TimeResolutionOf(Effects(), nullptr);
  }
  const lyra::runtime::ScopeHolder* named = Handles().Find(scope);
  if (named == nullptr) {
    return std::nullopt;
  }
  return lyra::runtime::TimeResolutionOf(
      Effects(), lyra::runtime::ScopeDeclarationsOf(*named).definition);
}

}  // namespace

// The Annex H context, caller, time and disable surface, linked into the
// simulation binary and resolved against the user's C by name. An `svScope` is
// a handle the C layer handed out for a scope. The current scope, and the
// caller's place, are those of the innermost entry of the running import call
// chain; the handles handed out answer the name and user-data queries; a time
// query reports the scope's unit or precision, or the simulation time unit for
// a null scope (LRM H.13); and the two disable entries are how foreign code
// reads and answers the protocol of LRM 35.9. Every entry that answers a scope
// hands it out, which is what makes it one foreign code may pass back. Errors
// follow the svdpi contract -- a null handle, null out slot, or invalid handle
// yields the documented null / -1 -- and nothing here throws across the C
// boundary.
extern "C" {

auto svGetScope() -> svScope {
  return HandOut(lyra::runtime::CurrentDpiScope());
}

// Whether the address is a scope is decided here, where it arrives, because
// only a scope this run handed out is one (LRM Annex H.9.3).
auto svSetScope(const svScope scope) -> svScope {
  const auto given = [&]() -> lyra::runtime::CurrentDpiHandle {
    if (scope == nullptr) return lyra::runtime::NoDpiScope{};
    if (const auto* named = Handles().Find(scope)) return *named;
    return lyra::runtime::UnissuedHandle{.address = scope};
  };
  return HandOut(lyra::runtime::ReplaceDpiScope(given()));
}

auto svGetNameFromScope(const svScope scope) -> const char* {
  return Handles().NameOf(scope);
}

auto svGetScopeFromName(const char* scopeName) -> svScope {
  if (scopeName == nullptr) return nullptr;
  const auto named = Handles().ScopeOfName(scopeName);
  return named.has_value() ? Handles().Issue(*named) : nullptr;
}

auto svPutUserData(const svScope scope, void* userKey, void* userData) -> int {
  return Handles().PutUserData(scope, userKey, userData);
}

auto svGetUserData(const svScope scope, void* userKey) -> void* {
  return Handles().GetUserData(scope, userKey);
}

// Where the design wrote the context import call running now, which the call
// chain keeps for every such call (LRM Annex H.9.3). Outside one there is no
// call to answer for, and a call the design did not write has no place.
auto svGetCallerInfo(const char** fileName, int* lineNumber) -> int {
  const lyra::runtime::RunningState* running = Effects().TryRunning();
  if (running == nullptr || !running->application_calls.InsideAnImportCall()) {
    return 0;
  }
  const lyra::base::SourceLocation written_at =
      running->application_calls.WrittenAt();
  if (!written_at.IsValid()) {
    return 0;
  }
  *fileName = written_at.File();
  *lineNumber = static_cast<int>(written_at.Line());
  return 1;
}

auto svGetTime(const svScope scope, svTimeVal* time) -> int {
  if (time == nullptr) {
    return -1;
  }
  const auto resolution = TimeResolutionAsked(scope);
  if (!resolution.has_value()) {
    return -1;
  }
  // An svTimeVal is an s_vpi_time (LRM Annex H.13).
  return lyra::runtime::FillTime(Effects(), resolution->unit_power, *time) ? 0
                                                                           : -1;
}

auto svGetTimeUnit(const svScope scope, std::int32_t* time_unit) -> int {
  if (time_unit == nullptr) {
    return -1;
  }
  const std::optional<std::int32_t> power =
      TimeResolutionAsked(scope).transform(
          [](const lyra::TimeResolution& asked) -> std::int32_t {
            return asked.unit_power;
          });
  if (!power.has_value()) {
    return -1;
  }
  *time_unit = *power;
  return 0;
}

auto svGetTimePrecision(const svScope scope, std::int32_t* time_precision)
    -> int {
  if (time_precision == nullptr) {
    return -1;
  }
  const std::optional<std::int32_t> power =
      TimeResolutionAsked(scope).transform(
          [](const lyra::TimeResolution& asked) -> std::int32_t {
            return asked.precision_power;
          });
  if (!power.has_value()) {
    return -1;
  }
  *time_precision = *power;
  return 0;
}

auto svIsDisabledState() -> int {
  return lyra::runtime::DisableIsActive(Effects());
}

void svAckDisabledState() {
  lyra::runtime::AcknowledgeStop(Effects());
}

}  // extern "C"
