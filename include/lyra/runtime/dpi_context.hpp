#pragma once

#include <cstdint>

#include "lyra/abi/records.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/application_routine_calls.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

class RuntimeEffects;
class Scope;

// The two ends of the extent a `context` DPI import's call runs inside (LRM
// 35.5.3). Entering makes the scope of the import declaration what the foreign
// side reports -- `decl_scope` where the run constructed it, or the package or
// compilation unit stating `declarations` of itself (LRM Annex H.9.2) -- and
// leaving reports whatever was reported before it. `is_task` says whether the
// import is a task, which decides whether the foreign side may call an exported
// one (LRM 35.8). The standard's subject is the import call chain: a context is
// created when SystemVerilog calls the import and ends when the chain unwinds
// back to it, so what stands for the chain here is the extent the generated
// body brackets its call with.
//
// The chain is state of whatever is running, so two foreign calls suspended on
// different processes never share one, and a call made before any process
// exists -- a variable declaration assignment runs first (LRM 10.5, 26.2) --
// still has one to enter.
void EnterDpiScope(
    RuntimeEffects& effects, Scope* decl_scope, bool is_task,
    base::SourceLocation at);
void EnterNamespaceDpiScope(
    RuntimeEffects& effects, const abi::ScopeDeclarations* declarations,
    bool is_task, base::SourceLocation at);
void LeaveDpiScope(RuntimeEffects& effects);

// The same chain read from the other side of the boundary, where the caller is
// foreign code holding nothing to find the run by. Nothing of the design
// running is not a case of its own: such a query is one no imported subroutine
// reached, which reports no scope exactly as a query from outside a context
// import's call does.
[[nodiscard]] auto CurrentDpiScope() -> CurrentDpiHandle;
auto ReplaceDpiScope(CurrentDpiHandle handle) -> CurrentDpiHandle;

// A string an export hands to the foreign code that called it (LRM Annex
// H.8.10), as characters the chain keeps until the import call that let that
// code in returns.
[[nodiscard]] auto HandStringToForeignCaller(
    RuntimeEffects& effects, const value::String& text) -> const char*;

// LRM 35.5.3: foreign code calls an exported subroutine only from inside the
// call of a `context` import. Where an export is reached from anywhere else,
// this raises that as an error of the design, which the region of the function
// foreign code called settles as it settles any error below it -- reported, the
// run ended and the execution stopped -- so nothing of the design runs. The
// call of a non-context imported function has no boundary where control coming
// back is checked, so the statements after it run until the execution next
// suspends; an imported task's call is checked there, whatever the import.
void RequireAContextImportCall(RuntimeEffects& effects);

// Where the design wrote the context import call foreign code is running under,
// the nearest statement of its own to what that code does wrong. Asked only
// once `RequireAContextImportCall` has passed: a plain import states no extent
// to keep it in (LRM 35.5.3).
[[nodiscard]] auto ImportCallWrittenAt(RuntimeEffects& effects)
    -> base::SourceLocation;

// What `svIsDisabledState` answers (LRM 35.9): 1 while this execution thread is
// disabled -- a disable reached a block it is inside, or its process was
// terminated, which LRM 9.7 counts with a disable -- and 0 otherwise. An
// execution that ended the run is not disabled: the run does not go on past
// it, so nothing asks the foreign side to cooperate, and it answers 0. An
// execution running none of the design's own code has nothing to stop, and
// answers 0.
[[nodiscard]] auto DisableIsActive(RuntimeEffects& effects) -> std::int32_t;

// LRM 35.8: the int an exported task's entry hands its foreign caller, which is
// what `svIsDisabledState` answers. Where the execution ended the run, the
// entry hands back nothing and never returns: the task waits on the foreign
// stack until the run's end releases that stack, as a task waiting inside the
// exported body would be. Foreign code told nothing of the run's end may call
// in for ever, and a simulator exits at `$finish` (LRM 20.2), so it is not
// handed control again. Only an imported task's call has a stack that can
// wait; an exported task reached from anything else answers as an exported
// function does, and the run leaves at that call's boundary.
[[nodiscard]] auto ExportedTaskReturnValue(RuntimeEffects& effects)
    -> std::int32_t;

// `svAckDisabledState` (LRM 35.9 item c): the foreign frame now running says it
// is following the protocol, which is what its boundary holds an imported
// function to before it returns.
void AcknowledgeStop(RuntimeEffects& effects);

// The foreign call of an import has returned, `at` being where the design wrote
// the call: what the foreign side left for its return is settled here, while
// the call is still the innermost. First LRM 35.9's protocol: an imported task,
// a `context` one or not, returns 1 where a disable ends its execution and 0
// otherwise (item b), and an imported function whose execution is disabled
// calls `svAckDisabledState` before returning (item c). A breach is reported
// and ends the run rather than leaving by an effect, since a task returns on a
// stack of its own; the execution leaves where control comes back to the
// design. Then a simulation control task foreign code asked for through
// `vpi_control` runs, as LRM 38.4 says, upon the return, which only a `context`
// import's code may ask for (LRM 35.5.3).
void ImportTaskReturned(
    RuntimeEffects& effects, std::int32_t returned, base::SourceLocation at);
void ContextImportTaskReturned(
    RuntimeEffects& effects, std::int32_t returned, base::SourceLocation at);
void ContextImportFunctionReturned(
    RuntimeEffects& effects, base::SourceLocation at);

// A callback's call has returned (LRM 38.36), which no design statement wrote:
// a simulation control task foreign code asked for through `vpi_control` runs
// now, as LRM 38.4 says, upon the return.
void CallbackReturned(RuntimeEffects& effects);

// Whether foreign code may call an exported subroutine, a task where `is_task`,
// where such a call arrives. LRM 35.5.3 lets an export be called only from
// inside a `context` import's call; that breach has no such call to be placed
// at, so it is raised as the run's own, and the region of the function foreign
// code called settles it. An imported function never calls an exported task
// (LRM 35.8), and no exported subroutine is called at all once the execution is
// in the disabled state (LRM 35.9 item d); a breach of either is reported at
// the call foreign code is running under and ends the run as those above do.
// The call asked about is the innermost `context` import's. A call of any other
// import inside it is not known here, and what an export called from one does
// is unpredictable (LRM 35.5.3).
void CheckExportReachable(RuntimeEffects& effects, bool is_task);

// `vpi_control` asks for `control` once the application routine foreign code
// is running in returns -- a context import's call or a callback's (LRM 38.4)
// -- answering whether one is there to return.
auto RequestControl(RuntimeEffects& effects, ForeignControl control) -> bool;

// Foreign code is about to run (LRM 35): each side hands over the standard
// output it holds, so the two print in the order written.
void BeforeForeignCodeRuns(RuntimeEffects& effects);

}  // namespace lyra::runtime
