#pragma once

#include <memory>

#include "lyra/abi/records.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/dpi_scope_handles.hpp"
#include "lyra/runtime/foreign_execution.hpp"

namespace lyra::runtime {

class Scope;
class RuntimeEffects;
class VpiObjectHandles;
class VariablesByStorage;

// The design context in effect for the duration of a running simulation. A
// foreign C function that calls back an exported SV subroutine (LRM 35.5), that
// queries the DPI scope surface (LRM 35.5.3, Annex H), or that calls a VPI
// routine (LRM 38), reaches the runtime with plain C arguments and no design
// pointer, so it has nothing to reach the run from unless the runtime anchors
// it ambiently. This holds the run's effects facade for the executing process
// and time queries, the handles the run has given foreign code -- DPI's to
// scopes, and VPI's to objects -- and the table VPI finds a variable by its
// storage in.
//
// It is an RAII guard over a thread-local slot: installed once around the
// simulation run at the single run entry, and torn down when the run returns.
// The context is valid only while a simulation is running on the current
// thread; a callback on a different thread must install its own.
class AmbientRunContext {
 public:
  AmbientRunContext(Scope& root, RuntimeEffects& effects);
  ~AmbientRunContext();
  AmbientRunContext(const AmbientRunContext&) = delete;
  auto operator=(const AmbientRunContext&) -> AmbientRunContext& = delete;
  AmbientRunContext(AmbientRunContext&&) = delete;
  auto operator=(AmbientRunContext&&) -> AmbientRunContext& = delete;

  [[nodiscard]] auto Effects() const -> RuntimeEffects& {
    return *effects_;
  }

  [[nodiscard]] auto ScopeHandles() -> DpiScopeHandles& {
    return scope_handles_;
  }

  // Held apart, since what a handle refers to is declared against the
  // standard's VPI header, which code a design compiles to never includes.
  [[nodiscard]] auto ObjectHandles() -> VpiObjectHandles& {
    return *object_handles_;
  }

  [[nodiscard]] auto StoredVariables() -> VariablesByStorage& {
    return *stored_variables_;
  }

  static auto Current() -> AmbientRunContext&;

  // The context in effect, or null where no simulation is running on this
  // thread, for a caller that answers that case itself rather than as an
  // error of the design.
  static auto TryCurrent() -> AmbientRunContext*;

 private:
  RuntimeEffects* effects_;
  DpiScopeHandles scope_handles_;
  std::unique_ptr<VpiObjectHandles> object_handles_;
  std::unique_ptr<VariablesByStorage> stored_variables_;
};

// The scope a module-scoped exported subroutine runs against: the current DPI
// scope of the process whose foreign call is executing (LRM 35.5.3). It is the
// instance the foreign call chain established -- the calling context import's
// scope, or one svSetScope redirected to -- and is the exported method's
// receiver. Throws where no context import's call is running, or where one is
// and no scope is current -- an import declared in a package with no
// svSetScope -- both of which LRM 35.5.3 makes an error. It also throws where
// svSetScope was given a handle the simulation never handed out, which is no
// scope and cannot be read as one.
auto CurrentExportScope() -> Scope*;

// The entry `scope` publishes for the exported subroutine of this name, with
// its prototype erased. Throws when the scope publishes none: LRM 35.5.3 lets
// an export be called directly only from an import declared in the same scope,
// and lets svSetScope redirect only to a scope that declares it, and both are
// obligations on the foreign side that nothing on this side can establish.
auto FindExportEntry(Scope* scope, const char* subroutine) -> abi::ErasedEntry;

// Runs an exported SV task's body to completion and hands back its completion
// payload. A foreign C caller of an exported task (LRM 35.8) is not a
// coroutine, so it cannot `co_await` the body the way an SV enabler does; its
// wrapper drives the body here instead, on the stack the foreign call is
// running on. The body runs as the process that entered that call (LRM 9.5),
// as that thread's innermost frame, which is what a disable and process control
// from outside act on while the body waits (LRM 9.6.2, 9.7). Whatever left the
// body leaves from here too, and the entry's own region receives it before it
// can reach the foreign frame.
template <class T>
auto RunExportedTaskToCompletion(Coroutine<T> task) -> T {
  Activation& body = *task.Token();
  body.thread = &CurrentForeignThread();
  EnterActivation(body);
  DriveOnForeignStack(body);
  LeaveActivation(body);
  return task.Handle().promise().Take();
}

}  // namespace lyra::runtime
