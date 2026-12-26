#include "lyra/runtime/ambient_run_context.hpp"

#include <memory>
#include <string_view>
#include <variant>

#include "lyra/abi/records.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/application_routine_calls.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/dpi_context.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/scope_holder.hpp"
#include "lyra/runtime/vpi_object.hpp"
#include "lyra/runtime/vpi_variable.hpp"
#include "lyra/value/constant_span.hpp"

namespace lyra::runtime {

namespace {

auto CurrentSlot() -> AmbientRunContext*& {
  static thread_local AmbientRunContext* context = nullptr;
  return context;
}

// The entry published under `name`, or null when the table holds none.
auto FindInCallableTable(
    value::ConstantSpan<abi::ScopeCallable> table, std::string_view name)
    -> abi::ErasedEntry {
  for (const abi::ScopeCallable& published : table.Entries()) {
    if (published.name == name) {
      return published.entry;
    }
  }
  return nullptr;
}

// The scope foreign code's call of an export is resolved in (LRM 35.5.3): the
// one the running `context` import's call has current. Raises where there is no
// such call, and where 'svSetScope' left the call none -- a null handle, or an
// address that is no handle, which nothing reads through (LRM Annex H.9.3).
auto ScopeExportsAreReachedIn() -> ScopeHolder {
  RuntimeEffects& effects = AmbientRunContext::Current().Effects();
  RequireAContextImportCall(effects);
  return std::visit(
      Overloaded{
          [](const ScopeHolder& scope) { return scope; },
          [&](const NoDpiScope&) -> ScopeHolder {
            const base::SourceLocationScope bound(ImportCallWrittenAt(effects));
            throw SimulationError(
                "a DPI export was reached without a scope; 'svSetScope' was "
                "given a null handle, and an export is found only in a scope");
          },
          [&](const UnissuedHandle&) -> ScopeHolder {
            const base::SourceLocationScope bound(ImportCallWrittenAt(effects));
            throw SimulationError(
                "a DPI export was reached under a handle 'svSetScope' was "
                "given that no DPI function returned; a scope handle is only "
                "what 'svGetScope', 'svSetScope' or 'svGetScopeFromName' "
                "returned");
          }},
      CurrentDpiScope());
}

}  // namespace

AmbientRunContext::AmbientRunContext(Scope& root, RuntimeEffects& effects)
    : effects_(&effects),
      scope_handles_(root, effects),
      object_handles_(std::make_unique<VpiObjectHandles>()),
      stored_variables_(std::make_unique<VariablesByStorage>()) {
  CurrentSlot() = this;
}

AmbientRunContext::~AmbientRunContext() {
  CurrentSlot() = nullptr;
}

auto AmbientRunContext::TryCurrent() -> AmbientRunContext* {
  return CurrentSlot();
}

auto AmbientRunContext::Current() -> AmbientRunContext& {
  if (CurrentSlot() == nullptr) {
    // LRM 35.5.3.
    throw SimulationError(
        base::kNoSourceLocation,
        "a DPI export was reached with no simulation running, and an exported "
        "subroutine is callable only from a foreign call the simulation "
        "made");
  }
  return *CurrentSlot();
}

auto CurrentExportScope() -> Scope* {
  return std::visit(
      Overloaded{
          [](Scope* scope) { return scope; },
          [](const NamespaceObject&) -> Scope* { return nullptr; }},
      ScopeExportsAreReachedIn());
}

auto FindExportEntry(const char* subroutine) -> abi::ErasedEntry {
  const ScopeHolder scope = ScopeExportsAreReachedIn();
  if (abi::ErasedEntry entry = FindInCallableTable(
          ScopeDeclarationsOf(scope).exports, std::string_view{subroutine})) {
    return entry;
  }
  // LRM 35.5.3.
  const base::SourceLocationScope bound(
      ImportCallWrittenAt(AmbientRunContext::Current().Effects()));
  throw SimulationError(
      "DPI export '{}' was entered under scope '{}', which declares no such "
      "export; an export is callable directly only from an import of its own "
      "scope, and 'svSetScope' must name a scope that declares it",
      subroutine, QualifiedNameOf(scope));
}

}  // namespace lyra::runtime
