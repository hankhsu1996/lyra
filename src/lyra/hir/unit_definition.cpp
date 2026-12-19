#include "lyra/hir/unit_definition.hpp"

#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/support/scope_execution.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::hir {

auto RootsAnObject(const UnitDefinition& definition) -> bool {
  return std::visit(
      Overloaded{
          [](const DesignElementDefinition&) { return true; },
          [](const PackageDefinition&) { return false; },
          [](const CompilationUnitScope&) { return false; },
          [](const ClassSpecialization&) { return false; },
          [](const ToolText&) { return false; },
          [](const DesignRoot&) { return true; }},
      definition.form);
}

auto DefinitionKindOf(DesignElementKind kind) -> support::DefinitionKind {
  switch (kind) {
    case DesignElementKind::kModule:
      return support::DefinitionKind::kModule;
    case DesignElementKind::kInterface:
      return support::DefinitionKind::kInterface;
    case DesignElementKind::kProgram:
      return support::DefinitionKind::kProgram;
  }
  throw InternalError("hir::DefinitionKindOf: a design element of no kind");
}

auto ExecutionOf(DesignElementKind kind) -> support::ScopeExecution {
  return support::ExecutionOf(DefinitionKindOf(kind));
}

auto ExecutionOf(const UnitDefinition& definition) -> support::ScopeExecution {
  const auto* element = std::get_if<DesignElementDefinition>(&definition.form);
  return element == nullptr ? support::ScopeExecution::kDesign
                            : ExecutionOf(element->kind);
}

auto IsProgram(const UnitDefinition& definition) -> bool {
  switch (ExecutionOf(definition)) {
    case support::ScopeExecution::kProgram:
      return true;
    case support::ScopeExecution::kDesign:
      return false;
  }
  throw InternalError("hir::IsProgram: an execution of no kind");
}

auto IsNamespaceObject(const UnitDefinition& definition) -> bool {
  return std::visit(
      Overloaded{
          [](const DesignElementDefinition&) { return false; },
          [](const PackageDefinition&) { return true; },
          [](const CompilationUnitScope&) { return true; },
          [](const ClassSpecialization&) { return false; },
          [](const ToolText&) { return false; },
          [](const DesignRoot&) { return false; }},
      definition.form);
}

}  // namespace lyra::hir
