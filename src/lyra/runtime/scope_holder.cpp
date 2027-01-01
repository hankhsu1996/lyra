#include "lyra/runtime/scope_holder.hpp"

#include <string>
#include <variant>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/scope.hpp"

namespace lyra::runtime {

auto ScopeDeclarationsOf(const ScopeHolder& holder)
    -> const abi::ScopeDeclarations& {
  return std::visit(
      Overloaded{
          [](Scope* scope) -> const abi::ScopeDeclarations& {
            return scope->Declarations();
          },
          [](const NamespaceObject& ns) -> const abi::ScopeDeclarations& {
            return *ns.scope_declarations;
          }},
      holder);
}

auto InstanceOf(const ScopeHolder& holder) -> GcObject* {
  return std::visit(
      Overloaded{
          [](Scope* scope) -> GcObject* { return scope; },
          [](const NamespaceObject&) -> GcObject* { return nullptr; }},
      holder);
}

namespace {

void VisitFrom(
    Scope& scope, const base::FunctionRef<void(const ScopeHolder&)>& visit) {
  visit(&scope);
  scope.ForEachChild([&](Scope& child) { VisitFrom(child, visit); });
}

}  // namespace

void ForEachScopeHolder(
    Runtime& runtime, base::FunctionRef<void(const ScopeHolder&)> visit) {
  for (const abi::ScopeDeclarations* const ns : runtime.Namespaces()) {
    visit(NamespaceObject{.scope_declarations = ns});
  }
  runtime.DesignRoot().ForEachChild([&](Scope& top) { VisitFrom(top, visit); });
}

auto NamespaceFullName(const NamespaceObject& ns) -> std::string {
  return std::string(ns.scope_declarations->definition->name) + "::";
}

auto QualifiedNameOf(const ScopeHolder& holder) -> std::string {
  return std::visit(
      Overloaded{
          [](Scope* scope) {
            return std::string(scope->HierarchicalPath().View());
          },
          [](const NamespaceObject& ns) { return NamespaceFullName(ns); }},
      holder);
}

}  // namespace lyra::runtime
