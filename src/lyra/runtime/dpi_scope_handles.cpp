#include "lyra/runtime/dpi_scope_handles.hpp"

#include <optional>
#include <string_view>
#include <variant>

#include "lyra/abi/records.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/hierarchical_name.hpp"
#include "lyra/runtime/name_lookup.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/runtime/scope_holder.hpp"

namespace lyra::runtime {

namespace {

// The address the run knows `scope` by: that of a constructed scope itself, or
// of what a package or compilation unit states of itself, each one per run.
auto ObjectAddressOf(const ScopeHolder& scope) -> const void* {
  return std::visit(
      Overloaded{
          [](const Scope* constructed) -> const void* { return constructed; },
          [](const NamespaceObject& ns) -> const void* {
            return ns.scope_declarations;
          }},
      scope);
}

}  // namespace

DpiScopeHandles::DpiScopeHandles(Scope& root, RuntimeEffects& effects)
    : root_(&root), effects_(&effects) {
}

auto DpiScopeHandles::Issue(const ScopeHolder& scope) -> void* {
  const auto [at, added] =
      issued_.try_emplace(ObjectAddressOf(scope), IssuedScope{.scope = scope});
  IssuedScope* issued = &at->second;
  if (added) by_handle_.emplace(issued, issued);
  return issued;
}

auto DpiScopeHandles::Find(const void* handle) const -> const ScopeHolder* {
  const auto it = by_handle_.find(handle);
  return it == by_handle_.end() ? nullptr : &it->second->scope;
}

auto DpiScopeHandles::NameOf(const void* handle) -> const char* {
  const auto it = by_handle_.find(handle);
  if (it == by_handle_.end()) {
    return nullptr;
  }
  IssuedScope& issued = *it->second;
  if (!issued.name.has_value()) {
    issued.name = QualifiedNameOf(issued.scope);
  }
  return issued.name->c_str();
}

auto DpiScopeHandles::ScopeOfName(std::string_view name) const
    -> std::optional<ScopeHolder> {
  const std::optional<HierarchicalName> read = ReadHierarchicalName(name);
  if (!read.has_value()) return std::nullopt;
  const auto from_root = [&]() -> std::optional<ScopeHolder> {
    const ScopeReached reached = LongestNamedPrefix(*root_, read->parts);
    if (reached.parts != read->parts.size()) return std::nullopt;
    return reached.scope;
  };
  const auto package =
      [&](std::string_view identifier) -> std::optional<ScopeHolder> {
    const abi::ScopeDeclarations* declared =
        AsRuntime(*effects_).Names().PackageNamed(identifier);
    if (declared == nullptr) return std::nullopt;
    return NamespaceObject{.scope_declarations = declared};
  };
  return std::visit(
      Overloaded{
          [&](const BeginsUnstated&) -> std::optional<ScopeHolder> {
            if (const auto scope = from_root()) return scope;
            const auto lone = LoneIdentifierOf(read->parts);
            return lone.has_value() ? package(*lone) : std::nullopt;
          },
          [&](const BeginsAtRoot&) { return from_root(); },
          // A package declares no scope a run constructs (LRM 26.2), so a
          // longer name names none.
          [&](const BeginsInPackage& begins) -> std::optional<ScopeHolder> {
            return read->parts.empty() ? package(begins.package) : std::nullopt;
          }},
      read->beginning);
}

auto DpiScopeHandles::PutUserData(const void* handle, void* key, void* data)
    -> int {
  const auto it = by_handle_.find(handle);
  if (it == by_handle_.end() || key == nullptr || data == nullptr) {
    return -1;
  }
  it->second->user_data[key] = data;
  return 0;
}

auto DpiScopeHandles::GetUserData(const void* handle, void* key) const
    -> void* {
  const auto it = by_handle_.find(handle);
  if (it == by_handle_.end()) {
    return nullptr;
  }
  const auto stored = it->second->user_data.find(key);
  return stored == it->second->user_data.end() ? nullptr : stored->second;
}

}  // namespace lyra::runtime
