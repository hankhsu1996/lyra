#pragma once

#include <string>
#include <variant>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"

namespace lyra::runtime {

class GcObject;
class Runtime;
class Scope;

// A package or the compilation unit's scope (LRM 37.10): one object of the
// run, stated by what its unit hands the library.
struct NamespaceObject {
  const abi::ScopeDeclarations* scope_declarations = nullptr;

  auto operator==(const NamespaceObject&) const -> bool = default;
};

// A scope the run knows: one it constructed, or a package or compilation unit.
// A declaration the run makes no object of its own for is held by the nearest
// one around it.
using ScopeHolder = std::variant<Scope*, NamespaceObject>;

// What `holder` states of itself.
[[nodiscard]] auto ScopeDeclarationsOf(const ScopeHolder& holder)
    -> const abi::ScopeDeclarations&;

// The object whose storage `holder`'s data objects are: the scope, none for a
// namespace, whose unit holds them.
[[nodiscard]] auto InstanceOf(const ScopeHolder& holder) -> GcObject*;

// Hands `visit` every holder of `runtime`'s design: each namespace, then each
// scope before those it holds.
void ForEachScopeHolder(
    Runtime& runtime, base::FunctionRef<void(const ScopeHolder&)> visit);

// The full name of `ns`, its name followed by the `::` a name inside it is
// written after (LRM 37.10).
[[nodiscard]] auto NamespaceFullName(const NamespaceObject& ns) -> std::string;

// The fully qualified name of `holder`: a scope's hierarchical one (LRM
// 21.2.1.5), and a namespace's full name.
[[nodiscard]] auto QualifiedNameOf(const ScopeHolder& holder) -> std::string;

}  // namespace lyra::runtime
