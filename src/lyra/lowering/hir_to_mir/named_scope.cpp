#include "lyra/lowering/hir_to_mir/named_scope.hpp"

#include <algorithm>
#include <optional>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/registry.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using ProceduralScopes =
    base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>;

// The scope an execution running `data` is inside while it does, where `data`
// is a block or a fork.
auto ScopeEntered(const hir::StmtData& data)
    -> std::optional<hir::ProceduralScopeId> {
  if (const auto* block = std::get_if<hir::BlockStmt>(&data)) {
    return block->scope;
  }
  if (const auto* fork = std::get_if<hir::ForkStmt>(&data)) {
    return fork->scope;
  }
  return std::nullopt;
}

// Appends to `found` the named scopes at `stmt` and under it, `outer` being the
// one the execution reaching it is inside.
void Collect(
    const ProceduralScopes& scopes, const hir::ProceduralBody& body,
    hir::StmtId stmt, std::optional<hir::ProceduralScopeId> outer,
    std::vector<NamedScope>& found) {
  const hir::StmtData& data = body.stmts.Get(stmt).data;
  std::optional<hir::ProceduralScopeId> inside = outer;
  if (const std::optional<hir::ProceduralScopeId> scope = ScopeEntered(data);
      scope.has_value() && scopes.Get(*scope).source_name.has_value()) {
    found.push_back(NamedScope{.scope = *scope, .outer = outer});
    inside = scope;
  }
  hir::ForEachChildStmt(
      data,
      [&](hir::StmtId child) { Collect(scopes, body, child, inside, found); },
      [&](hir::StmtId child) {
        Collect(scopes, body, child, std::nullopt, found);
      });
}

}  // namespace

auto NamedScopesOf(
    const ProceduralScopes& scopes, const hir::ProceduralBody& body)
    -> std::vector<NamedScope> {
  std::vector<NamedScope> found;
  // A task is itself one, which each execution of its body is inside from its
  // first statement to its last.
  std::optional<hir::ProceduralScopeId> outer;
  if (scopes.Get(body.root_scope).kind == hir::ProceduralScopeKind::kTask) {
    found.push_back(
        NamedScope{.scope = body.root_scope, .outer = std::nullopt});
    outer = body.root_scope;
  }
  // The statements a body starts at are those no other statement holds, since
  // its owner names each of them.
  std::vector<bool> held(body.stmts.size(), false);
  for (const hir::StmtId id : body.stmts.Ids()) {
    hir::ForEachChildStmt(body.stmts.Get(id).data, [&](hir::StmtId child) {
      held[child.value] = true;
    });
  }
  for (const hir::StmtId id : body.stmts.Ids()) {
    if (!held[id.value]) Collect(scopes, body, id, outer, found);
  }
  return found;
}

auto EntersNamedScope(
    std::span<const NamedScope> named, const hir::ProceduralBody& body,
    hir::StmtId stmt) -> bool {
  const hir::StmtData& data = body.stmts.Get(stmt).data;
  const std::optional<hir::ProceduralScopeId> scope = ScopeEntered(data);
  bool enters = scope.has_value() &&
                std::ranges::contains(named, *scope, &NamedScope::scope);
  hir::ForEachChildStmt(
      data,
      [&](hir::StmtId child) {
        enters = enters || EntersNamedScope(named, body, child);
      },
      [](hir::StmtId) {});
  return enters;
}

}  // namespace lyra::lowering::hir_to_mir
