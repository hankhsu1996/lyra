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

// What the execution reaching a statement is inside there: the innermost named
// scope, and whether any scope is, named or not, or a subroutine.
struct Surroundings {
  std::optional<hir::ProceduralScopeId> named;
  bool enclosed = false;
};

// Appends to `found` the named scopes at `stmt` and under it, `around` being
// what the execution reaching it is inside.
void Collect(
    const ProceduralScopes& scopes, const hir::ProceduralBody& body,
    hir::StmtId stmt, Surroundings around, std::vector<NamedScope>& found) {
  const hir::StmtData& data = body.stmts.Get(stmt).data;
  Surroundings inside = around;
  if (const std::optional<hir::ProceduralScopeId> scope = ScopeEntered(data)) {
    inside.enclosed = true;
    if (scopes.Get(*scope).source_name.has_value()) {
      found.push_back(
          NamedScope{
              .scope = *scope,
              .outer = around.named,
              .outermost_of_process = !around.enclosed});
      inside.named = scope;
    }
  }
  hir::ForEachChildStmt(
      data,
      [&](hir::StmtId child) { Collect(scopes, body, child, inside, found); },
      [&](hir::StmtId child) {
        Collect(scopes, body, child, Surroundings{}, found);
      });
}

}  // namespace

auto NamedScopesOf(
    const ProceduralScopes& scopes, const hir::ProceduralBody& body)
    -> std::vector<NamedScope> {
  std::vector<NamedScope> found;
  const hir::ProceduralScopeKind root = scopes.Get(body.root_scope).kind;
  Surroundings around{
      .named = std::nullopt,
      .enclosed = root != hir::ProceduralScopeKind::kProcessRoot};
  // A task is itself one, which each execution of its body is inside from its
  // first statement to its last.
  if (root == hir::ProceduralScopeKind::kTask) {
    found.push_back(
        NamedScope{
            .scope = body.root_scope,
            .outer = std::nullopt,
            .outermost_of_process = false});
    around.named = body.root_scope;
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
    if (!held[id.value]) Collect(scopes, body, id, around, found);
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
