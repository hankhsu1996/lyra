#pragma once

#include <optional>
#include <span>
#include <vector>

#include "lyra/base/registry.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

// A block, a fork or a task the source named, which a `disable` can name (LRM
// 9.6.2), as an execution of its body stands inside it: `outer` is the next one
// around it that the same execution is inside, none where it is the outermost.
// A thread a fork starts and an action an assertion runs later are executions
// of their own, so what is around the statement that started one is around none
// of what it runs.
//
// `outermost_of_process` is whether it is the outermost scope of the process
// executing it, whose disable clears what that process has pending (LRM 16.4.4,
// 16.14.6.4): no scope is around it there, one the source left unnamed
// included. A scope of a subroutine never is, since the process calling the
// subroutine only passes through it.
struct NamedScope {
  hir::ProceduralScopeId scope;
  std::optional<hir::ProceduralScopeId> outer;
  bool outermost_of_process = false;
};

// The named scopes of `body` an execution can stand inside, each after the one
// around it. A function is in none of them for itself, since no `disable` names
// a function (LRM 9.6.2).
[[nodiscard]] auto NamedScopesOf(
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    const hir::ProceduralBody& body) -> std::vector<NamedScope>;

// Whether an execution running `stmt`, a statement of `body`, can come to stand
// inside one of `named`, the named scopes of `body`, that `stmt` holds.
[[nodiscard]] auto EntersNamedScope(
    std::span<const NamedScope> named, const hir::ProceduralBody& body,
    hir::StmtId stmt) -> bool;

}  // namespace lyra::lowering::hir_to_mir
