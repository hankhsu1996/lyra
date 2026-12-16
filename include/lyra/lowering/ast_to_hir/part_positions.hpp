#pragma once

#include <cstddef>
#include <cstdint>
#include <map>
#include <span>
#include <unordered_map>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/support/event_edge.hpp"

namespace slang::ast {
class Expression;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

class UnitLowerer;

// What a scope under construction has built of the numbers its code's static
// prefixes name that differ between its objects: each index read, by the
// selector it reads, so a selector the front end holds equivalent to one
// already read is that one; each expression, by a hash of what it computes,
// so one computing what another already does is that one; and each number it
// derives.
struct DerivedNumbers {
  struct IndexRead {
    const slang::ast::Expression* selector = nullptr;
    hir::ExprId index;
  };
  std::vector<IndexRead> indices;
  std::unordered_multimap<std::size_t, hir::ExprId> built;
  std::map<hir::ExprId, hir::DerivedPositionId> derived;
};

// The part of its cell the static prefix `written` names (LRM 11.5.3), lowered
// as `lowered` where `frame` stands: each select's index, a constant
// expression (LRM 11.2.1), numbered as the type it selects from numbers its
// parts (LRM 7.4.5, 7.6, 11.5.1). A number every object built from the code
// names alike is that number; one that differs between them, its index
// reading a genvar or a parameter, the scope the code belongs to derives from
// what each object is constructed with. `bound_by_a_call` says the cell is a
// `ref` formal, whose actual may be a part no write says the change of (LRM
// 13.5.2), and `watched_for` what of the part its reader is told of: the edge
// a wait on it waits for (LRM 9.4.2), or any change.
auto PartPositionsOf(
    UnitLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::Expression& written, hir::ExprId lowered,
    bool bound_by_a_call, support::EventEdge watched_for)
    -> diag::Result<hir::PartPositions>;

// The part `path`, a descent a scope published into a member of type `root`,
// names of that member (LRM 23.2.2.2): each selector's constant index
// numbered as the type it selects from numbers its parts.
auto PublishedPathPositionsOf(
    const hir::CompilationUnit& unit, hir::TypeId root,
    std::span<const hir::PublishedSelector> path) -> hir::PartPositions;

// The part the static prefix `written`, lowered as `lowered`, names of the
// place `place` of what the name a view defines as `meaning`, in the scope
// class `scope`, stands for (LRM 25.5.4): the part of that place's declaration
// the view's own expression names, and of it what the prefix selects -- of a
// joined name, the bits of each place a select of the join covers (LRM
// 11.4.12, 11.5.1) -- for a reader told of `watched_for` of the part: the edge
// a wait on it waits for (LRM 9.4.2), or any change.
auto ViewPlacePositionsOf(
    UnitLowerer& lowerer, const WalkFrame& frame,
    const hir::ScopeClassSignature& scope, const hir::ViewDefinedPlace& meaning,
    std::uint32_t place, const slang::ast::Expression& written,
    hir::ExprId lowered, support::EventEdge watched_for)
    -> diag::Result<hir::PartPositions>;

}  // namespace lyra::lowering::ast_to_hir
