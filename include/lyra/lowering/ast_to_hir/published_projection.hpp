#pragma once

#include <span>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::ast_to_hir {

// The same descent with every type answered out of this unit's pool, for a
// caller reading a path straight off another unit's signature, where the types
// index that signature's storage. A caller reading one out of the record this
// unit took from a signature needs none of this: taking the record is where
// those types were answered.
auto ImportPublishedPath(
    UnitLowerer& unit_lowerer, const hir::UnitSignature& signature,
    std::span<const hir::PublishedSelector> path)
    -> std::vector<hir::PublishedSelector>;

// The reference to the part a connection point stands for: `base`, which
// reaches the whole of the member the declaring unit published, with the
// descent that unit stated applied on top (LRM 23.2.2.2, 25.5.4), each step
// written into `exprs` with its coordinates of type `int_type`. A point naming
// a whole declaration descends no steps, so what comes back is `base` as it
// stands. Every coordinate is the one the declaring unit wrote and resolves
// against the value it descends into, so nothing here synthesizes a storage
// position; every type on `path` is already the reader's.
auto ProjectPublishedPath(
    base::Arena<hir::Expr, hir::ExprId>& exprs, hir::TypeId int_type,
    std::span<const hir::PublishedSelector> path, hir::Expr base,
    source::SpanId span) -> hir::Expr;

// The expression of type `type` a port stands for, given the reference to each
// part its expression joins, most significant first (LRM 23.2.2.2). A single
// part already of that type is the port, and any other is a concatenation,
// which gives what it joins a type of its own (LRM 11.4.12).
auto JoinPublishedParts(
    base::Arena<hir::Expr, hir::ExprId>& exprs, hir::TypeId type,
    std::vector<hir::ExprId> parts, source::SpanId span) -> hir::ExprId;

}  // namespace lyra::lowering::ast_to_hir
