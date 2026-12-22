#pragma once

#include <functional>
#include <optional>
#include <span>
#include <string>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// LRM 12.7.3 `foreach`, as one ordinary loop per iterated dimension, nested
// outermost first. What a dimension's loop counts follows from the array's
// type there:
//
//   int a [2:5];        foreach (a[i])   i runs 2 through 5
//   int d [];           foreach (d[i])   i runs 0 up to a size read once, on
//                                        entry to the dimension
//   int m [string];     foreach (m[k])   k takes each stored key in order
//   int j [][];         foreach (j[r, c])  c's size is read from j[r], inside
//                                          the loop over r
//
// A `continue` in the body is the innermost loop's own, which advances to the
// next tuple of indices; a `break` leaves every loop, so it names the outermost
// one (LRM 12.8).
auto LowerForeachStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ForeachStmt& f) -> diag::Result<mir::Stmt>;

// What a `foreach` runs once per tuple of indices, lowered into a scope of its
// own under `frame`, where a `break` leaves every loop through `leaves`.
using ForeachPass =
    std::function<diag::Result<mir::Block>(const WalkFrame&, BreakTarget&)>;

// The loops of a `foreach` over the array `array` binding `loop_vars`, the
// same loops a `foreach` statement has, each pass running `pass`: what a
// `foreach` constraint (LRM 18.5.7) states once per tuple of indices too.
auto LowerForeachLoops(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    hir::ExprId array,
    std::span<const std::optional<hir::ProceduralVarId>> loop_vars,
    const ForeachPass& pass) -> diag::Result<mir::Stmt>;

// Whether a `foreach` over an array of `type` binding `loop_vars` reads the
// array to know which indices it visits, as it does where some dimension it
// iterates has a size or keys the running program holds, rather than a declared
// range (LRM 12.7.3).
[[nodiscard]] auto ForeachReadsArray(
    const UnitLowerer& unit_lowerer, hir::TypeId type,
    std::span<const std::optional<hir::ProceduralVarId>> loop_vars) -> bool;

// The type an index of the outermost dimension of `type` is held in as a
// `foreach` visits it: an associative array's index type, and an `int` for
// every dimension indexed by position (LRM 12.7.3). An associative array whose
// index is a wildcard has none, since no `foreach` visits it (LRM 7.8.1).
[[nodiscard]] auto IndexTypeOf(
    const UnitLowerer& unit_lowerer, hir::TypeId type)
    -> std::optional<mir::TypeId>;

// The one loop of a `foreach` over the outermost dimension of `type`, standing
// in `frame`'s block: `body_scope` runs once for each index the dimension
// holds, left where `index` names, which holds a value of the dimension's index
// type. The indices are the declared range's, 0 up to the count of a value
// whose size the running program holds, or the keys an associative array holds
// (LRM 12.7.3); `value` is the value of `type` in the frame where it is read,
// which only the latter two read. Each is asked for in the frame of the step
// that names it, since a node belongs to the block it is added to, and `index`
// evaluates nothing. A count read ahead of the loop is appended to `frame`'s
// block, whose statements therefore run before the returned loop.
[[nodiscard]] auto BuildDimensionLoopStmt(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::TypeId type,
    const std::function<mir::ExprId(const WalkFrame&)>& value,
    const std::function<AccessPath(const WalkFrame&)>& index,
    mir::BlockId body_scope, std::optional<mir::LabelId> break_label)
    -> mir::Stmt;

// Whether the array `array` names, of `type`, holds an element at `index` in
// its outermost dimension, as a machine boolean appended to `frame`'s block:
// `index` is one of the indices a `foreach` over the dimension would visit, and
// has no unknown bit (LRM 7.4.5, 7.8.6, 7.10.1). Neither `array` nor `index`
// evaluates anything.
[[nodiscard]] auto BuildHoldsIndexExpr(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::TypeId type,
    const AccessPath& array, mir::ExprId index) -> mir::ExprId;

// What a read of the array or string `array` names, of `type`, gives at an
// index its outermost dimension does not hold, a value of `element`, the type
// of what the read selects, appended to `frame`'s block and reporting nothing:
// the value a `default:` clause gave an associative array, where one did, and
// otherwise that type's default, 0 for a character of a string (LRM 6.16,
// 7.4.5, 7.8.6, 7.9.11). `array` evaluates nothing.
[[nodiscard]] auto BuildAbsentElementExpr(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::TypeId type,
    const AccessPath& array, mir::TypeId element) -> mir::ExprId;

}  // namespace lyra::lowering::hir_to_mir
