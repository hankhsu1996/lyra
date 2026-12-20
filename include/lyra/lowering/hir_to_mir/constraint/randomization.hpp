#pragma once

#include <functional>
#include <optional>
#include <span>
#include <string>
#include <string_view>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

class ProcessLowerer;
class UnitLowerer;

// A variable named by the reference the local `local` holds, of
// `reference_type`, to storage of `type`: read as the reference each time it
// is handed on, or as that storage.
struct NamedReference {
  mir::LocalId local;
  mir::TypeId reference_type;
  mir::TypeId type;

  [[nodiscard]] auto Reference(mir::Builder block) const -> mir::ExprId {
    return block.ReadLocal(local, reference_type);
  }
  [[nodiscard]] auto Storage(
      const mir::CompilationUnit& unit, mir::Builder block) const
      -> mir::ExprId {
    return block.Add(block.WrapperContents(unit.types, Reference(block), type));
  }
};

// The walk of a random variable (LRM 18.4) for what `begin` begins it for,
// which names the declared variable whole: begun there, taken by each of
// `enter` into the part `part` names, that part made by its own type's code --
// each element of an array and each random member of a structure in turn, at
// any depth -- and named to the problem where it is a value, then ended;
// `problem` reads the call's problem, once for each step that is handed it.
void AppendRandomWalk(
    const mir::CompilationUnit& unit, mir::Builder block,
    const std::function<mir::ExprId()>& problem, const RandomWalkCall& begin,
    std::span<const RandomWalkCall> enter, const NamedReference& part);

// The name the mode of the static constraint block `block` is kept under, which
// is the mode of `introducer`, the class that introduced it (LRM 18.5.10): the
// unit declaring the class, the class's path in it, and the block's name, so
// every unit naming the block names the one mode.
[[nodiscard]] auto StaticConstraintModeKey(
    const hir::CompilationUnit& unit, hir::ClassId introducer,
    std::string_view block) -> std::string;

// What a constraint block states (LRM 18.5), in the body of the method it is.
[[nodiscard]] auto LowerConstraintStmt(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    std::optional<std::string> label, const hir::ConstraintStmt& stmt)
    -> diag::Result<mir::Stmt>;

// A call of `randomize()` (LRM 18.6.1, 18.7, 18.11, 18.12): the steps of the
// call, in a block answering its result.
[[nodiscard]] auto LowerRandomizeExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandomizeExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;

// `rand_mode()` and `constraint_mode()` (LRM 18.8, 18.9).
[[nodiscard]] auto LowerRandModeSetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandModeSetExpr& call) -> diag::Result<mir::Expr>;
[[nodiscard]] auto LowerRandModeGetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandModeGetExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;
[[nodiscard]] auto LowerConstraintModeSetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::ConstraintModeSetExpr& call) -> diag::Result<mir::Expr>;
[[nodiscard]] auto LowerConstraintModeGetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::ConstraintModeGetExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
