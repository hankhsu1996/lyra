#pragma once

// Lowering of primary-expression leaves (LRM 11.4.1): literals -- integer,
// string, time, real -- and every form of reference to a named value, which
// `PrimaryExpr` is the sum over and which is dispatched here as one family.

#include <optional>
#include <string_view>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

auto LowerHirPrimaryExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::Primary& p,
    mir::TypeId result_type) -> diag::Result<mir::Expr>;

// Which storage the member of the design hierarchy `expr` names was declared
// as: one named by a route, through a virtual interface (LRM 25.9), or by the
// name a modport gives one place (LRM 25.5.4), whose member it lies in. Nothing
// where `expr` names no such member.
[[nodiscard]] auto PublishedStorageOf(
    const ExprLowerer& lowerer, const hir::Expr& expr)
    -> std::optional<hir::PublishedStorage>;

// Whether `expr` names a constant a scope holds, whose value nothing changes
// once the design is built: a parameter, a local parameter, a specify parameter
// (LRM 6.20) or the index a generate block was built at (LRM 27.4). What the
// value is differs from one instance to the next.
[[nodiscard]] auto NamesConstant(
    const ExprLowerer& lowerer, const hir::Expr& expr) -> bool;

// A value reference reaches its endpoint's observable cell as an lvalue; the
// dispatcher dereferences it to reach the storage the cell stands for. Every
// route funnels through the one endpoint binding, so read and write share
// exactly the reach that observation does.
auto LowerRoutedValueRefExpr(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::RoutedValueRef& reference) -> mir::Expr;

// The storage a variable a body declares is reached at, named in the frame's
// block: its cell where it has one, the local itself where it is the value.
// Whichever of the body's storage classes holds the variable (LRM 6.21), this
// is the one way it is reached, whether the source names it or a construct
// reads and writes it unnamed. The expression evaluates nothing.
auto LowerProceduralVarRefExpr(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    hir::ProceduralVarId var) -> mir::Expr;

// Translate a folded HIR integral constant to its MIR form. Shared by
// primary-literal lowering and member-default materialization.
auto LowerHirIntegralConstant(const hir::IntegralConstant& c)
    -> mir::IntegralConstant;

// A string literal's text at `type`. At an integral type it is the integer
// constant of its bytes, as every SV string literal is (LRM 5.9); at a string
// type it is the string the text constructs.
[[nodiscard]] auto BuildStringLiteral(
    const mir::CompilationUnit& unit, mir::Builder block, std::string_view text,
    mir::TypeId type) -> mir::Expr;

// The cell a static class property is reached through (LRM 8.9). It belongs to
// the type rather than to an object of it, so it is reached without a receiver:
// in a run-time class `lowerer` reaches, where the class is a type of
// instances (LRM 8.25), and otherwise in the cell the class keeps.
auto LowerStaticPropertyRefExpr(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::StaticPropertyRef& r) -> mir::Expr;

// The cell a variable of some unit's namespace is reached through (LRM 26.2).
auto LowerNamespaceValueRefExpr(
    UnitLowerer& unit_lowerer, const hir::NamespaceValueRef& r) -> mir::Expr;

// The storage of a formal or a function's result: a variable of the body, or
// one the scope declaring the subroutine keeps (LRM 13.3.2, 26.2). The
// expression evaluates nothing.
auto LowerSubroutineVariableExpr(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::SubroutineVariable& variable) -> mir::Expr;

}  // namespace lyra::lowering::hir_to_mir
