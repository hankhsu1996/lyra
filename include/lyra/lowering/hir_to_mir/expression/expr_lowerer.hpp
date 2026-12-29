#pragma once

#include <concepts>
#include <expected>
#include <map>
#include <utility>
#include <variant>

#include "lyra/base/arena.hpp"
#include "lyra/base/symbol_table.hpp"
#include "lyra/base/time.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

class StructuralScopeLowerer;
class UnitLowerer;

// What the lowering of an expression form needs of a lowerer to state what the
// form means: recurse into an operand, read or named, reach the HIR expression
// arena and the enclosing module, and hand each operation the form means to the
// lowerer's evaluation domain, which realizes it. The handler of a form a
// constraint can hold as well is one template constrained on this, so the form
// means one thing whichever domain carries it out -- the code a program runs,
// or the terms a constraint's solver reads.
template <typename L>
concept ValueLowerer = requires(L& lowerer, hir::ExprId id, WalkFrame frame) {
  typename L::Domain;
  {
    lowerer.LowerOperand(id, frame)
  } -> std::same_as<diag::Result<typename L::Domain::Value>>;
  {
    lowerer.LowerNamedOperand(id, frame)
  } -> std::same_as<diag::Result<typename L::Domain::Value>>;
  { lowerer.DomainAt(frame) } -> std::same_as<typename L::Domain>;
  {
    lowerer.HirExprs()
  } -> std::convertible_to<const base::Arena<hir::Expr, hir::ExprId>&>;
  lowerer.Owner();
};

// The value an expression lowered by `L` is, and the operand an operation of
// its domain takes once that value is added where the operation is written.
template <typename L>
using ValueOf = L::Domain::Value;
template <typename L>
using OperandOf = L::Domain::Operand;

// The operand `id` evaluated where `frame` stands.
template <ValueLowerer L>
auto LowerAndAddOperand(L& lowerer, const WalkFrame& frame, hir::ExprId id)
    -> diag::Result<OperandOf<L>> {
  auto lowered = lowerer.LowerOperand(id, frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return lowerer.DomainAt(frame).Add(*std::move(lowered));
}

// The same operand named rather than read -- a place where it names storage --
// for an operation that settles how it takes the operand once it knows which
// operation it is.
template <ValueLowerer L>
auto LowerAndAddNamed(L& lowerer, const WalkFrame& frame, hir::ExprId id)
    -> diag::Result<OperandOf<L>> {
  auto lowered = lowerer.LowerNamedOperand(id, frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return lowerer.DomainAt(frame).Add(*std::move(lowered));
}

struct AutomaticVarBinding {
  // The slot's declared MIR type. A `ref` / `const ref` formal's slot is the
  // library's reference, so a use of it reaches the place that reference
  // stands for rather than reading the slot as a value. The binding's
  // cross-body identity is its HIR procedural-var id, materialized through the
  // callable's binding context, not stored here.
  mir::TypeId type;
};

// LRM 6.21: an automatic variable -- a local, a formal, a function's result --
// a detached fork branch borrows and can outlive is promoted into a cell of its
// own, held by a shared pointer. Its reads and writes reach the cell through
// the pointer; a branch captures the pointer by value to keep the cell alive
// across the declaring frame's return.
struct PromotedVarBinding {
  BindingOriginId handle_origin;
  // The cell the handle holds, the observable cell every variable a body
  // declares is.
  mir::TypeId cell_type;
};

// The place a lifetime-extended automatic is: its cell, reached through the
// handle the body holds.
[[nodiscard]] auto PromotedVarPlace(
    const mir::TypePool& types, const WalkFrame& frame,
    const PromotedVarBinding& binding) -> mir::Expr;

// Where one HIR procedural var keeps its storage: an in-frame local for an
// automatic, or a cell behind a shared pointer for a lifetime-extended
// automatic (LRM 6.21). Every var an expression reaches has exactly one of
// these, so a reader visits the answer rather than probing one registry and
// falling back to another.
using ProceduralVarBinding =
    std::variant<AutomaticVarBinding, PromotedVarBinding>;

// Lowers the expressions of one piece of code a program runs: those of a body,
// or those a structural scope is written with outside its bodies. A form means
// the same in both, so its lowering is one function taking this, and what
// differs is what is held here: the arenas the ids index, the scope hops are
// counted from, and where each variable and each history the code names is
// kept.
class ExprLowerer {
 public:
  // `enclosing_scope_lowerer` resolves every reference to a declaration of the
  // structural scope the code counts its hops from, and is null for code that
  // counts from none -- a callable of a namespace unit, whose names resolve
  // against the unit rather than an instance. `histories` is where the sampled
  // value functions of the code keep the pieces of their operands.
  ExprLowerer(
      UnitLowerer& unit_lowerer,
      const StructuralScopeLowerer* enclosing_scope_lowerer,
      const hir::ExpressionArenas& hir_code, const KeptHistories& histories)
      : owner_(&unit_lowerer),
        enclosing_scope_lowerer_(enclosing_scope_lowerer),
        hir_code_(&hir_code),
        histories_(&histories) {
  }

  // Central expression dispatcher. One switch over `hir::Expr::data` routing
  // each kind to its per-family handler; handlers recurse through this
  // method, so sub-expressions reach `frame` through it. A capability-wrapper
  // leaf is dereferenced, so the result is a value-typed expression naming the
  // storage the wrapper stands for.
  auto LowerExpr(const hir::Expr& expr, WalkFrame frame)
      -> diag::Result<mir::Expr>;

  // The same expression where a part of it is reached: storage it names is
  // that place, unread, and any other expression is its value.
  auto LowerAsPlace(const hir::Expr& expr, WalkFrame frame)
      -> diag::Result<mir::Expr>;

  // The same expression where nothing reads its value: a statement, a loop's
  // initializer, or a loop generate's step. A write is then the write alone.
  auto LowerIgnoredExpr(const hir::Expr& expr, WalkFrame frame)
      -> diag::Result<mir::Expr>;

  // Dispatcher for an expression named as a part rather than read: same
  // dispatch as `LowerExpr` but peeling rather than composing, so what comes
  // out is the place that owns the value and the descent that reaches the
  // part. A capability wrapper leaf flows out as the bare wrapper, which is
  // what a destination re-roots from and what a reference binds to. Nothing is
  // appended, so a construct that only names the part -- a wait, a join of
  // nets -- asks this.
  auto LowerAccessPath(const hir::Expr& expr, WalkFrame frame)
      -> diag::Result<AccessPath>;

  // The same part as the target of a write, with whatever the write names more
  // than once evaluated where the statement is reached.
  auto LowerLhsExpr(const hir::Expr& expr, WalkFrame frame)
      -> diag::Result<AccessPath>;

  // Code a program runs evaluates what it computes as the program runs.
  using Domain = ConcreteDomain;
  [[nodiscard]] auto DomainAt(const WalkFrame& frame) const -> ConcreteDomain;
  // The operand `id` read, and named, as a handler shared with another domain
  // recurses into it.
  auto LowerOperand(hir::ExprId id, WalkFrame frame)
      -> diag::Result<mir::Expr> {
    return LowerExpr(HirExprs().Get(id), std::move(frame));
  }
  auto LowerNamedOperand(hir::ExprId id, WalkFrame frame)
      -> diag::Result<mir::Expr> {
    return LowerAsPlace(HirExprs().Get(id), std::move(frame));
  }

  // The code being lowered, which the ids its expressions hold index.
  [[nodiscard]] auto HirCode() const -> const hir::ExpressionArenas& {
    return *hir_code_;
  }
  [[nodiscard]] auto HirExprs() const
      -> const base::Arena<hir::Expr, hir::ExprId>& {
    return hir_code_->exprs;
  }
  [[nodiscard]] auto HirPatterns() const
      -> const base::Arena<hir::Pattern, hir::PatternId>& {
    return hir_code_->patterns;
  }

  [[nodiscard]] auto Owner() const -> UnitLowerer& {
    return *owner_;
  }

  // Whether the code stands in a structural scope it counts hops from.
  [[nodiscard]] auto HasEnclosingScope() const -> bool {
    return enclosing_scope_lowerer_ != nullptr;
  }

  // The lowering of the structural scope the code counts its hops from: the
  // one a body stands in, or the one the code is written in where it stands in
  // no body. Its registries resolve every reference to a declaration of a scope
  // (a structural variable, a generate loop variable, a cross-unit reference,
  // a peer subroutine). Absent for a body of a namespace unit, a method of a
  // class a package declares among them, because the source forms resolved
  // through it are meaningless there: such a body reaches what its namespace
  // declares as members of it. Reaching this from one is a compiler bug.
  [[nodiscard]] auto EnclosingScopeLowerer() const
      -> const StructuralScopeLowerer&;

  // The time scope the code is declared in (LRM 3.14.2.2), which what it waits
  // for and reports is read in.
  [[nodiscard]] auto Resolution() const -> TimeResolution;

  // Where the sampled value functions of the code keep the pieces of their
  // operands (LRM 16.9.3).
  [[nodiscard]] auto Histories() const -> const KeptHistories& {
    return *histories_;
  }

  void MapProceduralVar(
      hir::ProceduralVarId hir_id, ProceduralVarBinding binding) {
    bindings_.Define(hir_id, binding);
  }

  // The cell of a promoted var and its handle are built where the scope
  // declaring the var is entered, but its binding must register in HIR id order
  // at its declaration like any other. So entering the scope leaves the binding
  // here and the declaration takes it back out.
  void RecordPendingActivation(
      hir::ProceduralVarId hir_id, PromotedVarBinding binding) {
    pending_activation_.insert_or_assign(hir_id, binding);
  }
  [[nodiscard]] auto TakePendingActivation(hir::ProceduralVarId hir_id)
      -> PromotedVarBinding;

  // Where the named var keeps its storage. Every var a reference can name is
  // bound before anything reads it -- a formal by the signature, any other by
  // its declaration -- so an unbound var is a reference reaching a declaration
  // the walk has not passed, which is a compiler bug rather than an answer.
  [[nodiscard]] auto LookupProceduralVar(hir::ProceduralVarId hir_id) const
      -> const ProceduralVarBinding&;

 private:
  UnitLowerer* owner_;
  const StructuralScopeLowerer* enclosing_scope_lowerer_;
  const hir::ExpressionArenas* hir_code_;
  const KeptHistories* histories_;
  base::SymbolTable<hir::ProceduralVarId, ProceduralVarBinding> bindings_;
  std::map<hir::ProceduralVarId, PromotedVarBinding> pending_activation_;
};

}  // namespace lyra::lowering::hir_to_mir
