#pragma once

#include <optional>
#include <span>
#include <unordered_map>
#include <unordered_set>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Statement.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/statements/LoopStatements.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"

namespace slang::ast {
class AssertionInstanceExpression;
class ConcurrentAssertionStatement;
class Constraint;
class StatementBlockSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// A set of slang AST expressions an enclosing lowering has already consumed as
// a class- or scope-level semantic fact, so the body walker must not lower them
// a second time. It elides them by matching pointer identity, which needs no
// per-kind knowledge of which SV construct a node names -- and an entry the
// body never reaches simply matches nothing, so a caller adds what it consumed
// without first working out whether the source also wrote it inside a body.
// The single current user is the base construction (LRM 8.7), which the source
// may write as a `super.new(...)` statement in the ctor body or not write at
// all.
using ConsumedBodyExpressions =
    std::unordered_set<const slang::ast::Expression*>;

// Per-process-body lowerer: walks a slang procedural block or subroutine body
// into a hir::ProceduralBody. Constructed once per process / subroutine; runs
// once via Run for a procedural block, or used as a helper for subroutine
// lowering by StructuralScopeLowerer (which owns the body stack allocation in
// that case). Holds the procedural-var binding registry; the in-flight body is
// reached through `frame.current_procedural_body`.
class ProcessLowerer {
 public:
  ProcessLowerer(
      UnitLowerer& unit_lowerer, const slang::ast::Symbol& containing_symbol,
      ConsumedBodyExpressions consumed_body_exprs = {});

  // Lowers a procedural block to a complete hir::Process (initial / final /
  // always / always_comb / always_latch / always_ff). Stack-allocates the
  // body on entry, walks the slang body into it, and returns the assembled
  // Process by value.
  auto Run(
      const slang::ast::ProceduralBlockSymbol& proc, WalkFrame parent_frame)
      -> diag::Result<hir::Process>;

  // Lowers a procedure that is one concurrent assertion under no enabling
  // condition (LRM 16.14.5). The body it stack-allocates holds only the
  // statements an outcome selects, because the assertion itself is not
  // something the body runs. `named_block` is the block a statement label put
  // around the assertion, null where the source wrote no label; it is a scope
  // of the body like any other, and the name it carries is what the assertion
  // is reported under. An assertion the build turns off yields no declaration,
  // and the scopes it opens stand all the same.
  auto RunConcurrentAssertion(
      const slang::ast::ProceduralBlockSymbol& proc,
      const slang::ast::ConcurrentAssertionStatement& as,
      const slang::ast::StatementBlockSymbol* named_block,
      WalkFrame parent_frame)
      -> diag::Result<std::optional<hir::ConcurrentAssertionDecl>>;

  // Computes which automatic locals a detached fork branch borrows and can
  // outlive (LRM 6.21), as a set of slang symbols. Run once over the body
  // before it is lowered, so each declaration's status is settled when the
  // declaration is created rather than back-patched at a later reference.
  // `declared_ahead` are what the body's scope declares before its first
  // statement: a subroutine's formals and result, and nothing for a process.
  void AnalyzeLifetimeExtended(
      std::span<const slang::ast::VariableSymbol* const> declared_ahead,
      const slang::ast::Statement& body);

  // Extends the lifetime of each of `vars` that each activation makes for
  // itself, whatever the body does with them, for a body whose processes the
  // source does not write; a static one outlives every activation already.
  void ExtendLifetimes(std::span<const slang::ast::VariableSymbol* const> vars);

  // Mints the identity of an automatic variable the body declares and
  // registers it: the slang-to-HIR binding for `var`, and membership in the
  // lexical scope the walk frame is building. The declaration's content is
  // filled in a second step, because the initializer is an expression of this
  // body that may name this very identity -- so the identity has to exist
  // before its content does.
  auto DeclareProceduralVar(
      const WalkFrame& frame, hir::ProceduralBody& body,
      const slang::ast::VariableSymbol& var) -> hir::ProceduralVarId;

  void DefineProceduralVar(
      hir::ProceduralBody& body, hir::ProceduralVarId id,
      const slang::ast::VariableSymbol& var, hir::TypeId type,
      std::optional<hir::ExprId> init);

  // Both steps for a declaration the source gives no declaration assignment --
  // a formal, a function's result, a loop variable -- whose content is known
  // before anything names it.
  auto AddProceduralVar(
      const WalkFrame& frame, hir::ProceduralBody& body,
      const slang::ast::VariableSymbol& var, hir::TypeId type)
      -> hir::ProceduralVarId;

  // A parameter of this body standing for `var`, which a call hands a value of
  // its own each time, even where `var` itself is static storage the unit
  // declared: what the body reads through it is what the call handed.
  auto AddEvaluatorParameter(
      const WalkFrame& frame, hir::ProceduralBody& body,
      const slang::ast::VariableSymbol& var, hir::TypeId type)
      -> hir::ProceduralVarId;

  // A local variable a sequence or property instance declares (LRM 16.10): a
  // variable of the body, which the instantiation declaring it states rather
  // than a block's, since each thread evaluating the instance holds its own
  // copy. An instance entered under another clock too (LRM 16.12.17) declares
  // the same variables there.
  auto AddAssertionLocal(
      hir::ProceduralBody& body, const slang::ast::LocalAssertionVarSymbol& var,
      hir::TypeId type) -> hir::ProceduralVarId;

  [[nodiscard]] auto LookupProceduralVar(const slang::ast::ValueSymbol& var)
      const -> std::optional<hir::ProceduralVarId>;

  // The identity of what the innermost property instance of `expansion` enters,
  // minted before its body is lowered, as a variable's identity is minted
  // before its initializer, since a recursive instance in the body names it
  // (LRM 16.12.17). The instances enclosing it and the clock each stands under
  // are part of what it is, since they decide what its body means.
  auto DeclarePropertyInstantiation(
      hir::ProceduralBody& body, std::span<const ExpansionInstance> expansion)
      -> hir::PropertyInstantiationId;
  // That identity, or nothing where it has none yet.
  [[nodiscard]] auto PropertyInstantiationOf(
      std::span<const ExpansionInstance> expansion) const
      -> std::optional<hir::PropertyInstantiationId>;

  [[nodiscard]] auto Owner() -> UnitLowerer& {
    return *owner_;
  }
  [[nodiscard]] auto Owner() const -> const UnitLowerer& {
    return *owner_;
  }
  [[nodiscard]] auto ContainingSymbol() const -> const slang::ast::Symbol& {
    return *containing_symbol_;
  }

  // Slang AST expressions the enclosing lowering has already consumed as a
  // higher-level semantic fact; the body walker elides any statement whose
  // whole expression matches by pointer identity. Empty for a walk with
  // no consumed residues.
  [[nodiscard]] auto ConsumedBodyExprs() const
      -> const ConsumedBodyExpressions& {
    return consumed_body_exprs_;
  }

  auto LowerExpr(const slang::ast::Expression& expr, WalkFrame frame)
      -> diag::Result<hir::Expr>;
  // A constraint (LRM 18.5), the constraints nested in it stored in the arena
  // of the body being lowered, where it names them.
  auto LowerConstraint(
      const slang::ast::Constraint& constraint, WalkFrame frame)
      -> diag::Result<hir::Constraint>;

  auto LowerStmt(const slang::ast::Statement& stmt, WalkFrame frame)
      -> diag::Result<hir::Stmt>;
  auto LowerForeachStmt(
      const slang::ast::ForeachLoopStatement& fs, WalkFrame frame)
      -> diag::Result<hir::Stmt>;

 private:
  // Which procedure `proc` is (LRM 9.2), with the implicit list an
  // `always_comb` or `always_latch` waits on, stated in `frame`, the frame its
  // body lowered in.
  auto KindOf(
      const slang::ast::ProceduralBlockSymbol& proc, const WalkFrame& frame)
      -> diag::Result<hir::ProcessKind>;

  UnitLowerer* owner_;
  const slang::ast::Symbol* containing_symbol_;
  ConsumedBodyExpressions consumed_body_exprs_;

  std::unordered_map<const slang::ast::ValueSymbol*, hir::ProceduralVarId>
      procedural_var_bindings_;
  std::unordered_set<const slang::ast::VariableSymbol*> lifetime_extended_;

  struct InstantiatedProperty {
    std::vector<ExpansionInstance> expansion;
    hir::PropertyInstantiationId instantiation;
  };
  // By the innermost instance, which is expanded once however often it is
  // entered.
  std::unordered_map<
      const slang::ast::AssertionInstanceExpression*,
      std::vector<InstantiatedProperty>>
      property_instantiations_;
};

}  // namespace lyra::lowering::ast_to_hir
