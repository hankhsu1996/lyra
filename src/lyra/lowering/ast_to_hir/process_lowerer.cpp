#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"

#include <expected>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <vector>

#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/statements/MiscStatements.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/accesses.hpp"
#include "lyra/lowering/ast_to_hir/inferred_clocking.hpp"
#include "lyra/lowering/ast_to_hir/lifetime_extension.hpp"
#include "lyra/lowering/ast_to_hir/name_in_a_path.hpp"
#include "lyra/lowering/ast_to_hir/statement/assertions.hpp"
#include "lyra/lowering/ast_to_hir/statement/blocks.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"

namespace lyra::lowering::ast_to_hir {

void ProcessLowerer::AnalyzeLifetimeExtended(
    std::span<const slang::ast::VariableSymbol* const> declared_ahead,
    const slang::ast::Statement& body) {
  lifetime_extended_ = CollectLifetimeExtendedVars(declared_ahead, body);
}

void ProcessLowerer::ExtendLifetimes(
    std::span<const slang::ast::VariableSymbol* const> vars) {
  for (const slang::ast::VariableSymbol* var : vars) {
    if (!HasStaticStorage(*var)) lifetime_extended_.insert(var);
  }
}

ProcessLowerer::ProcessLowerer(
    UnitLowerer& unit_lowerer, const slang::ast::Symbol& containing_symbol,
    ConsumedBodyExpressions consumed_body_exprs)
    : owner_(&unit_lowerer),
      containing_symbol_(&containing_symbol),
      consumed_body_exprs_(std::move(consumed_body_exprs)) {
}

auto ProcessLowerer::Run(
    const slang::ast::ProceduralBlockSymbol& proc, WalkFrame parent_frame)
    -> diag::Result<hir::Process> {
  hir::ProceduralBody body;

  // A process is anonymous in SV (LRM 9.2), so its root scope takes a
  // synthesized segment.
  OpenProceduralScope root{
      owner_->LookupProceduralScope(proc),
      hir::ProceduralScopeKind::kProcessRoot, std::nullopt};
  const auto [body_owner, declared_at] = owner_->EnterOwner(proc);
  const WalkFrame frame =
      parent_frame.WithProceduralBody(&body, body_owner).WithOpenScope(&root);

  AnalyzeLifetimeExtended({}, proc.getBody());
  auto root_stmt_or = LowerStmt(proc.getBody(), frame);
  if (!root_stmt_or) return std::unexpected(std::move(root_stmt_or.error()));
  const hir::StmtId root_stmt = body.stmts.Add(*std::move(root_stmt_or));

  // LRM 9.2.2.2.1 / 9.2.2.3: an always_comb / always_latch wakes on what its
  // whole procedure reads, including what any function it calls reads, less
  // what either writes or declares. What it watches is stated in the body, so
  // it is stated while the body is still open.
  auto kind = KindOf(proc, frame);
  if (!kind) return std::unexpected(std::move(kind.error()));
  body.root_scope = parent_frame.SealScope(std::move(root));

  return hir::Process{
      .kind = *std::move(kind),
      .span = declared_at,
      .body = std::move(body),
      .root_stmt = root_stmt};
}

auto ProcessLowerer::KindOf(
    const slang::ast::ProceduralBlockSymbol& proc, const WalkFrame& frame)
    -> diag::Result<hir::ProcessKind> {
  const auto always_comb = [&]() -> diag::Result<hir::ProcessKind> {
    auto summary = AccessesOfImplicitListProcedure(*this, frame, proc);
    if (!summary) return std::unexpected(std::move(summary.error()));
    return hir::ProcessKind{
        hir::AlwaysCombProcess{.summary = *std::move(summary)}};
  };
  switch (proc.procedureKind) {
    case slang::ast::ProceduralBlockKind::Initial:
      return hir::ProcessKind{hir::InitialProcess{
          .summary = AccessesOfProcedure(*this, frame, proc)}};
    case slang::ast::ProceduralBlockKind::Final:
      return hir::ProcessKind{hir::FinalProcess{}};
    case slang::ast::ProceduralBlockKind::Always:
      // A deferred immediate assertion written outside procedural code is
      // treated as if it were contained in an always_comb procedure (LRM
      // 16.4.3), and the front end presents it as an `always` it marks as made
      // for that assertion.
      if (proc.isFromAssertion) return always_comb();
      return hir::ProcessKind{hir::AlwaysProcess{
          .summary = AccessesOfProcedure(*this, frame, proc)}};
    case slang::ast::ProceduralBlockKind::AlwaysFF:
      return hir::ProcessKind{hir::AlwaysFfProcess{
          .summary = AccessesOfProcedure(*this, frame, proc)}};
    case slang::ast::ProceduralBlockKind::AlwaysComb:
      return always_comb();
    case slang::ast::ProceduralBlockKind::AlwaysLatch: {
      auto summary = AccessesOfImplicitListProcedure(*this, frame, proc);
      if (!summary) return std::unexpected(std::move(summary.error()));
      return hir::ProcessKind{
          hir::AlwaysLatchProcess{.summary = *std::move(summary)}};
    }
  }
  throw InternalError("ProcessLowerer::KindOf: unknown ProceduralBlockKind");
}

auto ProcessLowerer::RunConcurrentAssertion(
    const slang::ast::ProceduralBlockSymbol& proc,
    const slang::ast::ConcurrentAssertionStatement& as,
    const slang::ast::StatementBlockSymbol* named_block, WalkFrame parent_frame)
    -> diag::Result<std::optional<hir::ConcurrentAssertionDecl>> {
  hir::ProceduralBody body;

  OpenProceduralScope root{
      owner_->LookupProceduralScope(proc),
      hir::ProceduralScopeKind::kProcessRoot, std::nullopt};
  const auto [body_owner, declared_at] = owner_->EnterOwner(proc);
  const WalkFrame root_frame =
      parent_frame.WithProceduralBody(&body, body_owner).WithOpenScope(&root);

  // A label puts a `begin` / `end` around the assertion (LRM 9.3.5), and the
  // statements an outcome selects stand inside it, so the walk descends into it
  // the way it descends into any block the source wrote.
  std::optional<OpenProceduralScope> labelled;
  if (named_block != nullptr) {
    labelled.emplace(
        owner_->LookupProceduralScope(*named_block),
        hir::ProceduralScopeKind::kBegin, NameInAPath(*named_block), &as);
  }
  const WalkFrame frame =
      labelled.has_value() ? root_frame.WithOpenScope(&*labelled) : root_frame;

  std::optional<hir::ConcurrentAssertion> assertion;
  if (EvaluatedInSimulation(as, owner_->AssertionPolicy())) {
    AnalyzeLifetimeExtended({}, proc.getBody());
    const auto span = frontend::PointSpanOf(proc.location);
    auto assertion_or = LowerConcurrentAssertion(*this, frame, as, span);
    if (!assertion_or) {
      return RefusalTheUncheckedBuildGetsPast(std::move(assertion_or.error()));
    }
    assertion = *std::move(assertion_or);
  } else {
    DefineScopesOf(*this, frame, as);
  }

  std::optional<hir::ProceduralScopeId> labelled_id;
  if (labelled.has_value()) {
    labelled_id = root_frame.SealScope(*std::move(labelled));
  }
  body.root_scope = parent_frame.SealScope(std::move(root));
  if (!assertion.has_value()) return std::nullopt;

  const hir::ProceduralScopeId standing_scope =
      labelled_id.value_or(body.root_scope);
  return hir::ConcurrentAssertionDecl{
      .span = declared_at,
      .assertion = *std::move(assertion),
      .action = std::move(body),
      .standing_scope = standing_scope};
}

auto ProcessLowerer::DeclareProceduralVar(
    const WalkFrame& frame, hir::ProceduralBody& body,
    const slang::ast::VariableSymbol& var) -> hir::ProceduralVarId {
  const hir::ProceduralVarId id = body.procedural_vars.Declare();
  const auto [_, inserted] = procedural_var_bindings_.emplace(&var, id);
  if (!inserted) {
    throw InternalError(
        "ProcessLowerer::DeclareProceduralVar: procedural variable symbol "
        "already mapped");
  }
  frame.OpenScope().declarations.push_back(id);
  return id;
}

void ProcessLowerer::DefineProceduralVar(
    hir::ProceduralBody& body, hir::ProceduralVarId id,
    const slang::ast::VariableSymbol& var, hir::TypeId type,
    std::optional<hir::ExprId> init) {
  if (HasStaticStorage(var)) {
    throw InternalError(
        "ProcessLowerer::DefineProceduralVar: a static variable is a "
        "declaration of the scope or class around the body, never of the "
        "body -- please report this as a bug");
  }
  body.procedural_vars.Define(
      id, hir::ProceduralVarDecl{
              .name = std::string{var.name},
              .type = type,
              .lifetime_extended = lifetime_extended_.contains(&var),
              .init = init});
}

auto ProcessLowerer::AddProceduralVar(
    const WalkFrame& frame, hir::ProceduralBody& body,
    const slang::ast::VariableSymbol& var, hir::TypeId type)
    -> hir::ProceduralVarId {
  const hir::ProceduralVarId id = DeclareProceduralVar(frame, body, var);
  DefineProceduralVar(body, id, var, type, std::nullopt);
  return id;
}

auto ProcessLowerer::AddEvaluatorParameter(
    const WalkFrame& frame, hir::ProceduralBody& body,
    const slang::ast::VariableSymbol& var, hir::TypeId type)
    -> hir::ProceduralVarId {
  const hir::ProceduralVarId id = body.procedural_vars.Declare();
  const auto [_, inserted] = procedural_var_bindings_.emplace(&var, id);
  if (!inserted) {
    throw InternalError(
        "ProcessLowerer::AddEvaluatorParameter: procedural variable symbol "
        "already mapped");
  }
  frame.OpenScope().declarations.push_back(id);
  body.procedural_vars.Define(
      id, hir::ProceduralVarDecl{
              .name = std::string{var.name},
              .type = type,
              .lifetime_extended = false,
              .init = std::nullopt});
  return id;
}

auto ProcessLowerer::AddAssertionLocal(
    hir::ProceduralBody& body, const slang::ast::LocalAssertionVarSymbol& var,
    hir::TypeId type) -> hir::ProceduralVarId {
  if (const auto declared = LookupProceduralVar(var)) return *declared;
  const hir::ProceduralVarId id = body.procedural_vars.Declare();
  procedural_var_bindings_.emplace(&var, id);
  body.procedural_vars.Define(
      id, hir::ProceduralVarDecl{
              .name = std::string{var.name},
              .type = type,
              .lifetime_extended = false,
              .init = std::nullopt});
  return id;
}

auto ProcessLowerer::LookupProceduralVar(const slang::ast::ValueSymbol& var)
    const -> std::optional<hir::ProceduralVarId> {
  const auto it = procedural_var_bindings_.find(&var);
  if (it == procedural_var_bindings_.end()) {
    return std::nullopt;
  }
  return it->second;
}

auto ProcessLowerer::DeclarePropertyInstantiation(
    hir::ProceduralBody& body, std::span<const ExpansionInstance> expansion)
    -> hir::PropertyInstantiationId {
  const hir::PropertyInstantiationId declared =
      body.property_instantiations.Declare();
  property_instantiations_[expansion.back().instance].push_back(
      InstantiatedProperty{
          .expansion = std::vector(expansion.begin(), expansion.end()),
          .instantiation = declared});
  return declared;
}

auto ProcessLowerer::PropertyInstantiationOf(
    std::span<const ExpansionInstance> expansion) const
    -> std::optional<hir::PropertyInstantiationId> {
  const auto entered = property_instantiations_.find(expansion.back().instance);
  if (entered == property_instantiations_.end()) return std::nullopt;
  for (const InstantiatedProperty& instantiated : entered->second) {
    if (IsSameExpansion(instantiated.expansion, expansion)) {
      return instantiated.instantiation;
    }
  }
  return std::nullopt;
}

}  // namespace lyra::lowering::ast_to_hir
