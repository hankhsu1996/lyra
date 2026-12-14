#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"

#include <algorithm>
#include <expected>
#include <format>
#include <functional>
#include <map>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/concurrent_assertion.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/declared_initial_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/statement/assertions.hpp"
#include "lyra/lowering/hir_to_mir/statement/assignment.hpp"
#include "lyra/lowering/hir_to_mir/statement/blocks.hpp"
#include "lyra/lowering/hir_to_mir/statement/branches.hpp"
#include "lyra/lowering/hir_to_mir/statement/flow.hpp"
#include "lyra/lowering/hir_to_mir/statement/foreach.hpp"
#include "lyra/lowering/hir_to_mir/statement/fork_join.hpp"
#include "lyra/lowering/hir_to_mir/statement/loops.hpp"
#include "lyra/lowering/hir_to_mir/statement/procedural_continuous.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/synthesized_body.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/process_hints.hpp"

namespace lyra::lowering::hir_to_mir {

auto PromotedVarPlace(
    const mir::TypePool& types, const WalkFrame& frame,
    const PromotedVarBinding& binding) -> mir::Expr {
  mir::Builder block = frame.Builder();
  const mir::ExprId handle = block.Add(frame.bindings->MakeBindingPlace(
      frame.bindings->EnsureCarrier(binding.handle_origin), block));
  return mir::MakeDerefExpr(
      block.DerefOperand(types, handle), binding.cell_type);
}

namespace {

// Whether `stmt`, a statement of `body`, forks or schedules something to happen
// after the call running it has returned: a fork, a nonblocking assignment
// (LRM 10.4.2) or event trigger, a deferred assertion.
auto OutlivesItsCall(const hir::ProceduralBody& body, const hir::Stmt& stmt)
    -> bool {
  const auto nonblocking = [](const hir::EffectTiming& timing) {
    return std::visit(
        Overloaded{
            [](const hir::ImmediateEffect&) { return false; },
            [](const hir::NonBlockingEffect&) { return true; }},
        timing);
  };
  // A deferred assertion holds its action for a later region (LRM 16.4).
  const auto deferred = [](hir::AssertionTiming timing) {
    switch (timing) {
      case hir::AssertionTiming::kSimple:
        return false;
      case hir::AssertionTiming::kObserved:
      case hir::AssertionTiming::kFinal:
        return true;
    }
    throw InternalError("OutlivesItsCall: unknown assertion timing");
  };
  return std::visit(
      Overloaded{
          [](const hir::EmptyStmt&) { return false; },
          [](const hir::VarDeclStmt&) { return false; },
          [&](const hir::ExprStmt& s) {
            const auto* assign =
                std::get_if<hir::AssignExpr>(&body.exprs.Get(s.expr).data);
            return assign != nullptr && nonblocking(assign->timing);
          },
          [](const hir::BlockStmt&) { return false; },
          [](const hir::ForkStmt&) { return true; },
          [](const hir::IfStmt&) { return false; },
          [](const hir::CaseStmt&) { return false; },
          [](const hir::PatternCaseStmt&) { return false; },
          [](const hir::RandCaseStmt&) { return false; },
          [&](const hir::AssertStmt& s) { return deferred(s.timing); },
          [&](const hir::CoverStmt& s) { return deferred(s.timing); },
          [](const hir::ConcurrentAssertStmt&) { return false; },
          [](const hir::ConcurrentCoverStmt&) { return false; },
          [](const hir::ExpectStmt&) { return false; },
          [](const hir::ForStmt&) { return false; },
          [](const hir::ForeachStmt&) { return false; },
          [](const hir::WhileStmt&) { return false; },
          [](const hir::RepeatStmt&) { return false; },
          [](const hir::DoWhileStmt&) { return false; },
          [](const hir::ForeverStmt&) { return false; },
          [](const hir::BreakStmt&) { return false; },
          [](const hir::ContinueStmt&) { return false; },
          [](const hir::ReturnStmt&) { return false; },
          [](const hir::TimedStmt&) { return false; },
          [&](const hir::EventTriggerStmt& s) { return nonblocking(s.timing); },
          [](const hir::WaitStmt&) { return false; },
          [](const hir::WaitForkStmt&) { return false; },
          [](const hir::DisableForkStmt&) { return false; },
          [](const hir::DisableStmt&) { return false; },
          [](const hir::ProceduralContinuousAssignStmt&) { return false; },
          [](const hir::ProceduralContinuousEndStmt&) { return false; },
          [](const hir::ConstraintStmt&) { return false; }},
      stmt.data);
}

}  // namespace

auto ProcessLowerer::LowerStmt(const hir::Stmt& stmt, WalkFrame frame)
    -> diag::Result<mir::Stmt> {
  const diag::FailureContext at(stmt.span);
  frame = frame.WithSpan(stmt.span);
  // A constant function schedules nothing to happen after it returns (LRM
  // 13.4.3), and the front end refuses a constant function call that reaches
  // such a statement, so the form one runs leaves it out rather than keep the
  // call's own variables past the call.
  if (frame.IsImmediateFunctionContext() && OutlivesItsCall(*hir_body_, stmt)) {
    return mir::Stmt{.label = stmt.label, .data = mir::EmptyStmt{}};
  }
  diag::Result<mir::Stmt> lowered = std::visit(
      Overloaded{
          [&](const hir::EmptyStmt&) { return LowerEmptyStmt(stmt.label); },
          [&](const hir::VarDeclStmt& v) {
            return LowerVarDeclStmt(*this, frame, stmt.label, v);
          },
          [&](const hir::ExprStmt& e) {
            return LowerExprStmt(*this, frame, stmt.label, e);
          },
          [&](const hir::BlockStmt& b) {
            return LowerBlockStmt(*this, frame, stmt.label, b);
          },
          [&](const hir::ForkStmt& f) {
            return LowerForkStmt(*this, frame, stmt.label, f);
          },
          [&](const hir::IfStmt& i) {
            return LowerIfStmt(*this, frame, stmt.label, i);
          },
          [&](const hir::CaseStmt& c) {
            return LowerCaseStmt(*this, frame, stmt.label, c);
          },
          [&](const hir::PatternCaseStmt& c) {
            return LowerPatternCaseStmt(*this, frame, stmt.label, c);
          },
          [&](const hir::RandCaseStmt& r) {
            return LowerRandCaseStmt(*this, frame, stmt.label, r);
          },
          [&](const hir::AssertStmt& a) {
            return LowerAssertStmt(*this, frame, stmt.label, a);
          },
          [&](const hir::CoverStmt& c) {
            return LowerCoverStmt(*this, frame, stmt.label, c);
          },
          [&](const hir::ConcurrentAssertStmt& a) {
            return LowerProceduralConcurrentAssertionStmt(
                *this, frame, stmt.label, hir::ConcurrentAssertion{a},
                stmt.span);
          },
          [&](const hir::ConcurrentCoverStmt& c) {
            return LowerProceduralConcurrentAssertionStmt(
                *this, frame, stmt.label, hir::ConcurrentAssertion{c},
                stmt.span);
          },
          [&](const hir::ExpectStmt& e) {
            return LowerExpectStmt(*this, frame, stmt.label, e, stmt.span);
          },
          [&](const hir::ForStmt& f) {
            return LowerForStmt(*this, frame, stmt.label, f);
          },
          [&](const hir::ForeachStmt& f) {
            return LowerForeachStmt(*this, frame, stmt.label, f);
          },
          [&](const hir::WhileStmt& w) {
            return LowerWhileStmt(*this, frame, stmt.label, w);
          },
          [&](const hir::RepeatStmt& r) {
            return LowerRepeatStmt(*this, frame, stmt.label, r);
          },
          [&](const hir::DoWhileStmt& d) {
            return LowerDoWhileStmt(*this, frame, stmt.label, d);
          },
          [&](const hir::ForeverStmt& f) {
            return LowerForeverStmt(*this, frame, stmt.label, f);
          },
          [&](const hir::BreakStmt&) {
            return LowerBreakStmt(stmt.label, frame);
          },
          [&](const hir::ContinueStmt&) {
            return LowerContinueStmt(stmt.label, frame);
          },
          [&](const hir::ReturnStmt& r) {
            return LowerReturnStmt(*this, frame, stmt.label, r);
          },
          [&](const hir::TimedStmt& t) {
            return LowerTimedStmt(*this, frame, stmt.label, t);
          },
          [&](const hir::EventTriggerStmt& et) {
            return LowerEventTriggerStmt(*this, frame, stmt.label, et);
          },
          [&](const hir::WaitStmt& w) {
            return LowerWaitStmt(*this, frame, stmt.label, w);
          },
          [&](const hir::WaitForkStmt&) {
            return LowerWaitForkStmt(*this, frame, stmt.label);
          },
          [&](const hir::DisableForkStmt&) {
            return LowerDisableForkStmt(*this, frame, stmt.label);
          },
          [&](const hir::DisableStmt& d) {
            return LowerDisableStmt(*this, frame, stmt.label, d);
          },
          [&](const hir::ProceduralContinuousAssignStmt& pca) {
            return LowerProceduralContinuousAssignStmt(
                *this, frame, stmt.label, pca);
          },
          [&](const hir::ProceduralContinuousEndStmt& pce) {
            return LowerProceduralContinuousEndStmt(
                *this, frame, stmt.label, pce);
          },
          [&](const hir::ConstraintStmt& c) {
            return LowerConstraintStmt(*this, frame, stmt.label, c);
          },
      },
      stmt.data);
  return mir::LoweredFrom(std::move(lowered), stmt.span);
}

namespace {

auto LowerStraightLineBodyInto(ProcessLowerer& process, WalkFrame frame)
    -> diag::Result<void> {
  frame = frame.WithSourceStatements();
  const hir::ProceduralBody& body = process.HirBody();
  const hir::Stmt& root = body.stmts.Get(process.HirRootStmt());
  // A body whose root statement is the block of its own scope begins and ends
  // as that block does.
  const auto* block = std::get_if<hir::BlockStmt>(&root.data);
  if (block != nullptr && block->scope == body.root_scope) {
    auto lowered = process.LowerStmt(root, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    frame.Builder().AppendStmt(*std::move(lowered));
    return {};
  }
  // Any other body is its scope's one statement, so what a covergroup samples
  // at the scope (LRM 19.3) is triggered around it here, its end on every
  // normal way out.
  const ScopeBlockEvents& events =
      process.Scopes().Get(body.root_scope).block_events;
  const WalkFrame around_root = frame.WithSpan(root.span);
  AppendBlockEventTriggers(process, around_root, events.at_begin);
  const NormalCleanup end{
      .emit =
          [&](const WalkFrame& at) {
            AppendBlockEventTriggers(process, at, events.at_end);
          },
      .outer = frame.normal_cleanups};
  auto lowered = process.LowerStmt(
      root, events.at_end.empty() ? frame : frame.WithNormalCleanup(end));
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  frame.Builder().AppendStmt(*std::move(lowered));
  end.emit(around_root);
  return {};
}

// What the way a procedure that runs its statement once is executed decides of
// its body. One that runs as a function call returns once its statement ends;
// any other is the coroutine a thread runs.
struct BodyOfExecution {
  bool runs_as_function_call = false;
};

auto LowerStraightLineProcedure(
    ProcessLowerer& process, diag::SourceSpan declared_at,
    const BodyOfExecution& body) -> diag::Result<mir::CallableCode> {
  const WalkFrame& parent = process.OwnerCtorFrame();
  mir::CallableCode code = mir::CallableCode::Defined(declared_at);
  CallableBindings bindings(process.Owner().Unit(), code);
  const mir::LocalId self_id = bindings.Declare(
      ReceiverOrigin{}, parent.current_class.cls->self_pointer_type);
  code.params = {self_id};
  const WalkFrame body_frame =
      process
          .InRootScope(parent.WithBlock(&code.Body()).WithBindings(&bindings))
          .WithRunsAsFunctionCall(body.runs_as_function_call);
  auto lowered = LowerStraightLineBodyInto(process, body_frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  // A procedure completes by falling off its end, which is a real body
  // statement rather than an implicit exit (LRM 9.2). A process's coroutine
  // result type is what makes that return a coroutine completion.
  body_frame.Builder().AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  const auto& builtins = process.Owner().Unit().builtins;
  code.result_type =
      body.runs_as_function_call ? builtins.void_type : builtins.coroutine_void;
  return code;
}

// What follows a forever process's body each time round, appended to the
// body's block.
using AfterBody = std::function<void(mir::Builder)>;

// Wraps the body of the process declared at `declared_at` in a `forever`
// loop. `ahead` adds what the process does once, before the loop, to the block
// the frame it is handed is writing, and answers what follows the body each
// time round.
template <typename Ahead>
auto LowerForeverProcess(
    ProcessLowerer& process, diag::SourceSpan declared_at, Ahead ahead)
    -> diag::Result<mir::CallableCode> {
  const WalkFrame& parent = process.OwnerCtorFrame();
  mir::CallableCode code = mir::CallableCode::Defined(declared_at);
  CallableBindings bindings(process.Owner().Unit(), code);
  const mir::LocalId self_id = bindings.Declare(
      ReceiverOrigin{}, parent.current_class.cls->self_pointer_type);
  code.params = {self_id};
  const WalkFrame entry_frame = process.InRootScope(
      parent.WithBlock(&code.Body()).WithBindings(&bindings));
  diag::Result<AfterBody> after_body = ahead(entry_frame);
  if (!after_body) return std::unexpected(std::move(after_body.error()));
  mir::Block body_block;
  {
    const WalkFrame body_frame =
        entry_frame.WithLoopPreheader(&code.Body()).WithBlock(&body_block);
    auto lowered = LowerStraightLineBodyInto(process, body_frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    (*after_body)(body_frame.Builder());
  }

  mir::Builder entry = entry_frame.Builder();
  const mir::BlockId body_scope_id = entry.AddScope(std::move(body_block));
  entry.AppendStmt(
      mir::ForStmt{
          .init = {},
          .condition = std::nullopt,
          .step = {},
          .scope = body_scope_id});
  entry.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  code.result_type = process.Owner().Unit().builtins.coroutine_void;
  return code;
}

// An `always` / `always_ff`: the body carries whatever timing it has, so
// nothing follows it.
auto LowerAlwaysProcess(ProcessLowerer& process, diag::SourceSpan declared_at)
    -> diag::Result<mir::CallableCode> {
  return LowerForeverProcess(
      process, declared_at, [](const WalkFrame&) -> diag::Result<AfterBody> {
        return AfterBody{[](mir::Builder) {}};
      });
}

// The hints a process states to the run before it runs: what it writes as it
// runs, `accesses` saying what that is. None where the unit states no such
// hint, where what it writes cannot be stated, or where it writes nothing and
// makes no call, since a write left unsaid costs a reader a run more and
// never a value.
auto LowerProcessHints(ProcessLowerer& process, const hir::Accesses& accesses)
    -> diag::Result<std::optional<mir::CallableCode>> {
  if (!process.Owner().ProcessHints().States(support::ProcessHint::kWrites) ||
      accesses.unreportable.has_value() ||
      (accesses.written_parts.empty() && accesses.calls.empty())) {
    return std::nullopt;
  }
  const WalkFrame& parent = process.OwnerCtorFrame();
  return ProcessHintsCode(
      process.Owner().Unit(), process.InRootScope(parent), parent.span,
      [&](const WalkFrame& frame, mir::LocalId report) {
        return ReportWritten(process, frame, accesses, report);
      });
}

// A process's body, and its hints, `accesses` saying what it writes as it
// runs. The hints are lowered first, as a body of their own that names what
// the process writes ahead of anything its statements declare.
template <typename LowerBody>
auto LowerProcessCode(
    ProcessLowerer& process, const hir::Accesses& accesses,
    LowerBody lower_body) -> diag::Result<ProcessCode> {
  auto hints = LowerProcessHints(process, accesses);
  if (!hints) return std::unexpected(std::move(hints.error()));
  auto body = lower_body();
  if (!body) return std::unexpected(std::move(body.error()));
  return ProcessCode{.body = *std::move(body), .hints = *std::move(hints)};
}

// An `always_comb` / `always_latch` (LRM 9.2.2.2.1): its list is collected
// once, ahead of the loop, and waited on after the body each time round.
auto LowerImplicitListProcess(
    ProcessLowerer& process, diag::SourceSpan declared_at,
    const hir::Accesses& accesses) -> diag::Result<mir::CallableCode> {
  return LowerForeverProcess(
      process, declared_at,
      [&](const WalkFrame& entry_frame) -> diag::Result<AfterBody> {
        auto held = HoldImplicitList(entry_frame, process, accesses);
        if (!held) return std::unexpected(std::move(held.error()));
        return AfterBody{[&process, held = *held](mir::Builder body) {
          body.AppendStmt(BuildParkStmt(process.Owner(), body, held));
        }};
      });
}

// A formal each activation makes for itself (LRM 13.3.2) that brings a value
// in: the parameter the call hands it through, which the variable starts at.
// Where the body runs as a function call the variable is the parameter itself.
auto DeclareParameterVar(
    ProcessLowerer& process, const WalkFrame& frame, hir::ProceduralVarId var,
    const hir::ProceduralVarDecl& decl) -> mir::LocalId {
  const mir::TypeId value_type = process.Owner().TranslateType(decl.type);
  if (frame.runs_as_function_call && !decl.lifetime_extended) {
    const mir::LocalId parameter = frame.bindings->DeclareProcedural(
        ProceduralOrigin{.var = var}, decl.name, value_type);
    process.MapProceduralVar(var, AutomaticVarBinding{.type = value_type});
    return parameter;
  }
  mir::Builder body = frame.Builder();
  const mir::LocalId parameter = frame.bindings->DeclareAnonymous(value_type);
  body.AppendStmt(LowerVarStart(process, frame, var, decl.name, [&] {
    return body.ReadLocal(parameter, value_type);
  }));
  return parameter;
}

// The variables a subroutine's scope declares before its first statement: the
// formals and, for a non-void function, the result (LRM 13.4.1) that are
// variables of its body.
auto DeclaredAhead(const hir::SubroutineDecl& decl)
    -> std::vector<hir::ProceduralVarId> {
  std::vector<hir::ProceduralVarId> declared;
  declared.reserve(decl.params.size() + 1);
  const auto declare = [&](const hir::SubroutineVariable& variable) {
    std::visit(
        Overloaded{
            [&](hir::ProceduralVarId var) { declared.push_back(var); },
            [](const hir::RoutedValueRef&) {},
            [](const hir::NamespaceValueRef&) {}},
        variable);
  };
  for (const auto& param : decl.params) declare(param.variable);
  if (decl.result_var.has_value()) declare(*decl.result_var);
  return declared;
}

// Whether a subroutine's body runs as a function call, which a function's and
// a constraint block's do and a task's does not (LRM 13.4, 18.5).
auto RunsAsFunctionCall(hir::SubroutineKind kind) -> bool {
  switch (kind) {
    case hir::SubroutineKind::kTask:
      return false;
    case hir::SubroutineKind::kFunction:
    case hir::SubroutineKind::kConstraintBlock:
    case hir::SubroutineKind::kStaticConstraintBlock:
      return true;
  }
  throw InternalError("RunsAsFunctionCall: unknown SubroutineKind");
}

}  // namespace

auto ProcessLowerer::Run(const hir::Process& src) -> diag::Result<ProcessCode> {
  const diag::FailureContext at(src.span);
  return std::visit(
      Overloaded{
          // An initial procedure is a process of its own (LRM 9.5), and its
          // body is the coroutine a thread runs.
          [&](const hir::InitialProcess& initial) {
            return LowerProcessCode(*this, initial.writes, [&] {
              return LowerStraightLineProcedure(
                  *this, src.span,
                  BodyOfExecution{.runs_as_function_call = false});
            });
          },
          // The final procedures are function calls one process makes in turn
          // (LRM 9.2.3), which the run is told nothing of ahead.
          [&](const hir::FinalProcess&) -> diag::Result<ProcessCode> {
            auto body = LowerStraightLineProcedure(
                *this, src.span,
                BodyOfExecution{.runs_as_function_call = true});
            if (!body) return std::unexpected(std::move(body.error()));
            return ProcessCode{.body = *std::move(body), .hints = std::nullopt};
          },
          [&](const hir::AlwaysProcess& always) {
            return LowerProcessCode(*this, always.writes, [&] {
              return LowerAlwaysProcess(*this, src.span);
            });
          },
          [&](const hir::AlwaysFfProcess& always_ff) {
            return LowerProcessCode(*this, always_ff.writes, [&] {
              return LowerAlwaysProcess(*this, src.span);
            });
          },
          [&](const hir::AlwaysCombProcess& comb) {
            return LowerProcessCode(*this, comb.accesses, [&] {
              return LowerImplicitListProcess(*this, src.span, comb.accesses);
            });
          },
          [&](const hir::AlwaysLatchProcess& latch) {
            return LowerProcessCode(*this, latch.accesses, [&] {
              return LowerImplicitListProcess(*this, src.span, latch.accesses);
            });
          }},
      src.kind);
}

auto ProcessLowerer::EnterSubroutineBody(
    const hir::SubroutineDecl& src, std::optional<CallableForm> member_form,
    mir::CallableCode& code, CallableBindings& bindings)
    -> BoundImplicitParameters {
  const WalkFrame& parent = owner_ctor_frame_;
  // A task or function is a scope the source named (LRM 23.9), so the body
  // starts inside it and `%m` there reports the task, not the scope around
  // it. What it takes ahead of its formals is what the class declaring it
  // states; a subroutine of a namespace unit (LRM 26.3) is a member of no
  // class and takes nothing.
  const WalkFrame entry_frame =
      InRootScope(parent.WithBlock(&code.Body()).WithBindings(&bindings))
          .WithRunsAsFunctionCall(RunsAsFunctionCall(src.kind));
  if (!member_form.has_value()) {
    return BoundImplicitParameters{
        .params = {}, .runs_on = std::nullopt, .frame = entry_frame};
  }
  return BindImplicitParameters(
      *owner_, entry_frame, owner_->GetClassShape(parent.current_class.id),
      *member_form);
}

auto ProcessLowerer::DeclareReferenceFormal(
    CallableBindings& bindings, hir::ProceduralVarId var,
    const hir::ProceduralVarDecl& declared, mir::TypeId type) -> mir::LocalId {
  const mir::LocalId parameter = bindings.DeclareProcedural(
      ProceduralOrigin{.var = var}, declared.name, type);
  MapProceduralVar(var, AutomaticVarBinding{.type = type});
  return parameter;
}

template <typename AfterFormals>
auto ProcessLowerer::LowerSubroutine(
    const hir::SubroutineDecl& src, std::optional<CallableForm> member_form,
    std::span<const SubroutineStatic> made_anew, AfterFormals after_formals)
    -> diag::Result<mir::CallableCode> {
  mir::CallableCode code = mir::CallableCode::Defined(src.span);
  CallableBindings bindings(owner_->Unit(), code);
  BoundImplicitParameters bound =
      EnterSubroutineBody(src, member_form, code, bindings);
  WalkFrame body_frame = bound.frame;
  std::vector<mir::LocalId> params = std::move(bound.params);
  runs_on_ = bound.runs_on;
  const mir::CompilationUnit& unit = owner_->Unit();

  // A formal or the result a detached branch names lives in a cell the body's
  // entry makes, kept alive by every branch naming it (LRM 6.21); it starts
  // where the others do, and the completion reads it from that cell.
  OpenActivationScope(*this, body_frame, DeclaredAhead(src));

  // A variable the subroutine keeps for every call that this body makes anew
  // starts at its type's value, before anything the call hands in is written
  // into it (LRM 13.4.3); a reference to it then names this one.
  for (const SubroutineStatic& kept : made_anew) {
    body_frame.Builder().AppendStmt(
        mir::LocalDeclStmt{
            .target = bindings.DeclareNamed(
                kept.origin, kept.name, owner_->TranslateType(kept.type)),
            .init = BuildDeclaredInitialValue(*owner_, body_frame, kept.type)});
  }

  // Formals normalize into the signature's data flow (LRM 13.5). A formal that
  // brings a value in is a parameter; one that is no parameter brings nothing
  // in, and its variable's final value rides the completion payload -- copied
  // out at completion rather than aliased live. An `inout` is both a parameter
  // and a payload component.
  for (const auto& param : src.params) {
    const mir::TypeId value_type = owner_->TranslateType(param.type);
    const std::optional<mir::TypeId> param_type =
        ParamTypeOf(owner_->Unit(), value_type, param.direction);
    const bool by_reference =
        param_type.has_value() && unit.types.Get(*param_type).Borrows();

    // A variable every call shares (LRM 13.3.2) is assigned what the call hands
    // in as the body begins; an output there takes nothing in and keeps what
    // the last call left.
    const auto shared = [&]() -> std::optional<mir::LocalId> {
      if (!param_type.has_value()) return std::nullopt;
      if (by_reference) {
        throw InternalError(
            "ProcessLowerer::LowerSubroutine: a formal bound by reference is "
            "one every call shares, though it stands for the actual each call "
            "binds (LRM 13.5.2) -- please report this as a bug");
      }
      mir::Builder body = body_frame.Builder();
      const mir::LocalId parameter = bindings.DeclareAnonymous(value_type);
      const AccessPath place{
          .owner = body.Add(
              LowerSubroutineVariableExpr(*this, body_frame, param.variable)),
          .descent = {}};
      body.AppendStmt(
          mir::ExprStmt{
              .expr = body.Add(BuildStoreExpr(
                  owner_->Unit(), body, place,
                  body.ReadLocal(parameter, value_type)))});
      return parameter;
    };
    // A variable this activation makes starts at what the call hands in, or
    // at its default where the call hands in nothing.
    const auto of_this_activation =
        [&](hir::ProceduralVarId var,
            const hir::ProceduralVarDecl& decl) -> std::optional<mir::LocalId> {
      if (!param_type.has_value()) {
        body_frame.Builder().AppendStmt(LowerVarStart(
            *this, body_frame, var, decl.name,
            DefaultInitialValue(*this, body_frame, decl)));
        return std::nullopt;
      }
      if (by_reference) {
        return DeclareReferenceFormal(bindings, var, decl, *param_type);
      }
      return DeclareParameterVar(*this, body_frame, var, decl);
    };

    const std::optional<mir::LocalId> parameter = std::visit(
        Overloaded{
            [&](hir::ProceduralVarId var) -> std::optional<mir::LocalId> {
              return of_this_activation(var, src.body.procedural_vars.Get(var));
            },
            [&](const hir::RoutedValueRef&) { return shared(); },
            [&](const hir::NamespaceValueRef&) { return shared(); }},
        param.variable);
    if (parameter.has_value()) params.push_back(*parameter);
    switch (param.direction) {
      case hir::ParamDirection::kOutput:
      case hir::ParamDirection::kInOut:
        output_vars_.push_back(param.variable);
        break;
      case hir::ParamDirection::kInput:
      case hir::ParamDirection::kRef:
      case hir::ParamDirection::kConstRef:
        break;
    }
  }

  // LRM 13.4.1 implicit result variable: the leading completion-payload
  // component, the value a fall-through or value-less `return` carries. One the
  // body declares starts at its default on each call (declared without its
  // source name, which is the function's own and has to keep resolving to the
  // function for a self-recursive call); one every call shares (LRM 13.3.2)
  // keeps what the last call left. void functions and tasks have none.
  if (src.result_var.has_value()) {
    std::visit(
        Overloaded{
            [&](hir::ProceduralVarId var) {
              body_frame.Builder().AppendStmt(LowerVarStart(
                  *this, body_frame, var, std::nullopt,
                  DefaultInitialValue(
                      *this, body_frame, src.body.procedural_vars.Get(var))));
            },
            [](const hir::RoutedValueRef&) {},
            [](const hir::NamespaceValueRef&) {}},
        *src.result_var);
    result_var_ = src.result_var;
  }

  // A definition produces the completion its declaration fixes, so it reads
  // that interface from the declaration rather than assembling it from the
  // locals it just built.
  const mir::TypeId result_type = SubroutineCallTypeOf(*owner_, src);
  result_type_ = result_type;
  result_passing_ = ResultPassingOf(src.result_direction);
  declared_result_type_ = owner_->TranslateType(src.result_type);

  auto after = after_formals(code, bindings, body_frame, params);
  if (!after) return std::unexpected(std::move(after.error()));

  DeclareCallerLocation(
      owner_->Unit(), src.track_caller, bindings, code, params);

  // A task carries a name, so any task can be a `disable` target (LRM 9.6.2)
  // and every task is therefore a region that consumes the effect naming it:
  // each activation leaves through its own body end and completes normally
  // there, so the enabling statement resumes and the completion payload is
  // still produced (the LRM leaves a disabled task's output values
  // unspecified). A function cannot be named and never suspends, so it needs
  // no region.
  const std::optional<StaticStorageHome> disable_target =
      owner_->Unit().types.Get(result_type).Is<mir::CoroutineType>()
          ? RootScope().disable_target
          : std::nullopt;
  if (disable_target.has_value()) {
    // The region brackets the whole body, so every activation of the task is
    // inside the target for as long as it runs -- which is what makes one
    // `disable` reach them all (LRM 9.6.2).
    mir::Block body_block;
    const WalkFrame inner_frame = body_frame.WithBlock(&body_block);
    auto lowered = body_writer_ ? body_writer_(*this, inner_frame)
                                : LowerStraightLineBodyInto(*this, inner_frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    body_frame.Builder().AppendStmt(BuildTargetExtent(
        *this, body_frame, std::move(body_block), *disable_target));
  } else {
    auto lowered = LowerStraightLineBodyInto(*this, body_frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
  }

  // Close the body with a trailing return of the fall-through payload, the same
  // completion a body falling off its end carries (LRM 13.3). The completion is
  // a real body statement, not a backend-appended epilogue. A body passing its
  // result back by reference is its one return, and has no result variable to
  // fall through with.
  if (result_passing_ == Passing::kByValue) {
    body_frame.Builder().AppendStmt(
        mir::ReturnStmt{.value = BuildReturnPayload(body_frame, std::nullopt)});
  }

  code.params = std::move(params);
  code.result_type = result_type;
  return code;
}

auto ProcessLowerer::Run(
    const hir::SubroutineDecl& src, std::optional<CallableForm> member_form,
    std::optional<TakenForm> reporting_at, std::optional<ConstantForm> constant)
    -> diag::Result<mir::CallableCode> {
  switch (src.kind) {
    case hir::SubroutineKind::kTask:
    case hir::SubroutineKind::kFunction:
      break;
    // A constraint block is handed the problem of the call of `randomize()`
    // calling it (LRM 18.5), after its object, and states its constraints to
    // it; the handle is held in a local for the body to name.
    case hir::SubroutineKind::kConstraintBlock:
    case hir::SubroutineKind::kStaticConstraintBlock:
      return LowerSubroutine(
          src, member_form, {},
          [&](mir::CallableCode&, CallableBindings& bindings, WalkFrame& frame,
              std::vector<mir::LocalId>& params) -> diag::Result<void> {
            mir::CompilationUnit& unit = owner_->Unit();
            const mir::TypeId handed =
                *ConstraintProblemParamTypeOf(unit, src.kind);
            const mir::LocalId param = bindings.DeclareAnonymous(handed);
            params.push_back(param);
            mir::Builder block = frame.Builder();
            const mir::LocalId held =
                bindings.DeclareAnonymous(unit.builtins.constraint_problem);
            block.AppendStmt(
                mir::LocalDeclStmt{
                    .target = held,
                    .init = block.Read(block.Add(
                        mir::MakeDerefExpr(
                            block.ReadLocal(param, handed),
                            unit.builtins.constraint_problem)))});
            frame = frame.WithConstraintProblem(held);
            return {};
          });
  }
  const std::optional<mir::TypeId> report_type =
      ReportParamTypeOf(owner_->Unit(), src.kind);
  // A task is never run by a waited evaluation, so it has one form.
  if (!report_type.has_value()) {
    return LowerSubroutine(
        src, member_form, {},
        [](mir::CallableCode&, CallableBindings&, WalkFrame&,
           std::vector<mir::LocalId>&) -> diag::Result<void> { return {}; });
  }

  // A function is handed where to report what a call of it reads (LRM 9.4.2),
  // after its formals. The form a waited evaluation runs states there what its
  // body reaches as it reaches it, and is made from the same body by a lowerer
  // of its own; the form every other call runs states nothing and enters the
  // first where it is handed a report to state what it reads into, so a body
  // run for no evaluation carries nothing of what one does, and hands the
  // functions it calls none.
  //
  // Each other form is declared beside the form that enters it -- a member of
  // the class that declares the function, or of the unit where none does -- so
  // it is entered on the same object. The form collecting into a report hands
  // the report its own name, so its number is taken before its body is lowered.
  const auto take = [&](const std::optional<TakenForm>& at) {
    if (at.has_value()) return at->callable;
    if (owner_ctor_frame_.current_class.cls != nullptr) {
      return owner_->Unit().TakeClassCallable(
          owner_ctor_frame_.current_class.id);
    }
    return owner_->Unit().TakeNamespaceCallable();
  };
  const auto state = [&](const std::optional<TakenForm>& at,
                         mir::CallableId form, mir::CallableCode code) {
    if (at.has_value()) {
      at->compiled->callables.emplace(form, std::move(code));
    } else if (owner_ctor_frame_.current_class.cls != nullptr) {
      owner_->Unit().StateClassCallable(form, std::nullopt, std::move(code));
    } else {
      owner_->Unit().StateCallable(form, std::move(code));
    }
    return mir::DirectTarget{mir::CallableTarget{.callable = form}};
  };

  const mir::CallableId recording_form = take(reporting_at);
  ProcessLowerer recording_lowerer = *this;
  auto recording_code = recording_lowerer.LowerSubroutine(
      src, member_form, {},
      [&](mir::CallableCode& code, CallableBindings& bindings, WalkFrame& frame,
          std::vector<mir::LocalId>& params) -> diag::Result<void> {
        const mir::LocalId report = bindings.DeclareAnonymous(*report_type);
        params.push_back(report);
        auto stated = recording_lowerer.BuildRecordingPrologue(
            frame, code, recording_form, src.accesses, report);
        if (!stated) return std::unexpected(std::move(stated.error()));
        frame =
            frame.WithEvaluationContext(ReportingEvaluation{.report = report});
        return {};
      });
  if (!recording_code) {
    return std::unexpected(std::move(recording_code.error()));
  }
  const mir::DirectTarget recording =
      state(reporting_at, recording_form, *std::move(recording_code));

  // The form a constant function call runs (LRM 13.4.3) is the same body
  // acting on nothing but its value: it makes anew each variable the function
  // keeps for every call, leaves out what acts on anything else, and hands the
  // report it is handed on to the functions it calls, so each runs its own such
  // form.
  std::optional<mir::DirectTarget> evaluating_as_constant;
  if (constant.has_value()) {
    ProcessLowerer constant_lowerer = *this;
    auto constant_code = constant_lowerer.LowerSubroutine(
        src, member_form, constant->made_anew,
        [&](mir::CallableCode&, CallableBindings& bindings, WalkFrame& frame,
            std::vector<mir::LocalId>& params) -> diag::Result<void> {
          const mir::LocalId report = bindings.DeclareAnonymous(*report_type);
          params.push_back(report);
          frame = frame.WithEvaluationContext(
              ImmediateFunctionContext{.report = report});
          return {};
        });
    if (!constant_code) {
      return std::unexpected(std::move(constant_code.error()));
    }
    evaluating_as_constant =
        state(constant->at, take(constant->at), *std::move(constant_code));
  }

  return LowerSubroutine(
      src, member_form, {},
      [&](mir::CallableCode& code, CallableBindings& bindings, WalkFrame& frame,
          std::vector<mir::LocalId>& params) -> diag::Result<void> {
        const mir::LocalId report = bindings.DeclareAnonymous(*report_type);
        params.push_back(report);
        ForwardToOtherForms(
            frame, code, params, report, recording, evaluating_as_constant);
        return {};
      });
}

namespace {

// The clause's test on a callee's kind and on the direction of each of its
// formals, `params`.
auto AdmitsConstantCall(hir::SubroutineKind kind, const auto& params) -> bool {
  switch (kind) {
    case hir::SubroutineKind::kFunction:
      break;
    case hir::SubroutineKind::kTask:
    case hir::SubroutineKind::kConstraintBlock:
    case hir::SubroutineKind::kStaticConstraintBlock:
      return false;
  }
  return std::ranges::all_of(params, [](const auto& param) {
    switch (param.direction) {
      case hir::ParamDirection::kInput:
        return true;
      case hir::ParamDirection::kOutput:
      case hir::ParamDirection::kInOut:
      case hir::ParamDirection::kRef:
      case hir::ParamDirection::kConstRef:
        return false;
    }
    throw InternalError("AdmitsConstantCall: unknown parameter direction");
  });
}

}  // namespace

auto AdmitsConstantCall(const hir::SubroutineDecl& decl) -> bool {
  return AdmitsConstantCall(decl.kind, decl.params);
}

auto AdmitsConstantCall(const hir::CalleeInterface& callee) -> bool {
  return AdmitsConstantCall(callee.kind, callee.params);
}

SubroutineStatics::SubroutineStatics(const hir::StructuralScope& scope)
    : scope_(&scope) {
  // A call writes only a variable. A local parameter the subroutine declares is
  // a constant (LRM 6.20.4) settled once for the object, so every call, a
  // constant function call among them, reads the object's own.
  const auto is_variable = [](const hir::StructuralDataObjectKind& kind) {
    return std::visit(
        Overloaded{
            [](const hir::StructuralVariableDecl&) { return true; },
            [](const hir::StructuralNetDecl&) { return false; },
            [](const hir::StructuralReferenceDecl&) { return false; },
            [](const hir::StructuralGenvarDecl&) { return false; },
            [](const hir::StructuralConstructionValueDecl&) { return false; },
            [](const hir::StructuralParameterDecl&) { return false; },
            [](const hir::StructuralLocalparamDecl&) { return false; },
        },
        kind);
  };
  for (const hir::StructuralDataObjectId id :
       scope.structural_data_objects.Ids()) {
    const hir::StructuralDataObjectDecl& declared =
        scope.structural_data_objects.Get(id);
    if (declared.lexical_scope.has_value() && is_variable(declared.kind)) {
      declared_in_[*declared.lexical_scope].push_back(id);
    }
  }
}

auto SubroutineStatics::Of(
    const hir::SubroutineDecl& decl,
    const std::function<SubroutineStaticOrigin(hir::StructuralDataObjectId)>&
        origin_of) const -> std::vector<SubroutineStatic> {
  std::vector<hir::StructuralDataObjectId> own;
  std::vector<hir::ProceduralScopeId> unvisited{decl.body.root_scope};
  while (!unvisited.empty()) {
    const hir::ProceduralScopeId at = unvisited.back();
    unvisited.pop_back();
    if (const auto declared = declared_in_.find(at);
        declared != declared_in_.end()) {
      own.insert(own.end(), declared->second.begin(), declared->second.end());
    }
    const hir::ProceduralScopeDecl& scope = scope_->procedural_scopes.Get(at);
    unvisited.insert(
        unvisited.end(), scope.child_scopes.begin(), scope.child_scopes.end());
  }
  std::ranges::sort(own);
  std::vector<SubroutineStatic> kept;
  for (const hir::StructuralDataObjectId id : own) {
    const hir::StructuralDataObjectDecl& declared =
        scope_->structural_data_objects.Get(id);
    kept.push_back(
        SubroutineStatic{
            .origin = origin_of(id),
            .name = declared.name,
            .type = declared.type});
  }
  return kept;
}

void ProcessLowerer::RegisterConstructorFormals(
    const hir::SubroutineDecl& ctor, const WalkFrame& frame,
    std::vector<mir::LocalId>& params) {
  OpenActivationScope(*this, frame, DeclaredAhead(ctor));
  for (const auto& param : ctor.params) {
    // A constructor is a class method, automatic (LRM 8.6), so each formal is
    // a variable of its body.
    const auto* var = std::get_if<hir::ProceduralVarId>(&param.variable);
    if (var == nullptr) {
      throw InternalError(
          "ProcessLowerer::RegisterConstructorFormals: a constructor's formal "
          "is kept beyond its body, though a class method is automatic (LRM "
          "8.6) -- please report this as a bug");
    }
    switch (param.direction) {
      case hir::ParamDirection::kInput:
        params.push_back(DeclareParameterVar(
            *this, frame, *var, ctor.body.procedural_vars.Get(*var)));
        break;
      case hir::ParamDirection::kRef:
      case hir::ParamDirection::kConstRef: {
        const hir::ProceduralVarDecl& declared =
            ctor.body.procedural_vars.Get(*var);
        params.push_back(DeclareReferenceFormal(
            *frame.bindings, *var, declared,
            *ParamTypeOf(
                owner_->Unit(), owner_->TranslateType(declared.type),
                param.direction)));
        break;
      }
      case hir::ParamDirection::kOutput:
      case hir::ParamDirection::kInOut:
        throw InternalError(
            "ProcessLowerer::RegisterConstructorFormals: a construction "
            "carries nothing back to an 'output' or 'inout' actual, and "
            "AST-to-HIR refuses a constructor declaring one");
    }
  }
}

auto ProcessLowerer::LowerConstructorBodyInto(const WalkFrame& frame)
    -> diag::Result<void> {
  return LowerStraightLineBodyInto(*this, frame);
}

namespace {

// The design asked a wait to watch what `why` says cannot be watched yet (LRM
// 9.4.2). The body compiled whether or not a wait reached it, so the request
// fails here, placed at what cannot be watched.
void AppendRefuseReport(
    const mir::CompilationUnit& unit, mir::Builder block,
    const std::string& why) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = support::BuiltinFn::kRefuseReport},
                  {block.Add(
                      mir::MakeStringLiteral(unit.builtins.string, why))},
                  unit.builtins.void_type))});
}

}  // namespace

auto ProcessLowerer::ReportCellsRead(
    const WalkFrame& frame, const hir::Accesses& accesses, mir::LocalId report)
    -> diag::Result<void> {
  if (accesses.unreportable.has_value()) {
    AppendRefuseReport(
        owner_->Unit(), frame.WithSpan(accesses.unreportable->span).Builder(),
        accesses.unreportable->why);
    return {};
  }
  return ReportCells(*this, frame, report, accesses.read_parts);
}

auto ProcessLowerer::BuildConstructionReport(
    const WalkFrame& frame, const hir::Accesses& accesses, mir::LocalId report)
    -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  mir::Block asked;
  auto reported = ReportCellsRead(frame.WithBlock(&asked), accesses, report);
  if (!reported) return std::unexpected(std::move(reported.error()));
  const mir::ExprId handed = BuildReportHanded(owner_->Unit(), block, report);
  block.AppendIfThen(handed, std::move(asked));
  return {};
}

auto ProcessLowerer::BuildRecordingPrologue(
    const WalkFrame& frame, const mir::CallableCode& code, mir::CallableId form,
    const hir::Accesses& accesses, mir::LocalId report) -> diag::Result<void> {
  mir::CompilationUnit& unit = owner_->Unit();
  mir::Builder block = frame.Builder();

  // An implicit list is collected without running anything (LRM 9.2.2.2.1),
  // and so is what a process writes: the function states what its text reads,
  // what it writes and the static variables it declares, has each function the
  // list follows do the same, and hands back the defaults its result and
  // outputs start at. What it states depends on nothing but its text and what
  // it runs on -- its object, or, for a function run on none, the instances its
  // class belongs to -- so it states it the first time the report reaches it
  // on that, and a function reached again -- through a cycle of calls, or by a
  // second path -- states nothing more. A body reading what no wait can
  // watch yet states nothing, and refuses only a report that asks what it
  // reads.
  mir::Block collecting;
  mir::Builder collecting_builder = block.Into(collecting);
  if (accesses.unreportable.has_value()) {
    mir::Block refused;
    AppendRefuseReport(
        unit,
        frame.WithBlock(&refused)
            .WithSpan(accesses.unreportable->span)
            .Builder(),
        accesses.unreportable->why);
    const mir::ExprId asks = collecting_builder.Add(
        mir::MakeBinary(
            unit, collecting_builder.Body(), mir::BinaryOp::kInequality,
            BuildReportCall(
                unit, collecting_builder, report,
                support::BuiltinFn::kAccessReportStatesReads, {},
                unit.builtins.machine_int64),
            mir::BuildMachineIntLiteral(unit, collecting_builder, 0),
            unit.builtins.machine_bool));
    collecting_builder.AppendIfThen(asks, std::move(refused));
  } else {
    mir::Block first_reached;
    auto listed = ReportAccesses(
        *this, frame.WithBlock(&first_reached), accesses, report);
    if (!listed) return std::unexpected(std::move(listed.error()));
    // The form's name: its unit's body and its number there, which no other
    // function of the program has.
    const mir::ExprId name = collecting_builder.Add(
        mir::MakeStringLiteral(
            unit.builtins.machine_c_string,
            std::format("{}#{}", unit.body_name, form.value)));
    const mir::TypeId erased = mir::ErasedPointer(unit.types);
    const mir::ExprId on =
        runs_on_.has_value()
            ? collecting_builder.Add(
                  mir::Expr{
                      .data =
                          mir::CastExpr{
                              .operand = collecting_builder.ReadLocal(
                                  *runs_on_, code.locals.Get(*runs_on_).type)},
                      .type = erased})
            : collecting_builder.Add(
                  mir::Expr{.data = mir::NullLiteral{}, .type = erased});
    const mir::ExprId visited = BuildReportCall(
        unit, collecting_builder, report,
        support::BuiltinFn::kAccessReportVisit, {name, on},
        unit.builtins.machine_int64);
    const mir::ExprId first = collecting_builder.Add(
        mir::MakeBinary(
            unit, collecting_builder.Body(), mir::BinaryOp::kInequality,
            visited, mir::BuildMachineIntLiteral(unit, collecting_builder, 0),
            unit.builtins.machine_bool));
    collecting_builder.AppendIfThen(first, std::move(first_reached));
  }
  // A result passed back by reference starts at the reference to nothing,
  // which no caller collecting reads.
  std::optional<mir::ExprId> starts_at;
  if (result_passing_ != Passing::kByValue) {
    starts_at = collecting_builder.Add(
        mir::Expr{
            .data = mir::CallExpr{.callee = mir::Construct{}, .arguments = {}},
            .type =
                PassedTypeOf(unit, declared_result_type_, result_passing_)});
  }
  collecting_builder.AppendStmt(
      mir::ReturnStmt{
          .value =
              BuildReturnPayload(frame.WithBlock(&collecting), starts_at)});
  const mir::ExprId runs_the_body = BuildReportCall(
      unit, block, report, support::BuiltinFn::kAccessReportRunsTheBody, {},
      unit.builtins.machine_int64);
  const mir::ExprId collects = block.Add(
      mir::MakeBinary(
          unit, block.Body(), mir::BinaryOp::kEquality, runs_the_body,
          mir::BuildMachineIntLiteral(unit, block, 0),
          unit.builtins.machine_bool));
  block.AppendIfThen(collects, std::move(collecting));

  // A waited evaluation runs the function, since it needs its value, and the
  // function states the cells its text reads before its body states what it
  // reaches through a handle.
  return ReportCellsRead(frame, accesses, report);
}

void ProcessLowerer::ForwardToOtherForms(
    const WalkFrame& frame, const mir::CallableCode& code,
    std::span<const mir::LocalId> params, mir::LocalId report,
    mir::DirectTarget recording, std::optional<mir::DirectTarget> constant) {
  const mir::CompilationUnit& unit = owner_->Unit();
  mir::Builder block = frame.Builder();
  // Another form is entered on the object this one was, and handed every other
  // parameter as it was handed them; what it answers is this one's answer.
  const auto enter = [&](mir::Builder at, mir::DirectTarget form) {
    mir::Direct callee{.target = form};
    std::vector<mir::ExprId> arguments;
    arguments.reserve(params.size());
    for (const mir::LocalId param : params) {
      const mir::ExprId value =
          at.ReadLocal(param, code.locals.Get(param).type);
      if (param == code.receiver) {
        callee.receiver = BuildObjectDeref(unit, at, value);
        continue;
      }
      arguments.push_back(value);
    }
    const mir::ExprId call = at.Add(
        mir::MakeCallExpr(
            std::move(callee), std::move(arguments), result_type_));
    if (result_type_ == unit.builtins.void_type) {
      at.AppendStmt(mir::ExprStmt{.expr = call});
      at.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
    } else {
      at.AppendStmt(mir::ReturnStmt{.value = call});
    }
  };
  mir::Block forwarding;
  mir::Builder forwarding_builder = block.Into(forwarding);
  const mir::ExprId evaluates_as_constant = forwarding_builder.Add(
      mir::MakeBinary(
          unit, forwarding_builder.Body(), mir::BinaryOp::kInequality,
          BuildReportCall(
              unit, forwarding_builder, report,
              support::BuiltinFn::kAccessReportEvaluatesAsConstant, {},
              unit.builtins.machine_int64),
          mir::BuildMachineIntLiteral(unit, forwarding_builder, 0),
          unit.builtins.machine_bool));
  mir::Block as_constant;
  if (constant.has_value()) {
    enter(forwarding_builder.Into(as_constant), *constant);
  }
  mir::Block recorded;
  enter(forwarding_builder.Into(recorded), recording);
  forwarding_builder.AppendStmt(
      mir::IfStmt{
          .condition = evaluates_as_constant,
          .then_scope = forwarding_builder.AddScope(std::move(as_constant)),
          .else_scope = forwarding_builder.AddScope(std::move(recorded))});
  const mir::ExprId handed = BuildReportHanded(unit, block, report);
  block.AppendIfThen(handed, std::move(forwarding));
}

auto ProcessLowerer::BuildReturnPayload(
    const WalkFrame& frame, std::optional<mir::ExprId> explicit_value)
    -> std::optional<mir::ExprId> {
  mir::Builder block = frame.Builder();
  const mir::Type& result_ty = owner_->Unit().types.Get(result_type_);
  const mir::TypeId payload_type =
      result_ty.Is<mir::CoroutineType>()
          ? result_ty.Get<mir::CoroutineType>().payload
          : result_type_;
  if (payload_type == owner_->Unit().builtins.void_type) return std::nullopt;

  mir::CompilationUnit& unit = owner_->Unit();
  std::vector<mir::ExprId> components;
  const auto read = [&](mir::Expr place) {
    return PathValue(
        unit, block,
        AccessPath{.owner = block.Add(std::move(place)), .descent = {}});
  };
  // A return's value is the result, bound as the result is passed; a body
  // falling off its end completes with its result variable (LRM 13.4.1).
  if (explicit_value.has_value()) {
    components.push_back(*explicit_value);
  } else if (result_var_.has_value()) {
    components.push_back(
        read(LowerSubroutineVariableExpr(*this, frame, *result_var_)));
  }
  for (const hir::SubroutineVariable& output : output_vars_) {
    components.push_back(
        read(LowerSubroutineVariableExpr(*this, frame, output)));
  }
  return block.Add(
      mir::Expr{
          .data = mir::CompositeExpr{.parts = std::move(components)},
          .type = payload_type});
}

auto ProcessLowerer::ControlCellOf(hir::ControlledAssertionId assertion) const
    -> const StaticCellBinding& {
  const auto found = controls_.find(assertion);
  if (found == controls_.end()) {
    throw InternalError(
        "ProcessLowerer::ControlCellOf: a statement the assertion control "
        "tasks select was given no control cell");
  }
  return found->second;
}

auto ProcessLowerer::AttemptsCellOf(hir::ControlledAssertionId assertion) const
    -> const StaticCellBinding& {
  const auto found = attempts_.find(assertion);
  if (found == attempts_.end()) {
    throw InternalError(
        "ProcessLowerer::AttemptsCellOf: a concurrent assertion statement was "
        "given no attempts -- please report this as a bug");
  }
  return found->second;
}

auto ProcessLowerer::ControlPlace(
    const WalkFrame& frame, hir::ControlledAssertionId assertion) const
    -> mir::ExprId {
  const StaticCellBinding& binding = ControlCellOf(assertion);
  return frame.Builder().Add(BuildStaticStorageAccess(
      owner_->Unit(), frame, binding.home, binding.cell_type,
      mir::EnclosingHops{}));
}

}  // namespace lyra::lowering::hir_to_mir
