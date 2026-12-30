#include "lyra/lowering/hir_to_mir/only_accesses_storage.hpp"

#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/hir/array_iterator_method.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/evaluation_effect.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Whether calling the system subroutine `id` gives a value computed from its
// arguments and does nothing else.
auto ComputesFromItsArguments(support::SystemSubroutineId id) -> bool {
  using support::LookupSystemSubroutine;
  return std::visit(
      Overloaded{
          [](const support::BitVectorSystemSubroutineInfo&) { return true; },
          [](const support::PrintSystemSubroutineInfo&) { return false; },
          [](const support::TerminationSystemSubroutineInfo&) { return false; },
          [](const support::ProgramControlSystemSubroutineInfo&) {
            return false;
          },
          [](const support::DiagnosticSystemSubroutineInfo&) { return false; },
          [](const support::FatalSystemSubroutineInfo&) { return false; },
          [](const support::FileIOSystemSubroutineInfo&) { return false; },
          [](const support::ScanSystemSubroutineInfo&) { return false; },
          [](const support::SFormatSystemSubroutineInfo&) { return false; },
          [](const support::TimeSystemSubroutineInfo&) { return false; },
          [](const support::TimeFormatSystemSubroutineInfo&) { return false; },
          [](const support::PrintTimescaleSystemSubroutineInfo&) {
            return false;
          },
          [](const support::PlusargsSystemSubroutineInfo&) { return false; },
          [](const support::MemFileSystemSubroutineInfo&) { return false; },
          [](const support::HostCommandSystemSubroutineInfo&) { return false; },
          [](const support::StacktraceSystemSubroutineInfo&) { return false; },
          [](const support::RandomSystemSubroutineInfo&) { return false; },
          [](const support::DistributionSystemSubroutineInfo&) {
            return false;
          },
          [](const support::StochasticAnalysisSystemSubroutineInfo&) {
            return false;
          },
          [](const support::SampledValueSystemSubroutineInfo&) {
            return false;
          },
          [](const support::ValueChangeSystemSubroutineInfo&) { return false; },
          [](const support::PastValueSystemSubroutineInfo&) { return false; },
          [](const support::ValueDumpSystemSubroutineInfo&) { return false; },
          [](const support::CoverageDatabaseSystemSubroutineInfo&) {
            return false;
          },
          [](const support::AssertionControlSystemSubroutineInfo&) {
            return false;
          }},
      LookupSystemSubroutine(id).semantic);
}

// Whether the array method `method` leaves the array as it found it (LRM 7.12).
auto LeavesTheArray(hir::ArrayIteratorMethod method) -> bool {
  switch (method) {
    case hir::ArrayIteratorMethod::kSort:
    case hir::ArrayIteratorMethod::kRsort:
      return false;
    case hir::ArrayIteratorMethod::kSum:
    case hir::ArrayIteratorMethod::kProduct:
    case hir::ArrayIteratorMethod::kAnd:
    case hir::ArrayIteratorMethod::kOr:
    case hir::ArrayIteratorMethod::kXor:
    case hir::ArrayIteratorMethod::kFind:
    case hir::ArrayIteratorMethod::kFindIndex:
    case hir::ArrayIteratorMethod::kFindFirst:
    case hir::ArrayIteratorMethod::kFindFirstIndex:
    case hir::ArrayIteratorMethod::kFindLast:
    case hir::ArrayIteratorMethod::kFindLastIndex:
    case hir::ArrayIteratorMethod::kMin:
    case hir::ArrayIteratorMethod::kMax:
    case hir::ArrayIteratorMethod::kUnique:
    case hir::ArrayIteratorMethod::kUniqueIndex:
    case hir::ArrayIteratorMethod::kMap:
      return true;
  }
  std::unreachable();
}

class ExprWalk {
 public:
  ExprWalk(
      const hir::CompilationUnit& unit, const hir::ExpressionArenas& code,
      const hir::TreeArenas& trees)
      : unit_(&unit), code_(&code), trees_(trees) {
  }

  [[nodiscard]] auto Expr(hir::ExprId id) const -> bool {
    const hir::Expr& expr = code_->exprs.Get(id);
    if (MayReport(expr.type) || !Itself(expr.data)) return false;
    bool only = true;
    const auto operand = [&](hir::ExprId held) { only = only && Expr(held); };
    hir::ForEachOperand(expr.data, Evaluated(operand));
    return only;
  }

  template <typename Visit>
  [[nodiscard]] auto Evaluated(const Visit& visit) const
      -> hir::EvaluatedOperands<Visit> {
    return {.trees = trees_, .visit = &visit};
  }

 private:
  // Whether reading a value of `type` or writing one may have the tool say
  // something each time, as the standard asks where an associative array is
  // read at an index naming no entry (LRM 7.8.6) or a queue is given more than
  // it holds (LRM 7.10.5).
  [[nodiscard]] auto MayReport(hir::TypeId type) const -> bool {
    const hir::Type& held = unit_->types.Get(type);
    return held.Is<hir::AssociativeArrayType>() || held.Is<hir::QueueType>();
  }

  // Whether evaluating the expression does nothing more, its operands set
  // aside. What an object reached through a handle holds is stated by no
  // summary, being whatever object that is when the body runs.
  [[nodiscard]] static auto Itself(const hir::ExprData& data) -> bool {
    switch (hir::EffectOf(data)) {
      case hir::EvaluationEffect::kNone:
        return true;
      case hir::EvaluationEffect::kWrites: {
        const auto* assign = std::get_if<hir::AssignExpr>(&data);
        return assign == nullptr || LandsUndelayed(assign->timing);
      }
      case hir::EvaluationEffect::kCalls:
        return DoesNoMoreThanStated(std::get<hir::CallExpr>(data).callee);
      case hir::EvaluationEffect::kOther:
        return false;
    }
    std::unreachable();
  }

  // Whether an assignment lands as it runs or in the NBA region of the time
  // step it runs in. One a control delays (LRM 10.4.2) waits for something no
  // summary states.
  static auto LandsUndelayed(const hir::EffectTiming& timing) -> bool {
    return std::visit(
        Overloaded{
            [](const hir::ImmediateEffect&) { return true; },
            [](const hir::NonBlockingEffect& effect) {
              return !effect.control.has_value();
            }},
        timing);
  }

  // Whether a call does nothing beside computing from its arguments and what
  // its callee states of itself, which a function of the source does.
  static auto DoesNoMoreThanStated(const hir::SubroutineRef& callee) -> bool {
    return std::visit(
        Overloaded{
            [](const hir::StructuralSubroutineRef&) { return true; },
            [](const hir::StaticMethodCallRef&) { return true; },
            [](const hir::ResolvedMethodCallRef&) { return true; },
            [](const hir::NamespaceSubroutineRef&) { return true; },
            [](const hir::PublishedScopeMethodRef&) { return true; },
            [](const hir::SystemSubroutineRef& ref) {
              return ComputesFromItsArguments(ref.id);
            },
            [](const hir::EnumMethodRef&) { return true; },
            [](const hir::ArrayIteratorMethodRef& ref) {
              return LeavesTheArray(ref.method);
            },
            // What a built-in method does is stated nowhere here, and a DPI-C
            // import's body is foreign code (LRM 35.5).
            [](const hir::BuiltinMethodRef&) { return false; },
            [](const hir::ForeignImportRef&) { return false; },
            // The value of an earlier tick, which no storage stated holds.
            [](const hir::PastValueRef&) { return false; },
            [](const hir::ValueChangeRef&) { return false; },
            [](const hir::MethodCallRef&) { return false; }},
        callee);
  }

  const hir::CompilationUnit* unit_;
  const hir::ExpressionArenas* code_;
  hir::TreeArenas trees_;
};

class Walk {
 public:
  explicit Walk(const ProcessLowerer& process)
      : process_(&process),
        body_(&process.HirBody()),
        exprs_(process.Owner().Hir(), body_->code, body_->Trees()) {
  }

  [[nodiscard]] auto Scope(hir::ProceduralScopeId id) const -> bool {
    // An event a covergroup is sampled at as the scope is entered or left (LRM
    // 19.3).
    const ScopeBlockEvents& events = process_->Scopes().Get(id).block_events;
    return events.at_begin.empty() && events.at_end.empty();
  }

  [[nodiscard]] auto Stmt(hir::StmtId id) const -> bool {
    const hir::StmtData& data = body_->stmts.Get(id).data;
    if (!Itself(data)) return false;
    bool only = true;
    hir::ForEachChildStmt(
        data, [&](hir::StmtId child) { only = only && Stmt(child); });
    const auto operand = [&](hir::ExprId expr) {
      only = only && exprs_.Expr(expr);
    };
    hir::ForEachExpr(data, exprs_.Evaluated(operand));
    return only;
  }

 private:
  // Whether the statement does nothing more, what it holds set aside.
  [[nodiscard]] auto Itself(const hir::StmtData& data) const -> bool {
    // A qualified statement reports each violation of its keyword (LRM 12.4.2,
    // 12.5.3, 12.6.3).
    return std::visit(
        Overloaded{
            [](const hir::EmptyStmt&) { return true; },
            [&](const hir::VarDeclStmt& s) {
              const std::optional<hir::ExprId>& init =
                  body_->code.procedural_vars.Get(s.var).init;
              return !init.has_value() || exprs_.Expr(*init);
            },
            [](const hir::ExprStmt&) { return true; },
            [&](const hir::BlockStmt& s) { return Scope(s.scope); },
            [](const hir::IfStmt& s) { return !s.check.has_value(); },
            [](const hir::CaseStmt& s) { return !s.check.has_value(); },
            [](const hir::PatternCaseStmt& s) { return !s.check.has_value(); },
            [](const hir::RandCaseStmt&) { return false; },
            [](const hir::ForStmt&) { return true; },
            [](const hir::ForeachStmt&) { return true; },
            [](const hir::WhileStmt&) { return true; },
            [](const hir::RepeatStmt&) { return true; },
            [](const hir::DoWhileStmt&) { return true; },
            [](const hir::ForeverStmt&) { return true; },
            [](const hir::BreakStmt&) { return true; },
            [](const hir::ContinueStmt&) { return true; },
            [](const hir::ReturnStmt&) { return true; },
            [](const hir::ForkStmt&) { return false; },
            [](const hir::AssertStmt&) { return false; },
            [](const hir::CoverStmt&) { return false; },
            [](const hir::ConcurrentAssertStmt&) { return false; },
            [](const hir::ConcurrentCoverStmt&) { return false; },
            [](const hir::ExpectStmt&) { return false; },
            [](const hir::TimedStmt&) { return false; },
            [](const hir::DelayedAssignStmt&) { return false; },
            [](const hir::EventTriggerStmt&) { return false; },
            [](const hir::WaitStmt&) { return false; },
            [](const hir::WaitOrderStmt&) { return false; },
            [](const hir::WaitForkStmt&) { return false; },
            [](const hir::DisableForkStmt&) { return false; },
            [](const hir::DisableStmt&) { return false; },
            [](const hir::ProceduralContinuousAssignStmt&) { return false; },
            [](const hir::ProceduralContinuousEndStmt&) { return false; },
            [](const hir::ConstraintStmt&) { return false; }},
        data);
  }

  const ProcessLowerer* process_;
  const hir::ProceduralBody* body_;
  ExprWalk exprs_;
};

}  // namespace

auto OnlyAccessesStorage(
    const ProcessLowerer& process, const hir::AccessSummary& summary,
    hir::StmtId from) -> bool {
  const Walk walk(process);
  return !summary.unreportable.has_value() && !summary.leaves_out_a_call &&
         walk.Scope(process.HirBody().root_scope) && walk.Stmt(from);
}

auto OnlyAccessesStorage(
    const hir::CompilationUnit& unit, const hir::ExpressionArenas& code,
    hir::ExprId expr) -> bool {
  return ExprWalk(unit, code, code.Trees()).Expr(expr);
}

}  // namespace lyra::lowering::hir_to_mir
