#include "lyra/lowering/hir_to_mir/statement/assignment.hpp"

#include <expected>
#include <optional>
#include <string>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/reads_storage_only.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/expression/assignment.hpp"
#include "lyra/lowering/hir_to_mir/expression/dpi_call.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/assertion_control.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/mem_file.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/sformat.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/stacktrace.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/subroutine_call.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The statement-position lowering a system subroutine needs where a call
// written as a statement does something other than evaluate the call as a
// value: a task whose only form is a statement (LRM 20.11, 21.4, 21.5), the
// `$sformat` / `$swrite` family whose result lands in an output variable, and
// `$stacktrace`, which called as a task displays what it answers as a function
// (LRM 20.17.2). Nullopt for every family that lowers as an ordinary
// expression. Exhaustive over the semantic families, so a new one forces a
// decision about whether it has a statement form.
//
// The label is borrowed rather than taken: this may decline, and a caller that
// had handed its label over would carry on with an emptied one and silently
// drop the name a `disable` resolves against (LRM 9.6.2). Only the paths that
// commit to a statement copy it.
auto LowerSystemSubroutineCallStmtForm(
    ProcessLowerer& process, WalkFrame frame,
    const std::optional<std::string>& label, const hir::CallExpr& call,
    const hir::SystemSubroutineRef& ref,
    std::optional<hir::ExprId> assign_target)
    -> std::optional<diag::Result<mir::Stmt>> {
  const auto& desc = support::LookupSystemSubroutine(ref.id);
  return std::visit(
      Overloaded{
          [](const support::FileIOSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [&](const support::SFormatSystemSubroutineInfo& sformat)
              -> std::optional<diag::Result<mir::Stmt>> {
            // The statement form writes into the call's own output variable
            // (`$sformat` / `$swrite`) or discards the text (`$sformatf`). A
            // call feeding an assignment target is necessarily the valued
            // `$sformatf`, whose result the assignment consumes, so it stays an
            // ordinary expression there.
            if (assign_target.has_value()) return std::nullopt;
            return LowerSFormatSystemSubroutineCallStmt(
                process, frame, label, call, sformat);
          },
          [](const support::PrintSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::TerminationSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::ProgramControlSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::DiagnosticSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::FatalSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::ScanSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::TimeSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::TimeFormatSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::PrintTimescaleSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::PlusargsSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::BitVectorSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::HostCommandSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [&](const support::StacktraceSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            // Called as a task it displays what the function form answers
            // (LRM 20.17.2); a call feeding an assignment target is the
            // function form, an ordinary expression there.
            if (assign_target.has_value()) return std::nullopt;
            return LowerStacktraceSystemSubroutineCallStmt(
                process, frame, label);
          },
          [](const support::RandomSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::DistributionSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            // The seed writeback is sequenced inside the call's own expression
            // lowering, so a statement-position call needs nothing extra.
            return std::nullopt;
          },
          [](const support::SampledValueSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            // Reading a sampled value settles nothing outside the value it
            // answers with, so a statement-position call has no form of its own
            // and lowers as the expression it is.
            return std::nullopt;
          },
          [](const support::ValueChangeSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::PastValueSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::ValueDumpSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [](const support::CoverageDatabaseSystemSubroutineInfo&)
              -> std::optional<diag::Result<mir::Stmt>> {
            return std::nullopt;
          },
          [&](const support::AssertionControlSystemSubroutineInfo& control)
              -> std::optional<diag::Result<mir::Stmt>> {
            // A task of LRM 20.11: its only form is a statement.
            return LowerAssertionControlSystemSubroutineCallStmt(
                process, frame, label, call, control);
          },
          [&](const support::MemFileSystemSubroutineInfo& mem_file)
              -> std::optional<diag::Result<mir::Stmt>> {
            // A void task (LRM 21.4 / 21.5): its only form is a statement, so
            // it never feeds an assignment target. The lowering branches on
            // load vs dump.
            return LowerMemFileSystemSubroutineCallStmt(
                process, frame, label, call, mem_file);
          },
      },
      desc.semantic);
}

// Whether `expr`, the whole of a statement, calls a system task: a system
// subroutine that yields no value, since a task returns none and every system
// function does (LRM 13.1, 20.1) -- the front end takes some tasks, the
// severity ones among them, for functions yielding nothing -- or `$cast`
// called as a task (LRM 6.24.2), which reports the assignment it could not
// make.
auto CallsSystemTask(const UnitLowerer& unit_lowerer, const hir::Expr& expr)
    -> bool {
  if (const auto* cast = std::get_if<hir::DynamicCastExpr>(&expr.data)) {
    switch (cast->on_invalid) {
      case hir::InvalidAssignmentHandling::kReported:
        return true;
      case hir::InvalidAssignmentHandling::kAnswered:
        return false;
    }
    throw InternalError("CallsSystemTask: unknown invalid assignment handling");
  }
  const auto* call = std::get_if<hir::CallExpr>(&expr.data);
  return call != nullptr &&
         std::holds_alternative<hir::SystemSubroutineRef>(call->callee) &&
         unit_lowerer.Hir().types.Get(expr.type).Is<hir::VoidType>();
}

}  // namespace

auto LowerExprStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ExprStmt& e) -> diag::Result<mir::Stmt> {
  const hir::ProceduralBody& hir_proc = process.HirBody();
  mir::Builder block = frame.Builder();
  const hir::Expr& inner = hir_proc.exprs.Get(e.expr);

  // A member the base's type fixes, named or called through a value of that
  // type, is two statements: the base, evaluated and let go where its
  // evaluation does more than read storage, then the member as the statement it
  // makes alone -- a task enable among them (LRM 11.3.5).
  if (const auto* access =
          std::get_if<hir::StaticMemberAccessExpr>(&inner.data)) {
    BlockBuilder steps(frame);
    const auto append = [&](hir::ExprId part) -> diag::Result<void> {
      auto stmt = LowerExprStmt(
          process, steps.Frame(), std::nullopt, hir::ExprStmt{.expr = part});
      if (!stmt) return std::unexpected(std::move(stmt.error()));
      steps.Body().AppendStmt(*std::move(stmt));
      return {};
    };
    if (!hir::ReadsStorageOnly(hir_proc.exprs, access->base_value)) {
      if (auto base = append(access->base_value); !base) {
        return std::unexpected(std::move(base.error()));
      }
    }
    if (auto member = append(access->member); !member) {
      return std::unexpected(std::move(member.error()));
    }
    mir::Stmt stmt = steps.BuildStatement();
    stmt.label = std::move(label);
    return stmt;
  }

  // A constant function call ignores every system task call within it (LRM
  // 13.4.3). The elaboration severity tasks, the clause's exception, report as
  // the design is elaborated, which the front end has already done for every
  // instance that reached one.
  if (frame.IsImmediateFunctionContext() &&
      CallsSystemTask(process.Owner(), inner)) {
    return mir::Stmt{.label = std::move(label), .data = mir::EmptyStmt{}};
  }

  // An assignment statement to a join of lvalues (LRM A.8.5) is a block of its
  // own rather than an expression whose value nobody reads.
  if (const auto* assign = std::get_if<hir::AssignExpr>(&inner.data)) {
    const hir::Expr& lhs = hir_proc.exprs.Get(assign->lhs);
    if (IsJoin(process, lhs)) {
      BlockBuilder steps(frame);
      auto stored = AssignToJoin(process, steps.Frame(), *assign, lhs);
      if (!stored) return std::unexpected(std::move(stored.error()));
      mir::Stmt stmt = steps.BuildStatement();
      stmt.label = std::move(label);
      return stmt;
    }
  }

  // A call statement. Some callees need a shape of their own here, because
  // what they do cannot be written as a bare value; the rest are the call
  // itself, awaited where the callee suspends, and the statement is the
  // discard either way.
  if (const auto* call = std::get_if<hir::CallExpr>(&inner.data)) {
    const mir::TypeId inner_type = process.Owner().TranslateType(inner.type);
    if (const auto* sys_ref =
            std::get_if<hir::SystemSubroutineRef>(&call->callee)) {
      if (auto stmt = LowerSystemSubroutineCallStmtForm(
              process, frame, label, *call, *sys_ref, std::nullopt)) {
        return *std::move(stmt);
      }
    }
    if (const auto* import_ref =
            std::get_if<hir::ForeignImportRef>(&call->callee)) {
      if (auto stmt = LowerForeignImportCallStmtForm(
              process, frame, label, *call, *import_ref)) {
        return *std::move(stmt);
      }
    }
    if (auto stmt = LowerSubroutineCallStmtForm(
            process, frame, label, *call, inner_type)) {
      return *std::move(stmt);
    }
    auto call_or = process.LowerExpr(inner, frame);
    if (!call_or) return std::unexpected(std::move(call_or.error()));
    const mir::ExprId call_id = block.Add(*std::move(call_or));
    const mir::TypeId call_type = block.Get(call_id).type;
    // What the call answers says what the statement is: a task enable's
    // execution, awaited (LRM 13.3); a wait, stopped at (LRM 9.7 `await`); or
    // a value nothing reads.
    const mir::CompilationUnit& unit = process.Owner().Unit();
    mir::Stmt stmt = [&] {
      if (unit.types.Get(call_type).Is<mir::CoroutineType>()) {
        return BuildAwaitStmt(process.Owner(), block, call_id);
      }
      if (unit.types.Get(call_type).IsAWait()) {
        return BuildStopStmt(process.Owner(), frame, call_id);
      }
      return mir::Stmt{
          .label = std::nullopt, .data = mir::ExprStmt{.expr = call_id}};
    }();
    stmt.label = std::move(label);
    return stmt;
  }
  if (const auto* assign = std::get_if<hir::AssignExpr>(&inner.data)) {
    if (!assign->compound.has_value() &&
        std::holds_alternative<hir::ImmediateEffect>(assign->timing)) {
      // Peek through an implicit conversion wrapper that slang inserts when
      // the call's return type does not match the LHS type bit-for-bit.
      const hir::Expr* call_carrier = &hir_proc.exprs.Get(assign->rhs);
      if (const auto* conv =
              std::get_if<hir::ConversionExpr>(&call_carrier->data)) {
        call_carrier = &hir_proc.exprs.Get(conv->operand);
      }
      if (const auto* call = std::get_if<hir::CallExpr>(&call_carrier->data)) {
        if (const auto* sys_ref =
                std::get_if<hir::SystemSubroutineRef>(&call->callee)) {
          if (auto stmt = LowerSystemSubroutineCallStmtForm(
                  process, frame, label, *call, *sys_ref, assign->lhs)) {
            return *std::move(stmt);
          }
        }
      }
    }
  }

  // The expression is an evaluation of its own, so what its lowering stages to
  // carry it out -- an object read and then written, a value a deferred update
  // keeps -- is a step of it and ends when it completes, as a C++
  // full-expression's temporaries do, and keeps no object in use past the
  // statement (LRM 8.29). Nothing reads its value, so where it staged anything
  // it is a block of those steps and the expression, as a hand-written
  // statement needing a local of its own is; where it staged nothing it is the
  // expression alone, as clang's Sema wraps a full-expression only once it has
  // cleanups.
  BlockBuilder evaluation(frame);
  auto expr_or = process.LowerIgnoredExpr(inner, evaluation.Frame());
  if (!expr_or) {
    return std::unexpected(std::move(expr_or.error()));
  }
  const mir::ExprId value = evaluation.Body().Add(*std::move(expr_or));
  if (!evaluation.Body().Body().root_stmts.empty()) {
    evaluation.Body().AppendStmt(mir::ExprStmt{.expr = value});
    mir::Stmt stmt = evaluation.BuildStatement();
    stmt.label = std::move(label);
    return stmt;
  }
  return mir::Stmt{
      .label = std::move(label),
      .data = mir::ExprStmt{.expr = block.Add(evaluation.Build(value))}};
}

}  // namespace lyra::lowering::hir_to_mir
