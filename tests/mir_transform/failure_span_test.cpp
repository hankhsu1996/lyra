#include <exception>
#include <format>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/phase.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/mir_transform/transform.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::mir_transform {
namespace {

// The pieces of source these units are lowered from: a body declared at
// `declared`, and a statement written inside it at `written`.
struct Spans {
  source::SpanId declared;
  source::SpanId written;
};

auto SpansOfABody() -> Spans {
  source::SpanTableBuilder numbering;
  const auto [body, declared] =
      numbering.Enter(source::Span{.start = 10, .end = 90});
  const source::SpanId written =
      numbering.Intern(body, source::Span{.start = 40, .end = 60});
  return Spans{.declared = declared, .written = written};
}

// A unit as lowered whose one body, declared at `declared`, runs one statement
// naming an expression its block does not hold, lowered from no piece of
// source of its own.
auto UnitOfABrokenStatement(const Spans& numbered) -> mir::CompilationUnit {
  mir::CompilationUnit unit;
  unit.name = "U";
  unit.phase = mir::Phase::kBuilt;
  mir::CallableCode code = mir::CallableCode::Defined(numbered.declared);
  code.result_type = unit.builtins.void_type;
  mir::Builder(code.Body(), source::SpanId{})
      .AppendStmt(mir::ExprStmt{.expr = mir::ExprId{999}});
  const mir::CallableId id = unit.AddNamespaceCallable(std::move(code));
  unit.named_callables.push_back(mir::NamedCallable{.name = "f", .body = id});
  return unit;
}

// A unit whose body `f`, declared at `declared`, runs a statement written at
// `written` that calls `g`, which reports where it is called from, in a call
// that names no span of its own.
auto UnitCallingFromNoSpan(const Spans& numbered) -> mir::CompilationUnit {
  mir::CompilationUnit unit;
  unit.name = "U";
  unit.phase = mir::Phase::kBuilt;
  const mir::TypeId void_type = unit.builtins.void_type;
  mir::CallableCode reporting = mir::CallableCode::Defined(numbered.declared);
  reporting.result_type = void_type;
  reporting.caller_location = reporting.AddLocal(unit.builtins.source_location);
  reporting.params = {*reporting.caller_location};
  mir::Builder(reporting.Body(), numbered.declared)
      .AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  const mir::CallableId g = unit.AddNamespaceCallable(std::move(reporting));
  unit.named_callables.push_back(mir::NamedCallable{.name = "g", .body = g});

  mir::CallableCode code = mir::CallableCode::Defined(numbered.declared);
  code.result_type = void_type;
  const mir::ExprId call =
      mir::Builder(code.Body(), source::SpanId{})
          .Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = mir::CallableTarget{.callable = g}}, {},
                  void_type));
  mir::Builder(code.Body(), numbered.written)
      .AppendStmt(mir::ExprStmt{.expr = call});
  const mir::CallableId f = unit.AddNamespaceCallable(std::move(code));
  unit.named_callables.push_back(mir::NamedCallable{.name = "f", .body = f});
  return unit;
}

// A unit whose one body, declared at `declared`, holds what `write` builds from
// the piece of source at `written`.
template <typename Write>
auto UnitWriting(const Spans& numbered, const Write& write)
    -> mir::CompilationUnit {
  mir::CompilationUnit unit;
  unit.name = "U";
  unit.phase = mir::Phase::kBuilt;
  mir::CallableCode code = mir::CallableCode::Defined(numbered.declared);
  code.result_type = unit.builtins.void_type;
  write(unit, mir::Builder(code.Body(), numbered.written));
  const mir::CallableId id = unit.AddNamespaceCallable(std::move(code));
  unit.named_callables.push_back(mir::NamedCallable{.name = "f", .body = id});
  return unit;
}

auto ReportOf(mir::CompilationUnit unit) -> diag::Diagnostic {
  try {
    std::ignore = Transform(std::move(unit), PassOptions{});
  } catch (const std::exception& failure) {
    return diag::InternalFailure(failure);
  }
  ADD_FAILURE() << "the unit was rewritten";
  return {};
}

// A rewrite failing in a body, at a node lowered from no piece of source of
// its own, is reported where the body was declared, naming the rewrite.
TEST(MirTransformFailureSpan, AFailureInARewriteStandsWhereItsBodyWasDeclared) {
  const Spans numbered = SpansOfABody();
  const diag::Diagnostic report = ReportOf(UnitOfABrokenStatement(numbered));
  EXPECT_EQ(report.span, numbered.declared);
  EXPECT_NE(report.message.find("(in pass '"), std::string::npos)
      << report.message;
}

// A rewrite failing while it rebuilds a statement the source wrote, at a node
// inside it that names no span, is reported at the statement.
TEST(
    MirTransformFailureSpan,
    AFailureInARewrittenStatementStandsAtTheStatement) {
  const Spans numbered = SpansOfABody();
  const diag::Diagnostic report = ReportOf(UnitCallingFromNoSpan(numbered));
  EXPECT_EQ(report.span, numbered.written);
  EXPECT_NE(report.message.find("(in pass '"), std::string::npos)
      << report.message;
}

// A rewrite failing while it looks for what it rewrites, before it rebuilds
// anything, is reported at the node it was looking at.
TEST(MirTransformFailureSpan, AFailureInARewritesSearchStandsAtTheNode) {
  constexpr mir::ExprId kMissing{999};
  const Spans numbered = SpansOfABody();
  const auto fails_in = [&](std::string_view pass, const auto& write) {
    const diag::Diagnostic report = ReportOf(UnitWriting(numbered, write));
    EXPECT_EQ(report.span, numbered.written) << report.message;
    EXPECT_NE(
        report.message.find(std::format("(in pass '{}'", pass)),
        std::string::npos)
        << report.message;
  };
  fails_in("InstSimplify", [&](mir::CompilationUnit& unit, mir::Builder block) {
    block.Add(
        mir::Expr{
            .data = mir::CopyExpr{.place = kMissing},
            .type = unit.builtins.machine_bool});
  });
  fails_in(
      "ExpandWideIntegrals",
      [&](mir::CompilationUnit& unit, mir::Builder block) {
        block.Add(
            mir::Expr{
                .data =
                    mir::BinaryExpr{
                        .op = mir::BinaryOp::kAdd,
                        .lhs = kMissing,
                        .rhs = kMissing},
                .type = unit.builtins.machine_bool});
      });
  fails_in(
      "LoopIdiomRecognize", [&](mir::CompilationUnit&, mir::Builder block) {
        const mir::BlockId body = block.AddScope(mir::Block{});
        block.AppendStmt(
            mir::ForStmt{
                .init = {},
                .condition = kMissing,
                .step = {kMissing},
                .scope = body});
      });
  fails_in(
      "ElaborateHandleDerefs",
      [&](mir::CompilationUnit& unit, mir::Builder block) {
        block.Add(
            mir::Expr{
                .data = mir::DerefExpr{.pointer = kMissing},
                .type = unit.builtins.machine_bool});
      });
  fails_in(
      "StateCallerLocations",
      [&](mir::CompilationUnit& unit, mir::Builder block) {
        block.Add(
            mir::MakeCallExpr(
                mir::Direct{
                    .target =
                        mir::CallableTarget{.callable = mir::CallableId{999}}},
                {}, unit.builtins.void_type));
      });
  fails_in(
      "OrderEvaluation", [&](mir::CompilationUnit& unit, mir::Builder block) {
        block.Add(
            mir::Expr{
                .data = mir::BorrowExpr{.operand = kMissing},
                .type = unit.builtins.machine_bool});
      });
}

}  // namespace
}  // namespace lyra::mir_transform
