#include <exception>
#include <gtest/gtest.h>
#include <memory>
#include <string>
#include <tuple>
#include <utility>

#include <slang/text/SourceManager.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/frontend/slang_source_manager.hpp"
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
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::mir_transform {
namespace {

// The pieces of source these units are lowered from: a body declared at
// `declared`, and a statement written inside it at `written`.
struct Spans {
  std::shared_ptr<const source::SpanTable> spans;
  source::SpanId declared;
  source::SpanId written;
};

auto SpansOfABody() -> Spans {
  source::SpanTableBuilder numbering;
  const auto [body, declared] =
      numbering.Enter(source::Span{.start = 10, .end = 90});
  const source::SpanId written =
      numbering.Intern(body, source::Span{.start = 40, .end = 60});
  return Spans{
      .spans = numbering.Table(), .declared = declared, .written = written};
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

auto ReportOf(mir::CompilationUnit unit, const Spans& numbered)
    -> diag::Diagnostic {
  // No rewrite of these bodies reads which file a piece of them is in.
  const slang::SourceManager read;
  const frontend::SlangSourceManager manager(read);
  const source::PresumedLocs positions(*numbered.spans, manager);
  try {
    std::ignore = Transform(std::move(unit), PassOptions{}, positions);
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
  const diag::Diagnostic report =
      ReportOf(UnitOfABrokenStatement(numbered), numbered);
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
  const diag::Diagnostic report =
      ReportOf(UnitCallingFromNoSpan(numbered), numbered);
  EXPECT_EQ(report.span, numbered.written);
  EXPECT_NE(report.message.find("(in pass '"), std::string::npos)
      << report.message;
}

}  // namespace
}  // namespace lyra::mir_transform
