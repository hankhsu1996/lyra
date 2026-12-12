#include <exception>
#include <gtest/gtest.h>
#include <string>
#include <tuple>
#include <utility>

#include <slang/text/SourceManager.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/source_span.hpp"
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

namespace lyra::mir_transform {
namespace {

constexpr diag::SourceSpan kDeclared{.start = 10, .end = 90};

// A unit as lowered whose one body, declared at `kDeclared`, runs one
// statement naming an expression its block does not hold, lowered from no
// piece of source of its own.
auto UnitOfABrokenStatement() -> mir::CompilationUnit {
  mir::CompilationUnit unit;
  unit.name = "U";
  unit.phase = mir::Phase::kBuilt;
  mir::CallableCode code = mir::CallableCode::Defined(kDeclared);
  code.result_type = unit.builtins.void_type;
  mir::Builder(code.Body(), diag::SourceSpan{})
      .AppendStmt(mir::ExprStmt{.expr = mir::ExprId{999}});
  const mir::CallableId id = unit.AddNamespaceCallable(std::move(code));
  unit.named_callables.push_back(mir::NamedCallable{.name = "f", .body = id});
  return unit;
}

constexpr diag::SourceSpan kWritten{.start = 40, .end = 60};

// A unit whose body `f`, declared at `kDeclared`, runs a statement written at
// `kWritten` that calls `g`, which reports where it is called from, in a call
// that names no place of its own.
auto UnitCallingFromNoPlace() -> mir::CompilationUnit {
  mir::CompilationUnit unit;
  unit.name = "U";
  unit.phase = mir::Phase::kBuilt;
  const mir::TypeId void_type = unit.builtins.void_type;
  mir::CallableCode reporting = mir::CallableCode::Defined(kDeclared);
  reporting.result_type = void_type;
  reporting.caller_location = reporting.AddLocal(unit.builtins.source_location);
  reporting.params = {*reporting.caller_location};
  mir::Builder(reporting.Body(), kDeclared)
      .AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  const mir::CallableId g = unit.AddNamespaceCallable(std::move(reporting));
  unit.named_callables.push_back(mir::NamedCallable{.name = "g", .body = g});

  mir::CallableCode code = mir::CallableCode::Defined(kDeclared);
  code.result_type = void_type;
  const mir::ExprId call =
      mir::Builder(code.Body(), diag::SourceSpan{})
          .Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = mir::CallableTarget{.callable = g}}, {},
                  void_type));
  mir::Builder(code.Body(), kWritten).AppendStmt(mir::ExprStmt{.expr = call});
  const mir::CallableId f = unit.AddNamespaceCallable(std::move(code));
  unit.named_callables.push_back(mir::NamedCallable{.name = "f", .body = f});
  return unit;
}

auto ReportOf(mir::CompilationUnit unit) -> diag::Diagnostic {
  // No rewrite of these bodies reads where a piece of them is.
  const slang::SourceManager read;
  const frontend::SlangSourceManager sources(read);
  try {
    std::ignore = Transform(std::move(unit), PassOptions{}, sources);
  } catch (const std::exception& failure) {
    return diag::InternalFailure(failure);
  }
  ADD_FAILURE() << "the unit was rewritten";
  return {};
}

// A rewrite failing in a body, at a node lowered from no piece of source of
// its own, is reported where the body was declared, naming the rewrite.
TEST(
    MirTransformFailurePlace, AFailureInARewriteStandsWhereItsBodyWasDeclared) {
  const diag::Diagnostic report = ReportOf(UnitOfABrokenStatement());
  EXPECT_EQ(report.primary.span, diag::DiagSpan{kDeclared});
  EXPECT_NE(report.primary.message.find("(in pass '"), std::string::npos)
      << report.primary.message;
}

// A rewrite failing while it rebuilds a statement the source wrote, at a node
// inside it that names no place, is reported at the statement.
TEST(
    MirTransformFailurePlace,
    AFailureInARewrittenStatementStandsAtTheStatement) {
  const diag::Diagnostic report = ReportOf(UnitCallingFromNoPlace());
  EXPECT_EQ(report.primary.span, diag::DiagSpan{kWritten});
  EXPECT_NE(report.primary.message.find("(in pass '"), std::string::npos)
      << report.primary.message;
}

}  // namespace
}  // namespace lyra::mir_transform
