#include "lyra/diag/source_span.hpp"

#include <algorithm>
#include <cstddef>
#include <exception>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "tests/mir_to_lir/lowered.hpp"

namespace lyra::lowering::mir_to_lir {
namespace {

constexpr diag::SourceSpan kFirst{.start = 1, .end = 2};
constexpr diag::SourceSpan kSecond{.start = 3, .end = 9};
constexpr diag::SourceSpan kInsideSecond{.start = 5, .end = 6};

constexpr diag::SourceSpan kDeclared{.start = 0, .end = 20};

// A namespace unit whose one named body declares two shared pointers, each a
// statement lowered from a piece of source of its own; the object the second
// starts out pointing at was made by a narrower piece inside it.
auto UnitOfTwoStatements() -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  mir::CallableCode code = mir::CallableCode::Defined(diag::SourceSpan{});
  code.result_type = unit.builtins.void_type;
  const mir::TypeId shared = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = unit.builtins.int_type,
          .ownership = mir::PointerOwnership::kShared}});
  const auto declare = [&](mir::Builder body, diag::SourceSpan made_at) {
    const mir::LocalId local = code.locals.Add(mir::LocalDecl{.type = shared});
    const mir::ExprId zero = body.Add(
        mir::Expr{
            .data = mir::MachineIntLiteral{.value = 0},
            .type = unit.builtins.int_type});
    body.AppendStmt(
        mir::LocalDeclStmt{
            .target = local,
            .init = body.Add(
                mir::Expr{
                    .data = mir::NewExpr{.initializer = zero},
                    .type = shared,
                    .span = made_at})});
  };
  mir::Builder first(code.Body(), kFirst);
  declare(first, diag::SourceSpan{});
  declare(mir::Builder(code.Body(), kSecond), kInsideSecond);
  AddNamedBody(unit, "f", std::move(code));
  return unit;
}

// The pieces of source the instructions of the body named `f` were lowered
// from, in the order they run, leaving out what was lowered from none.
auto SpansOfNamedBody(const lir::CompilationUnit& unit)
    -> std::vector<diag::SourceSpan> {
  std::vector<diag::SourceSpan> spans;
  for (const lir::Function& function : unit.functions) {
    if (!function.name.ends_with(":f")) {
      continue;
    }
    for (const lir::BasicBlock& block : function.blocks) {
      for (const lir::Instr& instr : block.instrs) {
        if (instr.span != diag::SourceSpan{}) {
          spans.push_back(instr.span);
        }
      }
    }
  }
  return spans;
}

// Every instruction a statement lowers to is lowered from the piece of source
// the statement was, unless it is the lowering of an expression inside it that
// names a narrower one; nothing of one statement is attributed to the other.
TEST(MirToLirSourceSpanTest, AnInstructionNamesTheSourceOfWhatItLowers) {
  const std::optional<lir::CompilationUnit> lowered =
      Lowered(UnitOfTwoStatements());
  ASSERT_TRUE(lowered.has_value());
  const std::vector<diag::SourceSpan> spans = SpansOfNamedBody(*lowered);
  ASSERT_FALSE(spans.empty());
  EXPECT_EQ(spans.front(), kFirst);
  std::size_t first_of_second = 0;
  while (first_of_second < spans.size() && spans[first_of_second] == kFirst) {
    ++first_of_second;
  }
  ASSERT_LT(first_of_second, spans.size());
  for (std::size_t i = first_of_second; i < spans.size(); ++i) {
    EXPECT_TRUE(spans[i] == kSecond || spans[i] == kInsideSecond)
        << "instruction " << i << " names " << spans[i].start;
  }
  EXPECT_NE(std::ranges::find(spans, kInsideSecond), spans.end());
}

// A namespace unit whose one named body, declared at `kDeclared`, runs one
// statement naming an expression its block does not hold, lowered from no
// piece of source of its own.
auto UnitOfABrokenStatement() -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  mir::CallableCode code = mir::CallableCode::Defined(kDeclared);
  code.result_type = unit.builtins.void_type;
  mir::Builder(code.Body(), diag::SourceSpan{})
      .AppendStmt(mir::ExprStmt{.expr = mir::ExprId{999}});
  AddNamedBody(unit, "f", std::move(code));
  return unit;
}

// A function states the piece of source its body was declared at, and a
// failure lowering it that no narrower piece places stands there.
TEST(MirToLirSourceSpanTest, AFunctionStandsWhereItsBodyWasDeclared) {
  mir::CompilationUnit declared = NamespaceUnit();
  mir::CallableCode code = mir::CallableCode::Defined(kDeclared);
  code.result_type = declared.builtins.void_type;
  AddNamedBody(declared, "f", std::move(code));
  const std::optional<lir::CompilationUnit> lowered = Lowered(declared);
  ASSERT_TRUE(lowered.has_value());
  std::vector<diag::SourceSpan> declared_at;
  for (const lir::Function& function : lowered->functions) {
    if (function.name.ends_with(":f")) {
      declared_at.push_back(function.span);
    }
  }
  EXPECT_EQ(declared_at, std::vector<diag::SourceSpan>{kDeclared});

  try {
    std::ignore = Lowered(UnitOfABrokenStatement());
    FAIL() << "a statement naming no expression was lowered";
  } catch (const std::exception& failure) {
    const diag::Diagnostic report = diag::InternalFailure(failure);
    EXPECT_EQ(report.primary.span, diag::DiagSpan{kDeclared});
    EXPECT_NE(report.primary.message.find("(in function '"), std::string::npos)
        << report.primary.message;
  }
}

}  // namespace
}  // namespace lyra::lowering::mir_to_lir
