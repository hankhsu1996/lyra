#include <algorithm>
#include <cstddef>
#include <cstdint>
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
#include "lyra/lir/function_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/source/span_id.hpp"
#include "tests/mir_to_lir/lowered.hpp"

namespace lyra::lowering::mir_to_lir {
namespace {

// The piece `id` of the source of one body.
constexpr auto Piece(std::uint32_t id) -> source::SpanId {
  return source::SpanId{.owner = {.value = 0}, .local_id = {.value = id}};
}

constexpr source::SpanId kDeclared = Piece(0);
constexpr source::SpanId kFirst = Piece(1);
constexpr source::SpanId kSecond = Piece(2);
constexpr source::SpanId kInsideSecond = Piece(3);

// A namespace unit whose one named body declares two shared pointers, each a
// statement lowered from a piece of source of its own; the object the second
// starts out pointing at was made by a narrower piece inside it.
auto UnitOfTwoStatements() -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  code.result_type = unit.builtins.void_type;
  const mir::TypeId shared = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = unit.builtins.int_type,
          .ownership = mir::PointerOwnership::kShared}});
  const auto declare = [&](mir::Builder body, source::SpanId made_at) {
    const mir::LocalId local = code.locals.Add(mir::LocalDecl{.type = shared});
    const mir::ExprId zero = mir::BuildIntLiteral(unit, body, 0);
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
  declare(first, source::SpanId{});
  declare(mir::Builder(code.Body(), kSecond), kInsideSecond);
  AddNamedBody(unit, "f", std::move(code));
  return unit;
}

// The pieces of source the instructions of the body named `f` were lowered
// from, in the order they run, leaving out what was lowered from none.
auto PiecesOfNamedBody(const lir::CompilationUnit& unit)
    -> std::vector<source::SpanId> {
  std::vector<source::SpanId> pieces;
  for (const lir::FunctionId id : unit.functions.Ids()) {
    if (!unit.functions.Declaration(id).name.ends_with(":f")) {
      continue;
    }
    for (const lir::BasicBlock& block : unit.functions.Get(id).blocks) {
      for (const lir::Instr& instr : block.instrs) {
        if (instr.span.IsValid()) {
          pieces.push_back(instr.span);
        }
      }
    }
  }
  return pieces;
}

// Every instruction a statement lowers to is lowered from the piece of source
// the statement was, unless it is the lowering of an expression inside it that
// names a narrower one; nothing of one statement is attributed to the other.
TEST(MirToLirSourceSpanTest, AnInstructionNamesTheSourceOfWhatItLowers) {
  const std::optional<lir::CompilationUnit> lowered =
      Lowered(UnitOfTwoStatements());
  ASSERT_TRUE(lowered.has_value());
  const std::vector<source::SpanId> pieces = PiecesOfNamedBody(*lowered);
  ASSERT_FALSE(pieces.empty());
  EXPECT_EQ(pieces.front(), kFirst);
  std::size_t first_of_second = 0;
  while (first_of_second < pieces.size() && pieces[first_of_second] == kFirst) {
    ++first_of_second;
  }
  ASSERT_LT(first_of_second, pieces.size());
  for (std::size_t i = first_of_second; i < pieces.size(); ++i) {
    EXPECT_TRUE(pieces[i] == kSecond || pieces[i] == kInsideSecond)
        << "instruction " << i << " names piece " << pieces[i].local_id.value;
  }
  EXPECT_NE(std::ranges::find(pieces, kInsideSecond), pieces.end());
}

// A namespace unit whose one named body, declared at `kDeclared`, runs one
// statement naming an expression its block does not hold, lowered from no
// piece of source of its own.
auto UnitOfABrokenStatement() -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  mir::CallableCode code = mir::CallableCode::Defined(kDeclared);
  code.result_type = unit.builtins.void_type;
  mir::Builder(code.Body(), source::SpanId{})
      .AppendStmt(mir::ExprStmt{.expr = mir::ExprId{999}});
  AddNamedBody(unit, "f", std::move(code));
  return unit;
}

// A function states the piece of source its body was declared at, and a
// failure lowering it that no narrower piece locates stands there.
TEST(MirToLirSourceSpanTest, AFunctionStandsWhereItsBodyWasDeclared) {
  mir::CompilationUnit declared = NamespaceUnit();
  mir::CallableCode code = mir::CallableCode::Defined(kDeclared);
  code.result_type = declared.builtins.void_type;
  AddNamedBody(declared, "f", std::move(code));
  const std::optional<lir::CompilationUnit> lowered = Lowered(declared);
  ASSERT_TRUE(lowered.has_value());
  std::vector<source::SpanId> declared_at;
  for (const lir::FunctionId id : lowered->functions.Ids()) {
    if (lowered->functions.Declaration(id).name.ends_with(":f")) {
      declared_at.push_back(lowered->functions.Get(id).span);
    }
  }
  EXPECT_EQ(declared_at, std::vector<source::SpanId>{kDeclared});

  try {
    std::ignore = Lowered(UnitOfABrokenStatement());
    FAIL() << "a statement naming no expression was lowered";
  } catch (const std::exception& failure) {
    const diag::Diagnostic report = diag::InternalFailure(failure);
    EXPECT_EQ(report.span, kDeclared);
    EXPECT_NE(report.message.find("(in function '"), std::string::npos)
        << report.message;
  }
}

}  // namespace
}  // namespace lyra::lowering::mir_to_lir
