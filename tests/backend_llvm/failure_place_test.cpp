#include <exception>
#include <gtest/gtest.h>
#include <string>
#include <tuple>
#include <utility>

#include "lyra/backend/llvm/emit.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/type.hpp"

namespace lyra::backend::llvm_backend {
namespace {

constexpr diag::SourceSpan kDeclared{.start = 10, .end = 90};

// A unit holding one function `f`, declared at `kDeclared`, that reads a value
// it does not hold, in an instruction lowered from no piece of source of its
// own.
auto UnitReadingAValueItLacks() -> lir::CompilationUnit {
  lir::CompilationUnit unit;
  unit.body_name = "U";
  const lir::TypeId integer = unit.types.Intern(
      lir::Type{lir::MachineIntType{
          .width = lir::MachineIntWidth::k32,
          .signedness = lir::Signedness::kSigned}});
  lir::Function fn;
  fn.name = "f";
  fn.span = kDeclared;
  fn.result_type = unit.types.Intern(lir::Type{lir::VoidType{}});
  const lir::ValueId read = fn.values.Add(
      lir::Local{.name = "t", .type = integer, .kind = lir::LocalKind::kTemp});
  fn.blocks.push_back(
      lir::BasicBlock{
          .instrs = {lir::Instr{
              .data =
                  lir::AssignInstr{
                      .destination = lir::Transient{.value = read},
                      .value =
                          lir::UseInstr{
                              .operand =
                                  lir::Use{.value = lir::ValueId{999}}}}}},
          .terminator = lir::Terminator{.data = lir::ReturnTerm{}}});
  unit.functions.Add(lir::FunctionAttributes{}, std::move(fn));
  return unit;
}

// A failure generating a function, at an instruction lowered from no piece of
// source of its own, is reported where the function's body was declared,
// naming the function.
TEST(LlvmFailurePlace, AFailureInAFunctionStandsWhereItsBodyWasDeclared) {
  const lir::CompilationUnit unit = UnitReadingAValueItLacks();
  diag::DiagnosticSink sink;
  try {
    std::ignore = EmitModule(unit, sink);
    FAIL() << "a read of a value the function lacks was generated";
  } catch (const std::exception& failure) {
    const diag::Diagnostic report = diag::InternalFailure(failure);
    EXPECT_EQ(report.primary.span, diag::DiagSpan{kDeclared});
    EXPECT_NE(
        report.primary.message.find("(in function 'f')"), std::string::npos)
        << report.primary.message;
  }
}

}  // namespace
}  // namespace lyra::backend::llvm_backend
