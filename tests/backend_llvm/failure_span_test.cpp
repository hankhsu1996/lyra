#include <exception>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <tuple>
#include <utility>

#include <llvm/Passes/OptimizationLevel.h>

#include "lyra/backend/llvm/emit.hpp"
#include "lyra/backend/llvm/type_operation_collector.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_registry.hpp"
#include "lyra/lir/operator.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/sanitizer.hpp"

namespace lyra::backend::llvm_backend {
namespace {

constexpr source::SpanId kDeclared{
    .owner = {.value = 0}, .local_id = {.value = 0}};
constexpr source::SpanId kWritten{
    .owner = {.value = 0}, .local_id = {.value = 1}};

constexpr lir::Use kMissing{.value = lir::LocalId{999}};

// A unit holding one function `f`, declared at `kDeclared`, that computes
// `computed` of a value it does not hold, in an instruction written at `span`.
auto UnitComputing(lir::Rvalue computed, source::SpanId span)
    -> lir::CompilationUnit {
  lir::CompilationUnit unit;
  unit.body_name = "U";
  const lir::TypeId integer = unit.types.Intern(
      lir::Type{lir::MachineIntType{
          .width = lir::MachineIntWidth::k32,
          .signedness = lir::Signedness::kSigned}});
  lir::Function fn;
  fn.span = kDeclared;
  fn.result_type = unit.types.Intern(lir::Type{lir::VoidType{}});
  const lir::LocalId read = fn.locals.Add(
      lir::LocalDecl{
          .name = "t", .type = integer, .kind = lir::LocalKind::kValue});
  fn.blocks.Add(
      lir::BasicBlock{
          .instrs = {lir::Instr{
              .data =
                  lir::AssignInstr{
                      .destination = lir::Transient{.value = read},
                      .value = std::move(computed)},
              .span = span}},
          .terminator = lir::Terminator{.data = lir::ReturnTerm{}}});
  unit.functions.Add(lir::FunctionDecl{.name = "f"}, std::move(fn));
  return unit;
}

// A failure generating a function, at an instruction lowered from no piece of
// source of its own, is reported where the function's body was declared,
// naming the function.
TEST(LlvmFailureSpan, AFailureInAFunctionStandsWhereItsBodyWasDeclared) {
  const lir::CompilationUnit unit =
      UnitComputing(lir::UseInstr{.operand = kMissing}, source::SpanId{});
  diag::DiagnosticSink sink;
  try {
    std::ignore = EmitModule(
        unit, std::nullopt, llvm::OptimizationLevel::O0,
        support::Sanitizer::kNone, sink);
    FAIL() << "a read of a value the function lacks was generated";
  } catch (const std::exception& failure) {
    const diag::Diagnostic report = diag::InternalFailure(failure);
    EXPECT_EQ(report.span, kDeclared);
    EXPECT_NE(report.message.find("(in function 'f')"), std::string::npos)
        << report.message;
  }
}

// A failure finding which operations of a type a function uses, before any of
// it is generated, is reported at the instruction, or at the function's
// declaration where the instruction was lowered from no piece of source.
TEST(LlvmFailureSpan, AFailureFindingWhatAFunctionUsesStandsAtTheInstruction) {
  const auto stands_at = [](source::SpanId span, source::SpanId expected) {
    const lir::CompilationUnit unit = UnitComputing(
        lir::BinaryInstr{
            .op = lir::BinaryOp::kAdd, .lhs = kMissing, .rhs = kMissing},
        span);
    try {
      std::ignore = TypeOperationCollectionOf(unit)();
      FAIL() << "an operand the function lacks was passed over";
    } catch (const std::exception& failure) {
      const diag::Diagnostic report = diag::InternalFailure(failure);
      EXPECT_EQ(report.span, expected) << report.message;
      EXPECT_NE(report.message.find("(in function 'f')"), std::string::npos)
          << report.message;
    }
  };
  stands_at(kWritten, kWritten);
  stands_at(source::SpanId{}, kDeclared);
}

}  // namespace
}  // namespace lyra::backend::llvm_backend
