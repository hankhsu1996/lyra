#include <exception>
#include <gtest/gtest.h>
#include <optional>
#include <tuple>
#include <utility>

#include "lyra/backend/cpp/type_operation_bodies.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/phase.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::backend::cpp {
namespace {

constexpr source::SpanId kDeclared{
    .owner = {.value = 0}, .local_id = {.value = 0}};
constexpr source::SpanId kWritten{
    .owner = {.value = 0}, .local_id = {.value = 1}};

// A unit whose one body, declared at `kDeclared`, calls an operation of a type
// the unit does not hold, in a call written at `kWritten`.
auto UnitCallingAnOperationOfNoType() -> mir::CompilationUnit {
  mir::CompilationUnit unit;
  unit.name = "U";
  unit.phase = mir::Phase::kLegalized;
  mir::CallableCode code = mir::CallableCode::Defined(kDeclared);
  code.result_type = unit.builtins.void_type;
  mir::Builder(code.Body(), kWritten)
      .Add(
          mir::MakeCallExpr(
              mir::Direct{
                  .target =
                      mir::TypeOperationTarget{
                          .type = mir::TypeId{999},
                          .answers = support::DefaultItem::kDeclaredDefault}},
              {}, unit.builtins.void_type));
  unit.AddNamespaceCallable(std::move(code));
  return unit;
}

// A failure finding which operations of a type a unit's code calls is reported
// at the call.
TEST(CppFailureSpan, AFailureFindingWhatABodyCallsStandsAtTheCall) {
  const mir::CompilationUnit unit = UnitCallingAnOperationOfNoType();
  const BodyBuilder none = [](const mir::TypeOperationTarget&) {
    return std::optional<mir::CallableCode>{};
  };
  try {
    std::ignore = TypeOperationBodiesOf(unit, none);
    FAIL() << "an operation of a type the unit lacks was passed over";
  } catch (const std::exception& failure) {
    EXPECT_EQ(diag::InternalFailure(failure).span, kWritten) << failure.what();
  }
}

}  // namespace
}  // namespace lyra::backend::cpp
