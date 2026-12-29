#include <gtest/gtest.h>

#include "lyra/backend/llvm/fn_abi.hpp"
#include "lyra/backend/llvm/type_realization.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/support/float_width.hpp"

namespace lyra::backend::llvm_backend {
namespace {

// A type whose values the runtime library keeps no form of is reported as
// unsupported, by the name of its kind, wherever a value of it or storage for
// one is asked for; a type it does keep one of is not.
TEST(LlvmBackendRefusal, ATypeWithNoFormIsReportedAsUnsupported) {
  lir::CompilationUnit unit;
  const lir::TypeId none = unit.types.Intern(lir::Type{lir::VoidType{}});
  const lir::TypeId real = unit.types.Intern(
      lir::Type{lir::RealType{.width = support::FloatWidth::k64}});

  const auto value = RealizedDomainOf(unit, none);
  ASSERT_FALSE(value.has_value());
  EXPECT_EQ(value.error().Kind(), diag::DiagKind::kUnsupported);
  EXPECT_EQ(
      value.error().message,
      "a value of type 'void' is not yet supported with '--backend llvm'");
  EXPECT_TRUE(RealizedDomainOf(unit, real).has_value());

  const auto storage = RealizedStorageOf(unit, none, MemberSlotRole::kVariable);
  ASSERT_FALSE(storage.has_value());
  EXPECT_EQ(storage.error().Kind(), diag::DiagKind::kUnsupported);
  EXPECT_EQ(
      storage.error().message,
      "storage of type 'void' is not yet supported with '--backend llvm'");
  EXPECT_TRUE(
      RealizedStorageOf(unit, real, MemberSlotRole::kVariable).has_value());
}

}  // namespace
}  // namespace lyra::backend::llvm_backend
