#include <cstdint>
#include <gtest/gtest.h>
#include <limits>
#include <optional>

#include <llvm/ADT/APInt.h>
#include <llvm/IR/Constants.h>
#include <llvm/Passes/OptimizationLevel.h>
#include <llvm/Support/Casting.h>

#include "lyra/backend/llvm/codegen_module.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/constant.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/support/sanitizer.hpp"

namespace lyra::backend::llvm_backend {
namespace {

// A machine integer constant is one number at every width its type can have:
// where the type is signed a negative one stays that number however wide the
// type is, and where it is unsigned the same bits are a number with nothing
// above them.
TEST(MachineIntegerConstantTest, TheNumberIsTheOneItsTypeReads) {
  lir::CompilationUnit unit;
  CodeGenModule module(
      unit, std::nullopt, llvm::OptimizationLevel::O0,
      support::Sanitizer::kNone);
  for (const lir::MachineIntWidth width :
       {lir::MachineIntWidth::k8, lir::MachineIntWidth::k16,
        lir::MachineIntWidth::k32, lir::MachineIntWidth::k64,
        lir::MachineIntWidth::k128}) {
    const std::uint32_t bits = lir::BitsOf(width);
    for (const std::int64_t value :
         {std::int64_t{0}, std::int64_t{1}, std::int64_t{100}, std::int64_t{-1},
          std::int64_t{-4}, std::int64_t{-128}}) {
      SCOPED_TRACE(testing::Message() << value << " at " << bits << " bits");
      const auto written = [&](lir::Signedness signedness) -> llvm::APInt {
        const lir::TypeId type = unit.types.Intern(
            lir::Type{
                lir::MachineIntType{.width = width, .signedness = signedness}});
        return llvm::cast<llvm::ConstantInt>(
                   module.ValueData(
                       type, lir::Constant{lir::ConstantInt{.value = value}}))
            ->getValue();
      };
      const llvm::APInt read_signed = written(lir::Signedness::kSigned);
      const llvm::APInt read_unsigned = written(lir::Signedness::kUnsigned);
      ASSERT_EQ(read_signed.getBitWidth(), bits);
      ASSERT_EQ(read_unsigned.getBitWidth(), bits);
      EXPECT_EQ(read_signed.trySExtValue(), std::optional(value));
      const std::uint64_t held = bits >= 64
                                     ? std::numeric_limits<std::uint64_t>::max()
                                     : (std::uint64_t{1} << bits) - 1;
      EXPECT_EQ(
          read_unsigned.tryZExtValue(),
          std::optional(static_cast<std::uint64_t>(value) & held));
    }
  }
}

}  // namespace
}  // namespace lyra::backend::llvm_backend
