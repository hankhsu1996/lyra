#include "lyra/backend/llvm/operand_value.hpp"

#include <variant>

#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/IRBuilder.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"

namespace lyra::backend::llvm_backend {

auto ScalarOf(const OperandValue& value) -> llvm::Value* {
  return std::visit(
      Overloaded{
          [](llvm::Value* scalar) { return scalar; },
          [](const ScalarPair&) -> llvm::Value* {
            throw InternalError(
                "llvm codegen: a value in two registers is read as one -- "
                "please report this as a bug");
          }},
      value);
}

auto IsIgnored(const OperandValue& value) -> bool {
  return std::visit(
      Overloaded{
          [](const llvm::Value* scalar) { return scalar == nullptr; },
          [](const ScalarPair&) { return false; }},
      value);
}

auto ScalarOrPackedPair(llvm::IRBuilderBase& builder, const OperandValue& value)
    -> llvm::Value* {
  return std::visit(
      Overloaded{
          [](llvm::Value* scalar) { return scalar; },
          [&](const ScalarPair& pair) {
            llvm::Value* const none = llvm::PoisonValue::get(
                llvm::StructType::get(
                    pair.first->getType(), pair.second->getType()));
            return builder.CreateInsertValue(
                builder.CreateInsertValue(none, pair.first, {0}), pair.second,
                {1});
          }},
      value);
}

auto FromScalarOrPackedPair(llvm::IRBuilderBase& builder, llvm::Value* answered)
    -> OperandValue {
  if (!answered->getType()->isStructTy()) {
    return answered;
  }
  return ScalarPair{
      .first = builder.CreateExtractValue(answered, {0}),
      .second = builder.CreateExtractValue(answered, {1})};
}

}  // namespace lyra::backend::llvm_backend
