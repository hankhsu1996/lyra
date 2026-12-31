#pragma once

#include <variant>

#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Value.h>

namespace lyra::backend::llvm_backend {

// A value in two registers: the value plane and the unknown plane of an
// integral value whose bits may be x or z, or where the values a view names lie
// and how many there are.
struct ScalarPair {
  llvm::Value* first;
  llvm::Value* second;
};

// A value as it is computed with, which its type settles, as rustc's
// `OperandValue` and clang's `RValue` are: one register -- a scalar, or the
// address of a value named by where it lies -- or two. A pair stays two values
// for as long as it is computed with, since LLVM's fast instruction selection
// takes no structure built of them.
using OperandValue = std::variant<llvm::Value*, ScalarPair>;

// The register `value` is, for a value of a type held in one.
auto ScalarOf(const OperandValue& value) -> llvm::Value*;

// Whether `value` stands for nothing, as clang's `RValue::isIgnored` answers:
// what was computed has no value, or was built where it goes already.
auto IsIgnored(const OperandValue& value) -> bool;

// `value` as the one LLVM value a function answers with, a pair packed into a
// structure of its two registers, and the value taken back out of such an
// answer.
auto ScalarOrPackedPair(llvm::IRBuilderBase& builder, const OperandValue& value)
    -> llvm::Value*;
auto FromScalarOrPackedPair(llvm::IRBuilderBase& builder, llvm::Value* answered)
    -> OperandValue;

}  // namespace lyra::backend::llvm_backend
