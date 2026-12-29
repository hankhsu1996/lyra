#include "lyra/backend/llvm/machine_signature.hpp"

#include <array>
#include <optional>
#include <vector>

#include <llvm/IR/Attributes.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Type.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/support/machine_signature.hpp"

namespace lyra::backend::llvm_backend {

auto ToLlvmType(llvm::LLVMContext& context, support::MachineKind kind)
    -> llvm::Type* {
  using support::MachineKind;
  switch (kind) {
    case MachineKind::kVoid:
      return llvm::Type::getVoidTy(context);
    case MachineKind::kAddress:
      return llvm::PointerType::getUnqual(context);
    case MachineKind::kTruth:
      return llvm::Type::getInt1Ty(context);
    case MachineKind::kInt8:
      return llvm::Type::getInt8Ty(context);
    case MachineKind::kInt32:
      return llvm::Type::getInt32Ty(context);
    case MachineKind::kInt64:
      return llvm::Type::getInt64Ty(context);
    case MachineKind::kFloat:
      return llvm::Type::getFloatTy(context);
    case MachineKind::kDouble:
      return llvm::Type::getDoubleTy(context);
  }
  throw InternalError("llvm codegen: unknown machine kind");
}

auto MachineKindOf(llvm::Type* type) -> std::optional<support::MachineKind> {
  using support::MachineKind;
  if (type->isVoidTy()) {
    return MachineKind::kVoid;
  }
  if (type->isPointerTy()) {
    return MachineKind::kAddress;
  }
  if (type->isIntegerTy(1)) {
    return MachineKind::kTruth;
  }
  if (type->isIntegerTy(8)) {
    return MachineKind::kInt8;
  }
  if (type->isIntegerTy(32)) {
    return MachineKind::kInt32;
  }
  if (type->isIntegerTy(64)) {
    return MachineKind::kInt64;
  }
  if (type->isFloatTy()) {
    return MachineKind::kFloat;
  }
  if (type->isDoubleTy()) {
    return MachineKind::kDouble;
  }
  return std::nullopt;
}

auto ExtensionAttributes(llvm::Type* type, ArgExtension extension)
    -> llvm::AttributeSet {
  constexpr unsigned kIntWidth = 32;
  llvm::LLVMContext& context = type->getContext();
  if (!type->isIntegerTy() || type->getIntegerBitWidth() >= kIntWidth) {
    return {};
  }
  switch (extension) {
    case ArgExtension::kZero:
      return llvm::AttributeSet::get(
          context, {llvm::Attribute::get(context, llvm::Attribute::ZExt)});
    case ArgExtension::kSign:
      return llvm::AttributeSet::get(
          context, {llvm::Attribute::get(context, llvm::Attribute::SExt)});
  }
  throw InternalError("llvm codegen: unknown argument extension");
}

auto UnsignedExtensions(llvm::FunctionType* type) -> llvm::AttributeList {
  std::vector<llvm::AttributeSet> params;
  params.reserve(type->getNumParams());
  for (llvm::Type* const param : type->params()) {
    params.push_back(ExtensionAttributes(param, ArgExtension::kZero));
  }
  return llvm::AttributeList::get(
      type->getContext(), llvm::AttributeSet{},
      ExtensionAttributes(type->getReturnType(), ArgExtension::kZero), params);
}

void AddAttributes(llvm::Function* function, llvm::AttributeList attributes) {
  const std::array<llvm::AttributeList, 2> both{
      function->getAttributes(), attributes};
  function->setAttributes(
      llvm::AttributeList::get(function->getContext(), both));
}

}  // namespace lyra::backend::llvm_backend
