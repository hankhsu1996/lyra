#pragma once

#include <cstdint>
#include <optional>

#include <llvm/IR/Attributes.h>

#include "lyra/support/machine_signature.hpp"

namespace llvm {
class Function;
class FunctionType;
class LLVMContext;
class Type;
}  // namespace llvm

namespace lyra::backend::llvm_backend {

// The LLVM type a value of `kind` is held in.
[[nodiscard]] auto ToLlvmType(
    llvm::LLVMContext& context, support::MachineKind kind) -> llvm::Type*;

// The machine kind a value of the LLVM type `type` crosses as, where it is one
// of them.
[[nodiscard]] auto MachineKindOf(llvm::Type* type)
    -> std::optional<support::MachineKind>;

// How an integer narrower than a C `int` fills the register it crosses a call
// in, the role of rustc's `ArgExtension`: by its sign, or with zeros. C code
// reads the whole register, so whoever hands the value over fills it. An
// integer as wide as an `int` or wider, and a value of any other kind, crosses
// as it is and this says nothing of it.
enum class ArgExtension : std::uint8_t { kZero, kSign };

// One parameter of a function at machine types.
struct MachineParam {
  llvm::Type* type;
  ArgExtension extension;
};

// The attributes of one parameter or answer of the type `type` that crosses
// extended as `extension` says, as clang writes them for an
// `ABIArgInfo::Extend`; none where the type is not narrower than an `int`.
[[nodiscard]] auto ExtensionAttributes(llvm::Type* type, ArgExtension extension)
    -> llvm::AttributeSet;

// The attributes of a function of the type `type` whose narrow integers are all
// unsigned, which every one the runtime library takes or answers is, a `bool`
// among them.
[[nodiscard]] auto UnsignedExtensions(llvm::FunctionType* type)
    -> llvm::AttributeList;

// Adds `attributes` to those `function` has.
void AddAttributes(llvm::Function* function, llvm::AttributeList attributes);

}  // namespace lyra::backend::llvm_backend
