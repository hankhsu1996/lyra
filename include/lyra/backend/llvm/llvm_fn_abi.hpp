#pragma once

#include <optional>
#include <variant>
#include <vector>

#include "lyra/backend/llvm/fn_abi.hpp"
#include "lyra/backend/llvm/machine_signature.hpp"
#include "lyra/backend/llvm/target_lowering.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/type_id.hpp"

namespace llvm {
class Type;
}  // namespace llvm

namespace lyra::backend::llvm_backend {

class CodeGenModule;
class CodeGenTypes;

// One argument of a call at machine types: the type its value crosses at, how
// an integer narrower than an `int` is extended, and what crosses with it.
struct LlvmArgAbi {
  llvm::Type* type;
  ArgExtension extension = ArgExtension::kZero;
  PassMode mode;
};

// How a callee's answer comes back, the role clang gives the `ABIArgInfo` of a
// function's return: as the machine value it is; as an immediate in registers,
// which the caller puts where the value is to lie; or built in storage the
// caller gives, which the callee is handed last. A callee building its answer
// there returns a machine value too: the address of that storage, or a count
// where the entry answers one beside the value it lays out.
struct ReturnDirect {
  llvm::Type* type;
  ArgExtension extension = ArgExtension::kZero;
};
struct ReturnImmediate {
  lir::TypeId type;
};
struct ReturnIndirect {
  llvm::Type* returned;
};
using ReturnInfo = std::variant<ReturnDirect, ReturnImmediate, ReturnIndirect>;

// How one call crosses to its callee at machine types, the role of clang's
// `CGFunctionInfo`: an `FnAbi` with the machine type of each argument and how
// the answer comes back. The machine type a callee is declared at, and the
// attributes it and each call of it have, are functions of this and of nothing
// else.
struct LlvmFnAbi {
  ImplicitArg implicit_arg;
  std::optional<NamedPartArg> named_part;
  std::vector<LlvmArgAbi> args;
  std::vector<TypeArg> type_args;
  ReturnInfo ret;
};

// `abi` at machine types, its answer coming back as `ret`.
auto AtMachineTypes(CodeGenModule& module, FnAbi abi, ReturnInfo ret)
    -> LlvmFnAbi;

// Arranges calls at machine types, apart from emitting them, as clang keeps
// `CodeGenTypes::arrange*` apart from `CodeGenFunction::EmitCall`. Nothing is
// emitted and no value is read.
class CallArranger {
 public:
  CallArranger(CodeGenModule& module, const TargetLowering& lowering);

  // How `call`, answering a value of `result_type`, crosses at machine types.
  [[nodiscard]] auto LlvmFnAbiOf(
      const lir::CallInstr& call, lir::TypeId result_type) const
      -> diag::Result<LlvmFnAbi>;
  // A call this target makes on its own account, stating no call of the layer
  // above: `args` in order, answering as `ret` says, with nothing led by and
  // nothing told of a type.
  [[nodiscard]] static auto Arrange(
      std::vector<LlvmArgAbi> args, ReturnInfo ret) -> LlvmFnAbi;
  // An argument that is the machine value of `type` it is: an address this
  // target computed, or a count it states.
  [[nodiscard]] static auto Direct(llvm::Type* type) -> LlvmArgAbi;
  // An argument that is a value of `type`, handed over with nothing beside it.
  [[nodiscard]] static auto DirectValue(CodeGenTypes& types, lir::TypeId type)
      -> LlvmArgAbi;
  // How a body of the program making a value of `type` hands it back, the one
  // return arrangement its declaration, its body and every call of it read, as
  // clang's `CGFunctionInfo` is: an immediate in registers, any other value
  // lying in storage built in storage the caller gives, and a machine value as
  // the value it is.
  [[nodiscard]] static auto ReturnOfBody(
      CodeGenModule& module, lir::TypeId type) -> ReturnInfo;

 private:
  // How the answer of `call`, a value of `result_type`, comes back: as a body
  // of the program hands one back where the call enters one, and from anything
  // else built in storage the caller gives where the call makes a value its
  // caller owns, and as the machine value it is otherwise.
  [[nodiscard]] auto ReturnOf(
      const lir::CallInstr& call, lir::TypeId result_type) const -> ReturnInfo;
  CodeGenModule* module_;
  const TargetLowering* lowering_;
};

}  // namespace lyra::backend::llvm_backend
