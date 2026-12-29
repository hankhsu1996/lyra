#include "lyra/backend/llvm/llvm_fn_abi.hpp"

#include <expected>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/backend/llvm/codegen_module.hpp"
#include "lyra/backend/llvm/fn_abi.hpp"
#include "lyra/backend/llvm/target_lowering.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/type.hpp"

namespace lyra::backend::llvm_backend {

namespace {

// How an operand of a call crosses, apart from what crosses with it.
auto DirectOperand(CodeGenTypes& types, const StatedOperand& operand)
    -> LlvmArgAbi {
  return std::visit(
      Overloaded{
          [&](const ValueOperand& value) {
            return CallArranger::DirectValue(types, value.type);
          },
          [&](const MachineOperand& machine) {
            switch (machine.kind) {
              case MachineOperandKind::kAddress:
                return CallArranger::Direct(types.Ptr());
              case MachineOperandKind::kCount:
                return CallArranger::Direct(
                    llvm::Type::getInt64Ty(types.Ptr()->getContext()));
              case MachineOperandKind::kSpan:
                return CallArranger::Direct(types.Span());
            }
            throw InternalError("llvm codegen: unknown machine operand");
          }},
      operand);
}

}  // namespace

auto AtMachineTypes(CodeGenModule& module, FnAbi abi, ReturnInfo ret)
    -> LlvmFnAbi {
  std::vector<LlvmArgAbi> args;
  args.reserve(abi.args.size());
  for (const ArgAbi& arg : abi.args) {
    LlvmArgAbi value = DirectOperand(module.Types(), arg.operand);
    value.mode = arg.mode;
    if (const auto* immediate = std::get_if<PassImmediate>(&arg.mode)) {
      value.type = module.Types().ImmediateType(immediate->type);
    }
    args.push_back(value);
  }
  return LlvmFnAbi{
      .implicit_arg = abi.implicit_arg,
      .named_part = abi.named_part,
      .args = std::move(args),
      .type_args = std::move(abi.type_args),
      .ret = ret};
}

CallArranger::CallArranger(
    CodeGenModule& module, const TargetLowering& lowering)
    : module_(&module), lowering_(&lowering) {
}

auto CallArranger::Direct(llvm::Type* type) -> LlvmArgAbi {
  return LlvmArgAbi{.type = type, .mode = PassDirect{}};
}

auto CallArranger::DirectValue(CodeGenTypes& types, lir::TypeId type)
    -> LlvmArgAbi {
  return LlvmArgAbi{
      .type = types.Map(type),
      .extension = types.ExtensionOf(type),
      .mode = PassDirect{}};
}

auto CallArranger::ReturnOfBody(CodeGenModule& module, lir::TypeId type)
    -> ReturnInfo {
  CodeGenTypes& types = module.Types();
  const lir::Type& answered = module.Unit().types.Get(type);
  if (IsImmediate(answered)) {
    return ReturnImmediate{.type = type};
  }
  if (answered.HasAggregateEvaluationKind()) {
    return ReturnIndirect{.returned = types.Ptr()};
  }
  return ReturnDirect{
      .type = types.Map(type), .extension = types.ExtensionOf(type)};
}

auto CallArranger::Arrange(std::vector<LlvmArgAbi> args, ReturnInfo ret)
    -> LlvmFnAbi {
  return LlvmFnAbi{
      .implicit_arg = NoImplicitArg{},
      .named_part = std::nullopt,
      .args = std::move(args),
      .type_args = {},
      .ret = ret};
}

auto CallArranger::ReturnOf(
    const lir::CallInstr& call, lir::TypeId result_type) const -> ReturnInfo {
  if (EntersABody(call.target)) {
    return ReturnOfBody(*module_, result_type);
  }
  // What builds its answer where its caller says answers with where that is.
  if (lowering_->AnswersInStorage(call, result_type)) {
    return ReturnIndirect{.returned = module_->Types().Ptr()};
  }
  return ReturnDirect{
      .type = module_->Types().Map(result_type),
      .extension = module_->Types().ExtensionOf(result_type)};
}

auto CallArranger::LlvmFnAbiOf(
    const lir::CallInstr& call, lir::TypeId result_type) const
    -> diag::Result<LlvmFnAbi> {
  auto abi = lowering_->FnAbiOf(call, result_type);
  if (!abi) {
    return std::unexpected(std::move(abi.error()));
  }
  return AtMachineTypes(*module_, *std::move(abi), ReturnOf(call, result_type));
}

}  // namespace lyra::backend::llvm_backend
