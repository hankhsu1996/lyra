#include "lyra/backend/llvm/codegen_module.hpp"

#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <iterator>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <llvm/ADT/APInt.h>
#include <llvm/ADT/ArrayRef.h>
#include <llvm/Analysis/ConstantFolding.h>
#include <llvm/IR/Attributes.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Constant.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DataLayout.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/GlobalVariable.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/Type.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Passes/OptimizationLevel.h>
#include <llvm/Support/Alignment.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/Transforms/Utils/ModuleUtils.h>

#include "lyra/backend/llvm/codegen_debug_info.hpp"
#include "lyra/backend/llvm/codegen_function.hpp"
#include "lyra/backend/llvm/codegen_types.hpp"
#include "lyra/backend/llvm/constant_record.hpp"
#include "lyra/backend/llvm/emit.hpp"
#include "lyra/backend/llvm/fn_abi.hpp"
#include "lyra/backend/llvm/llvm_fn_abi.hpp"
#include "lyra/backend/llvm/machine_signature.hpp"
#include "lyra/backend/llvm/operand_value.hpp"
#include "lyra/backend/llvm/runtime_entry.hpp"
#include "lyra/backend/llvm/type_realization.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/lir/class_id.hpp"
#include "lyra/lir/closure_id.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/constant.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/function_registry.hpp"
#include "lyra/lir/member_ref.hpp"
#include "lyra/lir/referent.hpp"
#include "lyra/lir/symbol_name.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lir/value_step.hpp"
#include "lyra/profiling/time_trace.hpp"
#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/object_layout.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/declared_member_storage.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/runtime_object.hpp"
#include "lyra/support/sanitizer.hpp"
#include "lyra/support/value_domain.hpp"
#include "lyra/support/value_step.hpp"
#include "lyra/value/constant_span.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/layout.hpp"

namespace lyra::backend::llvm_backend {

namespace {

// Whether anything after code generation reads when a frame's bytes are in use,
// in a body that is no coroutine.
auto LifetimeMarkersAreRead(
    llvm::OptimizationLevel level, support::Sanitizer sanitizer) -> bool {
  if (level != llvm::OptimizationLevel::O0) {
    return true;
  }
  switch (sanitizer) {
    case support::Sanitizer::kNone:
      return false;
    case support::Sanitizer::kAddress:
      return true;
  }
  throw InternalError("llvm codegen: unknown sanitizer");
}

}  // namespace

CodeGenModule::CodeGenModule(
    const lir::CompilationUnit& unit,
    const std::optional<source::LineTables>& lines,
    llvm::OptimizationLevel level, support::Sanitizer sanitizer)
    : context_(std::make_unique<llvm::LLVMContext>()),
      // A module carries the name of the body it holds, because the party
      // composing the program derives names of its own from it -- one that
      // collects what runs before the program starts gives its result a name
      // made from this one, so two modules sharing an identifier are two
      // artifacts that cannot be composed together, and two bodies of one
      // unit are two artifacts.
      module_(std::make_unique<llvm::Module>(unit.body_name, *context_)),
      unit_(&unit),
      should_emit_lifetime_markers_(LifetimeMarkersAreRead(level, sanitizer)),
      debug_info_(
          lines.has_value() ? std::make_unique<CodeGenDebugInfo>(
                                  *module_, unit.body_name, *lines)
                            : nullptr),
      types_(*this),
      value_types_(*this, types_, unit),
      functions_(unit.functions.size()) {
  for (const lir::FunctionId id : unit.functions.Ids()) {
    const lir::FunctionDecl& fn = unit.functions.Declaration(id);
    if (fn.linkage == support::Linkage::kInternal) {
      deferred_functions_.emplace(fn.name, id);
    }
  }
}

CodeGenModule::~CodeGenModule() = default;

auto CodeGenModule::Run(diag::DiagnosticSink& sink)
    -> std::optional<EmittedModule> {
  // A body gives a closure it builds storage of the closure's size, so a
  // capture this backend cannot hold is refused before any body asks.
  for (const lir::ClosureId id : unit_->closures.Ids()) {
    auto placed = PlacedMembersOf(
        unit_->types.Intern(lir::Type{lir::ClosureType{.closure_id = id}}));
    if (!placed) {
      sink.Report(std::move(placed.error()));
    }
  }
  if (sink.HasErrors()) return std::nullopt;
  for (const lir::StaticStorage& storage : unit_->static_storage) {
    if (auto defined = DefineSharedStorage(storage); !defined) {
      sink.Report(std::move(defined.error()));
    }
  }
  // A body reads the storage it names, so storage this backend cannot lay out
  // is refused before any body is generated, as a closure is.
  if (sink.HasErrors()) return std::nullopt;
  // A function another artifact may call is generated whoever calls it here;
  // one of this artifact's alone, only once something refers to it.
  for (const lir::FunctionId id : unit_->functions.Ids()) {
    if (unit_->functions.Declaration(id).linkage !=
        support::Linkage::kInternal) {
      EmitFunction(id, sink);
    }
  }
  value_types_.EmitDeclared();
  // Every class a value is built of states its tables.
  for (const lir::ClassId id : unit_->classes.Ids()) {
    const lir::Class& cls = unit_->classes.Get(id);
    // A class another unit defines is built and dispatched through there, and
    // an interface holds no storage and no value is built of one.
    if (cls.defining_unit.has_value() || !cls.base.has_value()) continue;
    EmitTables(cls, DeclaredClass(id));
  }
  for (const lir::GlobalConstant& definition : unit_->definitions) {
    DefineData(definition);
  }
  for (const lir::ClosureId id : unit_->closures.Ids()) {
    if (auto defined = EmitClosureVTable(id); !defined) {
      sink.Report(std::move(defined.error()));
    }
  }
  if (auto built = EmitSharedStorageConstruction(); !built) {
    sink.Report(std::move(built.error()));
  }
  EmitDeferred(sink);
  if (sink.HasErrors()) return std::nullopt;
  if (CodeGenDebugInfo* const debug_info = ModuleDebugInfo();
      debug_info != nullptr) {
    debug_info->Finalize();
  }

  std::string error;
  llvm::raw_string_ostream os(error);
  if (llvm::verifyModule(*module_, &os)) {
    throw InternalError(
        std::format("llvm codegen: produced an invalid module: {}", os.str()));
  }
  return EmittedModule{std::move(context_), std::move(module_)};
}

// A definition several artifacts write is one the link keeps one of, which
// is what every target spells as a weak definition; one this artifact owns is
// written once and a repeat of it is a program that does not link.
auto LinkageOf(support::Linkage linkage) -> llvm::GlobalValue::LinkageTypes {
  switch (linkage) {
    case support::Linkage::kInternal:
      return llvm::GlobalValue::InternalLinkage;
    case support::Linkage::kExternal:
      return llvm::GlobalValue::ExternalLinkage;
    case support::Linkage::kShared:
      return llvm::GlobalValue::WeakODRLinkage;
  }
  throw InternalError("llvm codegen: unknown linkage");
}

auto CodeGenModule::ArrangeFunction(
    std::span<const lir::TypeId> params, lir::TypeId result) -> LlvmFnAbi {
  std::vector<StatedOperand> taken;
  taken.reserve(params.size());
  for (const lir::TypeId param : params) {
    taken.emplace_back(ValueOperand{.type = param});
  }
  return AtMachineTypes(
      *this, ArrangeBodyCall(unit_->types, taken),
      CallArranger::ReturnOfBody(*this, result));
}

auto CodeGenModule::ArrangeUnitFunction(lir::FunctionId id) -> LlvmFnAbi {
  const lir::Function& fn = unit_->functions.Get(id);
  std::vector<lir::TypeId> params;
  params.reserve(fn.arg_count);
  for (const lir::LocalId arg : fn.Args()) {
    params.push_back(fn.locals.Get(arg).type);
  }
  return ArrangeFunction(params, fn.result_type);
}

auto CodeGenModule::ExternalFunction(
    const std::string& symbol, lir::TypeId prototype) -> llvm::Function* {
  const auto* function =
      unit_->types.Get(prototype).As<lir::MachineFunctionType>();
  if (function == nullptr) {
    throw InternalError(
        "llvm codegen: another module's function is declared at a type that "
        "is no function's -- please report this as a bug");
  }
  return DeclareFunction(
      symbol, ArrangeFunction(function->params, function->result));
}

auto CodeGenModule::DeclareFunction(std::string_view name, const LlvmFnAbi& abi)
    -> llvm::Function* {
  llvm::Function* const declared =
      GetOrCreateLLVMFunction(name, types_.GetFunctionType(abi));
  AddAttributes(declared, types_.AttributesOf(abi));
  return declared;
}

auto CodeGenModule::GetOrCreateLLVMFunction(
    std::string_view name, llvm::FunctionType* type) -> llvm::Function* {
  if (const auto deferred = deferred_functions_.find(name);
      deferred != deferred_functions_.end()) {
    deferred_functions_to_emit_.push_back(deferred->second);
    deferred_functions_.erase(deferred);
  }
  auto* const named = llvm::cast<llvm::Function>(
      module_->getOrInsertFunction(name, type).getCallee());
  if (named->getFunctionType() != type) {
    throw InternalError(
        std::format(
            "llvm codegen: {} is declared at two types -- please report this "
            "as a bug",
            name));
  }
  return named;
}

auto CodeGenModule::DeclareCallable(lir::FunctionId id) -> llvm::Function* {
  const lir::FunctionDecl& decl = unit_->functions.Declaration(id);
  llvm::Function* const declared =
      DeclareFunction(decl.name, ArrangeUnitFunction(id));
  declared->setLinkage(LinkageOf(decl.linkage));
  // A function no call can be unwound out of is `nounwind`, as clang marks a
  // `noexcept` one.
  if (!decl.can_unwind) {
    declared->addFnAttr(llvm::Attribute::NoUnwind);
  }
  if (decl.never_inline) {
    declared->addFnAttr(llvm::Attribute::NoInline);
  }
  return declared;
}

auto CodeGenModule::UnitFunction(lir::FunctionId function) -> llvm::Function* {
  llvm::Function*& declared = functions_.at(function.value);
  if (declared == nullptr) {
    const auto in_function = diag::FailureContext::InFunction(
        unit_->functions.Declaration(function).name,
        unit_->functions.Get(function).span);
    declared = DeclareCallable(function);
  }
  return declared;
}

namespace {

// The arguments `value` is handed over as, appended to `args`: the registers it
// is held in, one after another. So every argument a call hands over is a
// scalar or an address, which lands where its own kind says on every target; a
// pair handed as one structure lands where that target's rules for structures
// put it. The type a callee is declared at has a parameter for each.
void AppendRegisters(
    const OperandValue& value, std::vector<llvm::Value*>& args) {
  std::visit(
      Overloaded{
          [&](llvm::Value* scalar) { args.push_back(scalar); },
          [&](const ScalarPair& pair) {
            args.push_back(pair.first);
            args.push_back(pair.second);
          }},
      value);
}

}  // namespace

auto CodeGenModule::UnitFunctionByAddress(lir::FunctionId function)
    -> llvm::Function* {
  if (const auto found = by_address_.find(function);
      found != by_address_.end()) {
    return found->second;
  }
  llvm::Function* const body = UnitFunction(function);
  const LlvmFnAbi entered = ArrangeUnitFunction(function);
  const auto* const answered = std::get_if<ReturnImmediate>(&entered.ret);
  const auto is_immediate = [](const LlvmArgAbi& arg) {
    return std::holds_alternative<PassImmediate>(arg.mode);
  };
  if (answered == nullptr && std::ranges::none_of(entered.args, is_immediate)) {
    by_address_.emplace(function, body);
    return body;
  }
  LlvmFnAbi by_address = entered;
  for (LlvmArgAbi& arg : by_address.args) {
    if (is_immediate(arg)) {
      arg = CallArranger::Direct(types_.Ptr());
    }
  }
  if (answered != nullptr) {
    by_address.ret = ReturnIndirect{.returned = types_.Ptr()};
  }
  auto* const entry = llvm::Function::Create(
      types_.GetFunctionType(by_address), llvm::Function::InternalLinkage,
      std::format("{}.by_address", body->getName().str()), module_.get());
  AddAttributes(entry, types_.AttributesOf(by_address));
  if (body->doesNotThrow()) {
    entry->setDoesNotThrow();
  }
  llvm::IRBuilder<> builder(llvm::BasicBlock::Create(*context_, "", entry));
  std::vector<llvm::Value*> args;
  unsigned next = 0;
  for (const LlvmArgAbi& arg : entered.args) {
    llvm::Value* const handed = entry->getArg(next++);
    const auto* const immediate = std::get_if<PassImmediate>(&arg.mode);
    if (immediate == nullptr) {
      args.push_back(handed);
      continue;
    }
    AppendRegisters(types_.Load(builder, immediate->type, handed), args);
  }
  if (std::holds_alternative<ReturnIndirect>(entered.ret)) {
    args.push_back(entry->getArg(next));
  }
  llvm::CallInst* const call = builder.CreateCall(body, args);
  call->setAttributes(types_.AttributesOf(entered));
  if (answered != nullptr) {
    llvm::Value* const out = entry->getArg(next);
    types_.Store(
        builder, answered->type, FromScalarOrPackedPair(builder, call), out);
    builder.CreateRet(out);
  } else if (call->getType()->isVoidTy()) {
    builder.CreateRetVoid();
  } else {
    builder.CreateRet(call);
  }
  by_address_.emplace(function, entry);
  return entry;
}

void CodeGenModule::EmitFunction(
    lir::FunctionId id, diag::DiagnosticSink& sink) {
  const std::string& name = unit_->functions.Declaration(id).name;
  const source::SpanId span = unit_->functions.Get(id).span;
  const auto in_function = diag::FailureContext::InFunction(name, span);
  const profiling::TimeTraceScope traced("emit function", [&] { return name; });
  if (auto generated =
          diag::WithFallbackSpan(CodeGenFunction(*this, id).Run(), span);
      !generated) {
    sink.Report(std::move(generated.error()));
  }
}

void CodeGenModule::EmitDeferred(diag::DiagnosticSink& sink) {
  while (!deferred_functions_to_emit_.empty()) {
    const lir::FunctionId id = deferred_functions_to_emit_.back();
    deferred_functions_to_emit_.pop_back();
    EmitFunction(id, sink);
  }
}

auto CodeGenModule::EmitSharedStorageConstruction() -> diag::Result<void> {
  auto* fn_ty =
      llvm::FunctionType::get(llvm::Type::getVoidTy(*context_), {}, false);
  // Nothing outside this module calls it: whoever composes the program finds
  // it in the module's own list of what runs before the program starts. So it
  // is linked under no name another artifact could reach, and each module
  // carrying one does not collide with any other.
  auto* fn = llvm::Function::Create(
      fn_ty, llvm::Function::InternalLinkage, "unit_shared_storage",
      module_.get());
  auto* entry = llvm::BasicBlock::Create(*context_, "", fn);
  llvm::IRBuilder<> builder(entry);
  for (const lir::StaticStorage& storage : unit_->static_storage) {
    auto stated = StateSharedStorage(builder, storage);
    if (!stated) {
      return std::unexpected(std::move(stated.error()));
    }
  }
  builder.CreateRetVoid();
  llvm::appendToGlobalCtors(*module_, fn, 0);
  return {};
}

auto CodeGenModule::CreateRuntimeFunction(
    llvm::FunctionType* type, std::string_view name) -> llvm::FunctionCallee {
  llvm::Function* const entry = GetOrCreateLLVMFunction(name, type);
  AddAttributes(entry, UnsignedExtensions(type));
  return entry;
}

auto CodeGenModule::RuntimeFunction(
    std::string_view symbol, const LlvmFnAbi& abi) -> llvm::FunctionCallee {
  return DeclareFunction(symbol, abi);
}

auto CodeGenModule::WidthArg(const value::IntegralShape& shape)
    -> llvm::Constant* {
  return llvm::ConstantInt::get(llvm::Type::getInt64Ty(*context_), shape.width);
}

auto CodeGenModule::FourStateArg(const value::IntegralShape& shape)
    -> llvm::Constant* {
  return llvm::ConstantInt::getBool(*context_, shape.IsFourState());
}

auto CodeGenModule::BuildCallArgs(
    const LlvmFnAbi& abi, std::span<const OperandValue> operands)
    -> diag::Result<std::vector<llvm::Value*>> {
  if (operands.size() != abi.args.size()) {
    throw InternalError(
        "llvm codegen: a call hands over as many operands as it is arranged "
        "for -- please report this as a bug");
  }
  llvm::Type* const count = llvm::Type::getInt64Ty(*context_);
  // What the callee takes ahead of the operands leads, each operand crosses
  // as it is arranged with the part the callee names where the arrangement
  // puts it, and the types no operand is a value of follow them all.
  std::vector<llvm::Value*> args;
  auto led = std::visit(
      Overloaded{
          [](const NoImplicitArg&) -> diag::Result<void> { return {}; },
          [&](const WidthMetadataArg& held) -> diag::Result<void> {
            args.push_back(WidthArg(types_.RequiredIntegralShapeOf(held.of)));
            return {};
          },
          [&](const TypeAndNetWitnessesArg& held) -> diag::Result<void> {
            auto type_object = value_types_.GetAddrOfElementType(held.of);
            if (!type_object) {
              return std::unexpected(std::move(type_object.error()));
            }
            args.push_back(*type_object);
            args.push_back(value_types_.GetAddrOfNetWitnesses(held.of));
            return {};
          },
          [&](const TypeMetadataArg& held) -> diag::Result<void> {
            for (const TypeArg& told : held.args) {
              if (auto crossed = AppendTypeArg(told, args); !crossed) {
                return std::unexpected(std::move(crossed.error()));
              }
            }
            return {};
          }},
      abi.implicit_arg);
  if (!led) {
    return std::unexpected(std::move(led.error()));
  }
  for (std::size_t i = 0; i <= operands.size(); ++i) {
    if (abi.named_part.has_value() && abi.named_part->before == i) {
      args.push_back(llvm::ConstantInt::get(count, abi.named_part->position));
    }
    if (i == operands.size()) {
      break;
    }
    auto crossed = BuildCallArg(abi.args[i].mode, operands[i], args);
    if (!crossed) {
      return std::unexpected(std::move(crossed.error()));
    }
  }
  for (const TypeArg& told : abi.type_args) {
    if (auto crossed = AppendTypeArg(told, args); !crossed) {
      return std::unexpected(std::move(crossed.error()));
    }
  }
  return args;
}

auto CodeGenModule::AppendTypeArg(
    const TypeArg& told, std::vector<llvm::Value*>& args)
    -> diag::Result<void> {
  return std::visit(
      Overloaded{
          [&](const TypeConstantArg& of) -> diag::Result<void> {
            auto type_object = value_types_.GetAddrOfValueType(of.type);
            if (!type_object) {
              return std::unexpected(std::move(type_object.error()));
            }
            args.push_back(*type_object);
            return {};
          },
          [&](const TypeExtentArg& of) -> diag::Result<void> {
            const value::IntegralShape shape =
                types_.RequiredIntegralShapeOf(of.type);
            args.push_back(WidthArg(shape));
            args.push_back(FourStateArg(shape));
            return {};
          },
          [&](const ElementTypeArg& of) -> diag::Result<void> {
            auto element_type = value_types_.GetAddrOfElementType(of.type);
            if (!element_type) {
              return std::unexpected(std::move(element_type.error()));
            }
            args.push_back(*element_type);
            return {};
          },
          [&](const TakePositionsArg& of) -> diag::Result<void> {
            args.push_back(value_types_.GetAddrOfTakePositions(of.type));
            return {};
          },
          [&](const OperationsArg& of) -> diag::Result<void> {
            auto operations = value_types_.GetAddrOfOperations(of.type);
            if (!operations) {
              return std::unexpected(std::move(operations.error()));
            }
            args.push_back(*operations);
            return {};
          }},
      told);
}

auto CodeGenModule::BuildCallArg(
    const PassMode& mode, const OperandValue& value,
    std::vector<llvm::Value*>& args) -> diag::Result<void> {
  const auto alone = [&] -> diag::Result<void> {
    AppendRegisters(value, args);
    return {};
  };
  return std::visit(
      Overloaded{
          [&](const PassDirect&) { return alone(); },
          [&](const PassImmediate&) { return alone(); },
          [&](const PassWithExtent& with) -> diag::Result<void> {
            const value::IntegralShape shape =
                types_.RequiredIntegralShapeOf(with.type);
            AppendRegisters(value, args);
            args.push_back(WidthArg(shape));
            args.push_back(FourStateArg(shape));
            return {};
          },
          [&](const PassWithShape& with) -> diag::Result<void> {
            const value::IntegralShape shape =
                types_.RequiredIntegralShapeOf(with.type);
            AppendRegisters(value, args);
            args.push_back(WidthArg(shape));
            args.push_back(
                llvm::ConstantInt::getBool(
                    *context_, shape.signedness == value::Signedness::kSigned));
            args.push_back(FourStateArg(shape));
            return {};
          },
          [&](const PassWithType& with) -> diag::Result<void> {
            auto type_object = value_types_.GetAddrOfValueType(with.type);
            if (!type_object) {
              return std::unexpected(std::move(type_object.error()));
            }
            AppendRegisters(value, args);
            args.push_back(*type_object);
            return {};
          },
          [&](const PassWithWidth& with) -> diag::Result<void> {
            AppendRegisters(value, args);
            args.push_back(WidthArg(types_.RequiredIntegralShapeOf(with.type)));
            return {};
          },
          [&](const PassWithCount& with) -> diag::Result<void> {
            AppendRegisters(value, args);
            args.push_back(
                llvm::ConstantInt::get(
                    llvm::Type::getInt64Ty(*context_),
                    types_.LayoutOfArray(with.type).count));
            return {};
          }},
      mode);
}

auto CodeGenModule::EmitDeleteCall(
    llvm::IRBuilderBase& builder, lir::TypeId pointee, llvm::Value* storage)
    -> diag::Result<void> {
  auto layout = AllocationLayoutOf(pointee);
  if (!layout) {
    return std::unexpected(std::move(layout.error()));
  }
  const llvm::FunctionCallee release = SizedOperatorDelete();
  llvm::Value* const size = builder.getInt64(layout->size);
  builder.CreateCall(release, {storage, size});
  return {};
}

auto CodeGenModule::EmitStep(
    llvm::IRBuilderBase& builder, lir::TypeId type, support::ValueStep step,
    std::span<llvm::Value* const> args) -> diag::Result<void> {
  // What an owning pointer being ended reaches. Only its end goes through what
  // it points at: it relocates as its bytes and is never copied.
  const auto reached = [&] -> llvm::Value* {
    if (step != support::ValueStep::kEnd) {
      throw InternalError(
          "llvm codegen: an owning pointer is asked through what it points at "
          "for a step other than its end -- please report this as a bug");
    }
    return builder.CreateLoad(types_.Ptr(), args[0]);
  };
  return std::visit(
      Overloaded{
          // A value that is its bytes is copied as them, as clang copies a
          // trivially copyable aggregate, and ends with nothing to do.
          [&](const lir::TrivialStep&) -> diag::Result<void> {
            const support::Layout layout = types_.LayoutOf(type).layout;
            const llvm::Align align(layout.align);
            switch (step) {
              case support::ValueStep::kCopy:
              case support::ValueStep::kRelocate:
                builder.CreateMemCpy(
                    args[1], align, args[0], align, layout.size);
                return {};
              case support::ValueStep::kAssign:
                builder.CreateMemCpy(
                    args[0], align, args[1], align, layout.size);
                return {};
              case support::ValueStep::kEnd:
                return {};
            }
            throw InternalError("llvm codegen: unknown value step");
          },
          [&](const lir::GlueStep&) -> diag::Result<void> {
            builder.CreateCall(
                UnitFunction(lir::StepFunctionOf(*unit_, type, step)), args);
            return {};
          },
          [&](const lir::VirtualStep&) -> diag::Result<void> {
            EndObject(builder, reached());
            return {};
          },
          [&](const lir::ErasedClosureStep&) -> diag::Result<void> {
            llvm::Type* const box = types_.Ptr();
            llvm::Type* const result = types_.Void();
            builder.CreateCall(
                RuntimeFunction(
                    RuntimeSymbol(RuntimeOp::kClosureBoxEnd),
                    CallArranger::Arrange(
                        {CallArranger::Direct(box)},
                        ReturnDirect{.type = result})),
                {reached()});
            return {};
          },
          [&](const lir::CoroutineStep&) -> diag::Result<void> {
            builder.CreateCall(
                llvm::Intrinsic::getOrInsertDeclaration(
                    &Module(), llvm::Intrinsic::coro_destroy),
                {reached()});
            return {};
          },
          // Ending what the pointer owns and giving its storage back is
          // written out here, as clang writes a `delete` out where it is.
          [&](const lir::BoxStep&) -> diag::Result<void> {
            const lir::TypeId pointee = *unit_->types.Get(type).Pointee();
            const std::array<llvm::Value*, 1> at{reached()};
            auto ended =
                EmitStep(builder, pointee, support::ValueStep::kEnd, at);
            if (!ended) {
              return ended;
            }
            return EmitDeleteCall(builder, pointee, at[0]);
          },
          [&](const lir::CellBoxStep&) -> diag::Result<void> {
            const lir::TypeId cell = *unit_->types.Get(type).Pointee();
            llvm::Value* const at = reached();
            auto ended = VariableStorageOf(cell).and_then(
                [&](const support::DeclaredMemberStorage& storage) {
                  return EndStorageAt(builder, cell, storage, at);
                });
            if (!ended) {
              return ended;
            }
            return EmitDeleteCall(builder, cell, at);
          },
          [&](const lir::LibraryStep& library) -> diag::Result<void> {
            return EmitLibraryStep(builder, type, library.object, step, args);
          },
          [&](const lir::DeletedStep&) -> diag::Result<void> {
            throw InternalError(
                std::format(
                    "llvm codegen: a value with no {} step is asked for one -- "
                    "please report this as a bug",
                    support::ValueStepName(step)));
          }},
      lir::StepOf(*unit_, type, step));
}

auto CodeGenModule::EmitLibraryStep(
    llvm::IRBuilderBase& builder, lir::TypeId type,
    const support::RuntimeObject& object, support::ValueStep step,
    std::span<llvm::Value* const> args) -> diag::Result<void> {
  // Ending a value takes it; assigning takes the one written into and then
  // the one written; copying and moving take the source and build in storage
  // handed last, which they answer with.
  std::span<llvm::Value* const> operands = args;
  ReturnInfo ret = ReturnDirect{.type = types_.Void()};
  switch (step) {
    case support::ValueStep::kEnd:
    case support::ValueStep::kAssign:
      break;
    case support::ValueStep::kCopy:
    case support::ValueStep::kRelocate:
      operands = args.first(1);
      ret = ReturnIndirect{.returned = types_.Ptr()};
      break;
  }
  const RuntimeOp op = RuntimeOpOf(step);
  const LlvmFnAbi abi = AtMachineTypes(
      *this,
      ArrangeLibraryStep(unit_->types, type, object, op, operands.size()), ret);
  auto crossed = BuildCallArgs(
      abi, std::vector<OperandValue>(operands.begin(), operands.end()));
  if (!crossed) {
    return std::unexpected(std::move(crossed.error()));
  }
  const std::span<llvm::Value* const> built_in = args.subspan(operands.size());
  crossed->insert(crossed->end(), built_in.begin(), built_in.end());
  builder.CreateCall(RuntimeFunction(RuntimeSymbol(object, op), abi), *crossed);
  return {};
}

auto CodeGenModule::MemberStorageDestructor(
    support::DeclaredMemberStorage storage) -> llvm::Function* {
  return ValueFunction(RuntimeSymbol(storage, RuntimeOp::kDestroy));
}

auto CodeGenModule::OperatorNew() -> llvm::FunctionCallee {
  return CreateRuntimeFunction(
      llvm::FunctionType::get(
          types_.Ptr(), {llvm::Type::getInt64Ty(*context_)}, false),
      kOperatorNew);
}

auto CodeGenModule::SizedOperatorDelete() -> llvm::FunctionCallee {
  llvm::Type* const result = types_.Void();
  llvm::Type* const storage = types_.Ptr();
  return CreateRuntimeFunction(
      llvm::FunctionType::get(
          result, {storage, llvm::Type::getInt64Ty(*context_)}, false),
      "_ZdlPvm");
}

auto CodeGenModule::Int(std::uint64_t value, std::size_t bytes)
    -> llvm::Constant* {
  const std::uint64_t bits = bytes * 8;
  const std::uint64_t mask =
      bits >= 64 ? ~std::uint64_t{0} : (std::uint64_t{1} << bits) - 1;
  return llvm::ConstantInt::get(
      llvm::Type::getIntNTy(*context_, static_cast<unsigned>(bits)),
      value & mask);
}

auto CodeGenModule::NameConstant(std::string_view name) -> llvm::Constant* {
  llvm::IRBuilder<> strings(*context_);
  return strings.CreateGlobalString(name, "", 0, module_.get());
}

auto CodeGenModule::LibraryRecordData(
    lir::TypeId type, const lir::ConstantRecord& record) -> llvm::Constant* {
  const LibraryRecordLayout layout = LayoutOfLibraryRecord(
      unit_->types.Get(type).Get<lir::LibraryType>().decl);
  const std::span<const lir::TypeId> members =
      *lir::ComponentTypes(*unit_, type);
  if (layout.fields.size() != record.parts.size()) {
    throw InternalError(
        std::format(
            "llvm codegen: a constant states {} fields of a library structure "
            "that has {} -- please report this as a bug",
            record.parts.size(), layout.fields.size()));
  }
  // What a field's type is says which of the things a constant states belongs
  // in it, and anything else is a producer that stated the wrong one.
  const auto mismatch = [](std::string_view field) -> llvm::Constant* {
    throw InternalError(
        std::format(
            "llvm codegen: a constant states something else where the "
            "library's structure holds {} -- please report this as a bug",
            field));
  };
  ConstantRecord out(*context_, layout.layout.size);
  for (std::size_t i = 0; i < layout.fields.size(); ++i) {
    const FieldLayout& field = layout.fields[i];
    const lir::Constant& part = record.parts[i];
    std::visit(
        Overloaded{
            [&](const IntegerField& integer_field) {
              std::uint64_t number = 0;
              if (const auto* integer =
                      std::get_if<lir::ConstantInt>(&part.value)) {
                number = static_cast<std::uint64_t>(integer->value);
              } else if (
                  const auto* offset =
                      std::get_if<lir::ConstantOffsetOf>(&part.value)) {
                number = OffsetOf(offset->member);
              } else {
                mismatch("an integer");
              }
              out.Place(field.offset, Int(number, integer_field.size));
            },
            // The bits of the IEEE 754 value of the field's width.
            [&](const FloatingField& floating_field) {
              const auto* floating =
                  std::get_if<lir::ConstantFloating>(&part.value);
              if (floating == nullptr) {
                mismatch("a floating-point value");
              }
              const std::uint64_t bits =
                  floating_field.size == sizeof(float)
                      ? std::bit_cast<std::uint32_t>(
                            static_cast<float>(floating->value))
                      : std::bit_cast<std::uint64_t>(floating->value);
              out.Place(field.offset, Int(bits, floating_field.size));
            },
            [&](PointerField) { out.Place(field.offset, AddressData(part)); },
            [&](RecordField) {
              const auto* nested =
                  std::get_if<lir::ConstantRecord>(&part.value);
              if (nested == nullptr) {
                mismatch("a structure");
              }
              out.Place(field.offset, LibraryRecordData(members[i], *nested));
            },
            [&](SpanField) {
              const auto* span = std::get_if<lir::ConstantSpan>(&part.value);
              if (span == nullptr) {
                mismatch("a view of entries");
              }
              out.Place(field.offset, SpanData(*span));
            }},
        field.kind);
  }
  return std::move(out).Build();
}

auto CodeGenModule::ProductData(
    lir::TypeId type, const lir::ConstantRecord& record) -> llvm::Constant* {
  const ProductLayout& layout = types_.LayoutOfProduct(type);
  if (layout.components.size() != record.parts.size()) {
    throw InternalError(
        std::format(
            "llvm codegen: a constant states {} members of a structure that "
            "has {} -- please report this as a bug",
            record.parts.size(), layout.components.size()));
  }
  ConstantRecord out(*context_, layout.storage.layout.size);
  for (std::size_t i = 0; i < record.parts.size(); ++i) {
    out.Place(
        layout.offsets[i], ValueData(layout.components[i], record.parts[i]));
  }
  return std::move(out).Build();
}

// As clang emits an array constant (`EmitArrayConstant`): elements of one LLVM
// type a stride apart are that type's array, which holds plain numbers as
// their bytes; elements whose data differs in shape are placed one by one.
auto CodeGenModule::ArrayData(lir::TypeId type, const lir::ConstantArray& array)
    -> llvm::Constant* {
  const ArrayLayout& layout = types_.LayoutOfArray(type);
  if (layout.count != array.elements.size()) {
    throw InternalError(
        std::format(
            "llvm codegen: a constant states {} elements of an array that has "
            "{} -- please report this as a bug",
            array.elements.size(), layout.count));
  }
  std::vector<llvm::Constant*> elements;
  elements.reserve(array.elements.size());
  for (const lir::Constant& element : array.elements) {
    elements.push_back(ValueData(layout.element, element));
  }
  const auto lies_at_the_stride = [&](llvm::Constant* element) {
    llvm::Type* const common = elements.front()->getType();
    return element->getType() == common &&
           module_->getDataLayout().getTypeAllocSize(common) == layout.stride;
  };
  if (!elements.empty() && std::ranges::all_of(elements, lies_at_the_stride)) {
    return llvm::ConstantArray::get(
        llvm::ArrayType::get(elements.front()->getType(), elements.size()),
        elements);
  }
  ConstantRecord out(*context_, layout.storage.layout.size);
  for (std::size_t i = 0; i < elements.size(); ++i) {
    out.Place(i * layout.stride, elements[i]);
  }
  return std::move(out).Build();
}

auto CodeGenModule::OffsetOf(const lir::StatedMemberRef& member)
    -> std::uint64_t {
  const diag::Result<const PlacedMembers*> placed =
      PlacedMembersOf(member.declared_by);
  if (!placed) {
    throw InternalError(
        "llvm codegen: a constant states the offset of a member this backend "
        "gives no storage -- please report this as a bug");
  }
  return (*placed)->offsets.at(member.slot.value);
}

// A view as the library lays its own out: where the first entry is, and how
// many there are, which the viewed array's type says. A view of no entries
// points nowhere, as the library's own empty view does.
auto CodeGenModule::SpanData(const lir::ConstantSpan& span) -> llvm::Constant* {
  using View = value::ConstantSpan<std::byte>;
  const std::uint64_t count =
      unit_->types.Get(unit_->constants.Get(span.array).type)
          .Get<lir::ArrayType>()
          .size;
  ConstantRecord out(*context_, sizeof(View));
  out.Place(
      offsetof(View, data),
      count == 0 ? llvm::ConstantPointerNull::get(types_.Ptr())
                 : static_cast<llvm::Constant*>(GetAddrOfConstant(span.array)));
  out.Place(offsetof(View, size), Int(count, sizeof(View::size)));
  return std::move(out).Build();
}

auto CodeGenModule::DefineData(const lir::GlobalConstant& constant)
    -> llvm::GlobalVariable* {
  return DefineConstant(
      constant.symbol, ValueData(constant.type, constant.initializer),
      LinkageOf(constant.linkage),
      llvm::Align(types_.LayoutOf(constant.type).layout.align));
}

// Each value is laid out as a value of its type is held, so the program reads
// a constant as it reads any other value of the type.
auto CodeGenModule::ValueData(lir::TypeId type, const lir::Constant& value)
    -> llvm::Constant* {
  return std::visit(
      Overloaded{
          // The type says whether the 64 bits are signed, which fills the bits
          // above them at a wider type; a narrower one keeps the low bits.
          [&](const lir::ConstantInt& c) -> llvm::Constant* {
            const bool is_signed =
                unit_->types.Get(type).MachineIntegerSignedness() ==
                lir::Signedness::kSigned;
            const auto width =
                static_cast<unsigned>(types_.LayoutOf(type).layout.size * 8);
            return llvm::ConstantInt::get(
                llvm::Type::getIntNTy(*context_, width),
                static_cast<std::uint64_t>(c.value), is_signed, true);
          },
          [&](const lir::ConstantOffsetOf& c) -> llvm::Constant* {
            return Int(OffsetOf(c.member), types_.LayoutOf(type).layout.size);
          },
          // The bytes are laid out by the value layer's own rule, so a
          // constant here and a value the library builds of the same type are
          // the same bytes. A constant whose type can hold x or z and that
          // holds none states no unknown plane, which is then clear.
          [&](const lir::ConstantIntegral& c) -> llvm::Constant* {
            const value::IntegralShape shape =
                types_.RequiredIntegralShapeOf(type);
            value::WrittenWords words(shape);
            const value::IntegralView planes = words.MutableView();
            if (c.value.value_words.size() != planes.value.size() ||
                c.value.state_words.size() > planes.unknown.size()) {
              throw InternalError(
                  "llvm codegen: an integral constant's planes do not span the "
                  "width its type states -- please report this as a bug");
            }
            std::ranges::copy(c.value.value_words, planes.value.begin());
            std::ranges::copy(c.value.state_words, planes.unknown.begin());
            std::vector<std::uint8_t> bytes(shape.Bytes());
            words.StoreTo(bytes.data());
            return llvm::ConstantDataArray::get(*context_, bytes);
          },
          // A machine float is the target's own floating-point constant, and a
          // real the bits of the IEEE 754 value of its width, which is what a
          // value of it holds.
          [&](const lir::ConstantFloating& c) -> llvm::Constant* {
            const lir::Type& stated = unit_->types.Get(type);
            if (stated.Is<lir::MachineFloatType>()) {
              return llvm::ConstantFP::get(types_.Map(type), c.value);
            }
            switch (stated.Get<lir::RealType>().width) {
              case support::FloatWidth::k32:
                return Int(
                    std::bit_cast<std::uint32_t>(static_cast<float>(c.value)),
                    sizeof(float));
              case support::FloatWidth::k64:
                return Int(
                    std::bit_cast<std::uint64_t>(c.value), sizeof(double));
            }
            throw InternalError("llvm codegen: unknown float width");
          },
          // A structure of the library is laid out as the library's own
          // declaration of it says, and one the source declares as this
          // backend lays out every value of its type.
          [&](const lir::ConstantRecord& c) -> llvm::Constant* {
            if (unit_->types.Get(type).Is<lir::LibraryType>()) {
              return LibraryRecordData(type, c);
            }
            return ProductData(type, c);
          },
          [&](const lir::ConstantArray& c) { return ArrayData(type, c); },
          [&](const lir::ConstantSpan& c) { return SpanData(c); },
          // A handle naming nothing is every byte of it zero, as an address
          // naming nothing is.
          [&](const lir::ConstantNull&) -> llvm::Constant* {
            if (unit_->types.Get(type).HasAggregateEvaluationKind()) {
              return llvm::ConstantAggregateZero::get(
                  llvm::ArrayType::get(
                      llvm::Type::getInt8Ty(*context_),
                      types_.LayoutOf(type).layout.size));
            }
            return llvm::ConstantPointerNull::get(types_.Ptr());
          },
          [&](const lir::ConstantPointer& c) { return AddressOf(c.to); }},
      value.value);
}

auto CodeGenModule::ImmediateConstant(
    lir::TypeId type, const lir::Constant& value) -> OperandValue {
  llvm::Constant* const data = ValueData(type, value);
  const llvm::DataLayout& layout = module_->getDataLayout();
  const auto read = [&](llvm::Type* as, std::uint64_t offset) {
    llvm::Constant* const folded = llvm::ConstantFoldLoadFromConst(
        data, as, llvm::APInt(64, offset), layout);
    if (folded == nullptr) {
      throw InternalError(
          "llvm codegen: a constant's data holds no value of its type -- "
          "please report this as a bug");
    }
    return folded;
  };
  auto* const pair = llvm::dyn_cast<llvm::StructType>(types_.Map(type));
  if (pair == nullptr) {
    return read(types_.Map(type), 0);
  }
  const auto plane = [&](unsigned index) {
    return read(
        pair->getElementType(index),
        layout.getStructLayout(pair)->getElementOffset(index));
  };
  return ScalarPair{.first = plane(0), .second = plane(1)};
}

auto CodeGenModule::AddressData(const lir::Constant& address)
    -> llvm::Constant* {
  const auto no_address = [](std::string_view stated) -> llvm::Constant* {
    throw InternalError(
        std::format(
            "llvm codegen: a constant states {} where the library's structure "
            "holds an address -- please report this as a bug",
            stated));
  };
  return std::visit(
      Overloaded{
          [&](const lir::ConstantNull&) -> llvm::Constant* {
            return llvm::ConstantPointerNull::get(types_.Ptr());
          },
          [&](const lir::ConstantPointer& c) { return AddressOf(c.to); },
          [&](const lir::ConstantInt&) { return no_address("an integer"); },
          [&](const lir::ConstantOffsetOf&) {
            return no_address("a field's offset");
          },
          [&](const lir::ConstantIntegral&) {
            return no_address("an integral value");
          },
          [&](const lir::ConstantFloating&) {
            return no_address("a floating-point value");
          },
          [&](const lir::ConstantRecord&) { return no_address("a structure"); },
          [&](const lir::ConstantArray&) { return no_address("an array"); },
          [&](const lir::ConstantSpan&) { return no_address("a view"); }},
      address.value);
}

auto CodeGenModule::AddressOf(const lir::Referent& referent)
    -> llvm::Constant* {
  return std::visit(
      Overloaded{
          [&](const lir::FunctionReferent& r) -> llvm::Constant* {
            return UnitFunction(r.function);
          },
          [&](const lir::ExternalFunctionReferent& r) -> llvm::Constant* {
            return ExternalFunction(r.symbol, r.prototype);
          },
          [&](const lir::ConstantReferent& r) -> llvm::Constant* {
            return GetAddrOfConstant(r.constant);
          },
          [&](const lir::DefinitionReferent& r) -> llvm::Constant* {
            return GlobalNamed(lir::DefinitionSymbol(*unit_, r.cls));
          },
          [&](const lir::SharedStorageReferent& r) -> llvm::Constant* {
            return GlobalNamed(r.symbol);
          },
          [&](const lir::CreationReferent& r) -> llvm::Constant* {
            llvm::Type* const object = types_.Ptr();
            return GetOrCreateLLVMFunction(
                lir::CreationSymbol(
                    lir::DefinitionSymbol(*unit_, r.cls),
                    lir::Creation::kAllocating),
                llvm::FunctionType::get(object, {}, false));
          },
          [&](const lir::DestructorReferent& r) -> llvm::Constant* {
            return ValueFunction(
                lir::DestructorSymbol(
                    lir::DefinitionSymbol(*unit_, r.cls),
                    lir::Destructor::kDeleting));
          },
          [&](const lir::DispatchTableReferent& r) -> llvm::Constant* {
            return GlobalNamed(
                lir::DispatchTableSymbol(lir::DefinitionSymbol(*unit_, r.cls)));
          },
          [&](const lir::InterfaceTableReferent& r) -> llvm::Constant* {
            return GlobalNamed(
                lir::InterfaceTableSymbol(
                    lir::DefinitionSymbol(*unit_, r.cls),
                    lir::DefinitionSymbol(*unit_, r.iface)));
          },
          [&](const lir::TextReferent& r) -> llvm::Constant* {
            return NameConstant(r.text);
          }},
      referent);
}

auto CodeGenModule::DeclarationOf(lir::TypeId type) const -> Declared {
  const lir::Type& named = unit_->types.Get(type);
  if (const auto* object = named.As<lir::ObjectType>()) {
    return DeclaredClass(object->class_id);
  }
  throw InternalError(
      std::format(
          "llvm codegen: {} is read as a declaration a value holds part of -- "
          "please report this as a bug",
          named.KindName()));
}

auto CodeGenModule::DeclaredClass(lir::ClassId id) const -> Declared {
  const lir::Class& cls = unit_->classes.Get(id);
  return Declared{
      .definition = lir::DefinitionSymbol(*unit_, id),
      .base = cls.base,
      .members = cls.members,
      .dispatch = cls.dispatch};
}

void CodeGenModule::EndObject(
    llvm::IRBuilderBase& builder, llvm::Value* object) {
  auto* ptr_ty = types_.Ptr();
  llvm::Value* definition = builder.CreateLoad(ptr_ty, object);
  llvm::Value* end = builder.CreateLoad(
      ptr_ty,
      builder.CreateConstInBoundsGEP1_64(
          builder.getInt8Ty(), definition, runtime::DefinitionLayoutOf().end));
  builder.CreateCall(
      llvm::FunctionType::get(types_.Void(), {ptr_ty}, false), end, {object});
}

namespace {

// The part the library builds where a class extends the class of the
// runtime's `decl` states, which holds the object's class's definition at its
// start.
auto LibraryClassPart(support::LibraryDecl decl) -> PlacedMembers {
  const support::ObjectLayout layout = runtime::LibraryPartLayoutOf(decl);
  return PlacedMembers{
      .offsets = {}, .end = layout.layout.size, .layout = layout.layout};
}

}  // namespace

auto CodeGenModule::PlaceMembers(
    std::span<const lir::TypeId> members, MemberSlotRole role,
    const PlacedMembers& after) -> diag::Result<PlacedMembers> {
  PlacedMembers placed{
      .offsets = {},
      .end = after.end,
      .layout = {.size = 0, .align = after.layout.align}};
  placed.offsets.reserve(members.size());
  for (const lir::TypeId type : members) {
    const auto storage = RealizedStorageOf(*unit_, type, role);
    if (!storage) {
      return std::unexpected(storage.error());
    }
    const support::ObjectLayout layout = MemberLayout(type, *storage);
    const std::uint64_t offset =
        value::AlignTo(placed.end, layout.layout.align);
    placed.offsets.push_back(offset);
    placed.end = offset + layout.layout.size;
    placed.layout.align = std::max(placed.layout.align, layout.layout.align);
  }
  placed.layout.size = value::AlignTo(placed.end, placed.layout.align);
  return placed;
}

auto CodeGenModule::LayOut(const Declared& declared)
    -> diag::Result<PlacedMembers> {
  if (!declared.base.has_value()) {
    throw InternalError(
        "llvm codegen: an interface is laid out, which holds no storage "
        "-- please report this as a bug");
  }
  RequireEveryMember(*declared.base);
  auto extended = PlacedMembersOf(*declared.base);
  if (!extended) {
    return std::unexpected(std::move(extended.error()));
  }
  const PlacedMembers& base = **extended;
  std::vector<lir::TypeId> types;
  types.reserve(declared.members.size());
  for (const lir::Member& member : declared.members) {
    types.push_back(member.type);
  }
  return PlaceMembers(types, MemberSlotRole::kVariable, base);
}

auto CodeGenModule::LayOutCaptures(lir::ClosureId id)
    -> diag::Result<PlacedMembers> {
  const lir::Closure& closure = unit_->closures.Get(id);
  std::vector<lir::TypeId> types;
  types.reserve(closure.captures.size());
  for (const lir::Member& capture : closure.captures) {
    types.push_back(capture.type);
  }
  const support::Layout part = runtime::ClosurePart();
  return PlaceMembers(
      types, MemberSlotRole::kSnapshot,
      PlacedMembers{.offsets = {}, .end = part.size, .layout = part});
}

auto CodeGenModule::ClosureLayout(lir::TypeId closure) const
    -> support::Layout {
  const auto found = placed_members_.find(closure);
  if (found == placed_members_.end()) {
    throw InternalError(
        "llvm codegen: a closure is sized before its captures are laid out -- "
        "please report this as a bug");
  }
  return found->second.layout;
}

void CodeGenModule::RequireEveryMember(lir::TypeId type) const {
  const auto* object = unit_->types.Get(type).As<lir::ObjectType>();
  if (object != nullptr &&
      !unit_->classes.Get(object->class_id).states_every_member) {
    throw InternalError(
        std::format(
            "llvm codegen: the size of an object of '{}' is read, where the "
            "unit states part of its members -- please report this as a bug",
            *lir::DefinitionSymbol(*unit_, type)));
  }
}

auto CodeGenModule::PlacedMembersOf(lir::TypeId type)
    -> diag::Result<const PlacedMembers*> {
  if (const auto found = placed_members_.find(type);
      found != placed_members_.end()) {
    return &found->second;
  }
  const lir::Type& named = unit_->types.Get(type);
  const std::optional<lir::TypeDeclaration> declaration = named.Declaration();
  const std::optional<support::LibraryDecl> library = named.LibraryClassOf();
  if (!library.has_value() && !declaration.has_value()) {
    throw InternalError(
        "llvm codegen: members are placed for a type that declares no storage "
        "-- please report this as a bug");
  }
  auto laid =
      library.has_value()
          ? diag::Result<PlacedMembers>{LibraryClassPart(*library)}
          : std::visit(
                Overloaded{
                    [&](const lir::ObjectType&) -> diag::Result<PlacedMembers> {
                      return LayOut(DeclarationOf(type));
                    },
                    [&](const lir::ClosureType& closure)
                        -> diag::Result<PlacedMembers> {
                      return LayOutCaptures(closure.closure_id);
                    }},
                *declaration);
  if (!laid) {
    return std::unexpected(std::move(laid.error()));
  }
  return &placed_members_.emplace(type, *std::move(laid)).first->second;
}

auto CodeGenModule::AllocationLayoutOf(lir::TypeId type)
    -> diag::Result<support::Layout> {
  // A variable's cell takes what a body's variable of it does, and a value no
  // declaration lays out what its type lays it out in.
  if (unit_->types.Get(type).IsDeclaredBy(support::LibraryDecl::kCell)) {
    return VariableStorageOf(type).transform(
        [&](const support::DeclaredMemberStorage& storage) {
          return MemberLayout(type, storage).layout;
        });
  }
  const std::optional<lir::TypeDeclaration> declaration =
      unit_->types.Get(type).Declaration();
  if (!declaration.has_value()) {
    return types_.LayoutOf(type).layout;
  }
  const auto object = [&] -> diag::Result<support::Layout> {
    auto placed = PlacedMembersOf(type);
    if (!placed) {
      return std::unexpected(std::move(placed.error()));
    }
    return (*placed)->layout;
  };
  return std::visit(
      Overloaded{
          [&](const lir::ObjectType&) {
            RequireEveryMember(type);
            return object();
          },
          // A closure is as large as its captures are laid out.
          [&](const lir::ClosureType&) -> diag::Result<support::Layout> {
            auto placed = PlacedMembersOf(type);
            if (!placed) {
              return std::unexpected(std::move(placed.error()));
            }
            return (*placed)->layout;
          }},
      *declaration);
}

auto CodeGenModule::HoldsItsBytesInline(
    lir::TypeId type, support::DeclaredMemberStorage storage) const -> bool {
  const auto held_elsewhere = [](const auto&) { return false; };
  return std::visit(
      Overloaded{
          // A value of the program held inline is its own bytes where this
          // target lays it out -- a scalar, or a value laid out by its type --
          // and an object of the library's otherwise.
          [&](const support::InlineValueMember&) {
            const lir::Type& held = unit_->types.Get(type);
            return lir::IsScalar(held) || lir::IsLaidOutByItsType(held);
          },
          [](const support::InlineBytesMember&) { return true; },
          [&](const support::LibraryStorageMember& m) {
            return held_elsewhere(m);
          },
          [&](const support::ValueCellMember& m) { return held_elsewhere(m); },
          [&](const support::BorrowedHandleMember& m) {
            return held_elsewhere(m);
          },
          [&](const support::LibraryDeclMember& m) {
            return held_elsewhere(m);
          },
          [&](const support::LibraryObjectMember& m) {
            return held_elsewhere(m);
          }},
      storage);
}

auto CodeGenModule::MemberLayout(
    lir::TypeId type, support::DeclaredMemberStorage storage)
    -> support::ObjectLayout {
  if (HoldsItsBytesInline(type, storage)) {
    return types_.LayoutOf(type);
  }
  return runtime::LayoutOf(
      storage,
      ValuesHeldByMember(*unit_, type).transform([&](lir::TypeId held) {
        return types_.LayoutOf(held);
      }));
}

auto CodeGenModule::VariableStorageOf(lir::TypeId type) const
    -> diag::Result<support::DeclaredMemberStorage> {
  return RealizedStorageOf(*unit_, type, MemberSlotRole::kVariable);
}

auto CodeGenModule::BuildCell(
    llvm::IRBuilderBase& builder, lir::TypeId cell, llvm::Value* storage)
    -> diag::Result<void> {
  auto held = VariableStorageOf(cell);
  if (!held) {
    return std::unexpected(std::move(held.error()));
  }
  return BuildMemberStorage(builder, cell, *held, storage);
}

// Storage holding a value as its own bytes begins with every byte zero, as
// C++ value-initializes a member of a scalar type ([dcl.init]): the machine
// integer an object fills once it is built is zero until then, and a pointer
// owning what it points at owns nothing, so ending it ends nothing. Any other
// storage is the library's to build.
auto CodeGenModule::BeginStorageAt(
    llvm::IRBuilderBase& builder, lir::TypeId type,
    support::DeclaredMemberStorage storage, llvm::Value* at)
    -> diag::Result<void> {
  if (HoldsItsBytesInline(type, storage)) {
    const support::ObjectLayout layout = types_.LayoutOf(type);
    builder.CreateMemSet(
        at, builder.getInt8(0), layout.layout.size,
        llvm::Align(layout.layout.align));
    return {};
  }
  return BuildMemberStorage(builder, type, storage, at);
}

// The entry building a member's storage takes where the storage is, after
// what it is told of the values held there.
auto CodeGenModule::BuildMemberStorage(
    llvm::IRBuilderBase& builder, lir::TypeId type,
    support::DeclaredMemberStorage storage, llvm::Value* at)
    -> diag::Result<void> {
  llvm::Type* const result = types_.Void();
  const LlvmFnAbi abi = AtMachineTypes(
      *this, ArrangeMemberBuild(*unit_, type, storage),
      ReturnDirect{.type = result});
  const std::array<OperandValue, 1> operands{at};
  auto args = BuildCallArgs(abi, operands);
  if (!args) {
    return std::unexpected(std::move(args.error()));
  }
  builder.CreateCall(
      RuntimeFunction(RuntimeSymbol(storage, RuntimeOp::kConstruct), abi),
      *args);
  return {};
}

// Storage holding a value as its own bytes ends as the value does; any other
// is the library's, which ends it where ending it does anything.
auto CodeGenModule::EndStorageAt(
    llvm::IRBuilderBase& builder, lir::TypeId type,
    support::DeclaredMemberStorage storage, llvm::Value* at)
    -> diag::Result<void> {
  const std::array<llvm::Value*, 1> args{at};
  if (HoldsItsBytesInline(type, storage)) {
    return EmitStep(builder, type, support::ValueStep::kEnd, args);
  }
  if (!MemberLayout(type, storage).needs_end) {
    return {};
  }
  builder.CreateCall(MemberStorageDestructor(storage), args);
  return {};
}

auto CodeGenModule::CreationSymbol(lir::TypeId cls) const -> std::string {
  return lir::CreationSymbol(
      *lir::DefinitionSymbol(*unit_, cls), lir::Creation::kAllocating);
}

auto CodeGenModule::ValueFunction(const std::string& symbol)
    -> llvm::Function* {
  llvm::Type* const result = types_.Void();
  llvm::Type* const object = types_.Ptr();
  return GetOrCreateLLVMFunction(
      symbol, llvm::FunctionType::get(result, {object}, false));
}

void CodeGenModule::BeginParts(
    llvm::IRBuilderBase& builder, lir::TypeId cls, llvm::Value* value) {
  if (const std::optional<support::LibraryDecl> library =
          unit_->types.Get(cls).LibraryClassOf()) {
    llvm::Type* const result = types_.Void();
    llvm::Type* const kind = builder.getInt8Ty();
    llvm::Type* const object = types_.Ptr();
    const llvm::FunctionCallee part = CreateRuntimeFunction(
        llvm::FunctionType::get(result, {kind, object}, false),
        RuntimeSymbol(RuntimeOp::kBeginLibraryPart));
    llvm::Value* const which =
        builder.getInt8(static_cast<std::uint8_t>(*library));
    builder.CreateCall(part, {which, value});
    return;
  }
  builder.CreateCall(
      ValueFunction(
          lir::CreationSymbol(
              *lir::DefinitionSymbol(*unit_, cls), lir::Creation::kBaseObject)),
      {value});
}

void CodeGenModule::EndParts(
    llvm::IRBuilderBase& builder, lir::TypeId cls, llvm::Value* value) {
  if (const std::optional<support::LibraryDecl> library =
          unit_->types.Get(cls).LibraryClassOf()) {
    llvm::Type* const result = types_.Void();
    llvm::Type* const kind = builder.getInt8Ty();
    llvm::Type* const object = types_.Ptr();
    const llvm::FunctionCallee part = CreateRuntimeFunction(
        llvm::FunctionType::get(result, {kind, object}, false),
        RuntimeSymbol(RuntimeOp::kEndLibraryPart));
    llvm::Value* const which =
        builder.getInt8(static_cast<std::uint8_t>(*library));
    builder.CreateCall(part, {which, value});
    return;
  }
  builder.CreateCall(
      ValueFunction(
          lir::DestructorSymbol(
              *lir::DefinitionSymbol(*unit_, cls),
              lir::Destructor::kBaseObject)),
      {value});
}

auto CodeGenModule::EntryAddress(const std::optional<lir::TableBody>& body)
    -> llvm::Constant* {
  // A slot a class leaves abstract holds no body (LRM 8.21).
  if (!body.has_value()) {
    return llvm::ConstantPointerNull::get(types_.Ptr());
  }
  return AddressOf(lir::ReferentOf(*body));
}

void CodeGenModule::EmitTables(
    const lir::Class& cls, const Declared& declared) {
  auto* ptr_ty = types_.Ptr();
  const auto table = [&](const std::string& symbol,
                         std::vector<llvm::Constant*> entries) {
    DefineConstant(
        symbol,
        llvm::ConstantArray::get(
            llvm::ArrayType::get(ptr_ty, entries.size()), entries),
        LinkageOf(cls.linkage), llvm::Align(alignof(void*)));
  };
  // A table holds the bodies of what the class's lineage introduced in the
  // order the class states them, which lists each class's behaviors after
  // those of the class it extends, so a behavior lies where it does in its
  // introducer's table.
  std::vector<llvm::Constant*> own;
  own.reserve(cls.dispatch.size());
  for (const lir::DispatchedBehavior& dispatched : cls.dispatch) {
    own.push_back(EntryAddress(dispatched.answered_by));
  }
  table(lir::DispatchTableSymbol(declared.definition), std::move(own));
  for (const lir::InterfaceTable& implemented : cls.interface_tables) {
    std::vector<llvm::Constant*> entries;
    entries.reserve(implemented.answered_by.size());
    for (const std::optional<lir::TableBody>& body : implemented.answered_by) {
      entries.push_back(EntryAddress(body));
    }
    table(
        lir::InterfaceTableSymbol(
            declared.definition,
            *lir::DefinitionSymbol(*unit_, implemented.of)),
        std::move(entries));
  }
}

auto CodeGenModule::DispatchSlotOf(const lir::StatedDispatchRef& behavior)
    -> std::uint64_t {
  const Declared introducer = DeclarationOf(behavior.introduced_by);
  const auto found = std::ranges::find_if(
      introducer.dispatch, [&](const lir::DispatchedBehavior& dispatched) {
        return dispatched.behavior == behavior;
      });
  if (found == introducer.dispatch.end()) {
    throw InternalError(
        "llvm codegen: a dispatch names a behavior its introducer does not "
        "carry -- please report this as a bug");
  }
  return static_cast<std::uint64_t>(
      std::distance(introducer.dispatch.begin(), found));
}

auto CodeGenModule::DefineConstant(
    const std::string& symbol, llvm::Constant* value,
    llvm::GlobalValue::LinkageTypes linkage, llvm::Align align)
    -> llvm::GlobalVariable* {
  llvm::GlobalVariable* declared = module_->getNamedGlobal(symbol);
  if (declared != nullptr && declared->hasInitializer()) {
    throw InternalError(
        std::format(
            "llvm codegen: '{}' is defined twice -- please report this as a "
            "bug",
            symbol));
  }
  // What named it before it was defined -- a body, or the constant itself --
  // holds a declaration, which an address of any type stands for. The
  // declaration gives its name up to the definition and each reference then
  // names the definition instead, as clang replaces a global whose type it
  // learns late.
  if (declared != nullptr) {
    declared->setName("");
  }
  auto* defined = llvm::cast<llvm::GlobalVariable>(
      module_->getOrInsertGlobal(symbol, value->getType()));
  defined->setConstant(true);
  defined->setInitializer(value);
  defined->setLinkage(linkage);
  defined->setAlignment(align);
  // A definition several modules each state alike lies in a section of its own
  // name, as clang places one, so the linker keeps one section and drops the
  // others whole rather than keeping each module's copy unreferenced.
  if (linkage == llvm::GlobalValue::LinkOnceODRLinkage) {
    defined->setComdat(module_->getOrInsertComdat(symbol));
  }
  if (declared != nullptr) {
    declared->replaceAllUsesWith(defined);
    declared->eraseFromParent();
  }
  return defined;
}

auto CodeGenModule::EmitClosureVTable(lir::ClosureId id) -> diag::Result<void> {
  using runtime::ClosureCommonEntries;
  const lir::Closure& closure = unit_->closures.Get(id);
  const std::string symbol = lir::VTableSymbol(*unit_, id);

  // A body taking its closure over is started where it is made rather than
  // called, so its vtable is the common entries alone. Any other is called
  // through the vtable at the one signature it has; every call is a code
  // address wherever it lies, so the vtable at one signature lays out every
  // other.
  const lir::Function& invoke = unit_->functions.Get(closure.invoke);
  const auto takes_closure_over = [&] {
    const auto* receiver =
        unit_->types.Get(invoke.locals.Get(invoke.Arg(0)).type)
            .As<lir::PointerType>();
    if (receiver == nullptr) {
      return false;
    }
    switch (receiver->ownership) {
      case lir::PointerOwnership::kUnique:
        return true;
      case lir::PointerOwnership::kShared:
      case lir::PointerOwnership::kBorrowed:
        return false;
    }
    throw InternalError("llvm codegen: unknown PointerOwnership");
  }();
  using CalledVTable = runtime::ClosureVTable<support::EffectSignature>;
  const std::size_t size =
      takes_closure_over ? sizeof(ClosureCommonEntries) : sizeof(CalledVTable);
  ConstantRecord out(*context_, size);
  // What ends a value of the closure is the function the unit states for it,
  // and none where its captures have nothing to end.
  const lir::TypeId closure_type =
      unit_->types.Intern(lir::Type{lir::ClosureType{.closure_id = id}});
  if (lir::NeedsEnd(*unit_, closure_type)) {
    out.Place(
        offsetof(ClosureCommonEntries, end),
        UnitFunction(
            lir::StepFunctionOf(
                *unit_, closure_type, support::ValueStep::kEnd)));
  }
  if (!takes_closure_over) {
    out.Place(offsetof(CalledVTable, call), UnitFunction(closure.invoke));
  }
  // The vtable is named wherever the invoke is, and nowhere else.
  DefineConstant(
      symbol, std::move(out).Build(),
      LinkageOf(unit_->functions.Declaration(closure.invoke).linkage),
      llvm::Align(alignof(CalledVTable)));
  return {};
}

auto CodeGenModule::DomainOf(lir::TypeId type) const
    -> diag::Result<support::ValueDomain> {
  return RealizedDomainOf(*unit_, type);
}

auto CodeGenModule::DefineSharedStorage(const lir::StaticStorage& storage)
    -> diag::Result<void> {
  auto described = VariableStorageOf(storage.type);
  if (!described) {
    return std::unexpected(std::move(described.error()));
  }
  // The unit that declares the storage defines the symbol as the storage
  // itself, sized as the library states it; every other unit reaches the same
  // symbol as a declaration.
  const support::ObjectLayout layout = MemberLayout(storage.type, *described);
  auto* type = llvm::ArrayType::get(
      llvm::Type::getInt8Ty(*context_), layout.layout.size);
  auto* defined = llvm::cast<llvm::GlobalVariable>(
      module_->getOrInsertGlobal(storage.symbol, type));
  defined->setInitializer(llvm::ConstantAggregateZero::get(type));
  defined->setAlignment(llvm::Align(layout.layout.align));
  return {};
}

// The storage is built before the program starts and is never ended, as a Rust
// `static` is never dropped. It lives as long as the simulation
// (LRM 6.21, 8.9), and the process can end on a thread other than the one
// running the design -- foreign code calling C's `exit` -- while that thread
// still reads it.
auto CodeGenModule::StateSharedStorage(
    llvm::IRBuilderBase& builder, const lir::StaticStorage& storage)
    -> diag::Result<void> {
  auto described = VariableStorageOf(storage.type);
  if (!described) {
    return std::unexpected(std::move(described.error()));
  }
  return BuildMemberStorage(
      builder, storage.type, *described, GlobalNamed(storage.symbol));
}

auto CodeGenModule::LibraryData(std::string_view symbol) -> llvm::Constant* {
  return GlobalNamed(std::string(symbol));
}

auto CodeGenModule::GlobalNamed(const std::string& symbol)
    -> llvm::GlobalVariable* {
  return llvm::cast<llvm::GlobalVariable>(
      module_->getOrInsertGlobal(symbol, llvm::Type::getInt8Ty(*context_)));
}

auto CodeGenModule::DefinitionOf(lir::TypeId type) -> llvm::Constant* {
  const std::optional<std::string> symbol = lir::DefinitionSymbol(*unit_, type);
  if (!symbol.has_value()) {
    throw InternalError(
        std::format(
            "llvm codegen: the definition of type '{}' is named, which no "
            "declaration states",
            unit_->types.Get(type).KindName()));
  }
  return GlobalNamed(*symbol);
}

auto CodeGenModule::IsZeroConstant(lir::ConstantId constant) -> bool {
  const lir::ConstantDecl& decl = unit_->constants.Get(constant);
  return ValueData(decl.type, decl.value)->isNullValue();
}

auto CodeGenModule::GetAddrOfConstant(lir::ConstantId constant)
    -> llvm::GlobalVariable* {
  if (const auto found = constants_.find(constant); found != constants_.end()) {
    return found->second;
  }
  // Data of this artifact alone, which nothing outside it names, so it is
  // private, as clang defines an unnamed constant.
  const lir::ConstantDecl& decl = unit_->constants.Get(constant);
  llvm::Constant* const value = ValueData(decl.type, decl.value);
  auto* defined = new llvm::GlobalVariable(
      *module_, value->getType(), true, llvm::GlobalValue::PrivateLinkage,
      value, std::format("constant.{}", constant.value));
  defined->setAlignment(llvm::Align(types_.LayoutOf(decl.type).layout.align));
  constants_.emplace(constant, defined);
  return defined;
}

// Nothing reads where the data lies but the copy out of it, so its address is
// no one's to compare, and the optimizer may fold equal ones into one.
auto CodeGenModule::CreateUnnamedGlobalFrom(
    lir::TypeId type, const lir::Constant& value) -> llvm::GlobalVariable* {
  llvm::Constant* const data = ValueData(type, value);
  auto* defined = new llvm::GlobalVariable(
      *module_, data->getType(), true, llvm::GlobalValue::PrivateLinkage, data,
      "aggregate.data");
  defined->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global);
  defined->setAlignment(llvm::Align(types_.LayoutOf(type).layout.align));
  return defined;
}

}  // namespace lyra::backend::llvm_backend
