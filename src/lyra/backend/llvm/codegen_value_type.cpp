#include "lyra/backend/llvm/codegen_value_type.hpp"

#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <llvm/ADT/ArrayRef.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/GlobalValue.h>
#include <llvm/IR/GlobalVariable.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/Support/Alignment.h>
#include <llvm/Support/Casting.h>

#include "lyra/backend/llvm/codegen_module.hpp"
#include "lyra/backend/llvm/codegen_types.hpp"
#include "lyra/backend/llvm/constant_record.hpp"
#include "lyra/backend/llvm/integral_planes.hpp"
#include "lyra/backend/llvm/machine_signature.hpp"
#include "lyra/backend/llvm/runtime_entry.hpp"
#include "lyra/backend/llvm/witness_tables.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/record_id.hpp"
#include "lyra/lir/symbol_name.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lir/value_step.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/machine_signature.hpp"
#include "lyra/support/runtime_object.hpp"
#include "lyra/support/value_domain.hpp"
#include "lyra/support/value_operation.hpp"
#include "lyra/support/value_step.hpp"
#include "lyra/value/array_type_bodies.hpp"
#include "lyra/value/associative_array_type.hpp"
#include "lyra/value/dynamic_array_type.hpp"
#include "lyra/value/element_type.hpp"
#include "lyra/value/fixed_array_type.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/queue_type.hpp"
#include "lyra/value/scalar.hpp"
#include "lyra/value/tuple_type.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/value_type_kind.hpp"

namespace lyra::backend::llvm_backend {

namespace {

using support::ValueDomain;

// At the start of `out`, the numbers every type states, where the library's
// declaration of a type lays them out: its table, the size and alignment of a
// value of it, and which record the type opens.
void PlaceValueType(
    ConstantRecord& out, llvm::Constant* witnesses,
    const support::ObjectLayout& storage, value::ValueTypeKind kind) {
  using value::ValueType;
  out.Place(ValueType::WitnessesStatedAt(), witnesses);
  out.PlaceInteger(ValueType::SizeStatedAt(), storage.layout.size);
  out.PlaceInteger(ValueType::AlignStatedAt(), storage.layout.align);
  out.PlaceInteger(ValueType::KindStatedAt(), std::to_underlying(kind));
}

}  // namespace

CodeGenValueTypes::CodeGenValueTypes(
    CodeGenModule& module, CodeGenTypes& types,
    const lir::CompilationUnit& unit)
    : owner_(&module), types_(&types), unit_(&unit) {
}

auto CodeGenValueTypes::KeyOf(lir::TypeId type) -> const std::string& {
  if (const auto found = keys_.find(type); found != keys_.end()) {
    return found->second;
  }
  return keys_.emplace(type, lir::SymbolPartOf(*unit_, type).encoded)
      .first->second;
}

auto CodeGenValueTypes::DeclareBody(
    lir::TypeId type, std::string_view witness,
    const support::MachineSignature& stands_in_for) -> llvm::Function* {
  llvm::LLVMContext& context = owner_->Module().getContext();
  std::vector<llvm::Type*> params{types_->Ptr()};
  params.reserve(1 + stands_in_for.Takes().size());
  for (const support::MachineKind taken : stands_in_for.Takes()) {
    params.push_back(ToLlvmType(context, taken));
  }
  llvm::Function* body = llvm::Function::Create(
      llvm::FunctionType::get(
          ToLlvmType(context, stands_in_for.Returns()), params, false),
      llvm::GlobalValue::InternalLinkage,
      std::format("lyra.type{}.type.{}", KeyOf(type), witness),
      owner_->Module());
  AddAttributes(body, UnsignedExtensions(body->getFunctionType()));
  return body;
}

auto CodeGenValueTypes::Body(
    lir::TypeId type, std::string_view witness,
    const support::MachineSignature& stands_in_for, llvm::Function* filling)
    -> llvm::Constant* {
  llvm::Module& module = owner_->Module();
  if (filling == nullptr) {
    return llvm::cast<llvm::Constant>(
        owner_
            ->CreateRuntimeFunction(
                llvm::FunctionType::get(types_->Void(), false),
                kTypeLacksOperationSymbol)
            .getCallee());
  }
  // A body is entered with the type it belongs to ahead of the values it is
  // asked about, which it has no use for: everything the type is lies in the
  // function it hands them to.
  llvm::Function* body = DeclareBody(type, witness, stands_in_for);
  llvm::IRBuilder<> b(llvm::BasicBlock::Create(module.getContext(), "", body));
  std::vector<llvm::Value*> args;
  args.reserve(stands_in_for.Takes().size());
  for (std::size_t i = 1; i < body->arg_size(); ++i) {
    args.push_back(body->getArg(static_cast<unsigned>(i)));
  }
  llvm::Value* answered = b.CreateCall(filling, args);
  // A function answering in storage it was handed answers with that storage
  // too, which the witness it fills does not.
  switch (stands_in_for.Returns()) {
    case support::MachineKind::kVoid:
      b.CreateRetVoid();
      break;
    case support::MachineKind::kAddress:
    case support::MachineKind::kTruth:
    case support::MachineKind::kInt8:
    case support::MachineKind::kInt32:
    case support::MachineKind::kInt64:
    case support::MachineKind::kFloat:
    case support::MachineKind::kDouble:
      b.CreateRet(answered);
      break;
  }
  return body;
}

// A thunk being built. The library asks a type for an operation
// through one signature for every type, and the function the design compiled
// for that operation takes or answers one integral value at its own type. The
// thunk stands between the two, and this is what building one needs.
struct CodeGenValueTypes::ThunkBody {
  // The thunk itself.
  llvm::Function* function;
  // The thunk's arguments after the first, which is the type.
  std::vector<llvm::Value*> args;
  // Storage for the one integral value that crosses at the design's type.
  llvm::Value* storage;
  // That value's type, and the same as the value library is told it.
  lir::TypeId value_type;
  value::IntegralShape shape;
};

auto CodeGenValueTypes::OpenThunkBody(
    lir::TypeId type, std::string_view witness,
    const support::MachineSignature& stands_in_for, lir::TypeId stated)
    -> ThunkBody {
  const std::optional<value::IntegralShape> shape =
      types_->IntegralShapeOf(stated);
  if (!shape.has_value()) {
    throw InternalError(
        "llvm codegen: a type's own operation takes or answers no integral "
        "value where its type's table states one -- please report this as a "
        "bug");
  }
  llvm::Function* body = DeclareBody(type, witness, stands_in_for);
  llvm::IRBuilder<> b(
      llvm::BasicBlock::Create(owner_->Module().getContext(), "", body));
  // The value is a comparison's one-bit answer or a count's control bits,
  // which a design does not make wide.
  const support::ObjectLayout layout = types_->LayoutOf(stated);
  llvm::AllocaInst* const storage =
      b.CreateAlloca(llvm::ArrayType::get(b.getInt8Ty(), layout.layout.size));
  storage->setAlignment(llvm::Align(layout.layout.align));
  std::vector<llvm::Value*> args;
  args.reserve(stands_in_for.Takes().size());
  for (std::size_t i = 1; i < body->arg_size(); ++i) {
    args.push_back(body->getArg(static_cast<unsigned>(i)));
  }
  return ThunkBody{
      .function = body,
      .args = std::move(args),
      .storage = storage,
      .value_type = stated,
      .shape = *shape};
}

// The type of the value a type's own function takes its parameter `index` as
// a reference to, which is how it takes every value it is asked about.
auto CodeGenValueTypes::ParamReferent(
    lir::FunctionId method, std::size_t index) const -> lir::TypeId {
  const lir::Function& fn = unit_->functions.Get(method);
  return unit_->types.Get(fn.locals.Get(fn.Arg(index)).type)
      .Get<lir::PointerType>()
      .pointee;
}

// The function answers a comparison as a value of the one-bit type its own
// code states, laid out in storage it is handed last, and the body answers the
// scalar that value holds.
auto CodeGenValueTypes::ScalarAnswerBody(
    lir::TypeId type, std::string_view witness,
    const support::MachineSignature& stands_in_for, lir::FunctionId method,
    ComparisonAnswered answered) -> llvm::Constant* {
  const ThunkBody thunk = OpenThunkBody(
      type, witness, stands_in_for, unit_->functions.Get(method).result_type);
  llvm::IRBuilder<> b(&thunk.function->getEntryBlock());
  std::vector<llvm::Value*> args = thunk.args;
  args.push_back(thunk.storage);
  b.CreateCall(owner_->UnitFunctionByAddress(method), args);
  llvm::Value* const scalar =
      LoadComparisonAnswer(b, thunk.storage, thunk.shape);
  switch (answered) {
    case ComparisonAnswered::kAsItsScalar:
      b.CreateRet(scalar);
      break;
    case ComparisonAnswered::kAsWhetherItHolds:
      b.CreateRet(b.CreateICmpEQ(
          scalar, b.getInt8(std::to_underlying(value::FourStateBit::kOne))));
      break;
  }
  return thunk.function;
}

// A type's own function answers its stream as a value of the type its
// code states, and reads one as such a value, while the type is handed a
// stream to write into or read out of. The library stands between: it is
// handed the function, holds the value for it, and writes it into the stream
// or reads it out first, so the body here holds nothing.
auto CodeGenValueTypes::StreamWriteBody(
    lir::TypeId type, std::string_view witness,
    const support::MachineSignature& stands_in_for, lir::FunctionId method)
    -> llvm::Constant* {
  llvm::Function* const body = DeclareBody(type, witness, stands_in_for);
  llvm::IRBuilder<> b(
      llvm::BasicBlock::Create(owner_->Module().getContext(), "", body));
  const value::IntegralShape stream =
      types_->RequiredIntegralShapeOf(unit_->functions.Get(method).result_type);
  llvm::Type* const answers = b.getInt64Ty();
  b.CreateRet(ForwardToEntry(
      b, RuntimeOp::kStreamWrite, answers,
      {owner_->UnitFunctionByAddress(method), body->getArg(1),
       b.getInt64(stream.width), b.getInt1(stream.IsFourState()),
       body->getArg(2), body->getArg(3)}));
  return body;
}

// A value's positions as a net asks them: the type's function answers them as
// an integral value, which the library holds while the function makes it and
// writes into the view the net hands. The function can fail at nothing, so it
// is handed no place to report at.
auto CodeGenValueTypes::PositionsWriteBody(
    lir::TypeId type, std::string_view witness,
    const support::MachineSignature& stands_in_for, lir::FunctionId method)
    -> llvm::Constant* {
  llvm::Function* const body = DeclareBody(type, witness, stands_in_for);
  llvm::IRBuilder<> b(
      llvm::BasicBlock::Create(owner_->Module().getContext(), "", body));
  const value::IntegralShape positions =
      types_->RequiredIntegralShapeOf(unit_->functions.Get(method).result_type);
  ForwardToEntry(
      b, RuntimeOp::kPositionsWrite, b.getVoidTy(),
      {owner_->UnitFunctionByAddress(method), body->getArg(1),
       b.getInt64(positions.width), b.getInt1(positions.IsFourState()),
       body->getArg(2)});
  b.CreateRetVoid();
  return body;
}

auto CodeGenValueTypes::StreamReadBody(
    lir::TypeId type, std::string_view witness,
    const support::MachineSignature& stands_in_for, lir::FunctionId method)
    -> llvm::Constant* {
  llvm::Function* const body = DeclareBody(type, witness, stands_in_for);
  llvm::IRBuilder<> b(
      llvm::BasicBlock::Create(owner_->Module().getContext(), "", body));
  const value::IntegralShape stream =
      types_->RequiredIntegralShapeOf(ParamReferent(method, 0));
  llvm::Type* const answers = b.getInt64Ty();
  b.CreateRet(ForwardToEntry(
      b, RuntimeOp::kStreamBuild, answers,
      {owner_->UnitFunctionByAddress(method), body->getArg(1), body->getArg(2),
       b.getInt64(stream.width), b.getInt1(stream.IsFourState()),
       body->getArg(4)}));
  return body;
}

auto CodeGenValueTypes::RunWriteBody(
    lir::TypeId type, std::string_view witness,
    const support::MachineSignature& stands_in_for, lir::FunctionId method)
    -> llvm::Constant* {
  llvm::Function* const body = DeclareBody(type, witness, stands_in_for);
  llvm::IRBuilder<> b(
      llvm::BasicBlock::Create(owner_->Module().getContext(), "", body));
  llvm::Type* const answers = b.getInt64Ty();
  b.CreateRet(ForwardToEntry(
      b, RuntimeOp::kRunWrite, answers,
      {owner_->UnitFunctionByAddress(method), body->getArg(1), body->getArg(2),
       body->getArg(3)}));
  return body;
}

auto CodeGenValueTypes::RunBuildBody(
    lir::TypeId type, std::string_view witness,
    const support::MachineSignature& stands_in_for, lir::FunctionId method)
    -> llvm::Constant* {
  llvm::Function* const body = DeclareBody(type, witness, stands_in_for);
  llvm::IRBuilder<> b(
      llvm::BasicBlock::Create(owner_->Module().getContext(), "", body));
  llvm::Type* const answers = b.getInt64Ty();
  b.CreateRet(ForwardToEntry(
      b, RuntimeOp::kRunBuild, answers,
      {owner_->UnitFunctionByAddress(method), body->getArg(1), body->getArg(2),
       body->getArg(3), body->getArg(4)}));
  return body;
}

auto CodeGenValueTypes::ForwardToEntry(
    llvm::IRBuilderBase& b, RuntimeOp op, llvm::Type* answers,
    llvm::ArrayRef<llvm::Value*> args) -> llvm::Value* {
  std::vector<llvm::Type*> takes;
  takes.reserve(args.size());
  for (llvm::Value* const arg : args) {
    takes.push_back(arg->getType());
  }
  return b.CreateCall(
      owner_->CreateRuntimeFunction(
          llvm::FunctionType::get(answers, takes, false), RuntimeSymbol(op)),
      args);
}

// The function takes what the witness does and, ahead of the storage of its
// answer, where its caller wrote it, which is no location: a table's function
// is reached under the one the operation asking it bound.
auto CodeGenValueTypes::NoLocationBody(
    lir::TypeId type, std::string_view witness,
    const support::MachineSignature& stands_in_for, lir::FunctionId method)
    -> llvm::Constant* {
  llvm::Function* const body = DeclareBody(type, witness, stands_in_for);
  llvm::IRBuilder<> b(
      llvm::BasicBlock::Create(owner_->Module().getContext(), "", body));
  std::vector<llvm::Value*> args;
  args.reserve(body->arg_size());
  for (std::size_t i = 1; i + 1 < body->arg_size(); ++i) {
    args.push_back(body->getArg(static_cast<unsigned>(i)));
  }
  args.push_back(llvm::ConstantPointerNull::get(types_->Ptr()));
  args.push_back(body->getArg(static_cast<unsigned>(body->arg_size() - 1)));
  b.CreateCall(owner_->UnitFunctionByAddress(method), args);
  b.CreateRetVoid();
  return body;
}

auto CodeGenValueTypes::OwnOperationOf(
    lir::TypeId type, support::ValueOperation operation) const
    -> std::optional<lir::FunctionId> {
  if (const lir::RecordId* record = lir::RecordOf(unit_->types.Get(type))) {
    for (const lir::RecordMethod& method :
         unit_->records.Get(*record).methods) {
      if (method.answers == operation) {
        return method.function;
      }
    }
    return std::nullopt;
  }
  const auto stated = unit_->type_operations.find(
      lir::TypeOperation{.type = type, .answers = operation});
  if (stated == unit_->type_operations.end()) {
    throw InternalError(
        std::format(
            "llvm codegen: a record of type {} of unit '{}' is made with the "
            "operation \"{}\", which nothing asked for before emission -- "
            "please report this as a bug",
            lir::SymbolPartOf(*unit_, type).encoded, unit_->name,
            support::ValueOperationName(operation)));
  }
  return stated->second;
}

auto CodeGenValueTypes::WitnessFromOperation(
    lir::TypeId type, const Witness& witness, const OwnOperationWitness& own)
    -> llvm::Constant* {
  const std::optional<lir::FunctionId> method =
      OwnOperationOf(type, own.answers);
  if (!method.has_value()) {
    return Body(type, witness.name, witness.stands_in_for, nullptr);
  }
  const support::MachineSignature& signature = witness.stands_in_for;
  return std::visit(
      Overloaded{
          // A function of the type's own that can report takes where its
          // caller wrote it, which a table's function is not handed: it is
          // handed no location, so the one bound where the table was reached
          // stands.
          [&](TakenAsStated) -> llvm::Constant* {
            if (support::TakesCallerLocation(own.answers)) {
              return NoLocationBody(type, witness.name, signature, *method);
            }
            return Body(
                type, witness.name, signature,
                owner_->UnitFunctionByAddress(*method));
          },
          [&](AnswerScalar) -> llvm::Constant* {
            return ScalarAnswerBody(
                type, witness.name, signature, *method,
                ComparisonAnswered::kAsItsScalar);
          },
          [&](AnswerWhetherItHolds) -> llvm::Constant* {
            return ScalarAnswerBody(
                type, witness.name, signature, *method,
                ComparisonAnswered::kAsWhetherItHolds);
          },
          [&](AnswerIntoStream) -> llvm::Constant* {
            return StreamWriteBody(type, witness.name, signature, *method);
          },
          [&](AnswerIntoView) -> llvm::Constant* {
            return PositionsWriteBody(type, witness.name, signature, *method);
          },
          [&](StreamOutOfValue) -> llvm::Constant* {
            return StreamReadBody(type, witness.name, signature, *method);
          },
          [&](RunIntoStream) -> llvm::Constant* {
            return RunWriteBody(type, witness.name, signature, *method);
          },
          [&](StreamOutOfRun) -> llvm::Constant* {
            return RunBuildBody(type, witness.name, signature, *method);
          }},
      own.crossing);
}

auto CodeGenValueTypes::OwnBodyWitness(
    lir::TypeId type, support::ValueOperation answers, std::string_view witness,
    const support::MachineSignature& signature) -> llvm::Constant* {
  const std::optional<lir::FunctionId> method = OwnOperationOf(type, answers);
  if (!method.has_value()) {
    throw InternalError(
        std::format(
            "llvm codegen: a run-time-sized array's type record is made with "
            "no body for \"{}\" -- please report this as a bug",
            witness));
  }
  // A body that can report takes where its caller wrote it, which the record's
  // function is not handed: the location bound where the record was reached
  // stands.
  if (support::TakesCallerLocation(answers)) {
    return NoLocationBody(type, witness, signature, *method);
  }
  return Body(type, witness, signature, owner_->UnitFunctionByAddress(*method));
}

auto CodeGenValueTypes::FillWitness(lir::TypeId type, const Witness& witness)
    -> llvm::Constant* {
  return std::visit(
      Overloaded{
          [&](support::ValueStep step) -> llvm::Constant* {
            return Body(
                type, witness.name, witness.stands_in_for,
                owner_->UnitFunctionByAddress(
                    lir::StepFunctionOf(*unit_, type, step)));
          },
          [&](const OwnOperationWitness& own) -> llvm::Constant* {
            return WitnessFromOperation(type, witness, own);
          },
          [&](const EitherStreamForm& either) -> llvm::Constant* {
            return WitnessFromOperation(
                type, witness,
                OwnOperationOf(type, either.run.answers).has_value()
                    ? either.run
                    : either.fixed);
          }},
      witness.filled_by);
}

auto CodeGenValueTypes::GetAddrOfOperationFunctions(lir::TypeId type)
    -> llvm::GlobalVariable* {
  const std::string& key = KeyOf(type);
  if (const auto found = operation_functions_of_.find(key);
      found != operation_functions_of_.end()) {
    return found->second;
  }
  ConstantRecord function_record(
      owner_->Context(), sizeof(value::OperationFunctions));
  for (const Witness& witness : OperationWitnesses()) {
    function_record.Place(witness.offset, FillWitness(type, witness));
  }
  llvm::GlobalVariable* const functions = owner_->DefineConstant(
      std::format("lyra.type{}.operation_functions", key),
      std::move(function_record).Build(), llvm::GlobalValue::InternalLinkage,
      llvm::Align(alignof(value::OperationFunctions)));
  operation_functions_of_.emplace(key, functions);
  return functions;
}

namespace {

// Which record the library reads a value of `stated` through, among those an
// array opens; every other type opens none of these.
auto ValueTypeKindOf(const lir::Type& stated) -> value::ValueTypeKind {
  if (stated.Is<lir::ArrayType>()) {
    return value::ValueTypeKind::kFixedArray;
  }
  if (const auto* library = stated.As<lir::LibraryType>()) {
    if (library->decl == support::LibraryDecl::kDynamicArray) {
      return value::ValueTypeKind::kDynamicArray;
    }
    if (library->decl == support::LibraryDecl::kQueue) {
      return value::ValueTypeKind::kQueue;
    }
    if (library->decl == support::LibraryDecl::kAssociativeArray) {
      return value::ValueTypeKind::kAssociativeArray;
    }
  }
  return value::ValueTypeKind::kOther;
}

}  // namespace

auto CodeGenValueTypes::GetAddrOfLaidOutType(lir::TypeId type)
    -> llvm::GlobalVariable* {
  const std::string& key = KeyOf(type);
  if (const auto found = types_of_.find(key); found != types_of_.end()) {
    return found->second;
  }
  llvm::Module& module = owner_->Module();
  llvm::LLVMContext& ctx = module.getContext();
  auto* ptr = types_->Ptr();
  const lir::Type& stated = unit_->types.Get(type);
  const auto global = [&](std::string name, llvm::Type* of) {
    auto* made =
        llvm::cast<llvm::GlobalVariable>(module.getOrInsertGlobal(name, of));
    made->setLinkage(llvm::GlobalValue::InternalLinkage);
    made->setConstant(true);
    return made;
  };
  // Named before it is filled, so that a body emitted while filling it that
  // names this type again names the one being filled; the definition then
  // takes the name and every use, as clang replaces a global it declared
  // before it knew the type of its definition.
  llvm::GlobalVariable* constant =
      global(std::format("lyra.type{}", key), llvm::Type::getInt8Ty(ctx));
  types_of_.emplace(key, constant);

  // A struct or a union another unit declares is that unit's to state; this
  // one refers to it and fills nothing.
  const std::optional<llvm::GlobalValue::LinkageTypes> linkage =
      LinkageOfItsOperations(type);
  if (!linkage.has_value()) {
    constant->setLinkage(llvm::GlobalValue::ExternalLinkage);
    return constant;
  }
  constant->setLinkage(*linkage);
  // The table, each witness where the library's declaration of it lays it
  // out, and the library's answers for every type of a kind. The part a path's
  // step names is read off the type it is handed: an array's element by
  // position, a tuple's component by index. An associative array states none,
  // its entries named by an index and not a position; nor does a tagged union,
  // whose member holds a value only under its tag. Only an array may hold other
  // than what it is assigned (LRM 7.10.5), so only an array answers about it.
  ConstantRecord witnesses(ctx, sizeof(value::ValueWitnessTable));
  for (const Witness& witness : ValueWitnesses()) {
    witnesses.Place(witness.offset, FillWitness(type, witness));
  }
  const FieldsShape fields = types_->FieldsOf(type);
  llvm::Constant* steps = llvm::ConstantPointerNull::get(ptr);
  llvm::Constant* assignment = llvm::ConstantPointerNull::get(ptr);
  switch (ValueTypeKindOf(stated)) {
    case value::ValueTypeKind::kFixedArray:
      steps = owner_->LibraryData(kFixedArrayStepWitnessTableSymbol);
      assignment = owner_->LibraryData(kFixedArrayAssignmentWitnessTableSymbol);
      break;
    case value::ValueTypeKind::kDynamicArray:
      steps = owner_->LibraryData(kDynamicArrayStepWitnessTableSymbol);
      assignment =
          owner_->LibraryData(kDynamicArrayAssignmentWitnessTableSymbol);
      break;
    case value::ValueTypeKind::kQueue:
      steps = owner_->LibraryData(kQueueStepWitnessTableSymbol);
      assignment = owner_->LibraryData(kQueueAssignmentWitnessTableSymbol);
      break;
    case value::ValueTypeKind::kAssociativeArray:
      assignment =
          owner_->LibraryData(kAssociativeArrayAssignmentWitnessTableSymbol);
      break;
    // A tuple's record is the one a product laid out by its own type opens.
    case value::ValueTypeKind::kOther:
      if (std::holds_alternative<const ProductLayout*>(fields)) {
        steps = owner_->LibraryData(kTupleStepWitnessTableSymbol);
      }
      break;
    case value::ValueTypeKind::kIntegral:
      break;
  }
  witnesses.Place(OffsetInTable(&value::ValueWitnessTable::steps), steps);
  witnesses.Place(
      OffsetInTable(&value::ValueWitnessTable::assignment), assignment);
  llvm::Constant* const table_data = std::move(witnesses).Build();
  llvm::GlobalVariable* const table =
      global(std::format("lyra.type{}.witnesses", key), table_data->getType());
  table->setInitializer(table_data);
  table->setAlignment(llvm::Align(alignof(value::ValueWitnessTable)));

  // A container is the record its core keeps its elements in; a dynamic
  // array's type and a queue's also state their element's type and the type's
  // own bodies finding where a write through a position lands and making a
  // value a count long, which the library's steps within a write and
  // randomization's resize call.
  const auto* library = stated.As<lir::LibraryType>();
  switch (ValueTypeKindOf(stated)) {
    case value::ValueTypeKind::kDynamicArray: {
      const TypeConstantReferences container = ReferencesOf(*unit_, type);
      auto element = GetAddrOfElementType(*container.element_type);
      if (!element) {
        throw InternalError(
            "llvm codegen: a dynamic array's element is no value the runtime "
            "realizes");
      }
      ConstantRecord out(ctx, sizeof(value::DynamicArrayType));
      PlaceValueType(
          out, table, *support::ObjectStorageOf(library->decl),
          value::ValueTypeKind::kDynamicArray);
      out.Place(value::DynamicArrayType::ElementStatedAt(), *element);
      out.Place(
          value::DynamicArrayType::ElementPlaceStatedAt(),
          OwnBodyWitness(
              type, support::ElementAccessItem::kElementPlace, "element_place",
              WitnessSignatureOf<value::ElementPlaceFunction>::Get()));
      out.Place(
          value::DynamicArrayType::ResizedStatedAt(),
          OwnBodyWitness(
              type, support::ResizeItem::kResized, "resized",
              WitnessSignatureOf<value::ResizedFunction>::Get()));
      return Defined(
          key, constant, std::move(out).Build(),
          alignof(value::DynamicArrayType));
    }
    case value::ValueTypeKind::kQueue: {
      const TypeConstantReferences container = ReferencesOf(*unit_, type);
      auto element = GetAddrOfElementType(*container.element_type);
      if (!element) {
        throw InternalError(
            "llvm codegen: a queue's element is no value the runtime realizes");
      }
      ConstantRecord out(ctx, sizeof(value::QueueType));
      PlaceValueType(
          out, table, *support::ObjectStorageOf(library->decl),
          value::ValueTypeKind::kQueue);
      out.Place(value::QueueType::ElementStatedAt(), *element);
      out.Place(
          value::QueueType::ElementPlaceStatedAt(),
          OwnBodyWitness(
              type, support::ElementAccessItem::kElementPlace, "element_place",
              WitnessSignatureOf<value::ElementPlaceFunction>::Get()));
      out.Place(
          value::QueueType::ResizedStatedAt(),
          OwnBodyWitness(
              type, support::ResizeItem::kResized, "resized",
              WitnessSignatureOf<value::ResizedFunction>::Get()));
      return Defined(
          key, constant, std::move(out).Build(), alignof(value::QueueType));
    }
    // An associative array's type also states its index type, which what loads
    // a memory file into one builds its indices at (LRM 21.4.1), and has no
    // count to be made at.
    case value::ValueTypeKind::kAssociativeArray: {
      const TypeConstantReferences container = ReferencesOf(*unit_, type);
      auto element = GetAddrOfElementType(*container.element_type);
      auto index = GetAddrOfValueType(*stated.IndexType());
      if (!element || !index) {
        throw InternalError(
            "llvm codegen: an associative array's element or index is no "
            "value the runtime realizes");
      }
      ConstantRecord out(ctx, sizeof(value::AssociativeArrayType));
      PlaceValueType(
          out, table, *support::ObjectStorageOf(library->decl),
          value::ValueTypeKind::kAssociativeArray);
      out.Place(value::AssociativeArrayType::ElementStatedAt(), *element);
      out.Place(value::AssociativeArrayType::IndexStatedAt(), *index);
      out.Place(
          value::AssociativeArrayType::ElementPlaceStatedAt(),
          OwnBodyWitness(
              type, support::ElementAccessItem::kElementPlace, "element_place",
              WitnessSignatureOf<value::ElementPlaceFunction>::Get()));
      return Defined(
          key, constant, std::move(out).Build(),
          alignof(value::AssociativeArrayType));
    }
    case value::ValueTypeKind::kFixedArray:
    case value::ValueTypeKind::kIntegral:
    case value::ValueTypeKind::kOther:
      break;
  }
  using value::FixedArrayType;
  using value::TupleComponent;
  using value::TupleType;
  const TypeConstantReferences references = ReferencesOf(*unit_, type);
  return std::visit(
      Overloaded{
          [&](const TaggedUnionFields* overlay) -> llvm::GlobalVariable* {
            ConstantRecord out(ctx, sizeof(value::ValueType));
            PlaceValueType(
                out, table, overlay->storage, value::ValueTypeKind::kOther);
            return Defined(
                key, constant, std::move(out).Build(),
                alignof(value::ValueType));
          },
          [&](const ArrayLayout* laid) -> llvm::GlobalVariable* {
            auto element = GetAddrOfElementType(*references.element_type);
            if (!element) {
              throw InternalError(
                  "llvm codegen: an array's element is no value the runtime "
                  "realizes");
            }
            ConstantRecord out(ctx, sizeof(FixedArrayType));
            PlaceValueType(
                out, table, laid->storage, value::ValueTypeKind::kFixedArray);
            out.PlaceInteger(FixedArrayType::CountStatedAt(), laid->count);
            out.Place(FixedArrayType::ElementStatedAt(), *element);
            return Defined(
                key, constant, std::move(out).Build(), alignof(FixedArrayType));
          },
          [&](const ProductLayout* product) -> llvm::GlobalVariable* {
            // One component as its definition lays it out: where it lies, and
            // its type.
            const auto component = [&](std::uint64_t offset,
                                       llvm::Constant* of) {
              ConstantRecord record(ctx, sizeof(TupleComponent));
              record.PlaceInteger(
                  {.offset = offsetof(TupleComponent, offset),
                   .bytes = sizeof(TupleComponent::offset)},
                  offset);
              record.Place(offsetof(TupleComponent, type), of);
              return std::move(record).Build();
            };
            llvm::Type* const component_ty =
                component(0, llvm::ConstantPointerNull::get(ptr))->getType();
            std::vector<llvm::Constant*> components;
            components.reserve(references.components.size());
            for (std::size_t i = 0; i < references.components.size(); ++i) {
              auto component_type =
                  GetAddrOfValueType(references.components[i]);
              if (!component_type) {
                throw InternalError(
                    "llvm codegen: a tuple component is no value the runtime "
                    "realizes");
              }
              components.push_back(
                  component(product->offsets[i], *component_type));
            }
            llvm::Constant* const listed_data = llvm::ConstantArray::get(
                llvm::ArrayType::get(component_ty, components.size()),
                components);
            llvm::GlobalVariable* listed = global(
                std::format("lyra.type{}.components", key),
                listed_data->getType());
            listed->setInitializer(listed_data);
            listed->setAlignment(llvm::Align(alignof(TupleComponent)));
            ConstantRecord out(ctx, sizeof(TupleType));
            PlaceValueType(
                out, table, product->storage, value::ValueTypeKind::kOther);
            out.PlaceInteger(
                TupleType::CountStatedAt(), product->components.size());
            out.Place(TupleType::ComponentsStatedAt(), listed);
            return Defined(
                key, constant, std::move(out).Build(), alignof(TupleType));
          }},
      fields);
}

auto CodeGenValueTypes::LinkageOfItsOperations(lir::TypeId type) const
    -> std::optional<llvm::GlobalValue::LinkageTypes> {
  const lir::Type& stated = unit_->types.Get(type);
  if (const lir::RecordId* record = lir::RecordOf(stated)) {
    const lir::RecordDecl& declared = unit_->records.Get(*record);
    if (declared.defining_unit.has_value()) {
      return std::nullopt;
    }
    return LinkageOf(declared.linkage);
  }
  if (stated.Is<lir::ArrayType>()) {
    return llvm::GlobalValue::LinkOnceODRLinkage;
  }
  return llvm::GlobalValue::InternalLinkage;
}

auto CodeGenValueTypes::GetAddrOfNetWitnesses(lir::TypeId type)
    -> llvm::Constant* {
  const std::string& key = KeyOf(type);
  if (const auto found = net_witnesses_of_.find(key);
      found != net_witnesses_of_.end()) {
    return found->second;
  }
  llvm::Module& module = owner_->Module();
  const std::string name = std::format("lyra.type{}.net_witnesses", key);
  const std::optional<llvm::GlobalValue::LinkageTypes> linkage =
      LinkageOfItsOperations(type);
  if (!linkage.has_value()) {
    llvm::Constant* const elsewhere =
        module.getOrInsertGlobal(name, types_->Ptr());
    net_witnesses_of_.emplace(key, elsewhere);
    return elsewhere;
  }
  ConstantRecord witnesses(module.getContext(), sizeof(value::NetWitnessTable));
  for (const Witness& witness : NetWitnesses()) {
    witnesses.Place(witness.offset, FillWitness(type, witness));
  }
  llvm::GlobalVariable* const defined = owner_->DefineConstant(
      name, std::move(witnesses).Build(), *linkage,
      llvm::Align(alignof(value::NetWitnessTable)));
  net_witnesses_of_.emplace(key, defined);
  return defined;
}

auto CodeGenValueTypes::GetAddrOfTakePositions(lir::TypeId type)
    -> llvm::Constant* {
  const std::string& key = KeyOf(type);
  if (const auto found = take_positions_of_.find(key);
      found != take_positions_of_.end()) {
    return found->second;
  }
  const support::MachineSignature stands_in_for =
      WitnessSignatureOf<value::TakePositionsWitness>::Get();
  const std::optional<llvm::GlobalValue::LinkageTypes> linkage =
      LinkageOfItsOperations(type);
  if (!linkage.has_value()) {
    llvm::Function* const elsewhere =
        DeclareBody(type, "take_positions", stands_in_for);
    elsewhere->setLinkage(llvm::GlobalValue::ExternalLinkage);
    take_positions_of_.emplace(key, elsewhere);
    return elsewhere;
  }
  const std::optional<lir::FunctionId> method =
      OwnOperationOf(type, support::PositionsItem::kTakePositions);
  if (!method.has_value()) {
    throw InternalError(
        "llvm codegen: a takeover begins on a value whose type states no way "
        "to take some of its positions -- please report this as a bug");
  }
  llvm::Constant* const body = Body(
      type, "take_positions", stands_in_for,
      owner_->UnitFunctionByAddress(*method));
  llvm::cast<llvm::Function>(body)->setLinkage(*linkage);
  take_positions_of_.emplace(key, body);
  return body;
}

auto CodeGenValueTypes::GetAddrOfOperations(lir::TypeId type)
    -> diag::Result<llvm::Constant*> {
  const std::string& key = KeyOf(type);
  if (const auto found = operations_of_.find(key);
      found != operations_of_.end()) {
    return found->second;
  }
  llvm::Module& module = owner_->Module();
  const std::string name = std::format("lyra.type{}.operations", key);
  // The record, once its functions, the type and the element's operations are
  // known, under `linkage`.
  const auto define =
      [&](llvm::Constant* functions, llvm::Constant* of,
          llvm::Constant* element,
          llvm::GlobalValue::LinkageTypes linkage) -> llvm::Constant* {
    ConstantRecord out(module.getContext(), sizeof(value::ValueOperations));
    out.Place(offsetof(value::ValueOperations, functions), functions);
    out.Place(offsetof(value::ValueOperations, type), of);
    out.Place(offsetof(value::ValueOperations, element), element);
    llvm::GlobalVariable* const defined = owner_->DefineConstant(
        name, std::move(out).Build(), linkage,
        llvm::Align(alignof(value::ValueOperations)));
    operations_of_.emplace(key, defined);
    return defined;
  };
  llvm::Constant* const none = llvm::ConstantPointerNull::get(types_->Ptr());
  const lir::Type& stated = unit_->types.Get(type);
  if (lir::IsLaidOutByItsType(stated)) {
    const std::optional<llvm::GlobalValue::LinkageTypes> linkage =
        LinkageOfItsOperations(type);
    if (!linkage.has_value()) {
      llvm::Constant* const elsewhere =
          module.getOrInsertGlobal(name, types_->Ptr());
      operations_of_.emplace(key, elsewhere);
      return elsewhere;
    }
    llvm::GlobalVariable* const of = GetAddrOfLaidOutType(type);
    // An array names its element's operations, for what the library does with a
    // run of its elements.
    llvm::Constant* element = none;
    if (const std::optional<lir::TypeId> held = stated.ContainerElementType()) {
      auto of_element = GetAddrOfOperations(*held);
      if (!of_element) {
        return std::unexpected(std::move(of_element.error()));
      }
      element = *of_element;
    }
    return define(GetAddrOfOperationFunctions(type), of, element, *linkage);
  }
  if (types_->IntegralShapeOf(type).has_value()) {
    return define(
        owner_->LibraryData(kIntegralOperationFunctionsSymbol),
        GetAddrOfIntegralType(type), none,
        llvm::GlobalValue::LinkOnceODRLinkage);
  }
  auto domain = owner_->DomainOf(type);
  if (!domain) {
    return std::unexpected(std::move(domain.error()));
  }
  llvm::Constant* const library =
      owner_->LibraryData(ValueOperationsSymbol(*domain));
  operations_of_.emplace(key, library);
  return library;
}

auto CodeGenValueTypes::GetAddrOfIntegralType(lir::TypeId type)
    -> llvm::Constant* {
  const value::IntegralShape shape = types_->RequiredIntegralShapeOf(type);
  const std::string& key = KeyOf(type);
  if (const auto found = integral_types_.find(key);
      found != integral_types_.end()) {
    return found->second;
  }
  using value::IntegralShape;
  using value::IntegralValueType;
  const std::size_t shape_at = IntegralValueType::ShapeStatedAt();
  ConstantRecord out(owner_->Module().getContext(), sizeof(IntegralValueType));
  llvm::Constant* const witnesses =
      owner_->LibraryData(kIntegralValueWitnessTableSymbol);
  const support::ObjectLayout storage = types_->LayoutOf(type);
  PlaceValueType(out, witnesses, storage, value::ValueTypeKind::kIntegral);
  out.PlaceInteger(
      {.offset = shape_at + offsetof(IntegralShape, width),
       .bytes = sizeof(IntegralShape::width)},
      shape.width);
  out.PlaceInteger(
      {.offset = shape_at + offsetof(IntegralShape, signedness),
       .bytes = sizeof(IntegralShape::signedness)},
      std::to_underlying(shape.signedness));
  out.PlaceInteger(
      {.offset = shape_at + offsetof(IntegralShape, domain),
       .bytes = sizeof(IntegralShape::domain)},
      std::to_underlying(shape.domain));
  // An integral type is its shape wherever it is named, so every module naming
  // it states the same constant under the same name and the linker keeps one,
  // as it keeps one array type.
  llvm::GlobalVariable* const defined = owner_->DefineConstant(
      std::format("lyra.integral.{}", key), std::move(out).Build(),
      llvm::GlobalValue::LinkOnceODRLinkage,
      llvm::Align(alignof(IntegralValueType)));
  integral_types_.emplace(key, defined);
  return defined;
}

auto CodeGenValueTypes::Defined(
    const std::string& key, llvm::GlobalVariable* named,
    llvm::Constant* content, std::size_t align) -> llvm::GlobalVariable* {
  const llvm::GlobalValue::LinkageTypes linkage = named->getLinkage();
  llvm::GlobalVariable* const defined = owner_->DefineConstant(
      named->getName().str(), content, linkage, llvm::Align(align));
  types_of_.insert_or_assign(key, defined);
  return defined;
}

auto CodeGenValueTypes::EmitDeclared() -> void {
  for (const lir::RecordId id : unit_->records.Ids()) {
    // A record another unit defines is laid out by that unit.
    const lir::RecordDecl& declared = unit_->records.Get(id);
    if (declared.defining_unit.has_value()) continue;
    const lir::TypeId type =
        unit_->types.Intern(lir::Type{lir::RecordType{.declaration = id}});
    GetAddrOfLaidOutType(type);
    // Everything another unit hands the library of the record is stated here,
    // where the record states the operations it is made of. A net of a record
    // a net type resolves is built holding what it asks of the record's
    // positions, and only such a record states how they are written.
    if (OwnOperationOf(type, support::PositionsItem::kWritePositions)
            .has_value()) {
      GetAddrOfNetWitnesses(type);
    }
    if (OwnOperationOf(type, support::PositionsItem::kTakePositions)
            .has_value()) {
      GetAddrOfTakePositions(type);
    }
    if (!GetAddrOfOperations(type)) {
      throw InternalError(
          "llvm codegen: a record this unit declares has no operations the "
          "runtime realizes -- please report this as a bug");
    }
    if (!GetAddrOfElementType(type)) {
      throw InternalError(
          "llvm codegen: a record this unit declares is no value the runtime "
          "realizes -- please report this as a bug");
    }
  }
}

auto CodeGenValueTypes::GetAddrOfValueType(lir::TypeId type)
    -> diag::Result<llvm::Constant*> {
  using Answer = diag::Result<llvm::Constant*>;
  // A value no domain realizes is no value the library is told a type of.
  const auto unrealized = [&]() -> Answer {
    return diag::Fail(
        diag::DiagCode::kUnsupportedTypeKind,
        "a value of type '{}' is not yet supported with '--backend llvm'",
        unit_->types.Get(type).KindName());
  };
  const std::optional<lir::Holding> held = unit_->types.Get(type).HeldAs();
  if (!held.has_value()) {
    return unrealized();
  }
  return std::visit(
      Overloaded{
          // An integral value's type is stated here from its width; the
          // library states the type of each other scalar, whose bytes are what
          // generated code lays out.
          [&](const value::Scalar& scalar) -> Answer {
            const auto stated_by_the_library = [&]() -> Answer {
              return owner_->LibraryData(
                  ValueTypeSymbol(value::FactsOf(scalar).domain));
            };
            return std::visit(
                Overloaded{
                    [&](const value::IntegralScalar&) -> Answer {
                      return GetAddrOfIntegralType(type);
                    },
                    [&](const value::RealScalar&) -> Answer {
                      return stated_by_the_library();
                    },
                    [&](const value::UnmanagedRefScalar&) -> Answer {
                      return stated_by_the_library();
                    }},
                scalar);
          },
          // A type laid out by the design, whose table the code generator
          // fills.
          [&](const lir::LaidOutByType&) -> Answer {
            return GetAddrOfLaidOutType(type);
          },
          // A value domain's type is the library's own, and an object of the
          // library's that is no value of the design is a value of no type the
          // library states.
          [&](const support::RuntimeObject& object) -> Answer {
            return std::visit(
                Overloaded{
                    [&](ValueDomain domain) -> Answer {
                      return owner_->LibraryData(ValueTypeSymbol(domain));
                    },
                    [&](support::LibraryDecl) -> Answer {
                      return unrealized();
                    },
                    [&](support::LibraryObject) -> Answer {
                      return unrealized();
                    }},
                object);
          },
          [&](const lir::OwnedStorageAddress&) -> Answer {
            return unrealized();
          },
          [&](const lir::ClosureStorage&) -> Answer { return unrealized(); }},
      *held);
}

auto CodeGenValueTypes::UnboundedDefaultBody(
    std::string_view element_type, lir::FunctionId method) -> llvm::Constant* {
  llvm::Function* const filling = owner_->UnitFunctionByAddress(method);
  llvm::Function* const body = llvm::Function::Create(
      llvm::FunctionType::get(types_->Ptr(), {types_->Ptr()}, false),
      llvm::GlobalValue::InternalLinkage,
      std::format("{}.default", element_type), owner_->Module());
  llvm::IRBuilder<> b(
      llvm::BasicBlock::Create(owner_->Module().getContext(), "", body));
  b.CreateCall(
      filling, {owner_->LibraryData(kUnboundedSymbol), body->getArg(0)});
  b.CreateRet(body->getArg(0));
  return body;
}

auto CodeGenValueTypes::GetAddrOfElementType(lir::TypeId element)
    -> diag::Result<llvm::Constant*> {
  if (const auto found = element_types_.find(element);
      found != element_types_.end()) {
    return found->second;
  }
  using value::ElementScratch;
  using value::ElementType;
  // A record's default is its declaration's, so the record stating it, with
  // the type, is its declaring unit's, linked as the record is; another unit
  // refers to it. Any other type's is the default the unit states for it.
  const lir::RecordId* const record = lir::RecordOf(unit_->types.Get(element));
  std::string name = std::format("lyra.element.{}", element.value);
  llvm::GlobalValue::LinkageTypes linkage = llvm::GlobalValue::PrivateLinkage;
  if (record != nullptr) {
    name = std::format("lyra.type{}.held", KeyOf(element));
    const std::optional<llvm::GlobalValue::LinkageTypes> own =
        LinkageOfItsOperations(element);
    if (!own.has_value()) {
      llvm::Constant* const elsewhere =
          owner_->Module().getOrInsertGlobal(name, types_->Ptr());
      element_types_.emplace(element, elsewhere);
      return elsewhere;
    }
    linkage = *own;
  }
  const std::optional<lir::FunctionId> builder =
      OwnOperationOf(element, support::DefaultItem::kDeclaredDefault);
  if (!builder.has_value()) {
    throw InternalError(
        std::format(
            "llvm codegen: a value of type {} is held, whose default unit "
            "'{}' does not state -- please report this as a bug",
            KeyOf(element), unit_->name));
  }
  auto type = GetAddrOfValueType(element);
  if (!type) {
    return std::unexpected(std::move(type.error()));
  }
  // What the type keeps between calls, which a constant cannot hold: where its
  // default and the storage a discarded write lands in are, once built. It
  // lasts as long as the program, so neither is ever given back.
  auto* scratch_ty = llvm::ArrayType::get(
      llvm::Type::getInt8Ty(owner_->Context()), sizeof(ElementScratch));
  auto* scratch = llvm::cast<llvm::GlobalVariable>(
      owner_->Module().getOrInsertGlobal(name + ".scratch", scratch_ty));
  scratch->setLinkage(llvm::GlobalValue::PrivateLinkage);
  scratch->setInitializer(llvm::ConstantAggregateZero::get(scratch_ty));
  scratch->setAlignment(llvm::Align(alignof(ElementScratch)));
  ConstantRecord out(owner_->Context(), sizeof(ElementType));
  out.Place(ElementType::TypeStatedAt(), *type);
  out.Place(
      ElementType::BuildDefaultStatedAt(),
      unit_->functions.Get(*builder).arg_count == 0
          ? owner_->UnitFunctionByAddress(*builder)
          : UnboundedDefaultBody(name, *builder));
  out.Place(ElementType::ScratchStatedAt(), scratch);
  llvm::GlobalVariable* defined = owner_->DefineConstant(
      name, std::move(out).Build(), linkage, llvm::Align(alignof(ElementType)));
  element_types_.emplace(element, defined);
  return defined;
}

}  // namespace lyra::backend::llvm_backend
