#include <algorithm>
#include <array>
#include <cstddef>
#include <format>
#include <optional>
#include <span>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/GlobalVariable.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Type.h>
#include <llvm/IR/Value.h>
#include <llvm/Support/Casting.h>

#include "lyra/backend/llvm/codegen_function.hpp"
#include "lyra/backend/llvm/codegen_module.hpp"
#include "lyra/backend/llvm/integral_planes.hpp"
#include "lyra/backend/llvm/llvm_fn_abi.hpp"
#include "lyra/backend/llvm/machine_signature.hpp"
#include "lyra/backend/llvm/operand_value.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lir/operator.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/runtime/integral_abi.hpp"
#include "lyra/support/integral_operation.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_operation.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::backend::llvm_backend {

namespace {

using support::IntegralOp;
using support::IntegralOperandKind;
using support::IntegralOperation;
using support::IntegralOperationOf;

[[noreturn]] void Misapplied(
    const IntegralOperation& operation, std::string_view what) {
  throw InternalError(
      std::format(
          "llvm codegen: the integral operation {} {} -- please report this "
          "as a bug",
          operation.name, what));
}

}  // namespace

class CodeGenFunction::IntegralEmitter {
 public:
  explicit IntegralEmitter(CodeGenFunction& function)
      : function_(&function),
        module_(function.module_),
        builder_(&function.builder_) {
  }

  auto Lower(
      IntegralOp op, std::span<const OperandRef> operands,
      lir::TypeId answer_type, llvm::Value* out) -> OperandValue;
  auto StoreBitsInPlace(
      llvm::Value* at, lir::TypeId whole, std::span<const BitsPartRef> parts,
      OperandRef bits) -> bool;
  auto ReadBitsInPlace(
      llvm::Value* at, lir::TypeId whole, std::span<const BitsPartRef> parts,
      lir::TypeId answer_type, llvm::Value* out) -> std::optional<OperandValue>;
  // The planes of `operand`, an integral value: read off the registers it is,
  // or loaded from where it lies.
  auto PlanesOf(const OperandRef& operand) -> Planes;
  // The value of `type` whose planes `answer` states: the registers it is, or
  // laid out in `out`, which is what this then answers with.
  auto ValueOf(Planes answer, lir::TypeId type, llvm::Value* out)
      -> OperandValue;

 private:
  // The types `op` applied to `operands` and answering at `answer_type` is
  // at, held to what the operation declares: an operand it takes as an
  // integral value is one, operands it takes at one type are of one type, and
  // an answer whose type the operation fixes is stated at that type. This is
  // the one place an application's types are read, so performing the operation
  // here and handing it to the library start from the same answer.
  [[nodiscard]] auto ShapesOf(
      IntegralOp op, std::span<const OperandRef> operands,
      lir::TypeId answer_type) const -> IntegralShapes;
  // `target`, a value of `lying`, with `bits` written over the bits the parts
  // from `at` on name in it. A part between the value and the bits is taken
  // out as its bits lie -- at its own width and holding what `lying` holds, so
  // nothing is converted on the way -- changed, and put back.
  auto WithBitsWritten(
      Planes target, const value::IntegralShape& lying,
      std::span<const BitsPartRef> parts, std::size_t at, OperandRef bits)
      -> Planes;
  // The library's entry carrying out `op`, read out of the table the library
  // publishes its entries in.
  auto EntryOf(IntegralOp op) -> llvm::Value*;
  // The call on that entry: the arguments its declaration gives it, each taken
  // from the operands, which it reads where they lie, from `out`, which is
  // where it builds an integral answer, or from the types.
  auto ResolveEntryCall(
      IntegralOp op, std::span<const OperandRef> operands,
      const IntegralShapes& shapes, lir::TypeId answer_type, llvm::Value* out)
      -> ResolvedCall;

  CodeGenFunction* function_;
  CodeGenModule* module_;
  llvm::IRBuilder<>* builder_;
};

auto CodeGenFunction::IntegralEmitter::ShapesOf(
    IntegralOp op, std::span<const OperandRef> operands,
    lir::TypeId answer_type) const -> IntegralShapes {
  const IntegralOperation& operation = IntegralOperationOf(op);
  const std::span<const IntegralOperandKind> kinds = operation.operands.Kinds();
  if (operands.size() != kinds.size()) {
    Misapplied(operation, "is handed a number of operands it does not take");
  }
  IntegralShapes shapes;
  std::vector<value::IntegralShape> integral;
  std::vector<value::IntegralExtent> extents;
  for (std::size_t i = 0; i < kinds.size(); ++i) {
    std::optional<value::IntegralShape> shape;
    if (support::IsIntegralOperand(kinds[i])) {
      shape = module_->Types().IntegralShapeOf(operands[i].type);
      if (!shape.has_value()) {
        Misapplied(operation, "is handed no integral value where it takes one");
      }
      integral.push_back(*shape);
      extents.push_back(value::ExtentOf(*shape));
    }
    shapes.operands.push_back(shape);
  }
  value::RequireOperandTypes(op, integral);

  shapes.answer = value::AnswerShapeOf(
      op, extents, module_->Types().IntegralShapeOf(answer_type));
  return shapes;
}

auto CodeGenFunction::IntegralEmitter::EntryOf(IntegralOp op) -> llvm::Value* {
  llvm::Type* const table_type = llvm::ArrayType::get(
      module_->Types().Ptr(), runtime::kOperationsWithAnEntry.size());
  llvm::Constant* const table = module_->Module().getOrInsertGlobal(
      runtime::kIntegralEntriesSymbol, table_type);
  llvm::cast<llvm::GlobalVariable>(table)->setConstant(true);
  llvm::PointerType* const entry = module_->Types().Ptr();
  llvm::Value* const slot = builder_->CreateConstInBoundsGEP2_64(
      table_type, table, 0, runtime::EntryRowOf(op));
  return builder_->CreateLoad(
      entry, slot, std::format("integral.{}", IntegralOperationOf(op).name));
}

auto CodeGenFunction::IntegralEmitter::ResolveEntryCall(
    IntegralOp op, std::span<const OperandRef> operands,
    const IntegralShapes& shapes, lir::TypeId answer_type, llvm::Value* out)
    -> ResolvedCall {
  const auto fact = [&](const value::IntegralShape& shape,
                        runtime::IntegralTypeFact which) -> llvm::Value* {
    switch (which) {
      case runtime::IntegralTypeFact::kWidth:
        return llvm::ConstantInt::get(builder_->getInt64Ty(), shape.width);
      case runtime::IntegralTypeFact::kIsSigned:
        return builder_->getInt1(
            shape.signedness == value::Signedness::kSigned);
      case runtime::IntegralTypeFact::kIsFourState:
        return builder_->getInt1(shape.IsFourState());
    }
    throw InternalError("llvm codegen: unknown integral type fact");
  };
  const runtime::IntegralEntryArguments declared =
      runtime::IntegralEntryArgumentsOf(op);
  // The machine type each argument crosses as is the entry's own statement,
  // which the library's side of the same entry is compiled from.
  const auto crossing =
      [&](const runtime::IntegralEntryArgument& argument) -> llvm::Type* {
    switch (runtime::MachineTypeOf(op, argument)) {
      case runtime::IntegralEntryMachineType::kAddress:
      case runtime::IntegralEntryMachineType::kStorage:
        return builder_->getPtrTy();
      case runtime::IntegralEntryMachineType::kInt64:
        return builder_->getInt64Ty();
      case runtime::IntegralEntryMachineType::kBool:
        return builder_->getInt1Ty();
      case runtime::IntegralEntryMachineType::kByte:
        return builder_->getInt8Ty();
    }
    throw InternalError("llvm codegen: unknown integral entry machine type");
  };
  std::vector<llvm::Value*> args;
  std::vector<llvm::Type*> parameters;
  args.reserve(declared.All().size());
  parameters.reserve(declared.All().size());
  for (const runtime::IntegralEntryArgument& argument : declared.All()) {
    llvm::Value* const handed = std::visit(
        Overloaded{
            [&](const runtime::OperandArgument& operand) {
              const OperandRef& stated = operands[operand.operand];
              return function_->IsImmediate(stated.type)
                         ? function_->LocationOf(stated.type, stated.value)
                         : ScalarOf(stated.value);
            },
            [&](const runtime::AnswerStorageArgument&) { return out; },
            [&](const runtime::OperandTypeArgument& told) {
              return fact(*shapes.operands.at(told.operand), told.fact);
            },
            [&](const runtime::AnswerTypeArgument& told) {
              return fact(*shapes.answer, told.fact);
            }},
        argument);
    llvm::Type* const crosses_as = crossing(argument);
    if (handed->getType() != crosses_as) {
      Misapplied(
          IntegralOperationOf(op),
          "is handed an argument of another machine type than its entry takes");
    }
    args.push_back(handed);
    parameters.push_back(crosses_as);
  }
  // An answer laid out in storage the caller gives is all the entry answers
  // with; any other is a machine value of the type the call states.
  llvm::Type* const answered = shapes.answer.has_value()
                                   ? module_->Types().Void()
                                   : module_->Types().Map(answer_type);
  llvm::FunctionType* const type =
      llvm::FunctionType::get(answered, parameters, false);
  return ResolvedCall{
      .callee = llvm::FunctionCallee(type, EntryOf(op)),
      .args = std::move(args),
      .attributes = UnsignedExtensions(type),
      .ret = shapes.answer.has_value()
                 ? ReturnInfo{ReturnIndirect{.returned = answered}}
                 : ReturnInfo{ReturnDirect{.type = answered}},
      .return_slot = shapes.answer.has_value() ? out : nullptr};
}

auto CodeGenFunction::IntegralEmitter::Lower(
    IntegralOp op, std::span<const OperandRef> operands,
    lir::TypeId answer_type, llvm::Value* out) -> OperandValue {
  const IntegralShapes shapes = ShapesOf(op, operands, answer_type);
  const auto planes = [&](std::size_t index) {
    return PlanesOf(operands[index]);
  };
  const auto machine = [&](std::size_t index) {
    return ScalarOf(operands[index].value);
  };
  std::optional<WordsLyingAt> lying;
  const auto words = [&](std::size_t index) -> const ValueWords& {
    return lying.emplace(
        *builder_,
        function_->LocationOf(operands[index].type, operands[index].value),
        *shapes.operands.at(index));
  };
  if (const std::optional<PlaneAnswer> on_planes = LowerOnPlanes(
          *builder_, op, shapes,
          PlaneOperands{
              .planes = planes, .machine = machine, .words = words})) {
    return std::visit(
        Overloaded{
            [&](const Planes& answer) {
              return ValueOf(answer, answer_type, out);
            },
            [](llvm::Value* answer) -> OperandValue { return answer; }},
        *on_planes);
  }
  llvm::Value* const built_in = function_->StorageForAnswer(answer_type, out);
  const ResolvedCall entry =
      ResolveEntryCall(op, operands, shapes, answer_type, built_in);
  llvm::Value* const answered =
      function_->EmitCallOrInvoke(entry.callee, entry.args, entry.attributes);
  return shapes.answer.has_value()
             ? function_->LoadOnReturn(answer_type, built_in)
             : answered;
}

auto CodeGenFunction::IntegralEmitter::PlanesOf(const OperandRef& operand)
    -> Planes {
  const value::IntegralShape shape =
      module_->Types().RequiredIntegralShapeOf(operand.type);
  return function_->IsImmediate(operand.type)
             ? PlanesOfImmediate(*builder_, operand.value, shape)
             : LoadPlanes(*builder_, ScalarOf(operand.value), shape);
}

auto CodeGenFunction::IntegralEmitter::ValueOf(
    Planes answer, lir::TypeId type, llvm::Value* out) -> OperandValue {
  const value::IntegralShape shape =
      module_->Types().RequiredIntegralShapeOf(type);
  if (function_->IsImmediate(type)) {
    return ImmediateOfPlanes(*builder_, answer, shape);
  }
  StorePlanes(*builder_, answer, out, shape);
  return out;
}

auto CodeGenFunction::IntegralEmitter::WithBitsWritten(
    Planes target, const value::IntegralShape& lying,
    std::span<const BitsPartRef> parts, std::size_t at, OperandRef bits)
    -> Planes {
  const BitsPartRef& part = parts[at];
  const value::IntegralShape start_shape =
      module_->Types().RequiredIntegralShapeOf(part.start.type);
  const Planes start = PlanesOf(part.start);
  const auto no_machine_operand = [](std::size_t) -> llvm::Value* {
    throw InternalError(
        "llvm codegen: a part of an integral value is read or written over "
        "integral values alone -- please report this as a bug");
  };
  const auto no_words = [](std::size_t) -> const ValueWords& {
    throw InternalError(
        "llvm codegen: a part within one word is reached by words -- please "
        "report this as a bug");
  };
  // `op` over `target`, where the part starts, and whatever else it takes,
  // answering a value of `answer`.
  const auto applied =
      [&](IntegralOp op, const value::IntegralShape& answer,
          std::span<const Planes> further,
          std::span<const value::IntegralShape> further_shapes) {
        IntegralShapes shapes{
            .operands = {lying, start_shape}, .answer = answer};
        shapes.operands.insert(
            shapes.operands.end(), further_shapes.begin(),
            further_shapes.end());
        const std::array<Planes, 2> leading{target, start};
        const auto planes = [&](std::size_t index) -> Planes {
          return index < leading.size() ? leading.at(index)
                                        : further[index - leading.size()];
        };
        const std::optional<PlaneAnswer> answered = LowerOnPlanes(
            *builder_, op, shapes,
            PlaneOperands{
                .planes = planes,
                .machine = no_machine_operand,
                .words = no_words});
        if (!answered.has_value()) {
          throw InternalError(
              "llvm codegen: a part of a value stated on its planes is not "
              "stated on planes -- please report this as a bug");
        }
        return std::get<Planes>(*answered);
      };
  const auto with = [&](Planes written, const value::IntegralShape& shape) {
    return applied(
        IntegralOp::kWithSlice, lying, std::span(&written, 1),
        std::span(&shape, 1));
  };
  if (at + 1 == parts.size()) {
    const value::IntegralShape bits_shape =
        module_->Types().RequiredIntegralShapeOf(bits.type);
    return with(PlanesOf(bits), bits_shape);
  }
  const value::IntegralShape part_lying{
      .width = module_->Types().RequiredIntegralShapeOf(part.type).width,
      .signedness = value::Signedness::kUnsigned,
      .domain = lying.domain};
  const Planes taken = applied(IntegralOp::kSlice, part_lying, {}, {});
  return with(
      WithBitsWritten(taken, part_lying, parts, at + 1, bits), part_lying);
}

auto CodeGenFunction::IntegralEmitter::ReadBitsInPlace(
    llvm::Value* at, lir::TypeId whole, std::span<const BitsPartRef> parts,
    lir::TypeId answer_type, llvm::Value* out) -> std::optional<OperandValue> {
  const value::IntegralShape lying =
      module_->Types().RequiredIntegralShapeOf(whole);
  const value::IntegralShape answer =
      module_->Types().RequiredIntegralShapeOf(answer_type);
  const auto start_shape = [&](const BitsPartRef& part) {
    return module_->Types().RequiredIntegralShapeOf(part.start.type);
  };
  const auto single = [&](lir::TypeId type) {
    return IsSingleWord(module_->Types().RequiredIntegralShapeOf(type));
  };
  // Within one word, each part is taken out of the one before on planes.
  if (single(whole) && std::ranges::all_of(parts, [&](const BitsPartRef& p) {
        return single(p.type) && single(p.start.type);
      })) {
    const auto none = [](std::size_t) -> llvm::Value* {
      throw InternalError(
          "llvm codegen: bits of a value are read over integral values alone "
          "-- please report this as a bug");
    };
    const auto no_words = [](std::size_t) -> const ValueWords& {
      throw InternalError(
          "llvm codegen: bits within one word are not reached by words -- "
          "please report this as a bug");
    };
    Planes reached = LoadPlanes(*builder_, at, lying);
    value::IntegralShape reached_shape = lying;
    for (const BitsPartRef& part : parts) {
      const value::IntegralShape part_shape{
          .width = module_->Types().RequiredIntegralShapeOf(part.type).width,
          .signedness = value::Signedness::kUnsigned,
          .domain = answer.domain};
      const std::array operands{reached, PlanesOf(part.start)};
      const std::optional<PlaneAnswer> taken = LowerOnPlanes(
          *builder_, IntegralOp::kSlice,
          IntegralShapes{
              .operands = {reached_shape, start_shape(part)},
              .answer = part_shape},
          PlaneOperands{
              .planes = [&](std::size_t index) { return operands.at(index); },
              .machine = none,
              .words = no_words});
      if (!taken.has_value()) {
        throw InternalError(
            "llvm codegen: bits within one word are not stated on planes -- "
            "please report this as a bug");
      }
      reached = std::get<Planes>(*taken);
      reached_shape = part_shape;
    }
    return ValueOf(reached, answer_type, out);
  }
  // Past one word, the bits are read from the words they span; bits past what
  // a frame keeps are the library's.
  if (!IsReachedByWords(lying, answer)) {
    return std::nullopt;
  }
  std::vector<PartOfValue> reached;
  reached.reserve(parts.size());
  for (const BitsPartRef& part : parts) {
    reached.push_back(
        PartOfValue{
            .start = PlanesOf(part.start),
            .start_shape = start_shape(part),
            .width =
                module_->Types().RequiredIntegralShapeOf(part.type).width});
  }
  return ValueOf(
      ReadPartOfWords(
          *builder_, WordsLyingAt(*builder_, at, lying), lying, reached,
          answer),
      answer_type, out);
}

auto CodeGenFunction::IntegralEmitter::StoreBitsInPlace(
    llvm::Value* at, lir::TypeId whole, std::span<const BitsPartRef> parts,
    OperandRef bits) -> bool {
  const value::IntegralShape lying =
      module_->Types().RequiredIntegralShapeOf(whole);
  const value::IntegralShape bits_shape =
      module_->Types().RequiredIntegralShapeOf(bits.type);
  // Within one word, each part is taken out, changed and put back on planes.
  const auto single = [&](lir::TypeId type) {
    return IsSingleWord(module_->Types().RequiredIntegralShapeOf(type));
  };
  if (single(whole) && single(bits.type) &&
      std::ranges::all_of(parts, [&](const BitsPartRef& part) {
        return single(part.type) && single(part.start.type);
      })) {
    StorePlanes(
        *builder_,
        WithBitsWritten(
            LoadPlanes(*builder_, at, lying), lying, parts, 0, bits),
        at, lying);
    return true;
  }
  // Past one word, the bits are written into the words they span; bits past
  // what a frame keeps are the library's.
  if (!IsReachedByWords(lying, bits_shape)) {
    return false;
  }
  std::vector<PartOfValue> reached;
  reached.reserve(parts.size());
  for (const BitsPartRef& part : parts) {
    reached.push_back(
        PartOfValue{
            .start = PlanesOf(part.start),
            .start_shape =
                module_->Types().RequiredIntegralShapeOf(part.start.type),
            .width =
                module_->Types().RequiredIntegralShapeOf(part.type).width});
  }
  WritePartOfWords(
      *builder_, WordsLyingAt(*builder_, at, lying), lying, reached,
      PlanesOf(bits), bits_shape);
  return true;
}

auto CodeGenFunction::PositionPlanes(const OperandRef& position) -> Planes {
  const std::optional<value::IntegralShape> stated =
      module_->Types().IntegralShapeOf(position.type);
  if (!stated.has_value() || *stated != value::kShapeOf<value::Position>) {
    throw InternalError(
        "llvm codegen: an element is named by something that is not stated "
        "as a position -- please report this as a bug");
  }
  return IntegralEmitter(*this).PlanesOf(position);
}

auto CodeGenFunction::ComparisonAnswer(Planes answer, lir::TypeId type)
    -> OperandValue {
  return ImmediateOfPlanes(
      builder_, answer, module_->Types().RequiredIntegralShapeOf(type));
}

auto CodeGenFunction::StoreBitsInPlace(
    llvm::Value* at, lir::TypeId whole, std::span<const BitsPartRef> parts,
    OperandRef bits) -> bool {
  return IntegralEmitter(*this).StoreBitsInPlace(at, whole, parts, bits);
}

auto CodeGenFunction::ReadBitsInPlace(
    llvm::Value* at, lir::TypeId whole, std::span<const BitsPartRef> parts,
    lir::TypeId answer_type, llvm::Value* out) -> std::optional<OperandValue> {
  return IntegralEmitter(*this).ReadBitsInPlace(
      at, whole, parts, answer_type, out);
}

auto CodeGenFunction::LowerIntegral(
    IntegralOp op, std::span<const OperandRef> operands,
    lir::TypeId answer_type, llvm::Value* out) -> OperandValue {
  return IntegralEmitter(*this).Lower(op, operands, answer_type, out);
}

auto IntegralOpOf(lir::BinaryOp op) -> support::IntegralOp {
  switch (op) {
    case lir::BinaryOp::kAdd:
      return support::IntegralOp::kAdd;
    case lir::BinaryOp::kSub:
      return support::IntegralOp::kSubtract;
    case lir::BinaryOp::kMul:
      return support::IntegralOp::kMultiply;
    case lir::BinaryOp::kDiv:
      return support::IntegralOp::kDivide;
    case lir::BinaryOp::kMod:
      return support::IntegralOp::kModulo;
    case lir::BinaryOp::kBitwiseAnd:
      return support::IntegralOp::kBitwiseAnd;
    case lir::BinaryOp::kBitwiseOr:
      return support::IntegralOp::kBitwiseOr;
    case lir::BinaryOp::kBitwiseXor:
      return support::IntegralOp::kBitwiseXor;
    case lir::BinaryOp::kEquality:
      return support::IntegralOp::kEqual;
    case lir::BinaryOp::kInequality:
      return support::IntegralOp::kNotEqual;
    case lir::BinaryOp::kLessThan:
      return support::IntegralOp::kLess;
    case lir::BinaryOp::kLessEqual:
      return support::IntegralOp::kLessEqual;
    case lir::BinaryOp::kGreaterThan:
      return support::IntegralOp::kGreater;
    case lir::BinaryOp::kGreaterEqual:
      return support::IntegralOp::kGreaterEqual;
    case lir::BinaryOp::kLogicalAnd:
      return support::IntegralOp::kLogicalAnd;
    case lir::BinaryOp::kLogicalOr:
      return support::IntegralOp::kLogicalOr;
    case lir::BinaryOp::kShl:
      return support::IntegralOp::kShiftLeft;
    case lir::BinaryOp::kShr:
      return support::IntegralOp::kLogicalShiftRight;
  }
  throw InternalError("llvm codegen: unknown binary operator");
}

auto IntegralOpOf(lir::UnaryOp op) -> support::IntegralOp {
  switch (op) {
    case lir::UnaryOp::kMinus:
      return support::IntegralOp::kNegate;
    case lir::UnaryOp::kBitwiseNot:
      return support::IntegralOp::kBitwiseNot;
    case lir::UnaryOp::kLogicalNot:
      return support::IntegralOp::kLogicalNot;
  }
  throw InternalError("llvm codegen: unknown unary operator");
}

}  // namespace lyra::backend::llvm_backend
