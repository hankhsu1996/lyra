#include "lyra/mir/value_operations.hpp"

#include <array>
#include <cstdint>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/value_operation.hpp"
#include "lyra/value/container_core.hpp"

namespace lyra::mir {

auto OwnOperationTarget(
    const CompilationUnit& unit, TypeId type, support::ValueOperation answers)
    -> std::optional<DirectTarget> {
  const std::optional<TypeInterface> interface = TypeInterfaceOf(unit, type);
  if (!interface.has_value() || !Declares(*interface, answers)) {
    return std::nullopt;
  }
  if (const RecordId* record = RecordOf(unit.types.Get(type))) {
    return CallableTarget{.callable = RecordMethodOf(unit, *record, answers)};
  }
  return TypeOperationTarget{.type = type, .answers = answers};
}

auto OwnOperationCall(
    const CompilationUnit& unit, Builder block, TypeId type,
    DirectTarget target, support::ValueOperation answers,
    std::optional<ExprId> receiver, std::vector<ExprId> operands, TypeId result)
    -> ExprId {
  const std::optional<CallableCode> declared = OperationDeclarationOf(
      unit, TypeOperationTarget{.type = type, .answers = answers});
  if (!declared.has_value()) {
    throw InternalError(
        "mir: a call names an operation of a type that declares none such -- "
        "please report this as a bug");
  }
  PassedOperands passed =
      PassedAsDeclared(unit, block, *declared, receiver, std::move(operands));
  return block.Add(MakeCallExpr(
      Direct{.target = std::move(target), .receiver = passed.receiver},
      std::move(passed.arguments), result));
}

auto BuildValueOperation(
    const CompilationUnit& unit, Builder block,
    support::LibraryAnsweredItem item, std::optional<ExprId> receiver,
    std::vector<ExprId> operands, TypeId result) -> ExprId {
  const TypeId deciding =
      receiver.has_value() ? block.Get(*receiver).type : result;
  if (std::optional<DirectTarget> own =
          OwnOperationTarget(unit, deciding, item)) {
    return OwnOperationCall(
        unit, block, deciding, *std::move(own), item, receiver,
        std::move(operands), result);
  }
  return BuildLibraryCall(
      unit, block, support::LibraryEntryOf(item), receiver, std::move(operands),
      result);
}

auto BuildLibraryCall(
    const CompilationUnit& unit, Builder block, support::BuiltinFn entry,
    std::optional<ExprId> receiver, std::vector<ExprId> operands, TypeId result)
    -> ExprId {
  for (ExprId& operand : operands) {
    operand = block.AsValue(unit.types, operand);
  }
  return block.Add(MakeBuiltinCall(
      unit, block.Body(), entry, receiver, std::move(operands), result));
}

auto BuildToInt64Call(const CompilationUnit& unit, Builder block, ExprId value)
    -> ExprId {
  return block.Add(MakeBuiltinCall(
      unit, block.Body(), support::BuiltinFn::kToInt64, value, {},
      unit.builtins.machine_int64));
}

auto BuildBitIdentity(
    const CompilationUnit& unit, Builder block, ExprId lhs, ExprId rhs)
    -> ExprId {
  return BuildValueOperation(
      unit, block, support::ChangeTestItem::kBitIdentical, lhs, {rhs},
      unit.builtins.machine_bool);
}

auto BuildPositionWithin(
    const CompilationUnit& unit, Builder block, ExprId position, ExprId low,
    ExprId end) -> ExprId {
  const ExprId known = BuildConditionNot(
      unit, block,
      BuildValueOperation(
          unit, block, support::UnknownItem::kHasUnknown, position, {},
          unit.builtins.machine_bool));
  const ExprId from_low = BuildMachineIntComparison(
      unit, block, BinaryOp::kGreaterEqual,
      BuildToInt64Call(unit, block, position), low);
  const ExprId before_end = BuildMachineIntComparison(
      unit, block, BinaryOp::kLessThan, BuildToInt64Call(unit, block, position),
      end);
  return AllHold(unit, block, std::array{known, from_low, before_end});
}

auto ElementCount(
    const CompilationUnit& unit, Builder block, TypeId type, ExprId array)
    -> ExprId {
  const Type& stated = unit.types.Get(type);
  if (const auto* fixed = stated.As<UnpackedArrayType>()) {
    return BuildMachineIntLiteral(
        unit, block, static_cast<std::int64_t>(fixed->Size()));
  }
  const auto count_in_core = [&](auto member) {
    return block.Add(
        Expr{
            .data =
                CastExpr{
                    .operand = block.Read(
                        LibraryRecordMemberPlace(unit, block, array, member))},
            .type = unit.builtins.machine_int64});
  };
  if (stated.IsDeclaredBy(support::LibraryDecl::kDynamicArray)) {
    return count_in_core(&value::DynamicArrayCore::count);
  }
  if (stated.IsDeclaredBy(support::LibraryDecl::kQueue)) {
    return count_in_core(&value::QueueCore::count);
  }
  throw InternalError(
      "mir: the elements of a type that is no array positions name are "
      "counted -- please report this as a bug");
}

}  // namespace lyra::mir
