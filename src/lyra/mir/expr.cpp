#include "lyra/mir/expr.hpp"

#include <optional>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/closure.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local_ref.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/movability.hpp"

namespace lyra::mir {

auto MakeAssignExpr(
    const BuiltinMirTypes& builtins, ExprId target, ExprId value) -> Expr {
  return Expr{
      .data = AssignExpr{.target = target, .value = value},
      .type = builtins.void_type};
}

auto ConsumeByCopyOrMove(const TypePool& types, ExprId place, TypeId type)
    -> Expr {
  switch (ValueMovability(types, type)) {
    case support::Movability::kCopyable:
      return MakeCopyExpr(place, type);
    case support::Movability::kMovable:
    case support::Movability::kImmovable:
      return Expr{.data = MoveExpr{.operand = place}, .type = type};
  }
  throw InternalError("mir: unknown movability");
}

auto IsPlace(const ExprData& data) -> bool {
  return std::visit(
      Overloaded{
          [](const ReferenceExpr& e) {
            return std::visit(
                Overloaded{
                    [](const LocalRef&) { return true; },
                    [](const StaticPropertyRef&) { return true; },
                    [](const StaticVariableRef&) { return true; },
                    [](const ConstantRef&) { return false; },
                    [](const StaticDataRef&) { return false; },
                    [](const FunctionRef&) { return false; },
                    [](const DispatchEntryRef&) { return false; },
                    [](const MethodRef&) { return false; },
                    [](const NamedStaticPropertyRef&) { return true; },
                    [](const BringUpRef&) { return false; },
                    [](const CreationRef&) { return false; },
                    [](const DestructorRef&) { return false; },
                    [](const DispatchTableRef&) { return false; },
                    [](const InterfaceTableRef&) { return false; },
                    [](const ExternalObjectEntryRef&) { return false; }},
                e.target);
          },
          [](const DerefExpr&) { return true; },
          [](const FieldAccessExpr&) { return true; },
          [](const SliceExpr&) { return true; },
          [](const IndexExpr&) { return true; },
          [](const StringLiteral&) { return false; },
          [](const NullLiteral&) { return false; },
          [](const MachineBoolLiteral&) { return false; },
          [](const MachineIntLiteral&) { return false; },
          [](const FloatingLiteral&) { return false; },
          [](const UnaryExpr&) { return false; },
          [](const BinaryExpr&) { return false; },
          [](const CastExpr&) { return false; },
          [](const ConditionalExpr&) { return false; },
          [](const BlockExpr&) { return false; },
          [](const AssignExpr&) { return false; },
          [](const CallExpr&) { return false; },
          [](const NewExpr&) { return false; },
          [](const AddressOfExpr&) { return false; },
          [](const BorrowExpr&) { return false; },
          [](const MoveExpr&) { return false; },
          [](const CopyExpr&) { return false; },
          [](const DiscriminantExpr&) { return false; },
          [](const ClosureExpr&) { return false; },
          [](const CompositeExpr&) { return false; },
          [](const TaggedUnionExpr&) { return false; },
          [](const AwaitExpr&) { return false; },
          [](const WaitExpr&) { return false; }},
      data);
}

auto IsConstant(const ExprData& data) -> bool {
  return std::visit(
      Overloaded{
          [](const ReferenceExpr& e) {
            return std::visit(
                Overloaded{
                    [](const LocalRef&) { return false; },
                    [](const StaticPropertyRef&) { return false; },
                    [](const StaticVariableRef&) { return false; },
                    [](const ConstantRef&) { return true; },
                    [](const StaticDataRef&) { return true; },
                    [](const FunctionRef&) { return true; },
                    [](const DispatchEntryRef&) { return true; },
                    [](const MethodRef&) { return true; },
                    [](const NamedStaticPropertyRef&) { return false; },
                    [](const BringUpRef&) { return true; },
                    [](const CreationRef&) { return true; },
                    [](const DestructorRef&) { return true; },
                    [](const DispatchTableRef&) { return true; },
                    [](const InterfaceTableRef&) { return true; },
                    [](const ExternalObjectEntryRef&) { return true; }},
                e.target);
          },
          [](const StringLiteral&) { return true; },
          [](const NullLiteral&) { return true; },
          [](const MachineBoolLiteral&) { return true; },
          [](const MachineIntLiteral&) { return true; },
          [](const FloatingLiteral&) { return true; },
          [](const DerefExpr&) { return false; },
          [](const FieldAccessExpr&) { return false; },
          [](const SliceExpr&) { return false; },
          [](const IndexExpr&) { return false; },
          [](const UnaryExpr&) { return false; },
          [](const BinaryExpr&) { return false; },
          [](const CastExpr&) { return false; },
          [](const ConditionalExpr&) { return false; },
          [](const BlockExpr&) { return false; },
          [](const AssignExpr&) { return false; },
          [](const CallExpr&) { return false; },
          [](const NewExpr&) { return false; },
          [](const AddressOfExpr&) { return false; },
          [](const BorrowExpr&) { return false; },
          [](const MoveExpr&) { return false; },
          [](const CopyExpr&) { return false; },
          [](const DiscriminantExpr&) { return false; },
          [](const ClosureExpr&) { return false; },
          [](const CompositeExpr&) { return false; },
          [](const TaggedUnionExpr&) { return false; },
          [](const AwaitExpr&) { return false; },
          [](const WaitExpr&) { return false; }},
      data);
}

auto CalleeReceiver(const Callee& callee) -> std::optional<ExprId> {
  return std::visit(
      Overloaded{
          [](const Direct& d) { return d.receiver; },
          [](const Virtual& v) { return std::optional{v.receiver}; },
          [](const Indirect&) { return std::optional<ExprId>{}; },
          [](const Construct&) { return std::optional<ExprId>{}; }},
      callee);
}

auto ReceiverOf(const CallExpr& call) -> ExprId {
  const std::optional<ExprId> receiver = CalleeReceiver(call.callee);
  if (!receiver.has_value()) {
    throw InternalError("mir: a receiver asked of a call made on none");
  }
  return *receiver;
}

auto RunWrittenOnDesignation(
    const CompilationUnit& unit, const Block& block, const Direct& direct)
    -> const TypeOperationTarget* {
  const auto* operation = std::get_if<TypeOperationTarget>(&direct.target);
  if (operation == nullptr || !direct.receiver.has_value()) {
    return nullptr;
  }
  const std::optional<support::DereferenceReaches> reaches =
      unit.types.Get(block.exprs.Get(*direct.receiver).type)
          .DereferenceReaches();
  if (!reaches.has_value()) {
    return nullptr;
  }
  switch (*reaches) {
    case support::DereferenceReaches::kLanding:
      return operation;
    case support::DereferenceReaches::kStorage:
    case support::DereferenceReaches::kWrittenObject:
      return nullptr;
  }
  throw InternalError("mir: unknown dereference reach");
}

}  // namespace lyra::mir
