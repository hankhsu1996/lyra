#include "lyra/lowering/hir_to_mir/expression/dynamic_cast.hpp"

#include <expected>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/class_definition.hpp"
#include "lyra/lowering/hir_to_mir/expression/enum_method.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

auto LowerHirDynamicCastExpr(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::DynamicCastExpr& c,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  UnitLowerer& owner = lowerer.Owner();
  mir::CompilationUnit& unit = owner.Unit();
  if (unit.types.Get(result_type).Is<mir::VoidType>()) {
    throw InternalError(
        "LowerHirDynamicCastExpr: the task form of '$cast' reached a position "
        "that reads a value -- please report this as a bug");
  }

  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();

  const mir::TypeId destination_type =
      owner.TranslateType(lowerer.HirExprs().Get(c.destination).type);

  auto source_or =
      lowerer.LowerExpr(lowerer.HirExprs().Get(c.source), steps.Frame());
  if (!source_or) return std::unexpected(std::move(source_or.error()));
  const mir::ExprId source = body.Add(*std::move(source_or));

  // The answer, 1 where `valid` holds and 0 where it does not.
  const auto answer_of = [&](mir::ExprId valid) {
    return body.Add(
        mir::Expr{
            .data =
                mir::ConditionalExpr{
                    .condition = valid,
                    .then_value = mir::BuildIntLiteral(unit, body, 1),
                    .else_value = mir::BuildIntLiteral(unit, body, 0)},
            .type = result_type});
  };

  // Where the two declared types allow no assignment between them, none is
  // written on any run and the standard defines no conversion to write one with
  // (LRM 6.22.4, 6.22.5). So there is nothing to state but the source, which
  // the source wrote, and the answer the types settled.
  if (std::holds_alternative<hir::NoAssignmentAllowed>(c.validity)) {
    body.AppendStmt(mir::ExprStmt{.expr = source});
    return steps.Build(mir::BuildIntLiteral(unit, body, 0));
  }
  const hir::RunTimeCheck check =
      std::get<hir::AssignmentAllowed>(c.validity).check;

  // A destination of `dynamic_type` is of a type only the run knows (LRM
  // 15.4.9), so it is the destination that answers: it takes the value where
  // the two are of one identity, which asks for it as a reference.
  if (check == hir::RunTimeCheck::kValueIsOfAnEquivalentType) {
    auto destination_or = lowerer.LowerLhsExpr(
        lowerer.HirExprs().Get(c.destination), steps.Frame());
    if (!destination_or) {
      return std::unexpected(std::move(destination_or.error()));
    }
    const mir::ExprId reference = AtType(
        unit, body, PathReference(unit, body, *destination_or),
        *ParamTypeOf(unit, destination_type, hir::ParamDirection::kRef));
    const mir::ExprId received = body.Add(
        mir::MakeCallExpr(
            mir::Direct{.target = support::BuiltinFn::kReceiveAny},
            {reference, source}, unit.builtins.machine_bool));
    return steps.Build(answer_of(received));
  }

  // What the destination would take is settled once and then both asked about
  // and stored, so the question and the assignment cannot be about different
  // values. Toward a class the object may not be one of, forming the handle is
  // itself the question, and it refers to nothing where the answer is no.
  const mir::LocalId value_var =
      steps.Bindings().DeclareAnonymous(destination_type);
  const auto bind_value = [&](mir::ExprId converted) {
    body.AppendStmt(mir::LocalDeclStmt{.target = value_var, .init = converted});
  };
  // The value is read in two scopes -- where the check is made and where the
  // store happens -- and an expression belongs to the scope it is interned
  // into, so which one a read lands in is said at every read.
  const auto read_value = [&](mir::Builder into) {
    return into.ReadLocal(value_var, destination_type);
  };

  const mir::ExprId valid = [&] {
    switch (check) {
      case hir::RunTimeCheck::kNone:
        bind_value(ConvertToType(unit, body, source, destination_type));
        return mir::BuildIntLiteral(unit, body, 1);
      case hir::RunTimeCheck::kValueIsAMemberOfTheEnumeration:
        bind_value(ConvertToType(unit, body, source, destination_type));
        return body.Add(BuildEnumMembershipCallExpr(
            unit, body, read_value(body), destination_type));
      case hir::RunTimeCheck::kValueIsOfAnEquivalentType:
        throw InternalError(
            "LowerHirDynamicCastExpr: a destination of 'dynamic_type' is "
            "answered before any value is bound");
      case hir::RunTimeCheck::kObjectIsOfTheDestinationClass: {
        // `cls` is what names the class to the library.
        const auto cast_to = [&](support::BuiltinFn cast,
                                 std::vector<mir::ExprId> cls) {
          std::vector<mir::ExprId> operands{source};
          operands.insert(operands.end(), cls.begin(), cls.end());
          bind_value(body.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = cast}, std::move(operands),
                  destination_type)));
        };
        // A class with run-time classes is a type for each of them (LRM 6.22,
        // 8.25), as a JVM class is its name together with the loader that
        // defined it, so an object is of this type only where it is of the
        // run-time class named here: the one its creation recorded, one that
        // one extends, or an interface class one of those names (LRM 8.26.5).
        // Any other class is one type, which its definition is.
        if (!c.destination_class.has_value()) {
          cast_to(
              support::BuiltinFn::kDynamicCast,
              {BuildDefinitionRead(
                  unit, body,
                  mir::ClassOfObject(
                      unit.types, unit.types.Get(destination_type)
                                      .Get<mir::ManagedRefType>()
                                      .pointee))});
          return read_value(body);
        }
        std::visit(
            Overloaded{
                [&](const hir::ResolvedDefinition& named) {
                  cast_to(
                      support::BuiltinFn::kDynamicCastToResolvedDefinition,
                      OperandsNamingResolvedDefinition(
                          unit, steps.Frame(), named));
                },
                [&](const hir::RunTimeClassReach& reach) {
                  cast_to(
                      support::BuiltinFn::kDynamicCastToRunTimeClass,
                      {BuildReachedRunTimeClass(
                          lowerer, steps.Frame(), reach)});
                }},
            *c.destination_class);
        return read_value(body);
      }
    }
    throw InternalError("LowerHirDynamicCastExpr: unknown run-time check");
  }();
  const mir::LocalId answer_var = DeclareLocal(
      steps.Frame(), answer_of(ReduceToCondition(unit, body, valid)));
  const auto read_answer = [&] {
    return body.ReadLocal(answer_var, result_type);
  };

  // The destination is reached inside the arm that writes it, because that is
  // the only run on which it is written: an invalid assignment leaves the
  // destination alone, and reaching it is part of writing it.
  mir::Block taken;
  const WalkFrame taken_frame = steps.Frame().WithBlock(&taken);
  auto target_or =
      LowerLvalue(lowerer, lowerer.HirExprs().Get(c.destination), taken_frame);
  if (!target_or) return std::unexpected(std::move(target_or.error()));
  auto stored = AppendStores(
      lowerer, taken_frame, *target_or, read_value(taken_frame.Builder()));
  if (!stored) return std::unexpected(std::move(stored.error()));

  body.AppendStmt(
      mir::IfStmt{
          .condition = ReduceToCondition(unit, body, read_answer()),
          .then_scope = body.AddScope(std::move(taken)),
          .else_scope = std::nullopt});

  return steps.Build(read_answer());
}

auto LowerHirDynamicCastStmt(
    ProcessLowerer& process, const WalkFrame& frame,
    const hir::DynamicCastExpr& c) -> diag::Result<mir::Stmt> {
  mir::CompilationUnit& unit = process.Owner().Unit();
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  auto answer = LowerHirDynamicCastExpr(
      process, steps.Frame(), c, unit.builtins.int_type);
  if (!answer) return std::unexpected(std::move(answer.error()));
  const mir::ExprId answered = body.Add(*std::move(answer));

  // The task tells the design that the assignment it asked for did not happen.
  // It is the design's own error rather than a limit of this compiler, and the
  // standard leaves the destination holding what it held, which is a state the
  // run goes on from.
  mir::Block invalid;
  AppendToolReportStmt(
      unit, steps.Frame().WithBlock(&invalid), support::kErrorReport,
      base::DiagMessage(
          "the '$cast' assignment is invalid, so the destination is left "
          "unchanged"));
  body.AppendStmt(
      mir::IfStmt{
          .condition = BuildConditionNot(
              unit, body, ReduceToCondition(unit, body, answered)),
          .then_scope = body.AddScope(std::move(invalid)),
          .else_scope = std::nullopt});
  return steps.BuildStatement();
}

}  // namespace lyra::lowering::hir_to_mir
