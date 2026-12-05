#include "lyra/lowering/hir_to_mir/randomization.hpp"

#include <algorithm>
#include <cstdint>
#include <cstdlib>
#include <expected>
#include <format>
#include <functional>
#include <iterator>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/array_iterator_method.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/hir/with_clause_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/packed_projection.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/statement/foreach.hpp"
#include "lyra/lowering/hir_to_mir/statement/loops.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enum_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::BuiltinFn;

auto Unsupported(diag::SourceSpan span, std::string_view what)
    -> std::unexpected<diag::Diagnostic> {
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedExpressionForm,
      "{} in a constraint is not yet supported", what);
}

// What lowering one constraint needs at hand: the body it lowers into, the
// calls it makes on the problem the frame holds, and the loop variables of
// the `foreach` constraints around it, each a value fixed for one pass (LRM
// 18.5.7) rather than a variable of the problem.
class ConstraintWriter {
 public:
  ConstraintWriter(
      ProcessLowerer& lowerer, const WalkFrame& frame,
      std::vector<hir::ProceduralVarId> loop_vars = {})
      : lowerer_(&lowerer), frame_(frame), loop_vars_(std::move(loop_vars)) {
  }

  // The writer for the body of a `foreach` constraint, one pass of it
  // written into `frame`'s block, its loop variables `bound`.
  [[nodiscard]] auto Within(
      const WalkFrame& frame,
      std::span<const std::optional<hir::ProceduralVarId>> bound) const
      -> ConstraintWriter {
    std::vector<hir::ProceduralVarId> loop_vars = loop_vars_;
    for (const std::optional<hir::ProceduralVarId>& var : bound) {
      if (var.has_value()) {
        loop_vars.push_back(*var);
      }
    }
    return {*lowerer_, frame, std::move(loop_vars)};
  }

  [[nodiscard]] auto IsLoopVar(hir::ProceduralVarId var) const -> bool {
    return std::ranges::contains(loop_vars_, var);
  }

  // The terms an array method's `with` clause names one element by (LRM
  // 18.5.7.2): the element's, and its index's, each held in a local.
  struct Iteration {
    hir::WithClauseId clause;
    mir::LocalId element;
    mir::LocalId index;
  };
  // The writer for one element of a reduction, written into `frame`'s block,
  // `iteration` bound.
  [[nodiscard]] auto Iterating(
      const WalkFrame& frame, Iteration iteration) const -> ConstraintWriter {
    ConstraintWriter out(*lowerer_, frame, loop_vars_);
    out.iterations_ = iterations_;
    out.iterations_.push_back(iteration);
    return out;
  }
  [[nodiscard]] auto IterationTerm(const hir::IterationBindingRef& ref) const
      -> mir::ExprId {
    for (const Iteration& iteration : iterations_) {
      if (iteration.clause != ref.clause) {
        continue;
      }
      switch (ref.role) {
        case hir::IterationBindingRole::kElement:
          return ReadTerm(iteration.element);
        case hir::IterationBindingRole::kIndex:
          return ReadTerm(iteration.index);
      }
    }
    throw InternalError(
        "ConstraintWriter: a with clause names an element no reduction "
        "around it binds -- please report this as a bug");
  }

  [[nodiscard]] auto Unit() const -> mir::CompilationUnit& {
    return lowerer_->Owner().Unit();
  }
  [[nodiscard]] auto Block() const -> mir::Builder {
    return frame_.Builder();
  }
  [[nodiscard]] auto Frame() const -> const WalkFrame& {
    return frame_;
  }
  [[nodiscard]] auto Lowerer() const -> ProcessLowerer& {
    return *lowerer_;
  }

  [[nodiscard]] auto Problem() const -> mir::ExprId {
    if (!frame_.constraint_problem.has_value()) {
      throw InternalError(
          "ConstraintWriter: a constraint is lowered where no call of "
          "randomize() holds a problem -- please report this as a bug");
    }
    return Block().ReadLocal(
        *frame_.constraint_problem, Unit().builtins.constraint_problem);
  }

  [[nodiscard]] auto Call(
      BuiltinFn fn, std::vector<mir::ExprId> arguments, mir::TypeId type) const
      -> mir::ExprId {
    return Block().Add(
        mir::MakeCallExpr(
            mir::Direct{.target = fn}, std::move(arguments), type));
  }

  // A term the problem answers, a machine integer.
  [[nodiscard]] auto Term(BuiltinFn fn, std::vector<mir::ExprId> operands) const
      -> mir::ExprId {
    operands.insert(operands.begin(), Problem());
    return Call(fn, std::move(operands), Unit().builtins.machine_int64);
  }

  void Effect(BuiltinFn fn, std::vector<mir::ExprId> operands) const {
    operands.insert(operands.begin(), Problem());
    Block().AppendStmt(
        mir::ExprStmt{
            .expr = Call(fn, std::move(operands), Unit().builtins.void_type)});
  }

  [[nodiscard]] auto Bool(bool value) const -> mir::ExprId {
    return BuildMachineBool(Unit(), Block(), value);
  }
  [[nodiscard]] auto Machine(std::int64_t value) const -> mir::ExprId {
    return mir::BuildMachineIntLiteral(Unit(), Block(), value);
  }

  // `value` held in a local of the body, so the steps after it may name it more
  // than once.
  [[nodiscard]] auto Bind(mir::TypeId type, mir::ExprId value) const
      -> mir::LocalId {
    const mir::LocalId local = frame_.bindings->DeclareAnonymous(type);
    Block().AppendStmt(mir::LocalDeclStmt{.target = local, .init = value});
    return local;
  }

  [[nodiscard]] auto ReadTerm(mir::LocalId term) const -> mir::ExprId {
    return Block().ReadLocal(term, Unit().builtins.machine_int64);
  }

 private:
  ProcessLowerer* lowerer_;
  WalkFrame frame_;
  std::vector<hir::ProceduralVarId> loop_vars_;
  std::vector<Iteration> iterations_;
};

auto HirExpr(const ConstraintWriter& w, hir::ExprId id) -> const hir::Expr& {
  return w.Lowerer().HirExprs().Get(id);
}

auto MirTypeOf(const ConstraintWriter& w, hir::ExprId id) -> mir::TypeId {
  return w.Lowerer().Owner().TranslateType(HirExpr(w, id).type);
}

auto IsIntegral(const ConstraintWriter& w, hir::ExprId id) -> bool {
  return w.Unit().types.Get(MirTypeOf(w, id)).IsIntegral();
}

auto WidthOf(const ConstraintWriter& w, hir::ExprId id) -> std::int64_t {
  return static_cast<std::int64_t>(
      w.Unit().types.Get(MirTypeOf(w, id)).Integral().bit_width);
}

auto IsSigned(const ConstraintWriter& w, hir::ExprId id) -> bool {
  return w.Unit().types.Get(MirTypeOf(w, id)).Integral().signedness ==
         mir::Signedness::kSigned;
}

// Whether a part of a value of the HIR type `type` may be a random variable of
// its own: an element of an unpacked array of any kind, or a member of an
// unpacked structure (LRM 18.4). Those are storage of their own; a union's
// member is never random, its union not being one (LRM 18.4), and bits of an
// integral value are that value's.
auto PartsMayBeRandom(const ConstraintWriter& w, hir::TypeId type) -> bool {
  const hir::Type& held = w.Lowerer().Owner().Hir().types.Get(type);
  return held.Is<hir::UnpackedArrayType>() ||
         held.Is<hir::DynamicArrayType>() || held.Is<hir::QueueType>() ||
         held.Is<hir::AssociativeArrayType>() ||
         held.Is<hir::UnpackedStructType>();
}

// Whether the expression names storage a variable of the problem is: a name,
// a property, or an element or member of a variable whose parts are its own.
// Bits of an integral value are not; they are that value's.
auto NamesVariable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const hir::Expr& expr = HirExpr(w, id);
  return std::visit(
      Overloaded{
          [&](const hir::PrimaryExpr& p) {
            return std::visit(
                Overloaded{
                    [](const hir::IntegerLiteral&) { return false; },
                    [](const hir::StringLiteral&) { return false; },
                    [](const hir::RealLiteral&) { return false; },
                    [](const hir::NullLiteral&) { return false; },
                    [](const hir::ThisHandle&) { return false; },
                    [](const hir::RandomizedObject&) { return false; },
                    [](const hir::QueueLastIndex&) { return false; },
                    [&](const hir::ProceduralVarRef& r) {
                      return !w.IsLoopVar(r.var);
                    },
                    [](const hir::ClassPropertyRef&) { return true; },
                    [](const hir::StaticPropertyRef&) { return true; },
                    [](const hir::RoutedValueRef&) { return true; },
                    [&](const hir::RoutedViewPlaceRef&) {
                      return WholeRoutedTarget(
                                 w.Lowerer().Owner(),
                                 w.Lowerer().EnclosingScopeLowerer().HirScope(),
                                 expr)
                          .has_value();
                    },
                    [](const hir::RoutedViewValueRef&) { return false; },
                    [](const hir::RoutedObjectRef&) { return false; },
                    [](const hir::ScopeArgumentRef&) { return false; },
                    [](const hir::IterationBindingRef&) { return false; },
                    [](const hir::PatternVarRef&) { return false; },
                    [](const hir::NamespaceValueRef&) { return true; }},
                p.data);
          },
          [](const hir::UnaryExpr&) { return false; },
          [](const hir::BinaryExpr&) { return false; },
          [](const hir::ConditionalExpr&) { return false; },
          [](const hir::AssignExpr&) { return false; },
          [](const hir::IncDecExpr&) { return false; },
          [](const hir::CallExpr&) { return false; },
          [](const hir::CalleeDefaultExpr&) { return false; },
          [](const hir::ConversionExpr&) { return false; },
          [](const hir::ConstantExpr&) { return false; },
          [](const hir::ValueRangeExpr&) { return false; },
          [](const hir::InsideExpr&) { return false; },
          [&](const hir::ElementSelectExpr& e) {
            return PartsMayBeRandom(w, HirExpr(w, e.base_value).type) &&
                   NamesVariable(w, e.base_value);
          },
          [](const hir::RangeSelectExpr&) { return false; },
          [&](const hir::MemberAccessExpr& e) {
            return PartsMayBeRandom(w, HirExpr(w, e.base_value).type) &&
                   NamesVariable(w, e.base_value);
          },
          [](const hir::ClassPropertyAccessExpr&) { return true; },
          [](const hir::InterfaceMemberAccessExpr&) { return false; },
          [](const hir::InterfaceInstanceAccessExpr&) { return false; },
          [](const hir::ConcatExpr&) { return false; },
          [](const hir::StreamingConcatExpr&) { return false; },
          [](const hir::ReplicationExpr&) { return false; },
          [](const hir::AssignmentPatternExpr&) { return false; },
          [](const hir::AssignmentPatternReplicationExpr&) { return false; },
          [](const hir::DynamicArrayNewExpr&) { return false; },
          [](const hir::ClassNewExpr&) { return false; },
          [](const hir::AssociativeAssignmentPatternExpr&) { return false; },
          [](const hir::AssignmentPatternKeyedExpr&) { return false; },
          [](const hir::TaggedUnionExpr&) { return false; },
          [](const hir::DynamicCastExpr&) { return false; },
          [](const hir::CovergroupNewExpr&) { return false; },
          [](const hir::CovergroupMethodCallExpr&) { return false; },
          [](const hir::CovergroupOptionsExpr&) { return false; },
          [](const hir::RandomizeExpr&) { return false; },
          [](const hir::RandModeSetExpr&) { return false; },
          [](const hir::RandModeGetExpr&) { return false; },
          [](const hir::ConstraintModeSetExpr&) { return false; },
          [](const hir::ConstraintModeGetExpr&) { return false; }},
      expr.data);
}

// Whether the expression is an element or an index a reduction's `with`
// clause binds (LRM 18.5.7.2).
auto IsIterationBinding(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const auto* primary = std::get_if<hir::PrimaryExpr>(&HirExpr(w, id).data);
  return primary != nullptr &&
         std::holds_alternative<hir::IterationBindingRef>(primary->data);
}

// Whether anything under the expression is a variable of the problem, which
// is what makes it more than a value to evaluate where the constraint is.
auto MentionsVariable(const ConstraintWriter& w, hir::ExprId id) -> bool;

// Whether reaching the part `id` selects reads a variable of the problem
// anywhere but at the value its selects begin from: in a position, or in what
// that value is computed by. A part of a value no random variable lies in is
// then still one the constraint decides, and cannot be read as it is now.
auto SelectReadsAVariable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const auto base_reads = [&](hir::ExprId base) {
    return SelectReadsAVariable(w, base);
  };
  const auto computed = [&] { return MentionsVariable(w, id); };
  return std::visit(
      Overloaded{
          [](const hir::PrimaryExpr&) { return false; },
          [&](const hir::ElementSelectExpr& e) {
            return MentionsVariable(w, e.index) || base_reads(e.base_value);
          },
          [&](const hir::RangeSelectExpr& e) {
            bool bounds_read = false;
            hir::ReachRangeBounds(
                e.bounds, [&](hir::ExprId bound, hir::OperandSlot) {
                  bounds_read = bounds_read || MentionsVariable(w, bound);
                });
            return bounds_read || base_reads(e.base_value);
          },
          [&](const hir::MemberAccessExpr& e) {
            return base_reads(e.base_value);
          },
          // A property is reached on the object its handle names, which is
          // where the selects begin.
          [&](const hir::ClassPropertyAccessExpr& e) {
            return base_reads(e.base_value);
          },
          [&](const hir::UnaryExpr&) { return computed(); },
          [&](const hir::BinaryExpr&) { return computed(); },
          [&](const hir::ConditionalExpr&) { return computed(); },
          [&](const hir::AssignExpr&) { return computed(); },
          [&](const hir::IncDecExpr&) { return computed(); },
          [&](const hir::CallExpr&) { return computed(); },
          [&](const hir::CalleeDefaultExpr&) { return computed(); },
          [&](const hir::ConversionExpr&) { return computed(); },
          [&](const hir::ConstantExpr&) { return computed(); },
          [&](const hir::ValueRangeExpr&) { return computed(); },
          [&](const hir::InsideExpr&) { return computed(); },
          [&](const hir::InterfaceMemberAccessExpr&) { return computed(); },
          [&](const hir::InterfaceInstanceAccessExpr&) { return computed(); },
          [&](const hir::ConcatExpr&) { return computed(); },
          [&](const hir::StreamingConcatExpr&) { return computed(); },
          [&](const hir::ReplicationExpr&) { return computed(); },
          [&](const hir::AssignmentPatternExpr&) { return computed(); },
          [&](const hir::AssignmentPatternReplicationExpr&) {
            return computed();
          },
          [&](const hir::DynamicArrayNewExpr&) { return computed(); },
          [&](const hir::ClassNewExpr&) { return computed(); },
          [&](const hir::AssociativeAssignmentPatternExpr&) {
            return computed();
          },
          [&](const hir::AssignmentPatternKeyedExpr&) { return computed(); },
          [&](const hir::TaggedUnionExpr&) { return computed(); },
          [&](const hir::DynamicCastExpr&) { return computed(); },
          [&](const hir::CovergroupNewExpr&) { return computed(); },
          [&](const hir::CovergroupMethodCallExpr&) { return computed(); },
          [&](const hir::CovergroupOptionsExpr&) { return computed(); },
          [&](const hir::RandomizeExpr&) { return computed(); },
          [&](const hir::RandModeSetExpr&) { return computed(); },
          [&](const hir::RandModeGetExpr&) { return computed(); },
          [&](const hir::ConstraintModeSetExpr&) { return computed(); },
          [&](const hir::ConstraintModeGetExpr&) { return computed(); }},
      HirExpr(w, id).data);
}

// The array `id` asks the size of, where it is `size()` of an array that is a
// variable of the problem (LRM 18.5.7.1): a size the call may choose.
auto SizedArray(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId> {
  const auto* call = std::get_if<hir::CallExpr>(&HirExpr(w, id).data);
  if (call == nullptr) {
    return std::nullopt;
  }
  const auto* method = std::get_if<hir::BuiltinMethodRef>(&call->callee);
  if (method == nullptr || method->method != support::BuiltinFn::kSize ||
      !method->receiver.has_value() || !NamesVariable(w, *method->receiver)) {
    return std::nullopt;
  }
  return method->receiver;
}

// The call `id` is and the array it reduces, where it is `sum()`,
// `product()`, `and()`, `or()` or `xor()` of an array that is a variable of
// the problem (LRM 18.5.7.2): a value its elements decide.
struct Reduction {
  const hir::ArrayIteratorMethodRef* method;
  hir::ExprId array;
};

auto ReducedArray(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<Reduction> {
  const auto* call = std::get_if<hir::CallExpr>(&HirExpr(w, id).data);
  if (call == nullptr || call->arguments.empty() ||
      !call->arguments.front().has_value()) {
    return std::nullopt;
  }
  const auto* method = std::get_if<hir::ArrayIteratorMethodRef>(&call->callee);
  if (method == nullptr || !NamesVariable(w, *call->arguments.front())) {
    return std::nullopt;
  }
  switch (method->method) {
    case hir::ArrayIteratorMethod::kSum:
    case hir::ArrayIteratorMethod::kProduct:
    case hir::ArrayIteratorMethod::kAnd:
    case hir::ArrayIteratorMethod::kOr:
    case hir::ArrayIteratorMethod::kXor:
      return Reduction{.method = method, .array = *call->arguments.front()};
    case hir::ArrayIteratorMethod::kSort:
    case hir::ArrayIteratorMethod::kRsort:
    case hir::ArrayIteratorMethod::kFind:
    case hir::ArrayIteratorMethod::kFindIndex:
    case hir::ArrayIteratorMethod::kFindFirst:
    case hir::ArrayIteratorMethod::kFindFirstIndex:
    case hir::ArrayIteratorMethod::kFindLast:
    case hir::ArrayIteratorMethod::kFindLastIndex:
    case hir::ArrayIteratorMethod::kMin:
    case hir::ArrayIteratorMethod::kMax:
    case hir::ArrayIteratorMethod::kUnique:
    case hir::ArrayIteratorMethod::kUniqueIndex:
    case hir::ArrayIteratorMethod::kMap:
      return std::nullopt;
  }
  throw InternalError("ReducedArray: unknown array method");
}

// The expressions directly under `id` a variable of the problem may stand in:
// the operands of an operator, a select's subject and index, and the
// arguments of a call.
auto Operands(const ConstraintWriter& w, hir::ExprId id)
    -> std::vector<hir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  return std::visit(
      Overloaded{
          [](const hir::PrimaryExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::UnaryExpr& e) -> std::vector<hir::ExprId> {
            return {e.operand};
          },
          [](const hir::BinaryExpr& e) -> std::vector<hir::ExprId> {
            return {e.lhs, e.rhs};
          },
          [](const hir::ConditionalExpr& e) -> std::vector<hir::ExprId> {
            std::vector<hir::ExprId> out;
            for (const hir::ConditionClause& clause : e.conditions) {
              out.push_back(clause.expr);
            }
            out.push_back(e.then_value);
            out.push_back(e.else_value);
            return out;
          },
          [](const hir::AssignExpr&) -> std::vector<hir::ExprId> { return {}; },
          [](const hir::IncDecExpr&) -> std::vector<hir::ExprId> { return {}; },
          [](const hir::CallExpr& e) -> std::vector<hir::ExprId> {
            std::vector<hir::ExprId> out;
            for (const std::optional<hir::ExprId>& argument : e.arguments) {
              if (argument.has_value()) out.push_back(*argument);
            }
            return out;
          },
          [](const hir::CalleeDefaultExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ConversionExpr& e) -> std::vector<hir::ExprId> {
            return {e.operand};
          },
          [](const hir::ConstantExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ValueRangeExpr& e) -> std::vector<hir::ExprId> {
            std::vector<hir::ExprId> out;
            if (e.lo.has_value()) out.push_back(*e.lo);
            if (e.hi.has_value()) out.push_back(*e.hi);
            return out;
          },
          [](const hir::InsideExpr& e) -> std::vector<hir::ExprId> {
            std::vector<hir::ExprId> out{e.lhs};
            out.insert(out.end(), e.items.begin(), e.items.end());
            return out;
          },
          [](const hir::ElementSelectExpr& e) -> std::vector<hir::ExprId> {
            return {e.base_value, e.index};
          },
          [](const hir::RangeSelectExpr& e) -> std::vector<hir::ExprId> {
            return {e.base_value};
          },
          [](const hir::MemberAccessExpr& e) -> std::vector<hir::ExprId> {
            return {e.base_value};
          },
          [](const hir::ClassPropertyAccessExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::InterfaceMemberAccessExpr&)
              -> std::vector<hir::ExprId> { return {}; },
          [](const hir::InterfaceInstanceAccessExpr&)
              -> std::vector<hir::ExprId> { return {}; },
          [](const hir::ConcatExpr& e) -> std::vector<hir::ExprId> {
            return e.operands;
          },
          [](const hir::StreamingConcatExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ReplicationExpr& e) -> std::vector<hir::ExprId> {
            return {e.concat};
          },
          [](const hir::AssignmentPatternExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::AssignmentPatternReplicationExpr&)
              -> std::vector<hir::ExprId> { return {}; },
          [](const hir::DynamicArrayNewExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ClassNewExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::AssociativeAssignmentPatternExpr&)
              -> std::vector<hir::ExprId> { return {}; },
          [](const hir::AssignmentPatternKeyedExpr&)
              -> std::vector<hir::ExprId> { return {}; },
          [](const hir::TaggedUnionExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::DynamicCastExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::CovergroupNewExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::CovergroupMethodCallExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::CovergroupOptionsExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::RandomizeExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::RandModeSetExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::RandModeGetExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ConstraintModeSetExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ConstraintModeGetExpr&) -> std::vector<hir::ExprId> {
            return {};
          }},
      expr.data);
}

auto MentionsVariable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  if (NamesVariable(w, id) || SizedArray(w, id).has_value() ||
      ReducedArray(w, id).has_value() || IsIterationBinding(w, id)) {
    return true;
  }
  return std::ranges::any_of(Operands(w, id), [&](hir::ExprId operand) {
    return MentionsVariable(w, operand);
  });
}

auto Term(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId>;

auto ReductionTerm(
    const ConstraintWriter& w, hir::ExprId id, const Reduction& reduction)
    -> diag::Result<mir::ExprId>;

// A value the constraint reads that no variable stands in, evaluated where
// the constraint is.
auto ConstantTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  if (!IsIntegral(w, id)) {
    return Unsupported(expr.span, "a value that is not integral");
  }
  auto value = w.Lowerer().LowerExpr(expr, w.Frame());
  if (!value) return std::unexpected(std::move(value.error()));
  return w.Term(
      BuiltinFn::kConstraintConstant, {w.Block().Add(*std::move(value))});
}

// A constant term of `width` bits holding `value`, for the arithmetic a select
// does on a position.
auto NumberTerm(const ConstraintWriter& w, std::int64_t value) -> mir::ExprId {
  const mir::TypeId type = w.Unit().types.Intern(
      mir::Type{mir::IntegralType{
          .bit_width = 64,
          .signedness = mir::Signedness::kSigned,
          .state_kind = mir::IntegralStateKind::kTwoState}});
  const mir::ExprId literal = mir::BuildIntegralLiteral(
      w.Unit(), w.Block(), type,
      mir::IntegralConstant{
          .value_words = {static_cast<std::uint64_t>(value)},
          .state_words = {}});
  return w.Term(BuiltinFn::kConstraintConstant, {literal});
}

// The term of an expression read as a position: its value at 64 bits, signed,
// so the arithmetic of a select on it cannot wrap.
auto PositionTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  auto term = Term(w, id);
  if (!term) return term;
  return w.Term(
      BuiltinFn::kConstraintResize,
      {*term, w.Machine(64), w.Bool(IsSigned(w, id))});
}

// The value the storage a named variable names holds now, and, where it is an
// array whose size the program chooses, how many elements it holds now (LRM
// 7.5.2, 7.10.2.1), as a machine count.
auto ValueOf(const ConstraintWriter& w, const NamedReference& named)
    -> mir::ExprId {
  return w.Block().Read(named.Storage(w.Unit(), w.Block()));
}
auto CountOf(const ConstraintWriter& w, const NamedReference& named)
    -> mir::ExprId {
  mir::Builder block = w.Block();
  return BuildToInt64Call(
      w.Unit(), block,
      block.Add(BuildBuiltinMethodCall(
          w.Unit(), block, BuiltinFn::kSize, named.Storage(w.Unit(), block), {},
          w.Unit().builtins.int_type)));
}

// The storage `at` names, of `value_type`, bound to a reference as a `ref`
// formal of that type takes one (LRM 13.5.2).
auto ReferenceBound(
    const ConstraintWriter& w, const AccessPath& at, mir::TypeId value_type)
    -> NamedReference {
  const mir::TypeId reference_type =
      *ParamTypeOf(w.Unit(), value_type, hir::ParamDirection::kRef);
  const mir::LocalId reference = w.Bind(
      reference_type,
      AtType(
          w.Unit(), w.Block(), PathReference(w.Unit(), w.Block(), at),
          reference_type));
  return NamedReference{
      .local = reference, .reference_type = reference_type, .type = value_type};
}

// The storage `at` names, bound to a reference at the type it holds.
auto ReferenceBound(const ConstraintWriter& w, const AccessPath& at)
    -> NamedReference {
  return ReferenceBound(w, at, PathValueType(w.Unit(), w.Block().Body(), at));
}

// A reference to the storage `id` names.
auto NameVariable(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<NamedReference> {
  const hir::Expr& expr = HirExpr(w, id);
  auto path = w.Lowerer().LowerLhsExpr(expr, w.Frame());
  if (!path) return std::unexpected(std::move(path.error()));
  return ReferenceBound(w, *path, MirTypeOf(w, id));
}

// The variable the source declares that the part `at` reaches lies in (LRM
// 18.4): a property or a variable, or a member of a structure one is, reached
// by the steps that name storage of its own.
auto DeclaredVariableOf(const AccessPath& at) -> AccessPath {
  AccessPath declared{.owner = at.owner, .descent = {}};
  for (const DescentStep& step : at.descent) {
    if (!std::holds_alternative<StepToComponent>(step.to)) {
      break;
    }
    declared.descent.Append(step);
  }
  return declared;
}

// The variables the part `at`, of the HIR type `type`, stands for: itself, or,
// where it is an unpacked structure, each member at any depth, each a
// variable of its own (LRM 18.4), as a call naming a structure without a
// member names every member (LRM 18.8).
auto VariablesNamed(
    const ConstraintWriter& w, const AccessPath& at, hir::TypeId type)
    -> std::vector<AccessPath> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  const hir::Type& held = unit_lowerer.Hir().types.Get(type);
  const auto* declared = held.As<hir::UnpackedStructType>();
  if (declared == nullptr) {
    return {at};
  }
  const hir::UnpackedStructDefinition& structure =
      unit_lowerer.Hir().DefinitionOf(*declared);
  std::vector<AccessPath> out;
  for (std::uint32_t i = 0; i < structure.fields.size(); ++i) {
    const hir::TypeId member = structure.fields[i].type;
    AccessPath deeper = at;
    deeper.descent.Append(MemberStep(
        unit_lowerer, w.Block(), held, base::ComponentIndex{.value = i},
        unit_lowerer.TranslateType(member)));
    std::ranges::move(
        VariablesNamed(w, deeper, member), std::back_inserter(out));
  }
  return out;
}

// What `rand_mode()` names (LRM 18.8): the random variable the class declares
// as a reference, and the positions of the part the call names within it,
// none for the whole and an element's at any depth, as machine numbers. A
// mode is kept for the variable and those positions, which an element keeps
// when an array holding it moves.
struct NamedModeVariable {
  mir::ExprId declared;
  mir::ExprId positions;
};

// Each random variable `id` names (LRM 18.8).
auto NameModeVariables(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<std::vector<NamedModeVariable>> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  auto path = w.Lowerer().LowerLhsExpr(HirExpr(w, id), w.Frame());
  if (!path) return std::unexpected(std::move(path.error()));
  const SettledPath settled =
      SettledForRead(unit_lowerer.Unit(), w.Frame(), *std::move(path));
  const auto bind = [&](const AccessPath& at) {
    return ReferenceBound(w, at).Reference(block);
  };
  // The position of each element the steps past the variable's own name, at
  // any depth, which is all a mode is kept by; nothing where a step past an
  // element names a member of it, a part a mode is not yet kept for.
  const auto positions_of =
      [&](const AccessPath& at) -> std::optional<mir::ExprId> {
    const std::span<const DescentStep> past =
        at.descent.Steps().subspan(DeclaredVariableOf(at).descent.size());
    if (!std::ranges::all_of(past, [](const DescentStep& step) {
          return std::holds_alternative<StepToElement>(step.to);
        })) {
      return std::nullopt;
    }
    std::vector<mir::ExprId> positions;
    for (const DescentStep& step : past) {
      positions.push_back(BuildToInt64Call(
          unit, block, std::get<StepToElement>(step.to).position));
    }
    return mir::BuildMachineIntArray(unit, block, std::move(positions));
  };
  std::vector<NamedModeVariable> out;
  for (const AccessPath& at :
       VariablesNamed(w, NamedIn(unit, settled, block), HirExpr(w, id).type)) {
    const std::optional<mir::ExprId> positions = positions_of(at);
    if (!positions.has_value()) {
      return diag::Fail(
          HirExpr(w, id).span, diag::DiagCode::kUnsupportedExpressionForm,
          "the mode of a member of an element of an array of structures is "
          "not yet supported");
    }
    out.push_back(
        NamedModeVariable{
            .declared = bind(DeclaredVariableOf(at)), .positions = *positions});
  }
  return out;
}

// A variable of the problem, through a reference to its storage, with the value
// it holds now.
auto VariableTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  if (!IsIntegral(w, id)) {
    return Unsupported(
        HirExpr(w, id).span, "a random variable that is not integral");
  }
  auto named = NameVariable(w, id);
  if (!named) return std::unexpected(std::move(named.error()));
  return w.Term(
      BuiltinFn::kConstraintVariable,
      {named->Reference(w.Block()), ValueOf(w, *named)});
}

// Each variable of the problem the operands of `id` name, wanted ahead of the
// constraints `id` enters (LRM 18.5.11).
auto WantVariables(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<void> {
  for (const hir::ExprId operand : Operands(w, id)) {
    if (NamesVariable(w, operand)) {
      auto term = VariableTerm(w, operand);
      if (!term) return std::unexpected(std::move(term.error()));
      w.Effect(BuiltinFn::kConstraintWant, {*term});
    } else if (MentionsVariable(w, operand)) {
      if (auto r = WantVariables(w, operand); !r) return r;
    }
  }
  return {};
}

// Whether `id` names a variable of the problem, or a part of one its selects
// reach: an element, a member, or bits.
auto NamesPartOfVariable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  if (NamesVariable(w, id)) {
    return true;
  }
  const hir::Expr& expr = HirExpr(w, id);
  if (const auto* e = std::get_if<hir::ElementSelectExpr>(&expr.data)) {
    return NamesPartOfVariable(w, e->base_value);
  }
  if (const auto* e = std::get_if<hir::RangeSelectExpr>(&expr.data)) {
    return NamesPartOfVariable(w, e->base_value);
  }
  if (const auto* e = std::get_if<hir::MemberAccessExpr>(&expr.data)) {
    return NamesPartOfVariable(w, e->base_value);
  }
  return false;
}

// A select reaching a part: the value it selects from, and the positions it is
// taken at -- an element's index, or a part-select's bounds.
struct ReachingSelect {
  hir::ExprId from;
  std::vector<hir::ExprId> positions;
};

// The selects reaching `id`, from the outermost in, through the handles the
// way to it reads as well: a member, of a value or of an object, is reached
// at no position, and which object a handle names is decided by the selects
// reaching the handle.
auto SelectsReaching(const ConstraintWriter& w, hir::ExprId id)
    -> std::vector<ReachingSelect> {
  std::vector<ReachingSelect> out;
  for (std::optional<hir::ExprId> at = id; at.has_value();) {
    const hir::Expr& expr = HirExpr(w, *at);
    at.reset();
    if (const auto* e = std::get_if<hir::ElementSelectExpr>(&expr.data)) {
      out.push_back({.from = e->base_value, .positions = {e->index}});
      at = e->base_value;
    } else if (const auto* e = std::get_if<hir::RangeSelectExpr>(&expr.data)) {
      ReachingSelect select{.from = e->base_value, .positions = {}};
      hir::ReachRangeBounds(
          e->bounds, [&](hir::ExprId bound, hir::OperandSlot) {
            select.positions.push_back(bound);
          });
      out.push_back(std::move(select));
      at = e->base_value;
    } else if (const auto* e = std::get_if<hir::MemberAccessExpr>(&expr.data)) {
      at = e->base_value;
    } else if (
        const auto* e = std::get_if<hir::ClassPropertyAccessExpr>(&expr.data)) {
      at = e->base_value;
    }
  }
  return out;
}

// The positions the selects reaching `id` are taken at, from the outermost in.
auto SelectPositions(const ConstraintWriter& w, hir::ExprId id)
    -> std::vector<hir::ExprId> {
  std::vector<hir::ExprId> out;
  for (const ReachingSelect& select : SelectsReaching(w, id)) {
    std::ranges::copy(select.positions, std::back_inserter(out));
  }
  return out;
}

// What the name `id` reaches, settled: the path, the storage of its own it
// lies in (LRM 18.4), and, where it selects bits of that storage, the run it
// selects, or an unnumbered part where those lie at no position.
struct StorageNamed {
  AccessPath settled;
  AccessPath storage;
  std::optional<std::expected<PositionsOfPart, UnnumberedPart>> bits;
};

auto NameStorage(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<StorageNamed> {
  auto path = w.Lowerer().LowerLhsExpr(HirExpr(w, id), w.Frame());
  if (!path) return std::unexpected(std::move(path.error()));
  AccessPath settled = Settled(w.Unit(), w.Frame(), *std::move(path));
  AccessPath storage = StorageOf(settled);
  std::optional<std::expected<PositionsOfPart, UnnumberedPart>> bits;
  if (!settled.descent.WithinValue().empty()) {
    bits = PositionsWithinStorage(w.Unit(), w.Frame(), settled);
  }
  return StorageNamed{
      .settled = std::move(settled),
      .storage = std::move(storage),
      .bits = std::move(bits)};
}

// Whether anything under the expression is an element or an index a
// reduction's `with` clause binds (LRM 18.5.7.2).
auto ReadsIteration(const ConstraintWriter& w, hir::ExprId id) -> bool {
  if (IsIterationBinding(w, id)) {
    return true;
  }
  return std::ranges::any_of(Operands(w, id), [&](hir::ExprId operand) {
    return ReadsIteration(w, operand);
  });
}

// The value the selects reaching `id` select from at a position a reduction's
// `with` clause binds, the innermost such select's, where one does: the part
// they reach is a different one for each element, and lies in that value.
auto SelectedPerElement(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId> {
  std::optional<hir::ExprId> found;
  for (const ReachingSelect& select : SelectsReaching(w, id)) {
    if (std::ranges::any_of(select.positions, [&](hir::ExprId position) {
          return ReadsIteration(w, position);
        })) {
      found = select.from;
    }
  }
  return found;
}

// The primaries the name `id` stands for in an ordering, a `disable soft` or a
// soft constraint's own text (LRM 18.5.9, 18.5.13.2), each held in a local:
// the size of an array, which an ordering may name as a variable (LRM 18.5.9);
// the bits of integral storage of its own the name reaches, within the
// variable the source declares; and otherwise every part of each declared
// variable it reaches -- a whole array, each member of a structure -- or of
// the one it lies in. Where a position a select reaches bits or an array by is
// one a variable of the problem decides, the problem is told of it, since the
// part is settled only once the call's answer is; a value that is not integral
// is never chosen (LRM 18.4).
auto PrimariesOf(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = w.Unit();
  const auto bind = [&](const AccessPath& at) {
    return ReferenceBound(w, at).Reference(w.Block());
  };
  const auto add = [&](BuiltinFn fn, std::vector<mir::ExprId> operands) {
    out.push_back(
        w.Bind(unit.builtins.machine_int64, w.Term(fn, std::move(operands))));
    return out.back();
  };
  const auto every_part = [&](const AccessPath& at) {
    add(BuiltinFn::kConstraintPrimaryEveryPart, {bind(DeclaredVariableOf(at))});
  };
  const auto placed_by = [&](mir::LocalId primary,
                             hir::ExprId reached) -> diag::Result<void> {
    for (const hir::ExprId position : SelectPositions(w, reached)) {
      if (!IsIntegral(w, position) || !MentionsVariable(w, position)) {
        continue;
      }
      auto term = Term(w, position);
      if (!term) return std::unexpected(std::move(term.error()));
      w.Effect(
          BuiltinFn::kConstraintPrimaryPlacedBy, {w.ReadTerm(primary), *term});
    }
    return {};
  };
  // A member of a tagged union lies under the union's tag, not in storage of
  // its own, so no reference names it (LRM 7.3.2, 13.5.2).
  const auto lent = [](const AccessPath& storage) {
    return LendableSteps(storage) == storage.descent.size();
  };
  if (const std::optional<hir::ExprId> array = SizedArray(w, id)) {
    auto named = NameStorage(w, *array);
    if (!named) return std::unexpected(std::move(named.error()));
    if (!lent(named->storage)) {
      every_part(named->settled);
      return {};
    }
    return placed_by(
        add(BuiltinFn::kConstraintPrimarySize,
            {bind(DeclaredVariableOf(named->settled)), bind(named->settled)}),
        *array);
  }
  auto named = NameStorage(w, id);
  if (!named) return std::unexpected(std::move(named.error()));
  if (!IsIntegral(w, id)) {
    for (const AccessPath& at :
         VariablesNamed(w, named->settled, HirExpr(w, id).type)) {
      every_part(at);
    }
    return {};
  }
  const mir::Type& stored =
      unit.types.Get(PathValueType(unit, w.Block().Body(), named->storage));
  const bool numbered = !named->bits.has_value() || named->bits->has_value();
  if (!stored.IsIntegral() || !numbered || !lent(named->storage)) {
    every_part(named->settled);
    return {};
  }
  mir::ExprId first = w.Machine(0);
  mir::ExprId count =
      w.Machine(static_cast<std::int64_t>(stored.Integral().bit_width));
  if (named->bits.has_value()) {
    first = (*named->bits)->reached_first;
    count = (*named->bits)->reached_count;
  }
  return placed_by(
      add(BuiltinFn::kConstraintPrimaryBits,
          {first, count, bind(DeclaredVariableOf(named->settled)),
           bind(named->storage)}),
      id);
}

// The primaries the expression `id` names directly (LRM 18.5.13.2): each
// variable of the problem it reads or part of one it selects; an array's
// size; and every part of an array it reduces, with what the reduction's
// `with` clause reads, where a part selected at a position the clause binds
// stands for the value it is selected from. Each also names what the
// positions it is reached at read.
auto NamedDirectly(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out)
    -> diag::Result<void> {
  const auto at_positions = [&](hir::ExprId reached) -> diag::Result<void> {
    for (const hir::ExprId position : SelectPositions(w, reached)) {
      if (auto r = NamedDirectly(w, position, out); !r) return r;
    }
    return {};
  };
  if (const std::optional<hir::ExprId> array = SizedArray(w, id)) {
    if (auto r = PrimariesOf(w, id, out); !r) return r;
    return at_positions(*array);
  }
  if (const std::optional<Reduction> reduction = ReducedArray(w, id)) {
    if (auto r = PrimariesOf(w, reduction->array, out); !r) return r;
    if (auto r = at_positions(reduction->array); !r) return r;
    std::vector<hir::ExprId> read;
    if (reduction->method->with_clause.has_value()) {
      read.push_back(reduction->method->with_clause->expr);
    }
    for (const hir::ExprId operand : Operands(w, id)) {
      if (operand != reduction->array) {
        read.push_back(operand);
      }
    }
    for (const hir::ExprId operand : read) {
      if (auto r = NamedDirectly(w, operand, out); !r) return r;
    }
    return {};
  }
  if (!NamesPartOfVariable(w, id)) {
    for (const hir::ExprId operand : Operands(w, id)) {
      if (!MentionsVariable(w, operand)) {
        continue;
      }
      if (auto r = NamedDirectly(w, operand, out); !r) return r;
    }
    return {};
  }
  if (const std::optional<hir::ExprId> whole = SelectedPerElement(w, id)) {
    if (auto r = NamedDirectly(w, *whole, out); !r) return r;
  } else if (auto r = PrimariesOf(w, id, out); !r) {
    return r;
  }
  return at_positions(id);
}

// The primaries `primaries` hold, as the list a soft constraint names.
auto PrimaryList(
    const ConstraintWriter& w, std::span<const mir::LocalId> primaries)
    -> mir::ExprId {
  std::vector<mir::ExprId> parts;
  for (const mir::LocalId primary : primaries) {
    parts.push_back(w.ReadTerm(primary));
  }
  return mir::BuildMachineIntArray(w.Unit(), w.Block(), std::move(parts));
}

// The part of an integral value at `position` bits from its least significant
// end, `width` bits wide.
auto PartTerm(
    const ConstraintWriter& w, mir::ExprId whole, mir::ExprId position,
    std::int64_t width) -> mir::ExprId {
  const mir::ExprId shifted = w.Term(
      BuiltinFn::kConstraintShiftRight, {whole, position, w.Bool(false)});
  return w.Term(
      BuiltinFn::kConstraintResize, {shifted, w.Machine(width), w.Bool(false)});
}

// The position, as a term, the index term `index` names under `map`, moved by
// `shift` positions: the mapping a select's receiver states for every lowering
// of a select, applied in the solver's arithmetic, as `WrapIndexAsPosition`
// applies it in MIR's.
auto PositionUnder(
    const ConstraintWriter& w, const PositionMap& map, mir::ExprId index,
    std::int64_t shift) -> mir::ExprId {
  mir::ExprId position = index;
  if (map.reversed) {
    position = w.Term(
        BuiltinFn::kConstraintSubtract, {NumberTerm(w, map.origin), position});
  } else if (map.origin != 0) {
    position = w.Term(
        BuiltinFn::kConstraintSubtract, {position, NumberTerm(w, map.origin)});
  }
  if (map.step != 1) {
    position = w.Term(
        BuiltinFn::kConstraintMultiply, {position, NumberTerm(w, map.step)});
  }
  if (shift != 0) {
    position =
        w.Term(BuiltinFn::kConstraintAdd, {position, NumberTerm(w, shift)});
  }
  return position;
}

// The receiver a select of `base` numbers its parts by.
auto MapOfSelected(const ConstraintWriter& w, hir::ExprId base) -> PositionMap {
  return PositionMapOf(w.Lowerer().Owner(), HirExpr(w, base).type);
}

auto SelectTerm(
    const ConstraintWriter& w, hir::ExprId id, const hir::RangeSelectExpr& sel)
    -> diag::Result<mir::ExprId> {
  auto whole = Term(w, sel.base_value);
  if (!whole) return whole;
  const PositionMap map = MapOfSelected(w, sel.base_value);
  const SliceStart<hir::ExprId> start =
      SliceStartOf(sel.bounds, map, SliceCount(w.Unit(), MirTypeOf(w, id)));
  auto index = PositionTerm(w, start.index);
  if (!index) return index;
  return PartTerm(
      w, *whole, PositionUnder(w, map, *index, start.shift), WidthOf(w, id));
}

auto UnaryTerm(const ConstraintWriter& w, const hir::UnaryExpr& e)
    -> diag::Result<mir::ExprId> {
  auto a = Term(w, e.operand);
  if (!a) return a;
  switch (e.op) {
    case hir::UnaryOp::kPlus:
      return *a;
    case hir::UnaryOp::kMinus:
      return w.Term(BuiltinFn::kConstraintNegate, {*a});
    case hir::UnaryOp::kBitwiseNot:
      return w.Term(BuiltinFn::kConstraintBitwiseNot, {*a});
    case hir::UnaryOp::kLogicalNot:
      return w.Term(BuiltinFn::kConstraintLogicalNot, {*a});
    case hir::UnaryOp::kReductionAnd:
      return w.Term(BuiltinFn::kConstraintReduceAnd, {*a});
    case hir::UnaryOp::kReductionOr:
      return w.Term(BuiltinFn::kConstraintReduceOr, {*a});
    case hir::UnaryOp::kReductionXor:
      return w.Term(BuiltinFn::kConstraintReduceXor, {*a});
    case hir::UnaryOp::kReductionNand:
      return w.Term(
          BuiltinFn::kConstraintBitwiseNot,
          {w.Term(BuiltinFn::kConstraintReduceAnd, {*a})});
    case hir::UnaryOp::kReductionNor:
      return w.Term(
          BuiltinFn::kConstraintBitwiseNot,
          {w.Term(BuiltinFn::kConstraintReduceOr, {*a})});
    case hir::UnaryOp::kReductionXnor:
      return w.Term(
          BuiltinFn::kConstraintBitwiseNot,
          {w.Term(BuiltinFn::kConstraintReduceXor, {*a})});
  }
  throw InternalError("UnaryTerm: unknown unary operator");
}

// `base ** exponent` by squaring: each bit of the exponent multiplies in the
// square it stands for where it is set.
auto PowerTerm(
    const ConstraintWriter& w, mir::ExprId base, mir::ExprId exponent,
    std::int64_t width, std::int64_t exponent_width) -> mir::ExprId {
  const mir::LocalId result = w.Bind(
      w.Unit().builtins.machine_int64,
      w.Term(
          BuiltinFn::kConstraintResize,
          {NumberTerm(w, 1), w.Machine(width), w.Bool(false)}));
  mir::LocalId square = w.Bind(w.Unit().builtins.machine_int64, base);
  const mir::LocalId bits = w.Bind(w.Unit().builtins.machine_int64, exponent);
  for (std::int64_t k = 0; k < exponent_width; ++k) {
    const mir::ExprId bit = w.Term(
        BuiltinFn::kConstraintSlice,
        {w.ReadTerm(bits), w.Machine(k), w.Machine(1)});
    const mir::ExprId times = w.Term(
        BuiltinFn::kConstraintMultiply,
        {w.ReadTerm(result), w.ReadTerm(square)});
    const mir::ExprId target =
        w.Block().LocalPlace(result, w.Unit().builtins.machine_int64);
    const mir::ExprId selected =
        w.Term(BuiltinFn::kConstraintSelect, {bit, times, w.ReadTerm(result)});
    w.Block().AppendStmt(
        mir::ExprStmt{
            .expr = w.Block().Add(
                mir::MakeAssignExpr(w.Unit().builtins, target, selected))});
    square = w.Bind(
        w.Unit().builtins.machine_int64,
        w.Term(
            BuiltinFn::kConstraintMultiply,
            {w.ReadTerm(square), w.ReadTerm(square)}));
  }
  return w.ReadTerm(result);
}

auto BinaryTerm(
    const ConstraintWriter& w, hir::ExprId id, const hir::BinaryExpr& e)
    -> diag::Result<mir::ExprId> {
  auto a = Term(w, e.lhs);
  if (!a) return a;
  auto b = Term(w, e.rhs);
  if (!b) return b;
  const bool is_signed = IsSigned(w, e.lhs) && IsSigned(w, e.rhs);
  const auto two = [&](BuiltinFn fn, mir::ExprId x, mir::ExprId y) {
    return w.Term(fn, {x, y});
  };
  const auto signed_two = [&](BuiltinFn fn, mir::ExprId x, mir::ExprId y) {
    return w.Term(fn, {x, y, w.Bool(is_signed)});
  };
  const auto negate = [&](mir::ExprId x) {
    return w.Term(BuiltinFn::kConstraintLogicalNot, {x});
  };
  switch (e.op) {
    case hir::BinaryOp::kAdd:
      return two(BuiltinFn::kConstraintAdd, *a, *b);
    case hir::BinaryOp::kSub:
      return two(BuiltinFn::kConstraintSubtract, *a, *b);
    case hir::BinaryOp::kMul:
      return two(BuiltinFn::kConstraintMultiply, *a, *b);
    case hir::BinaryOp::kDiv:
      return signed_two(BuiltinFn::kConstraintDivide, *a, *b);
    case hir::BinaryOp::kMod:
      return signed_two(BuiltinFn::kConstraintRemainder, *a, *b);
    case hir::BinaryOp::kPower: {
      const std::int64_t width = WidthOf(w, id);
      const std::int64_t exponent_width = WidthOf(w, e.rhs);
      return PowerTerm(w, *a, *b, width, exponent_width);
    }
    case hir::BinaryOp::kBitwiseAnd:
      return two(BuiltinFn::kConstraintBitwiseAnd, *a, *b);
    case hir::BinaryOp::kBitwiseOr:
      return two(BuiltinFn::kConstraintBitwiseOr, *a, *b);
    case hir::BinaryOp::kBitwiseXor:
      return two(BuiltinFn::kConstraintBitwiseXor, *a, *b);
    case hir::BinaryOp::kBitwiseXnor:
      return w.Term(
          BuiltinFn::kConstraintBitwiseNot,
          {two(BuiltinFn::kConstraintBitwiseXor, *a, *b)});
    // Constraints are two-state (LRM 18.3), where the case and wildcard
    // equalities are the equality.
    case hir::BinaryOp::kEquality:
    case hir::BinaryOp::kCaseEquality:
    case hir::BinaryOp::kWildcardEquality:
      return two(BuiltinFn::kConstraintEqual, *a, *b);
    case hir::BinaryOp::kInequality:
    case hir::BinaryOp::kCaseInequality:
    case hir::BinaryOp::kWildcardInequality:
      return negate(two(BuiltinFn::kConstraintEqual, *a, *b));
    case hir::BinaryOp::kLessThan:
      return signed_two(BuiltinFn::kConstraintLess, *a, *b);
    case hir::BinaryOp::kGreaterThan:
      return signed_two(BuiltinFn::kConstraintLess, *b, *a);
    case hir::BinaryOp::kLessEqual:
      return negate(signed_two(BuiltinFn::kConstraintLess, *b, *a));
    case hir::BinaryOp::kGreaterEqual:
      return negate(signed_two(BuiltinFn::kConstraintLess, *a, *b));
    case hir::BinaryOp::kLogicalAnd:
      return two(BuiltinFn::kConstraintLogicalAnd, *a, *b);
    case hir::BinaryOp::kLogicalOr:
      return two(BuiltinFn::kConstraintLogicalOr, *a, *b);
    case hir::BinaryOp::kLogicalImplication:
      return two(BuiltinFn::kConstraintLogicalOr, negate(*a), *b);
    case hir::BinaryOp::kLogicalEquivalence: {
      const mir::ExprId lhs = w.Term(BuiltinFn::kConstraintReduceOr, {*a});
      const mir::ExprId rhs = w.Term(BuiltinFn::kConstraintReduceOr, {*b});
      return two(BuiltinFn::kConstraintEqual, lhs, rhs);
    }
    case hir::BinaryOp::kLogicalShiftLeft:
    case hir::BinaryOp::kArithmeticShiftLeft:
      return two(BuiltinFn::kConstraintShiftLeft, *a, *b);
    case hir::BinaryOp::kLogicalShiftRight:
      return w.Term(BuiltinFn::kConstraintShiftRight, {*a, *b, w.Bool(false)});
    case hir::BinaryOp::kArithmeticShiftRight:
      return w.Term(
          BuiltinFn::kConstraintShiftRight,
          {*a, *b, w.Bool(IsSigned(w, e.lhs))});
  }
  throw InternalError("BinaryTerm: unknown binary operator");
}

// The term of `id` at `width` bits, extended as its own type is signed.
auto AtWidth(const ConstraintWriter& w, hir::ExprId id, std::int64_t width)
    -> diag::Result<mir::ExprId> {
  auto term = Term(w, id);
  if (!term) return term;
  return w.Term(
      BuiltinFn::kConstraintResize,
      {*term, w.Machine(width), w.Bool(IsSigned(w, id))});
}

// The elements of the array `array_id` names, folded into one term from
// `start`: `fold` answers the term after one more element, given the term so
// far and the element, as a term, and its index in the coordinates the array
// was declared with.
struct FoldedElement {
  const ConstraintWriter* writer = nullptr;
  const WalkFrame* frame = nullptr;
  mir::ExprId so_far;
  mir::LocalId element;
  mir::LocalId index;
};
auto FoldElements(
    const ConstraintWriter& w, hir::ExprId array_id, mir::ExprId start,
    const std::function<diag::Result<mir::ExprId>(const FoldedElement&)>& fold)
    -> diag::Result<mir::ExprId>;

// Whether `id` is an unpacked array whose elements a constraint can walk.
auto IsArray(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const hir::Type& type =
      w.Lowerer().Owner().Hir().types.Get(HirExpr(w, id).type);
  return type.Is<hir::UnpackedArrayType>() ||
         type.Is<hir::DynamicArrayType>() || type.Is<hir::QueueType>();
}

auto InsideTerm(const ConstraintWriter& w, const hir::InsideExpr& e)
    -> diag::Result<mir::ExprId> {
  auto subject = Term(w, e.lhs);
  if (!subject) return subject;
  const mir::LocalId held = w.Bind(w.Unit().builtins.machine_int64, *subject);
  const std::int64_t width = WidthOf(w, e.lhs);
  const bool is_signed = IsSigned(w, e.lhs);
  const auto at_width = [&](hir::ExprId id) { return AtWidth(w, id, width); };
  std::optional<mir::ExprId> any;
  for (const hir::ExprId item : e.items) {
    mir::ExprId matches{};
    if (const auto* range =
            std::get_if<hir::ValueRangeExpr>(&HirExpr(w, item).data)) {
      std::vector<mir::ExprId> holds;
      if (range->lo.has_value()) {
        auto lo = at_width(*range->lo);
        if (!lo) return lo;
        holds.push_back(w.Term(
            BuiltinFn::kConstraintLogicalNot,
            {w.Term(
                BuiltinFn::kConstraintLess,
                {w.ReadTerm(held), *lo, w.Bool(is_signed)})}));
      }
      if (range->hi.has_value()) {
        auto hi = at_width(*range->hi);
        if (!hi) return hi;
        holds.push_back(w.Term(
            BuiltinFn::kConstraintLogicalNot,
            {w.Term(
                BuiltinFn::kConstraintLess,
                {*hi, w.ReadTerm(held), w.Bool(is_signed)})}));
      }
      matches = holds.empty() ? NumberTerm(w, 1) : holds.front();
      for (std::size_t i = 1; i < holds.size(); ++i) {
        matches = w.Term(BuiltinFn::kConstraintLogicalAnd, {matches, holds[i]});
      }
    } else if (IsArray(w, item)) {
      // An unpacked array in the set stands for each of its elements (LRM
      // 11.4.13).
      const mir::Type& element =
          w.Unit().types.Get(w.Lowerer().Owner().TranslateType(ChosenValueType(
              w.Lowerer().Owner().Hir().types, HirExpr(w, item).type)));
      const bool element_signed =
          element.Integral().signedness == mir::Signedness::kSigned;
      const mir::ExprId none = NumberTerm(w, 0);
      auto found = FoldElements(
          w, item, none,
          [&](const FoldedElement& e) -> diag::Result<mir::ExprId> {
            const mir::ExprId value = e.writer->Term(
                BuiltinFn::kConstraintResize,
                {e.writer->ReadTerm(e.element), e.writer->Machine(width),
                 e.writer->Bool(element_signed)});
            return e.writer->Term(
                BuiltinFn::kConstraintLogicalOr,
                {e.so_far, e.writer->Term(
                               BuiltinFn::kConstraintEqual,
                               {e.writer->ReadTerm(held), value})});
          });
      if (!found) return found;
      matches = *found;
    } else {
      auto value = at_width(item);
      if (!value) return value;
      matches = w.Term(BuiltinFn::kConstraintEqual, {w.ReadTerm(held), *value});
    }
    any = any.has_value()
              ? w.Term(BuiltinFn::kConstraintLogicalOr, {*any, matches})
              : matches;
  }
  return any.has_value() ? *any
                         : w.Term(
                               BuiltinFn::kConstraintResize,
                               {NumberTerm(w, 0), w.Machine(1), w.Bool(false)});
}

auto Term(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  if (NamesVariable(w, id)) {
    return VariableTerm(w, id);
  }
  if (const auto* primary = std::get_if<hir::PrimaryExpr>(&HirExpr(w, id).data);
      primary != nullptr) {
    if (const auto* bound =
            std::get_if<hir::IterationBindingRef>(&primary->data)) {
      return w.IterationTerm(*bound);
    }
  }
  if (const std::optional<Reduction> reduction = ReducedArray(w, id)) {
    return ReductionTerm(w, id, *reduction);
  }
  if (const std::optional<hir::ExprId> array = SizedArray(w, id)) {
    auto named = NameVariable(w, *array);
    if (!named) return std::unexpected(std::move(named.error()));
    return w.Term(
        BuiltinFn::kConstraintArraySize,
        {named->Reference(w.Block()), CountOf(w, *named)});
  }
  if (!MentionsVariable(w, id)) {
    return ConstantTerm(w, id);
  }
  const hir::Expr& expr = HirExpr(w, id);
  // A select of a value that is no integral value, where the select names no
  // variable of the problem, is of a part no random variable lies in -- within
  // a union (LRM 18.4), a character of a string -- which the constraint reads
  // as it is now, where nothing it reaches it by is the problem's to decide. A
  // select of an integral value is bits of the term for that value.
  const auto held_part = [&](hir::ExprId base) { return !IsIntegral(w, base); };
  const auto held_value = [&]() -> diag::Result<mir::ExprId> {
    if (SelectReadsAVariable(w, id)) {
      return Unsupported(
          expr.span,
          "reaching a part of a value no random variable lies in at a "
          "position a variable of the problem decides");
    }
    return ConstantTerm(w, id);
  };
  return std::visit(
      Overloaded{
          [&](const hir::UnaryExpr& e) { return UnaryTerm(w, e); },
          [&](const hir::BinaryExpr& e) { return BinaryTerm(w, id, e); },
          [&](const hir::ConditionalExpr& e) -> diag::Result<mir::ExprId> {
            std::optional<mir::ExprId> condition;
            for (const hir::ConditionClause& clause : e.conditions) {
              if (clause.pattern.has_value()) {
                return Unsupported(expr.span, "a pattern-matching condition");
              }
              auto truth = Term(w, clause.expr);
              if (!truth) return truth;
              condition = condition.has_value()
                              ? w.Term(
                                    BuiltinFn::kConstraintLogicalAnd,
                                    {*condition, *truth})
                              : *truth;
            }
            auto then_term = Term(w, e.then_value);
            if (!then_term) return then_term;
            auto else_term = Term(w, e.else_value);
            if (!else_term) return else_term;
            return w.Term(
                BuiltinFn::kConstraintSelect,
                {*condition, *then_term, *else_term});
          },
          [&](const hir::ConversionExpr& e) -> diag::Result<mir::ExprId> {
            if (!IsIntegral(w, e.operand) || !IsIntegral(w, id)) {
              return Unsupported(
                  expr.span, "a conversion that is not integral");
            }
            auto operand = Term(w, e.operand);
            if (!operand) return operand;
            return w.Term(
                BuiltinFn::kConstraintResize,
                {*operand, w.Machine(WidthOf(w, id)),
                 w.Bool(IsSigned(w, e.operand))});
          },
          [&](const hir::InsideExpr& e) { return InsideTerm(w, e); },
          [&](const hir::ConcatExpr& e) -> diag::Result<mir::ExprId> {
            std::optional<mir::ExprId> joined;
            for (const hir::ExprId operand : e.operands) {
              auto part = Term(w, operand);
              if (!part) return part;
              joined =
                  joined.has_value()
                      ? w.Term(
                            BuiltinFn::kConstraintConcatenate, {*joined, *part})
                      : *part;
            }
            return *joined;
          },
          [&](const hir::ElementSelectExpr& e) -> diag::Result<mir::ExprId> {
            if (held_part(e.base_value)) {
              return held_value();
            }
            auto whole = Term(w, e.base_value);
            if (!whole) return whole;
            auto index = PositionTerm(w, e.index);
            if (!index) return index;
            return PartTerm(
                w, *whole,
                PositionUnder(w, MapOfSelected(w, e.base_value), *index, 0),
                WidthOf(w, id));
          },
          [&](const hir::RangeSelectExpr& e) -> diag::Result<mir::ExprId> {
            if (held_part(e.base_value)) {
              return held_value();
            }
            return SelectTerm(w, id, e);
          },
          // LRM 18.5.11: a function is called before the constraints its
          // answer enters are solved, and the answer is a value they read;
          // the variables it is handed are chosen first, so the call reads
          // them as chosen.
          [&](const hir::CallExpr&) -> diag::Result<mir::ExprId> {
            if (auto r = WantVariables(w, id); !r) {
              return std::unexpected(std::move(r.error()));
            }
            return ConstantTerm(w, id);
          },
          [&](const hir::MemberAccessExpr& e) -> diag::Result<mir::ExprId> {
            if (held_part(e.base_value)) {
              return held_value();
            }
            // A member lies where the packed aggregate's projection puts it
            // (LRM 7.2.1, 7.3.1). A tagged union's member is reached through a
            // check of its tag where the tag has bits (LRM 11.9), which no
            // constraint carries out yet.
            const PackedProjection projection = ProjectPackedAggregate(
                w.Lowerer().Owner(), w.Lowerer().Owner().Hir().types.Get(
                                         HirExpr(w, e.base_value).type));
            if (projection.tag_bits != 0) {
              return Unsupported(expr.span, "a member of a tagged union");
            }
            auto whole = Term(w, e.base_value);
            if (!whole) return whole;
            return PartTerm(
                w, *whole,
                NumberTerm(
                    w,
                    static_cast<std::int64_t>(
                        projection.members.at(e.field_index.value).bit_offset)),
                WidthOf(w, id));
          },
          // A name, a constant and a property are either a variable of the
          // problem or a value the constraint reads, which are answered above.
          [](const hir::PrimaryExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          [&](const hir::AssignExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an assignment");
          },
          [&](const hir::IncDecExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an increment or a decrement");
          },
          [](const hir::CalleeDefaultExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: an omitted argument's default stands only in the call "
                "omitting it -- please report this as a bug");
          },
          [](const hir::ConstantExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          [&](const hir::ValueRangeExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(
                expr.span, "a value range outside a set membership");
          },
          [](const hir::ClassPropertyAccessExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          [&](const hir::InterfaceMemberAccessExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a member of an interface");
          },
          [&](const hir::InterfaceInstanceAccessExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an interface instance");
          },
          [&](const hir::StreamingConcatExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a streaming concatenation");
          },
          [&](const hir::ReplicationExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a replication");
          },
          [&](const hir::AssignmentPatternExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an assignment pattern");
          },
          [&](const hir::AssignmentPatternReplicationExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an assignment pattern");
          },
          [&](const hir::DynamicArrayNewExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a new[] expression");
          },
          [&](const hir::ClassNewExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a new expression");
          },
          [&](const hir::AssociativeAssignmentPatternExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an assignment pattern");
          },
          [&](const hir::AssignmentPatternKeyedExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an assignment pattern");
          },
          [&](const hir::TaggedUnionExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a tagged union expression");
          },
          [&](const hir::DynamicCastExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a dynamic cast");
          },
          [&](const hir::CovergroupNewExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a covergroup construction");
          },
          [&](const hir::CovergroupMethodCallExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a covergroup method call");
          },
          [&](const hir::CovergroupOptionsExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a covergroup's options");
          },
          [&](const hir::RandomizeExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a call of randomize()");
          },
          [&](const hir::RandModeSetExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "rand_mode()");
          },
          [&](const hir::RandModeGetExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "rand_mode()");
          },
          [&](const hir::ConstraintModeSetExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "constraint_mode()");
          },
          [&](const hir::ConstraintModeGetExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "constraint_mode()");
          }},
      expr.data);
}

// `array.sum()` and its kin (LRM 18.5.7.2): the operation folded over a term
// per element, starting from what it leaves a value as, each element's term
// the element itself or what the `with` clause makes of it, at the width of
// the call's own type. The elements are counted where the description is
// stated, so a size a constraint chose is the one counted (LRM 18.5.7.1).
auto FoldElements(
    const ConstraintWriter& w, hir::ExprId array_id, mir::ExprId start,
    const std::function<diag::Result<mir::ExprId>(const FoldedElement&)>& fold)
    -> diag::Result<mir::ExprId> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  const mir::LocalId acc = w.Bind(unit.builtins.machine_int64, start);

  // Which positions the array has, and the index each stands for in the
  // coordinates the array was declared with, which is what `item.index` is.
  const hir::Expr& array = HirExpr(w, array_id);
  const hir::Type& array_type = unit_lowerer.Hir().types.Get(array.type);
  std::optional<hir::TypeId> element;
  std::int64_t left = 0;
  std::int64_t step = 1;
  std::optional<std::int64_t> fixed;
  if (const auto* fixed_array = array_type.As<hir::UnpackedArrayType>()) {
    element = fixed_array->element_type;
    left = fixed_array->dim.left;
    step = fixed_array->dim.left <= fixed_array->dim.right ? 1 : -1;
    fixed = std::abs(fixed_array->dim.right - fixed_array->dim.left) + 1;
  } else if (const auto* dynamic = array_type.As<hir::DynamicArrayType>()) {
    element = dynamic->element_type;
  } else if (const auto* queue = array_type.As<hir::QueueType>()) {
    element = queue->element_type;
  } else {
    return Unsupported(array.span, "this kind of array");
  }
  auto path = w.Lowerer().LowerAccessPath(array, w.Frame());
  if (!path) return std::unexpected(std::move(path.error()));
  const SettledPath settled =
      SettledForRead(unit_lowerer.Unit(), w.Frame(), *std::move(path));
  const mir::ExprId count =
      fixed.has_value()
          ? mir::BuildIntLiteral(unit, block, *fixed)
          : block.Add(BuildBuiltinMethodCall(
                unit, block, BuiltinFn::kSize,
                PathValue(unit, block, NamedIn(unit, settled, block)), {},
                unit.builtins.int_type));
  const mir::LocalId position =
      w.Frame().bindings->DeclareAnonymous(unit.builtins.int_type);

  mir::Block pass;
  mir::Builder pass_builder = block.Into(pass);
  const WalkFrame at = w.Frame().WithBlock(&pass);
  const auto read_position = [&] {
    return pass_builder.ReadLocal(position, unit.builtins.int_type);
  };
  const mir::ExprId index =
      left == 0 && step == 1
          ? read_position()
          : pass_builder.Add(
                mir::Expr{
                    .data =
                        mir::BinaryExpr{
                            .op = mir::BinaryOp::kAdd,
                            .lhs =
                                mir::BuildIntLiteral(unit, pass_builder, left),
                            .rhs =
                                step == 1
                                    ? read_position()
                                    : pass_builder.Add(
                                          mir::Expr{
                                              .data =
                                                  mir::UnaryExpr{
                                                      .op =
                                                          mir::UnaryOp::kMinus,
                                                      .operand =
                                                          read_position()},
                                              .type = unit.builtins.int_type})},
                    .type = unit.builtins.int_type});
  const mir::LocalId index_local =
      at.bindings->DeclareAnonymous(unit.builtins.int_type);
  pass_builder.AppendStmt(
      mir::LocalDeclStmt{.target = index_local, .init = index});
  const mir::TypeId element_type = unit_lowerer.TranslateType(*element);
  const AccessPath array_path = NamedIn(unit, settled, pass_builder);
  const DescentStep to_element = ElementStep(
      unit_lowerer, pass_builder, array.type,
      pass_builder.ReadLocal(index_local, unit.builtins.int_type),
      element_type);
  const AccessPath element_path = DescendInto(array_path, to_element);
  const ConstraintWriter in_pass(w.Lowerer(), at);
  const mir::TypeId reference_type =
      *ParamTypeOf(unit, element_type, hir::ParamDirection::kRef);
  const mir::LocalId reference = in_pass.Bind(
      reference_type,
      AtType(
          unit, pass_builder, PathReference(unit, pass_builder, element_path),
          reference_type));
  const mir::ExprId element_term = in_pass.Term(
      BuiltinFn::kConstraintVariable,
      {pass_builder.ReadLocal(reference, reference_type),
       pass_builder.Read(pass_builder.Add(pass_builder.WrapperContents(
           unit.types, pass_builder.ReadLocal(reference, reference_type),
           element_type)))});
  const mir::LocalId element_local =
      in_pass.Bind(unit.builtins.machine_int64, element_term);
  auto next = fold(
      FoldedElement{
          .writer = &in_pass,
          .frame = &at,
          .so_far = in_pass.ReadTerm(acc),
          .element = element_local,
          .index = index_local});
  if (!next) return next;
  pass_builder.AppendStmt(
      mir::ExprStmt{
          .expr = pass_builder.Add(
              mir::MakeAssignExpr(
                  unit.builtins,
                  pass_builder.LocalPlace(acc, unit.builtins.machine_int64),
                  *next))});
  const mir::BlockId body = block.AddScope(std::move(pass));
  block.AppendStmt(
      BuildCountingLoopStmt(unit, w.Frame(), block, count, position, body));
  return w.ReadTerm(acc);
}

auto ReductionTerm(
    const ConstraintWriter& w, hir::ExprId id, const Reduction& reduction)
    -> diag::Result<mir::ExprId> {
  const std::int64_t width = WidthOf(w, id);
  const auto at_width = [&](mir::ExprId term, bool is_signed) {
    return w.Term(
        BuiltinFn::kConstraintResize,
        {term, w.Machine(width), w.Bool(is_signed)});
  };
  const mir::ExprId zero = at_width(NumberTerm(w, 0), false);
  BuiltinFn fold{};
  mir::ExprId start{};
  switch (reduction.method->method) {
    case hir::ArrayIteratorMethod::kSum:
      fold = BuiltinFn::kConstraintAdd;
      start = zero;
      break;
    case hir::ArrayIteratorMethod::kProduct:
      fold = BuiltinFn::kConstraintMultiply;
      start = at_width(NumberTerm(w, 1), false);
      break;
    case hir::ArrayIteratorMethod::kAnd:
      fold = BuiltinFn::kConstraintBitwiseAnd;
      start = w.Term(BuiltinFn::kConstraintBitwiseNot, {zero});
      break;
    case hir::ArrayIteratorMethod::kOr:
      fold = BuiltinFn::kConstraintBitwiseOr;
      start = zero;
      break;
    case hir::ArrayIteratorMethod::kXor:
      fold = BuiltinFn::kConstraintBitwiseXor;
      start = zero;
      break;
    case hir::ArrayIteratorMethod::kSort:
    case hir::ArrayIteratorMethod::kRsort:
    case hir::ArrayIteratorMethod::kFind:
    case hir::ArrayIteratorMethod::kFindIndex:
    case hir::ArrayIteratorMethod::kFindFirst:
    case hir::ArrayIteratorMethod::kFindFirstIndex:
    case hir::ArrayIteratorMethod::kFindLast:
    case hir::ArrayIteratorMethod::kFindLastIndex:
    case hir::ArrayIteratorMethod::kMin:
    case hir::ArrayIteratorMethod::kMax:
    case hir::ArrayIteratorMethod::kUnique:
    case hir::ArrayIteratorMethod::kUniqueIndex:
    case hir::ArrayIteratorMethod::kMap:
      throw InternalError("ReductionTerm: a method that reduces nothing");
  }
  return FoldElements(
      w, reduction.array, start,
      [&](const FoldedElement& e) -> diag::Result<mir::ExprId> {
        const mir::TypeId int_type = e.writer->Unit().builtins.int_type;
        mir::ExprId item{};
        if (reduction.method->with_clause.has_value()) {
          const ConstraintWriter bound = w.Iterating(
              *e.frame,
              ConstraintWriter::Iteration{
                  .clause = reduction.method->with_clause->id,
                  .element = e.element,
                  .index = e.writer->Bind(
                      e.writer->Unit().builtins.machine_int64,
                      e.writer->Term(
                          BuiltinFn::kConstraintConstant,
                          {e.writer->Block().ReadLocal(e.index, int_type)}))});
          auto term = Term(bound, reduction.method->with_clause->expr);
          if (!term) return term;
          item = bound.Term(
              BuiltinFn::kConstraintResize,
              {*term, bound.Machine(width),
               bound.Bool(
                   IsSigned(bound, reduction.method->with_clause->expr))});
        } else {
          item = e.writer->Term(
              BuiltinFn::kConstraintResize,
              {e.writer->ReadTerm(e.element), e.writer->Machine(width),
               e.writer->Bool(false)});
        }
        return e.writer->Term(fold, {e.so_far, item});
      });
}

// A constraint (LRM 18.5, 18.7) is stated to the problem of the call of
// `randomize()` that reaches it, as the calls describing it: each operand that
// names storage is a variable of the problem, each operator one of its
// operations, and each constraint a requirement or a preference. A value the
// constraint reads that names no storage is evaluated where the constraint is
// and handed over as a constant. The constraints under `id` are appended to
// the writer's block, each holding where `guard` does where one is: a
// constraint under an implication or a condition holds where that condition
// does.
auto LowerConstraintInto(
    const ConstraintWriter& w, hir::ConstraintId id,
    std::optional<mir::LocalId> guard) -> diag::Result<void>;

// The same for `constraint`, written where `w` is, which is where the source
// wrote it.
auto LowerConstraintInto(
    const ConstraintWriter& w, const hir::Constraint& constraint,
    std::optional<mir::LocalId> guard) -> diag::Result<void>;

auto Guarded(
    const ConstraintWriter& w, std::optional<mir::LocalId> guard,
    mir::ExprId condition) -> mir::ExprId {
  if (!guard.has_value()) {
    return condition;
  }
  return w.Term(
      BuiltinFn::kConstraintLogicalOr,
      {w.Term(BuiltinFn::kConstraintLogicalNot, {w.ReadTerm(*guard)}),
       condition});
}

auto Within(
    const ConstraintWriter& w, std::optional<mir::LocalId> guard,
    mir::ExprId condition) -> mir::LocalId {
  const mir::ExprId truth = w.Term(BuiltinFn::kConstraintReduceOr, {condition});
  return w.Bind(
      w.Unit().builtins.machine_int64,
      guard.has_value()
          ? w.Term(
                BuiltinFn::kConstraintLogicalAnd, {w.ReadTerm(*guard), truth})
          : truth);
}

auto LowerConstraintInto(
    const ConstraintWriter& w, hir::ConstraintId id,
    std::optional<mir::LocalId> guard) -> diag::Result<void> {
  const hir::Constraint& constraint = w.Lowerer().HirBody().constraints.Get(id);
  return LowerConstraintInto(
      w.Within(w.Frame().WithSpan(constraint.span), {}), constraint, guard);
}

auto LowerConstraintInto(
    const ConstraintWriter& w, const hir::Constraint& constraint,
    std::optional<mir::LocalId> guard) -> diag::Result<void> {
  return std::visit(
      Overloaded{
          [&](const hir::ConstraintList& c) -> diag::Result<void> {
            for (const hir::ConstraintId item : c.items) {
              if (auto r = LowerConstraintInto(w, item, guard); !r) return r;
            }
            return {};
          },
          // LRM 18.5.13.2: a soft constraint names what its own expression
          // reads, never the condition it is under.
          [&](const hir::ExpressionConstraint& c) -> diag::Result<void> {
            auto term = Term(w, c.condition);
            if (!term) return std::unexpected(std::move(term.error()));
            if (!c.is_soft) {
              w.Effect(
                  BuiltinFn::kConstraintRequire, {Guarded(w, guard, *term)});
              return {};
            }
            std::vector<mir::LocalId> named;
            if (auto r = NamedDirectly(w, c.condition, named); !r) {
              return r;
            }
            w.Effect(
                BuiltinFn::kConstraintPrefer,
                {Guarded(w, guard, *term), PrimaryList(w, named)});
            return {};
          },
          // LRM 18.5.3: each item's bounds at the subject's width, compared
          // as the subject is, and its weight as the value it reads. A soft
          // one names its subject and what its items read (LRM 18.5.13.2).
          [&](const hir::DistConstraint& c) -> diag::Result<void> {
            auto subject = Term(w, c.subject);
            if (!subject) return std::unexpected(std::move(subject.error()));
            const std::int64_t width = WidthOf(w, c.subject);
            std::vector<mir::ExprId> operands{
                *subject,
                guard.has_value() ? w.ReadTerm(*guard) : NumberTerm(w, 1),
                w.Bool(IsSigned(w, c.subject))};
            if (c.is_soft) {
              std::vector<hir::ExprId> read{c.subject};
              for (const hir::DistItem& item : c.items) {
                read.push_back(item.low);
                if (item.high.has_value()) read.push_back(*item.high);
                if (item.weight.has_value()) read.push_back(*item.weight);
              }
              if (c.default_weight.has_value()) {
                read.push_back(*c.default_weight);
              }
              std::vector<mir::LocalId> named;
              for (const hir::ExprId expr : read) {
                if (auto r = NamedDirectly(w, expr, named); !r) {
                  return r;
                }
              }
              operands.push_back(PrimaryList(w, named));
            }
            const mir::LocalId distribution = w.Bind(
                w.Unit().builtins.machine_int64,
                w.Term(
                    c.is_soft ? BuiltinFn::kConstraintSoftDistribution
                              : BuiltinFn::kConstraintDistribution,
                    std::move(operands)));
            const auto weight_of = [&](std::optional<hir::ExprId> weight)
                -> diag::Result<mir::ExprId> {
              return weight.has_value()
                         ? Term(w, *weight)
                         : diag::Result<mir::ExprId>{NumberTerm(w, 1)};
            };
            for (const hir::DistItem& item : c.items) {
              auto low = AtWidth(w, item.low, width);
              if (!low) return std::unexpected(std::move(low.error()));
              const mir::LocalId held_low =
                  w.Bind(w.Unit().builtins.machine_int64, *low);
              mir::ExprId high = w.ReadTerm(held_low);
              if (item.high.has_value()) {
                auto upper = AtWidth(w, *item.high, width);
                if (!upper) return std::unexpected(std::move(upper.error()));
                high = *upper;
              }
              auto weight = weight_of(item.weight);
              if (!weight) return std::unexpected(std::move(weight.error()));
              w.Effect(
                  BuiltinFn::kConstraintDistributionItem,
                  {w.ReadTerm(distribution), w.ReadTerm(held_low), high,
                   *weight, w.Bool(!item.weight_per_range)});
            }
            if (c.default_weight.has_value()) {
              auto weight = weight_of(c.default_weight);
              if (!weight) return std::unexpected(std::move(weight.error()));
              w.Effect(
                  BuiltinFn::kConstraintDistributionDefault,
                  {w.ReadTerm(distribution), *weight});
            }
            return {};
          },
          [&](const hir::ImplicationConstraint& c) -> diag::Result<void> {
            auto predicate = Term(w, c.predicate);
            if (!predicate)
              return std::unexpected(std::move(predicate.error()));
            return LowerConstraintInto(w, c.body, Within(w, guard, *predicate));
          },
          [&](const hir::ConditionalConstraint& c) -> diag::Result<void> {
            auto predicate = Term(w, c.predicate);
            if (!predicate)
              return std::unexpected(std::move(predicate.error()));
            const mir::LocalId held =
                w.Bind(w.Unit().builtins.machine_int64, *predicate);
            if (auto r = LowerConstraintInto(
                    w, c.then_body, Within(w, guard, w.ReadTerm(held)));
                !r) {
              return r;
            }
            if (!c.else_body.has_value()) {
              return {};
            }
            return LowerConstraintInto(
                w, *c.else_body,
                Within(
                    w, guard,
                    w.Term(
                        BuiltinFn::kConstraintLogicalNot, {w.ReadTerm(held)})));
          },
          // LRM 18.5.4: an array stands for each of its elements, which
          // only the running program counts.
          [&](const hir::UniquenessConstraint& c) -> diag::Result<void> {
            const mir::LocalId set = w.Bind(
                w.Unit().builtins.machine_int64,
                w.Term(BuiltinFn::kConstraintUniqueSet, {}));
            for (const hir::ExprId item : c.items) {
              if (IsIntegral(w, item)) {
                auto term = Term(w, item);
                if (!term) return std::unexpected(std::move(term.error()));
                w.Effect(
                    BuiltinFn::kConstraintUniqueMember,
                    {w.ReadTerm(set), *term});
                continue;
              }
              auto named = NameVariable(w, item);
              if (!named) return std::unexpected(std::move(named.error()));
              AppendRandomWalk(
                  w.Unit(), w.Block(), [&] { return w.Problem(); },
                  BuiltinFn::kConstraintUniqueArray, {w.ReadTerm(set)}, *named);
            }
            w.Effect(
                BuiltinFn::kConstraintUniqueRequire,
                {w.ReadTerm(set),
                 guard.has_value() ? w.ReadTerm(*guard) : NumberTerm(w, 1)});
            return {};
          },
          // LRM 18.5.7: the body once for each tuple of indices, in the loops
          // a `foreach` statement over the array has.
          [&](const hir::ForeachConstraint& c) -> diag::Result<void> {
            auto loops = LowerForeachLoops(
                w.Lowerer(), w.Frame(), std::nullopt, c.array, c.loop_vars,
                [&](const WalkFrame& at,
                    BreakTarget&) -> diag::Result<mir::Block> {
                  mir::Block pass;
                  if (auto r = LowerConstraintInto(
                          w.Within(at.WithBlock(&pass), c.loop_vars), c.body,
                          guard);
                      !r) {
                    return std::unexpected(std::move(r.error()));
                  }
                  return pass;
                });
            if (!loops) return std::unexpected(std::move(loops.error()));
            w.Block().AppendStmt(*std::move(loops));
            return {};
          },
          // LRM 18.5.9: every item of the first list before every item of
          // the second.
          [&](const hir::SolveBeforeConstraint& c) -> diag::Result<void> {
            const auto primaries = [&](std::span<const hir::ExprId> items)
                -> diag::Result<std::vector<mir::LocalId>> {
              std::vector<mir::LocalId> out;
              for (const hir::ExprId item : items) {
                if (auto r = PrimariesOf(w, item, out); !r) {
                  return std::unexpected(std::move(r.error()));
                }
              }
              return out;
            };
            auto before = primaries(c.solve);
            if (!before) return std::unexpected(std::move(before.error()));
            auto after = primaries(c.after);
            if (!after) return std::unexpected(std::move(after.error()));
            for (const mir::LocalId b : *before) {
              for (const mir::LocalId a : *after) {
                w.Effect(
                    BuiltinFn::kConstraintSolveBefore,
                    {w.ReadTerm(b), w.ReadTerm(a)});
              }
            }
            return {};
          },
          // LRM 18.5.13.2: a whole array or structure names every part of
          // it. An element that is itself an array or a structure lies at
          // positions no primary keeps apart from the rest of its array. A
          // disable under a condition drops only where the condition holds.
          [&](const hir::DisableSoftConstraint& c) -> diag::Result<void> {
            if (!IsIntegral(w, c.target) &&
                !SelectPositions(w, c.target).empty()) {
              return diag::Fail(
                  HirExpr(w, c.target).span,
                  diag::DiagCode::kUnsupportedExpressionForm,
                  "'disable soft' naming an element that is an array or a "
                  "structure is not yet supported");
            }
            std::vector<mir::LocalId> targets;
            if (auto r = PrimariesOf(w, c.target, targets); !r) return r;
            for (const mir::LocalId target : targets) {
              w.Effect(
                  BuiltinFn::kConstraintDisableSoft,
                  {w.ReadTerm(target),
                   guard.has_value() ? w.ReadTerm(*guard) : NumberTerm(w, 1)});
            }
            return {};
          }},
      constraint.data);
}

auto ListVariables(
    const ConstraintWriter& w, std::span<const hir::ExprId> variables)
    -> diag::Result<void> {
  for (const hir::ExprId variable : variables) {
    // A listed array is each of its elements (LRM 18.11).
    UnitLowerer& unit_lowerer = w.Lowerer().Owner();
    const mir::TypeId chosen = unit_lowerer.TranslateType(
        ChosenValueType(unit_lowerer.Hir().types, HirExpr(w, variable).type));
    if (!w.Unit().types.Get(chosen).IsIntegral()) {
      return diag::Fail(
          HirExpr(w, variable).span, diag::DiagCode::kUnsupportedExpressionForm,
          "randomizing a listed variable that is not integral, or an array of "
          "integral values, is not yet supported");
    }
    // A variable is named by the storage of its own the select reaches, and a
    // select of bits of it, which the front end accepts as an extension,
    // chooses only those bits of that storage.
    auto reached = NameStorage(w, variable);
    if (!reached) return std::unexpected(std::move(reached.error()));
    const NamedReference named = ReferenceBound(w, reached->storage);
    BuiltinFn listed = BuiltinFn::kRandomizeList;
    std::vector<mir::ExprId> chosen_bits;
    const std::optional<mir::ExprId> members = ChosenMembers(
        w.Lowerer().Owner(), w.Block(), HirExpr(w, variable).type);
    if (reached->bits.has_value()) {
      // A select naming bits that lie at no position -- an index with an
      // unknown bit, or past the vector (LRM 11.5.1) -- names none, and the
      // call chooses none of them.
      const std::expected<PositionsOfPart, UnnumberedPart>& bits =
          *reached->bits;
      if (!bits.has_value() || members.has_value()) {
        return diag::Fail(
            HirExpr(w, variable).span,
            diag::DiagCode::kUnsupportedExpressionForm,
            "randomizing a listed part of a variable other than its bits, or "
            "bits of an enumerated type, is not yet supported");
      }
      listed = BuiltinFn::kRandomizeListBits;
      chosen_bits = {bits->reached_first, bits->reached_count};
    }
    if (members.has_value()) {
      w.Effect(
          BuiltinFn::kConstraintMembers,
          {named.Reference(w.Block()), *members});
    }
    AppendRandomWalk(
        w.Unit(), w.Block(), [&] { return w.Problem(); }, listed,
        std::move(chosen_bits), named);
  }
  return {};
}

auto OnArgument(const ConstraintWriter& w, hir::ExprId on)
    -> diag::Result<mir::ExprId> {
  auto value = w.Lowerer().LowerExpr(HirExpr(w, on), w.Frame());
  if (!value) return std::unexpected(std::move(value.error()));
  return ReduceToCondition(
      w.Unit(), w.Block(), w.Block().Add(*std::move(value)));
}

// The object a call acts on, as the value reaching it, read where a variable
// holds it.
auto ObjectArgument(const ConstraintWriter& w, hir::ExprId object)
    -> diag::Result<mir::ExprId> {
  auto value = w.Lowerer().LowerExpr(HirExpr(w, object), w.Frame());
  if (!value) return std::unexpected(std::move(value.error()));
  return w.Block().AsValue(w.Unit().types, w.Block().Add(*std::move(value)));
}

auto StringArgument(const ConstraintWriter& w, const std::string& text)
    -> mir::ExprId {
  return BuildStringValueExpr(w.Unit(), w.Block(), text);
}

auto StaticKey(
    const ConstraintWriter& w, const hir::StaticConstraintBlockMode& mode)
    -> std::string {
  return StaticConstraintModeKey(
      w.Lowerer().Owner().Hir(), mode.introducer, mode.block);
}

}  // namespace

auto LowerConstraintStmt(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    std::optional<std::string> label, const hir::ConstraintStmt& stmt)
    -> diag::Result<mir::Stmt> {
  mir::Block body;
  if (auto r = LowerConstraintInto(
          ConstraintWriter(lowerer, frame.WithBlock(&body)), stmt.constraints,
          std::nullopt);
      !r) {
    return std::unexpected(std::move(r.error()));
  }
  const mir::BlockId scope = frame.Builder().AddScope(std::move(body));
  return mir::Stmt{
      .label = std::move(label), .data = mir::BlockStmt{.scope = scope}};
}

auto LowerRandomizeExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandomizeExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter outer(lowerer, steps.Frame());
  mir::CompilationUnit& unit = outer.Unit();
  std::optional<mir::LocalId> object;
  std::optional<mir::LocalId> problem;
  std::vector<hir::ExprId> listed;
  auto begun = std::visit(
      Overloaded{
          [&](const hir::RandomizedClassObject& target) -> diag::Result<void> {
            auto handle = ObjectArgument(outer, target.object);
            if (!handle) return std::unexpected(std::move(handle.error()));
            const mir::TypeId handle_type = outer.Block().Get(*handle).type;
            object = outer.Bind(handle_type, *handle);
            const BuiltinFn begin = std::visit(
                Overloaded{
                    [](const hir::DeclaredRandomVariables&) {
                      return BuiltinFn::kRandomizeObject;
                    },
                    [&](const hir::ListedRandomVariables& l) {
                      listed = l.variables;
                      return BuiltinFn::kRandomizeObjectListed;
                    }},
                target.variables);
            problem = outer.Bind(
                unit.builtins.constraint_problem,
                outer.Call(
                    begin,
                    {outer.Block().ReadLocal(*object, handle_type),
                     outer.Block().Add(
                         BuildCurrentRuntimeCallExpr(lowerer.Owner().Unit()))},
                    unit.builtins.constraint_problem));
            return {};
          },
          [&](const hir::RandomizedScopeVariables& target)
              -> diag::Result<void> {
            listed = target.variables;
            problem = outer.Bind(
                unit.builtins.constraint_problem,
                outer.Call(
                    BuiltinFn::kRandomizeScope,
                    {outer.Block().Add(
                        BuildCurrentRuntimeCallExpr(lowerer.Owner().Unit()))},
                    unit.builtins.constraint_problem));
            return {};
          }},
      call.target);
  if (!begun) return std::unexpected(std::move(begun.error()));

  WalkFrame within = steps.Frame().WithConstraintProblem(*problem);
  if (object.has_value()) {
    within = within.WithRandomizedObject(*object);
  }
  // The description is stated again once what is chosen first is settled --
  // the sizes a constraint chose (LRM 18.5.7.1), the variables a function is
  // handed (LRM 18.5.11) -- with those held; a call choosing neither states it
  // once.
  mir::Block pass;
  const ConstraintWriter w(lowerer, within.WithBlock(&pass));
  if (auto r = ListVariables(w, listed); !r) {
    return std::unexpected(std::move(r.error()));
  }
  w.Effect(BuiltinFn::kRandomizeConstrain, {});
  if (call.with.has_value()) {
    if (auto r = LowerConstraintInto(w, *call.with, std::nullopt); !r) {
      return std::unexpected(std::move(r.error()));
    }
  }
  const ConstraintWriter after(lowerer, within);
  after.Block().AppendStmt(
      mir::DoWhileStmt{
          .condition = after.Call(
              BuiltinFn::kRandomizeSettleFirst, {after.Problem()},
              unit.builtins.machine_bool),
          .scope = after.Block().AddScope(std::move(pass))});
  const mir::ExprId answer =
      after.Call(BuiltinFn::kRandomizeFinish, {after.Problem()}, result_type);
  return steps.Build(answer);
}

auto LowerRandModeSetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandModeSetExpr& call) -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  auto done = std::visit(
      Overloaded{
          [&](const hir::RandomVariableMode& m) -> diag::Result<mir::ExprId> {
            auto named = NameModeVariables(w, m.variable);
            if (!named) return std::unexpected(std::move(named.error()));
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            const mir::TypeId on_type = w.Block().Get(*on).type;
            const mir::LocalId held = w.Bind(on_type, *on);
            // Each call but the last is a statement; the last is the value
            // the call expression answers.
            std::optional<mir::ExprId> set;
            for (const NamedModeVariable& variable : *named) {
              if (set.has_value()) {
                w.Block().AppendStmt(mir::ExprStmt{.expr = *set});
              }
              set = w.Call(
                  BuiltinFn::kRandModeSet,
                  {variable.declared, variable.positions,
                   w.Block().ReadLocal(held, on_type)},
                  w.Unit().builtins.void_type);
            }
            return *set;
          },
          [&](const hir::ObjectModes& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kObjectRandModeSet, {*object, *on},
                w.Unit().builtins.void_type);
          }},
      call.target);
  if (!done) return std::unexpected(std::move(done.error()));
  return steps.Build(*done);
}

auto LowerRandModeGetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandModeGetExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  auto named = NameModeVariables(w, call.target.variable);
  if (!named) return std::unexpected(std::move(named.error()));
  // The value form names one variable (LRM 18.8), which the front end checks.
  const NamedModeVariable& variable = named->front();
  return steps.Build(w.Call(
      BuiltinFn::kRandModeGet, {variable.declared, variable.positions},
      result_type));
}

auto ChosenValueType(const hir::TypePool& types, hir::TypeId type)
    -> hir::TypeId {
  const hir::Type& held = types.Get(type);
  if (const auto* array = held.As<hir::UnpackedArrayType>()) {
    return ChosenValueType(types, array->element_type);
  }
  if (const auto* array = held.As<hir::DynamicArrayType>()) {
    return ChosenValueType(types, array->element_type);
  }
  if (const auto* queue = held.As<hir::QueueType>()) {
    return ChosenValueType(types, queue->element_type);
  }
  return type;
}

void AppendRandomWalk(
    const mir::CompilationUnit& unit, mir::Builder block,
    const std::function<mir::ExprId()>& problem, support::BuiltinFn begin,
    std::vector<mir::ExprId> begin_operands, const NamedReference& variable) {
  begin_operands.insert(begin_operands.begin(), problem());
  begin_operands.push_back(variable.Reference(block));
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = begin}, std::move(begin_operands),
                  unit.builtins.void_type))});
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(RandomWalkStep(
              unit, block, variable.Reference(block), problem(),
              variable.type))});
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeBuiltinCall(
                  unit, block.Body(), support::BuiltinFn::kRandomWalkEnd,
                  std::nullopt, {problem()}, unit.builtins.void_type))});
}

auto ChosenMembers(
    UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId type)
    -> std::optional<mir::ExprId> {
  const mir::TypeId value = unit_lowerer.TranslateType(
      ChosenValueType(unit_lowerer.Hir().types, type));
  if (!unit_lowerer.Unit().types.Get(value).Is<mir::EnumType>()) {
    return std::nullopt;
  }
  return mir::BuildEnumMemberTable(unit_lowerer.Unit(), block, value);
}

auto StaticConstraintModeKey(
    const hir::CompilationUnit& unit, hir::ClassId introducer,
    std::string_view block) -> std::string {
  const hir::ClassKey& key = unit.classes.KeyOf(introducer);
  return std::format(
      "{}::{}::{}", key.unit_name, support::DisplayOf(key.class_path), block);
}

auto LowerConstraintModeSetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::ConstraintModeSetExpr& call) -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  const mir::TypeId void_type = w.Unit().builtins.void_type;
  auto done = std::visit(
      Overloaded{
          [&](const hir::ConstraintBlockMode& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kConstraintModeSet,
                {*object, StringArgument(w, m.name), *on}, void_type);
          },
          [&](const hir::StaticConstraintBlockMode& m)
              -> diag::Result<mir::ExprId> {
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kStaticConstraintModeSet,
                {StringArgument(w, StaticKey(w, m)), *on}, void_type);
          },
          [&](const hir::ObjectModes& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kObjectConstraintModeSet, {*object, *on}, void_type);
          }},
      call.target);
  if (!done) return std::unexpected(std::move(done.error()));
  return steps.Build(*done);
}

auto LowerConstraintModeGetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::ConstraintModeGetExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  auto done = std::visit(
      Overloaded{
          [&](const hir::ConstraintBlockMode& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            return w.Call(
                BuiltinFn::kConstraintModeGet,
                {*object, StringArgument(w, m.name)}, result_type);
          },
          [&](const hir::StaticConstraintBlockMode& m)
              -> diag::Result<mir::ExprId> {
            return w.Call(
                BuiltinFn::kStaticConstraintModeGet,
                {StringArgument(w, StaticKey(w, m))}, result_type);
          }},
      call.target);
  if (!done) return std::unexpected(std::move(done.error()));
  return steps.Build(*done);
}

}  // namespace lyra::lowering::hir_to_mir
