#include "lyra/hir/evaluation_effect.hpp"

#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/value_ref.hpp"

namespace lyra::hir {

namespace {

auto EffectOfNaming(const Primary& primary) -> EvaluationEffect {
  using enum EvaluationEffect;
  return std::visit(
      Overloaded{
          // A property named bare is one of the object the method runs on (LRM
          // 8.4).
          [](const ClassPropertyRef&) { return kOther; },
          // A name a view offers as a value is computed by a call no callee
          // here names, which may do anything.
          [](const RoutedViewValueRef&) { return kOther; },
          [](const IntegerLiteral&) { return kNone; },
          [](const StringLiteral&) { return kNone; },
          [](const RealLiteral&) { return kNone; },
          [](const NullLiteral&) { return kNone; },
          [](const ThisHandle&) { return kNone; },
          [](const RandomizedObject&) { return kNone; },
          [](const QueueLastIndex&) { return kNone; },
          [](const ProceduralVarRef&) { return kNone; },
          [](const StaticPropertyRef&) { return kNone; },
          [](const RoutedValueRef&) { return kNone; },
          [](const RoutedViewPlaceRef&) { return kNone; },
          [](const RoutedObjectRef&) { return kNone; },
          [](const ScopeArgumentRef&) { return kNone; },
          [](const IterationBindingRef&) { return kNone; },
          [](const PatternVarRef&) { return kNone; },
          [](const NamespaceValueRef&) { return kNone; }},
      primary);
}

}  // namespace

auto EffectOf(const ExprData& data) -> EvaluationEffect {
  using enum EvaluationEffect;
  return std::visit(
      Overloaded{
          [](const PrimaryExpr& e) { return EffectOfNaming(e.data); },
          [](const UnaryExpr&) { return kNone; },
          [](const BinaryExpr&) { return kNone; },
          [](const ConditionalExpr&) { return kNone; },
          [](const ConversionExpr&) { return kNone; },
          [](const ConstantExpr&) { return kNone; },
          [](const ElaborationConstantExpr&) { return kNone; },
          [](const ValueRangeExpr&) { return kNone; },
          [](const InsideExpr&) { return kNone; },
          [](const ElementSelectExpr&) { return kNone; },
          [](const RangeSelectExpr&) { return kNone; },
          [](const MemberAccessExpr&) { return kNone; },
          [](const StaticMemberAccessExpr&) { return kNone; },
          [](const ConcatExpr&) { return kNone; },
          [](const StreamingConcatExpr&) { return kNone; },
          [](const ReplicationExpr&) { return kNone; },
          [](const AssignmentPatternExpr&) { return kNone; },
          [](const AssignmentPatternReplicationExpr&) { return kNone; },
          [](const AssociativeAssignmentPatternExpr&) { return kNone; },
          [](const AssignmentPatternKeyedExpr&) { return kNone; },
          [](const TaggedUnionExpr&) { return kNone; },
          // The callee evaluates it, as part of what the call does (LRM
          // 13.5.3).
          [](const CalleeDefaultExpr&) { return kNone; },
          [](const AssignExpr&) { return kWrites; },
          [](const IncDecExpr&) { return kWrites; },
          [](const CallExpr&) { return kCalls; },
          [](const ClassPropertyAccessExpr&) { return kOther; },
          [](const InterfaceMemberAccessExpr&) { return kOther; },
          [](const InterfaceInstanceAccessExpr&) { return kOther; },
          [](const DynamicArrayNewExpr&) { return kOther; },
          [](const ClassNewExpr&) { return kOther; },
          [](const CopyClassExpr&) { return kOther; },
          [](const DynamicCastExpr&) { return kOther; },
          [](const CovergroupNewExpr&) { return kOther; },
          [](const CovergroupMethodCallExpr&) { return kOther; },
          [](const CovergroupOptionsExpr&) { return kOther; },
          [](const RandomizeExpr&) { return kOther; },
          [](const RandModeSetExpr&) { return kOther; },
          [](const RandModeGetExpr&) { return kOther; },
          [](const ConstraintModeSetExpr&) { return kOther; },
          [](const ConstraintModeGetExpr&) { return kOther; }},
      data);
}

}  // namespace lyra::hir
