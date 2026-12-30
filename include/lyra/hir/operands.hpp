#pragma once

#include <algorithm>
#include <cstdint>
#include <optional>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/clocking_block_id.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/constraint_id.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/published_scope_ref.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"

namespace lyra::hir {

// How a holder names an expression. `kOperand` is an expression the holder
// evaluates where it stands. A function's report evaluates what it names in
// an evaluation of its own, ahead of the body; a sensitivity evaluates
// nothing; a shared name is the value another holder's evaluation gives, as
// the instance a synchronous drive's target reaches; and a sampled value
// function's clock is evaluated by what keeps its history, at each tick, never
// where the call stands. Only an operand and a clock are places an expression
// is evaluated at; the others are held only to naming one the arena has.
enum class OperandSlot : std::uint8_t {
  kOperand,
  kReport,
  kSensitivity,
  kShared,
  kHistory
};

// The expression `id` names, with the base a member its type fixes is named
// through set aside, as clang's `IgnoreParens` sets aside what does not change
// which entity an expression names.
inline auto IgnoreStaticMemberBase(
    const base::Arena<Expr, ExprId>& exprs, ExprId id) -> const Expr& {
  const Expr& expr = exprs.Get(id);
  if (const auto* access = std::get_if<StaticMemberAccessExpr>(&expr.data)) {
    return exprs.Get(access->member);
  }
  return expr;
}

// The string literal the source wrote as the expression `id` names, null where
// it wrote any other. A string constant the front end settled is a value, and
// is none.
inline auto AsStringLiteral(const base::Arena<Expr, ExprId>& exprs, ExprId id)
    -> const StringLiteral* {
  const auto* primary = std::get_if<PrimaryExpr>(&exprs.Get(id).data);
  return primary == nullptr ? nullptr
                            : std::get_if<StringLiteral>(&primary->data);
}

// The expression `id` names as the source wrote it, with every conversion the
// language puts on an operand by its context set aside, as clang's
// `IgnoreImpCasts` sets aside the casts no source text wrote.
inline auto IgnoreImplicitConversions(
    const base::Arena<Expr, ExprId>& exprs, ExprId id) -> ExprId {
  for (;;) {
    const auto* conversion = std::get_if<ConversionExpr>(&exprs.Get(id).data);
    if (conversion == nullptr) return id;
    switch (conversion->kind) {
      case ConversionKind::kImplicit:
      case ConversionKind::kPropagated:
        id = conversion->operand;
        continue;
      case ConversionKind::kStreamingConcat:
      case ConversionKind::kExplicit:
      case ConversionKind::kBitstreamCast:
      case ConversionKind::kConstCast:
      case ConversionKind::kCondition:
        return id;
    }
    throw InternalError("IgnoreImplicitConversions: unknown conversion kind");
  }
}

void ReachStaticPrefix(const StaticPrefix& static_prefix, const auto& reach) {
  std::visit(
      Overloaded{
          [](const WholeCell&) {},
          [&](const PrefixSelect& part) {
            reach(part.prefix, OperandSlot::kSensitivity);
          }},
      static_prefix.part);
}

void ReachSensitivity(
    std::span<const StaticPrefix> static_prefixes, const auto& reach) {
  for (const StaticPrefix& static_prefix : static_prefixes) {
    ReachStaticPrefix(static_prefix, reach);
  }
}

// The expressions an event control evaluates, each in `evaluated`.
void ReachEventControl(
    const EventControl& control, OperandSlot evaluated, const auto& reach) {
  for (const EventEntry& entry : control.entries) {
    std::visit(
        Overloaded{
            [&](const ValueChange& c) {
              reach(c.signal, evaluated);
              ReachSensitivity(c.cells, reach);
            },
            [&](const NamedEventTrigger& t) { reach(t.event, evaluated); }},
        entry.occurrence);
    if (entry.condition.has_value()) {
      reach(*entry.condition, evaluated);
    }
  }
}

void ReachTimingControl(const TimingControl& timing, const auto& reach) {
  std::visit(
      Overloaded{
          [&](const DelayControl& c) {
            reach(c.duration, OperandSlot::kOperand);
          },
          [&](const EventControl& c) {
            ReachEventControl(c, OperandSlot::kOperand, reach);
          },
          [&](const ImplicitEventControl& c) {
            ReachSensitivity(c.sensitivity_list, reach);
          },
          [&](const CycleDelay& c) {
            reach(c.count, OperandSlot::kOperand);
            reach(c.event, OperandSlot::kOperand);
          }},
      timing);
}

void ReachClockingLanding(const ClockingLanding& landing, const auto& reach) {
  std::visit(
      Overloaded{
          [](const ClockingOutputLanding&) {},
          [&](const PublishedLanding& published) {
            std::visit(
                Overloaded{
                    [](const RoutedObjectRef&) {},
                    [&](const InstanceOfTarget& target) {
                      reach(target.access, OperandSlot::kShared);
                    }},
                published.receiver);
          }},
      landing);
}

void ReachDelayOrEventControl(
    const DelayOrEventControl& control, const auto& reach) {
  std::visit(
      Overloaded{
          [&](const DelayControl& c) {
            reach(c.duration, OperandSlot::kOperand);
          },
          [&](const EventControl& c) {
            ReachEventControl(c, OperandSlot::kOperand, reach);
          },
          [&](const RepeatedEventControl& c) {
            reach(c.count, OperandSlot::kOperand);
            ReachEventControl(c.event, OperandSlot::kOperand, reach);
          }},
      control);
}

void ReachNonBlockingControl(
    const NonBlockingControl& control, const auto& reach) {
  std::visit(
      Overloaded{
          [&](const DelayOrEventControl& c) {
            ReachDelayOrEventControl(c, reach);
          },
          [&](const ClockingDriveControl& c) {
            if (c.cycles.has_value()) reach(*c.cycles, OperandSlot::kOperand);
            ReachClockingLanding(c.landing, reach);
          }},
      control);
}

void ReachEffectTiming(const EffectTiming& timing, const auto& reach) {
  std::visit(
      Overloaded{
          [](const ImmediateEffect&) {},
          [&](const NonBlockingEffect& deferred) {
            if (deferred.control.has_value()) {
              ReachNonBlockingControl(*deferred.control, reach);
            }
          }},
      timing);
}

void ReachConditions(
    std::span<const ConditionClause> conditions, const auto& reach) {
  for (const ConditionClause& clause : conditions) {
    reach(clause.expr, OperandSlot::kOperand);
    if (clause.pattern.has_value()) {
      reach.ThroughPattern(*clause.pattern);
    }
  }
}

void ReachPropertySpec(const PropertySpec& spec, const auto& reach) {
  for (const AssertionClockId clock : spec.clocks.Ids()) {
    ReachEventControl(
        spec.clocks.Get(clock).control, OperandSlot::kOperand, reach);
  }
  if (spec.disable.has_value()) {
    reach(spec.disable->condition, OperandSlot::kOperand);
    ReachSensitivity(spec.disable->sensitivity, reach);
  }
  reach.ThroughProperty(spec.body);
}

// What an access through a virtual interface evaluates: the handle, and what
// selects each loop's block on the way down.
void ReachInstanceAccess(
    const InterfaceInstanceAccessExpr& access, const auto& reach) {
  reach(access.handle, OperandSlot::kOperand);
  for (const PublishedStep& step : access.steps) {
    if (const auto* loop = std::get_if<PublishedGenerateLoopRef>(&step.names)) {
      reach(loop->position, OperandSlot::kOperand);
    }
  }
}

// What reaching another unit's object evaluates: nothing where a route does,
// and what the access does where a virtual interface holds it.
void ReachUnitObject(const UnitObjectReceiver& receiver, const auto& reach) {
  std::visit(
      Overloaded{
          [](const RoutedObjectRef&) {},
          [&](const InterfaceInstanceAccessExpr& access) {
            ReachInstanceAccess(access, reach);
          }},
      receiver);
}

// The expressions a callee holds: the object a call is made on, where the
// callee names it by an expression, and the expression an array method
// evaluates at each entry (LRM 7.12).
void ReachCallee(const SubroutineRef& callee, const auto& reach) {
  std::visit(
      Overloaded{
          [](const StructuralSubroutineRef&) {},
          [&](const MethodCallRef& ref) {
            reach(ref.receiver, OperandSlot::kOperand);
          },
          [](const StaticMethodCallRef&) {},
          [](const ResolvedMethodCallRef&) {},
          [](const SystemSubroutineRef&) {},
          [&](const BuiltinMethodRef& ref) {
            if (ref.receiver.has_value()) {
              reach(*ref.receiver, OperandSlot::kOperand);
            }
          },
          [](const EnumMethodRef&) {},
          [&](const ArrayIteratorMethodRef& ref) {
            if (ref.with_clause.has_value()) {
              reach(ref.with_clause->expr, OperandSlot::kOperand);
            }
            if (ref.lowest_index.has_value()) {
              reach(*ref.lowest_index, OperandSlot::kOperand);
            }
          },
          [&](const PastValueRef& ref) {
            ReachEventControl(ref.clock.control, OperandSlot::kHistory, reach);
          },
          [&](const ValueChangeRef& ref) {
            ReachEventControl(ref.clock.control, OperandSlot::kHistory, reach);
          },
          [&](const ForeignImportRef& ref) {
            if (!ref.declaring_scope.has_value()) return;
            std::visit(
                Overloaded{
                    [](const OwnDeclaringScope&) {},
                    [&](const PublishedDeclaringScope& scope) {
                      ReachUnitObject(scope.receiver, reach);
                    },
                    [](const NamespaceDeclaringScope&) {}},
                *ref.declaring_scope);
          },
          [](const NamespaceSubroutineRef&) {},
          [&](const PublishedScopeMethodRef& ref) {
            ReachUnitObject(ref.receiver, reach);
          }},
      callee);
}

void ReachRangeBounds(const RangeBounds& bounds, const auto& reach) {
  std::visit(
      Overloaded{
          [&](const RangeConstantBounds& b) {
            reach(b.left_bound, OperandSlot::kOperand);
            reach(b.right_bound, OperandSlot::kOperand);
          },
          [&](const RangeIndexedUpBounds& b) {
            reach(b.base_index, OperandSlot::kOperand);
            reach(b.width, OperandSlot::kOperand);
          },
          [&](const RangeIndexedDownBounds& b) {
            reach(b.base_index, OperandSlot::kOperand);
            reach(b.width, OperandSlot::kOperand);
          }},
      bounds);
}

// Calls `operand` with each expression a value range is written with, a side
// left open with `$` having none.
void ReachValueRange(const ValueRangeExpr& range, const auto& operand) {
  std::visit(
      Overloaded{
          [&](const SimpleValueRange& r) {
            if (r.lo.has_value()) operand(*r.lo);
            if (r.hi.has_value()) operand(*r.hi);
          },
          [&](const AbsoluteToleranceRange& r) {
            operand(r.center);
            operand(r.tolerance);
          },
          [&](const RelativeToleranceRange& r) {
            operand(r.center);
            operand(r.tolerance);
          }},
      range.form);
}

void ReachReceiver(const CovergroupReceiver& receiver, const auto& operand) {
  std::visit(
      Overloaded{
          [&](const CovergroupInstanceReceiver& r) { operand(r.instance); },
          [](const CovergroupTypeReceiver&) {}},
      receiver);
}

// Calls `reach` with each expression `data` names itself, all of them in the
// arena that holds `data`. What a pattern or a constraint tree `data` holds is
// built from is that tree's.
void ForEachExprNamed(const ExprData& data, const auto& reach) {
  const auto operand = [&](ExprId id) { reach(id, OperandSlot::kOperand); };
  const auto operands = [&](std::span<const ExprId> ids) {
    for (const ExprId id : ids) {
      operand(id);
    }
  };
  const auto optional_operand = [&](const std::optional<ExprId>& id) {
    if (id.has_value()) {
      operand(*id);
    }
  };
  std::visit(
      Overloaded{
          [&](const PrimaryExpr& e) {
            if (const auto* opaque = std::get_if<OpaqueValueRef>(&e.data)) {
              reach(opaque->source, OperandSlot::kShared);
            }
          },
          [&](const UnaryExpr& e) { operand(e.operand); },
          [&](const BinaryExpr& e) {
            operand(e.lhs);
            operand(e.rhs);
          },
          [&](const ConditionalExpr& e) {
            for (const ConditionClause& clause : e.conditions) {
              operand(clause.expr);
            }
            operand(e.then_value);
            operand(e.else_value);
          },
          [&](const AssignExpr& e) {
            ReachEffectTiming(e.timing, reach);
            operand(e.lhs);
            operand(e.rhs);
          },
          [&](const IncDecExpr& e) { operand(e.target); },
          [&](const CallExpr& e) {
            ReachCallee(e.callee, reach);
            for (const std::optional<ExprId>& argument : e.arguments) {
              optional_operand(argument);
            }
          },
          [](const CalleeDefaultExpr&) {},
          [&](const ConversionExpr& e) { operand(e.operand); },
          [](const ConstantExpr&) {},
          [](const ElaborationConstantExpr&) {},
          [](const ResolvedValueExpr&) {},
          [&](const ValueRangeExpr& e) { ReachValueRange(e, operand); },
          [&](const InsideExpr& e) {
            operand(e.lhs);
            operands(e.items);
          },
          [&](const ElementSelectExpr& e) {
            operand(e.base_value);
            operand(e.index);
          },
          [&](const RangeSelectExpr& e) {
            operand(e.base_value);
            ReachRangeBounds(e.bounds, reach);
          },
          [&](const MemberAccessExpr& e) { operand(e.base_value); },
          [&](const ClassPropertyAccessExpr& e) { operand(e.base_value); },
          [&](const StaticMemberAccessExpr& e) {
            operand(e.base_value);
            operand(e.member);
          },
          [&](const InterfaceMemberAccessExpr& e) {
            ReachInstanceAccess(e.instance, reach);
          },
          [&](const InterfaceInstanceAccessExpr& e) {
            ReachInstanceAccess(e, reach);
          },
          [&](const ConcatExpr& e) { operands(e.operands); },
          [&](const StreamingConcatExpr& e) {
            for (const StreamOperand& streamed : e.operands) {
              operand(streamed.value);
              if (streamed.with.has_value()) {
                std::visit(
                    Overloaded{
                        [&](ExprId element) { operand(element); },
                        [&](const RangeBounds& bounds) {
                          ReachRangeBounds(bounds, reach);
                        }},
                    *streamed.with);
              }
            }
          },
          [&](const ReplicationExpr& e) {
            operand(e.count);
            operand(e.concat);
          },
          [&](const AssignmentPatternExpr& e) { operands(e.elements); },
          [&](const AssignmentPatternReplicationExpr& e) {
            operand(e.count);
            operands(e.items);
          },
          [&](const DynamicArrayNewExpr& e) {
            operand(e.size);
            optional_operand(e.initializer);
          },
          [&](const ClassNewExpr& e) { operands(e.arguments); },
          [&](const CopyClassExpr& e) { operand(e.source); },
          [&](const AssociativeAssignmentPatternExpr& e) {
            for (const auto& entry : e.entries) {
              operand(entry.key);
              operand(entry.value);
            }
            optional_operand(e.default_value);
          },
          [&](const AssignmentPatternKeyedExpr& e) {
            for (const auto& entry : e.entries) {
              operand(entry.index);
              operand(entry.value);
            }
            optional_operand(e.default_value);
          },
          [&](const TaggedUnionExpr& e) { optional_operand(e.payload); },
          [&](const DynamicCastExpr& e) {
            operand(e.destination);
            operand(e.source);
          },
          [&](const CovergroupNewExpr& e) {
            operands(e.arguments);
            optional_operand(e.embedding);
          },
          [&](const CovergroupMethodCallExpr& e) {
            ReachReceiver(e.receiver, operand);
            for (const std::optional<ExprId>& argument : e.arguments) {
              optional_operand(argument);
            }
          },
          [&](const CovergroupOptionsExpr& e) {
            ReachReceiver(e.receiver, operand);
          },
          [&](const RandomizeExpr& e) {
            std::visit(
                Overloaded{
                    [&](const RandomizedClassObject& o) {
                      operand(o.object);
                      std::visit(
                          Overloaded{
                              [](const DeclaredRandomVariables&) {},
                              [&](const ListedRandomVariables& l) {
                                operands(l.variables);
                              }},
                          o.variables);
                    },
                    [&](const RandomizedScopeVariables& v) {
                      operands(v.variables);
                    }},
                e.target);
          },
          [&](const RandModeSetExpr& e) {
            std::visit(
                Overloaded{
                    [&](const RandomVariableMode& m) { operand(m.variable); },
                    [&](const ObjectModes& m) { operand(m.object); }},
                e.target);
            operand(e.on);
          },
          [&](const RandModeGetExpr& e) { operand(e.target.variable); },
          [&](const ConstraintModeSetExpr& e) {
            std::visit(
                Overloaded{
                    [&](const ConstraintBlockMode& m) { operand(m.object); },
                    [](const StaticConstraintBlockMode&) {},
                    [&](const ObjectModes& m) { operand(m.object); }},
                e.target);
            operand(e.on);
          },
          [&](const ConstraintModeGetExpr& e) {
            std::visit(
                Overloaded{
                    [&](const ConstraintBlockMode& m) { operand(m.object); },
                    [](const StaticConstraintBlockMode&) {}},
                e.target);
          }},
      data);
}

// The same, and calls `ThroughPattern` or `ThroughConstraint` of `reach` with
// each pattern or constraint tree `data` holds.
void ForEachOperand(const ExprData& data, const auto& reach) {
  ForEachExprNamed(data, reach);
  if (const auto* conditional = std::get_if<ConditionalExpr>(&data)) {
    for (const ConditionClause& clause : conditional->conditions) {
      if (clause.pattern.has_value()) reach.ThroughPattern(*clause.pattern);
    }
  }
  if (const auto* randomize = std::get_if<RandomizeExpr>(&data);
      randomize != nullptr && randomize->with.has_value()) {
    reach.ThroughConstraint(*randomize->with);
  }
}

// Calls `reach` with each expression `data` holds itself, and its
// `ThroughPattern`, `ThroughProperty` or `ThroughConstraint` with each tree
// `data` holds. The statements under `data` are `ForEachChildStmt`'s, and a
// declared variable's initializer is the variable's, not the statement's.
void ForEachExpr(const StmtData& data, const auto& reach) {
  const auto operand = [&](ExprId id) { reach(id, OperandSlot::kOperand); };
  std::visit(
      Overloaded{
          [](const EmptyStmt&) {},
          [](const VarDeclStmt&) {},
          [&](const ExprStmt& s) { operand(s.expr); },
          [](const BlockStmt&) {},
          [](const ForkStmt&) {},
          [&](const IfStmt& s) { ReachConditions(s.conditions, reach); },
          [&](const CaseStmt& s) {
            operand(s.condition);
            for (const CaseItem& item : s.items) {
              for (const ExprId label : item.labels) {
                operand(label);
              }
            }
          },
          [&](const PatternCaseStmt& s) {
            operand(s.condition);
            for (const PatternCaseItem& item : s.items) {
              reach.ThroughPattern(item.pattern);
              if (item.filter.has_value()) {
                operand(*item.filter);
              }
            }
          },
          [&](const RandCaseStmt& s) {
            for (const RandCaseItem& item : s.items) {
              operand(item.weight);
            }
          },
          [&](const AssertStmt& s) { operand(s.condition); },
          [&](const CoverStmt& s) { operand(s.condition); },
          [&](const ConcurrentAssertStmt& s) {
            ReachPropertySpec(s.spec, reach);
          },
          [&](const ConcurrentCoverStmt& s) {
            ReachPropertySpec(s.spec, reach);
          },
          [&](const ExpectStmt& s) { ReachPropertySpec(s.spec, reach); },
          [&](const ForStmt& s) {
            for (const ExprId init : s.init) {
              operand(init);
            }
            if (s.condition.has_value()) {
              operand(*s.condition);
            }
            for (const ExprId step : s.step) {
              operand(step);
            }
          },
          [&](const ForeachStmt& s) { operand(s.array); },
          [&](const WhileStmt& s) { operand(s.condition); },
          [&](const RepeatStmt& s) { operand(s.count); },
          [&](const DoWhileStmt& s) { operand(s.condition); },
          [](const ForeverStmt&) {},
          [](const BreakStmt&) {},
          [](const ContinueStmt&) {},
          [&](const ReturnStmt& s) {
            if (s.value.has_value()) {
              operand(*s.value);
            }
          },
          [&](const TimedStmt& s) { ReachTimingControl(s.timing, reach); },
          [&](const DelayedAssignStmt& s) {
            operand(s.lhs);
            ReachDelayOrEventControl(s.control, reach);
            operand(s.rhs);
          },
          [&](const EventTriggerStmt& s) {
            operand(s.event);
            ReachEffectTiming(s.timing, reach);
          },
          [&](const WaitStmt& s) {
            operand(s.cond);
            ReachSensitivity(s.cells, reach);
          },
          [&](const WaitOrderStmt& s) {
            for (const ExprId event : s.events) {
              operand(event);
            }
          },
          [](const WaitForkStmt&) {},
          [](const DisableForkStmt&) {},
          [](const DisableStmt&) {},
          [&](const ProceduralContinuousAssignStmt& s) {
            operand(s.target);
            operand(s.source);
            ReachSensitivity(s.sensitivity_list, reach);
          },
          [&](const ProceduralContinuousEndStmt& s) { operand(s.target); },
          [&](const ConstraintStmt& s) {
            reach.ThroughConstraint(s.constraints);
          }},
      data);
}

// Calls `enter` with each statement `data` holds that the execution running
// `data` runs itself, and `start` with each it holds that is run as an
// execution of its own: a branch of a fork (LRM 9.3.2), and the action of an
// assertion decided after its statement was reached, deferred (LRM 16.4) or
// concurrent (LRM 16.14.1).
void ForEachChildStmt(
    const StmtData& data, const auto& enter, const auto& start) {
  const auto optional_child = [&](const std::optional<StmtId>& id) {
    if (id.has_value()) {
      enter(*id);
    }
  };
  const auto action = [&](const std::optional<ActionStatement>& arm) {
    if (arm.has_value()) {
      enter(arm->stmt);
    }
  };
  const auto started_action = [&](const std::optional<ActionStatement>& arm) {
    if (arm.has_value()) {
      start(arm->stmt);
    }
  };
  const auto immediate_action = [&](AssertionTiming timing,
                                    const std::optional<ActionStatement>& arm) {
    switch (timing) {
      case AssertionTiming::kSimple:
        action(arm);
        return;
      case AssertionTiming::kObserved:
      case AssertionTiming::kFinal:
        started_action(arm);
        return;
    }
  };
  std::visit(
      Overloaded{
          [](const EmptyStmt&) {},
          [](const VarDeclStmt&) {},
          [](const ExprStmt&) {},
          [&](const BlockStmt& s) {
            for (const StmtId id : s.statements) {
              enter(id);
            }
          },
          [&](const ForkStmt& s) {
            for (const StmtId id : s.declarations) {
              enter(id);
            }
            for (const StmtId id : s.branches) {
              start(id);
            }
          },
          [&](const IfStmt& s) {
            enter(s.then_stmt);
            optional_child(s.else_stmt);
          },
          [&](const CaseStmt& s) {
            for (const CaseItem& item : s.items) {
              enter(item.stmt);
            }
            optional_child(s.default_stmt);
          },
          [&](const PatternCaseStmt& s) {
            for (const PatternCaseItem& item : s.items) {
              enter(item.stmt);
            }
            optional_child(s.default_stmt);
          },
          [&](const RandCaseStmt& s) {
            for (const RandCaseItem& item : s.items) {
              enter(item.stmt);
            }
          },
          [&](const AssertStmt& s) {
            immediate_action(s.timing, s.pass_stmt);
            immediate_action(s.timing, s.fail_stmt);
          },
          [&](const CoverStmt& s) { immediate_action(s.timing, s.pass_stmt); },
          [&](const ConcurrentAssertStmt& s) {
            started_action(s.pass_stmt);
            started_action(s.fail_stmt);
          },
          [&](const ConcurrentCoverStmt& s) { started_action(s.pass_stmt); },
          [&](const ExpectStmt& s) {
            action(s.pass_stmt);
            action(s.fail_stmt);
          },
          [&](const ForStmt& s) { enter(s.body); },
          [&](const ForeachStmt& s) { enter(s.body); },
          [&](const WhileStmt& s) { enter(s.body); },
          [&](const RepeatStmt& s) { enter(s.body); },
          [&](const DoWhileStmt& s) { enter(s.body); },
          [&](const ForeverStmt& s) { enter(s.body); },
          [](const BreakStmt&) {},
          [](const ContinueStmt&) {},
          [](const ReturnStmt&) {},
          [&](const TimedStmt& s) { enter(s.stmt); },
          [](const DelayedAssignStmt&) {},
          [](const EventTriggerStmt&) {},
          [&](const WaitStmt& s) { enter(s.body); },
          [&](const WaitOrderStmt& s) {
            optional_child(s.pass_stmt);
            optional_child(s.fail_stmt);
          },
          [](const WaitForkStmt&) {},
          [](const DisableForkStmt&) {},
          [](const DisableStmt&) {},
          [](const ProceduralContinuousAssignStmt&) {},
          [](const ProceduralContinuousEndStmt&) {},
          [](const ConstraintStmt&) {}},
      data);
}

// Calls `enter` with each statement `data` holds, whichever execution runs it.
void ForEachChildStmt(const StmtData& data, const auto& enter) {
  ForEachChildStmt(data, enter, enter);
}

// The expressions a pattern holds are the constants it matches against (LRM
// 12.6), however deep in it they are written.
void ForEachPatternOperand(
    const base::Arena<Pattern, PatternId>& patterns, PatternId id,
    const auto& operand) {
  const Pattern& node = patterns.Get(id);
  const diag::FailureContext at(node.span);
  std::visit(
      Overloaded{
          [](const WildcardPattern&) {},
          [&](const ConstantPattern& pattern) { operand(pattern.value); },
          [](const VariablePattern&) {},
          [&](const TaggedPattern& pattern) {
            if (pattern.value_pattern.has_value()) {
              ForEachPatternOperand(patterns, *pattern.value_pattern, operand);
            }
          },
          [&](const StructurePattern& pattern) {
            for (const auto& field : pattern.field_patterns) {
              ForEachPatternOperand(patterns, field.second, operand);
            }
          }},
      node.data);
}

// The trees an assertion's property is written in: its own nodes, the
// sequences they hold, and what the instances among them enter.
struct PropertyTrees {
  const base::Arena<PropertyExpr, PropertyExprId>* properties;
  const base::Arena<SequenceExpr, SequenceExprId>* sequences;
  const base::Arena<SequenceInstantiation, SequenceInstantiationId>*
      sequence_instantiations;
  const base::Registry<PropertyInstantiation, PropertyInstantiationId>*
      property_instantiations;
};

// What the sequence `node` holds itself, in the order written: an expression
// goes to `operand`, a sequence, the body an instance enters among them, to
// `sequence`.
void ForEachPartOf(
    const SequenceExpr& node,
    const base::Arena<SequenceInstantiation, SequenceInstantiationId>&
        instantiations,
    const auto& operand, const auto& sequence) {
  std::visit(
      Overloaded{
          [&](const SequenceBoolean& s) { operand(s.condition); },
          [&](const SequenceDelay& s) {
            if (s.head.has_value()) sequence(*s.head);
            sequence(s.tail);
          },
          [&](const SequenceRepetition& s) { sequence(s.body); },
          [&](const SequenceBooleanRepetition& s) { operand(s.condition); },
          [&](const SequenceBinary& s) {
            sequence(s.lhs);
            sequence(s.rhs);
          },
          [&](const SequenceThroughout& s) {
            operand(s.condition);
            sequence(s.sequence);
          },
          [&](const SequenceFirstMatch& s) { sequence(s.sequence); },
          [&](const SequenceMatchItems& s) {
            sequence(s.sequence);
            for (const MatchItem& item : s.items) operand(item.expr);
          },
          [&](const SequenceInstance& s) {
            for (const LocalArgument& argument : s.arguments) {
              operand(argument.actual);
            }
            const SequenceInstantiation& entered =
                instantiations.Get(s.instantiation);
            for (const ExprId initializer : entered.initializers)
              operand(initializer);
            sequence(entered.body);
            for (const ExprId output : s.outputs) operand(output);
          },
          [&](const SequenceClocking& s) { sequence(s.operand); }},
      node.data);
}

// The expressions a sequence holds are the Boolean expressions it is built
// from (LRM 16.7), what it does to its local variables and calls at a match
// (LRM 16.10, 16.11), and what sets and hands back the local variables of each
// instance (LRM 16.8.2, 16.10).
void ForEachSequenceOperand(
    const PropertyTrees& trees, SequenceExprId id, const auto& operand) {
  const SequenceExpr& node = trees.sequences->Get(id);
  const diag::FailureContext at(node.span);
  ForEachPartOf(
      node, *trees.sequence_instantiations, operand, [&](SequenceExprId inner) {
        ForEachSequenceOperand(trees, inner, operand);
      });
}

// What the property `node` holds itself, in the order written: an expression
// goes to `operand`, a sequence to `sequence`, a property to `property`, and
// the instantiation an instance enters to `instantiation`.
void ForEachPartOf(
    const PropertyExpr& node, const auto& operand, const auto& sequence,
    const auto& property, const auto& instantiation) {
  std::visit(
      Overloaded{
          [&](const PropertySequence& p) { sequence(p.sequence); },
          [&](const PropertyImplication& p) {
            sequence(p.antecedent);
            property(p.consequent);
          },
          [&](const PropertyFollowedBy& p) {
            sequence(p.antecedent);
            property(p.consequent);
          },
          [&](const PropertyNot& p) { property(p.operand); },
          [&](const PropertyBinary& p) {
            property(p.lhs);
            property(p.rhs);
          },
          [&](const PropertyConditional& p) {
            operand(p.condition);
            property(p.then_property);
            if (p.else_property.has_value()) property(*p.else_property);
          },
          [&](const PropertyCase& p) {
            operand(p.subject);
            for (const PropertyCaseItem& item : p.items) {
              for (const ExprId label : item.labels) operand(label);
              property(item.property);
            }
            if (p.default_property.has_value()) property(*p.default_property);
          },
          [&](const PropertyNextTime& p) { property(p.operand); },
          [&](const PropertyRange& p) { property(p.operand); },
          [&](const PropertyUntil& p) {
            property(p.lhs);
            property(p.rhs);
          },
          [&](const PropertyAbort& p) {
            operand(p.condition);
            property(p.operand);
          },
          [&](const PropertyInstance& p) {
            for (const LocalArgument& argument : p.arguments) {
              operand(argument.actual);
            }
            instantiation(p.instantiation);
          },
          [&](const PropertyClocking& p) { property(p.operand); }},
      node.data);
}

// The expressions a property holds are its sequences', what an if-else or a
// case property selects by (LRM 16.12.6, 16.12.16), what an abort is
// conditioned on (LRM 16.12.14), and what sets the local variables of each
// instance, with those of the instantiation it enters. A recursive property's
// instantiation is entered again by an instance within its own body (LRM
// 16.12.17), so it is followed where an instance enters it and not again from
// within it; `entering` holds the instantiations the walk is within.
void ForEachPropertyOperand(
    const PropertyTrees& trees, PropertyExprId id, const auto& operand,
    std::vector<PropertyInstantiationId>& entering) {
  const PropertyExpr& node = trees.properties->Get(id);
  const diag::FailureContext at(node.span);
  const auto property = [&](PropertyExprId inner) {
    ForEachPropertyOperand(trees, inner, operand, entering);
  };
  ForEachPartOf(
      node, operand,
      [&](SequenceExprId inner) {
        ForEachSequenceOperand(trees, inner, operand);
      },
      property,
      [&](PropertyInstantiationId instantiation) {
        if (std::ranges::contains(entering, instantiation)) return;
        const PropertyInstantiation& entered =
            trees.property_instantiations->Get(instantiation);
        entering.push_back(instantiation);
        for (const ExprId initializer : entered.initializers) {
          operand(initializer);
        }
        property(entered.body);
        entering.pop_back();
      });
}

void ForEachPropertyOperand(
    const PropertyTrees& trees, PropertyExprId id, const auto& operand) {
  std::vector<PropertyInstantiationId> entering;
  ForEachPropertyOperand(trees, id, operand, entering);
}

// The expressions a constraint holds, however deep in its tree (LRM 18.5).
void ForEachConstraintOperand(
    const base::Arena<Constraint, ConstraintId>& constraints, ConstraintId id,
    const auto& operand) {
  const Constraint& node = constraints.Get(id);
  const diag::FailureContext at(node.span);
  const auto inner = [&](ConstraintId c) {
    ForEachConstraintOperand(constraints, c, operand);
  };
  std::visit(
      Overloaded{
          [&](const ConstraintList& c) {
            for (const ConstraintId item : c.items) inner(item);
          },
          [&](const ExpressionConstraint& c) { operand(c.condition); },
          [&](const DistConstraint& c) {
            operand(c.subject);
            for (const DistItem& item : c.items) {
              operand(item.value);
              if (item.weight.has_value()) operand(*item.weight);
            }
            if (c.default_weight.has_value()) operand(*c.default_weight);
          },
          [&](const ImplicationConstraint& c) {
            operand(c.predicate);
            inner(c.body);
          },
          [&](const ConditionalConstraint& c) {
            operand(c.predicate);
            inner(c.then_body);
            if (c.else_body.has_value()) inner(*c.else_body);
          },
          [&](const UniquenessConstraint& c) {
            for (const ExprId item : c.items) operand(item);
          },
          [&](const ForeachConstraint& c) {
            operand(c.array);
            inner(c.body);
          },
          [&](const SolveBeforeConstraint& c) {
            for (const ExprId e : c.solve) operand(e);
            for (const ExprId e : c.after) operand(e);
          },
          [&](const DisableSoftConstraint& c) { operand(c.target); }},
      node.data);
}

// The arenas holding the trees one body's expressions name, each absent where
// the holder keeps none of that kind.
struct TreeArenas {
  const base::Arena<Pattern, PatternId>* patterns = nullptr;
  std::optional<PropertyTrees> properties;
  const base::Arena<Constraint, ConstraintId>* constraints = nullptr;
};

// The reach `ForEachOperand` and `ForEachExpr` take, handing `visit` each
// expression the holder evaluates where it stands: an operand, and each
// expression a pattern, a property or a constraint tree it holds is built
// from. What a report, a sensitivity or a shared name names, and a sampled
// value function's clock, are evaluated elsewhere and are not handed over.
template <typename Visit>
struct EvaluatedOperands {
  TreeArenas trees;
  const Visit* visit;

  void operator()(ExprId id, OperandSlot slot) const {
    switch (slot) {
      case OperandSlot::kOperand:
        (*visit)(id);
        return;
      case OperandSlot::kReport:
      case OperandSlot::kSensitivity:
      case OperandSlot::kShared:
      case OperandSlot::kHistory:
        return;
    }
  }
  void ThroughPattern(PatternId id) const {
    if (trees.patterns == nullptr) {
      throw InternalError("hir: a pattern was named where no tree of one is");
    }
    ForEachPatternOperand(*trees.patterns, id, *visit);
  }
  void ThroughProperty(PropertyExprId id) const {
    if (!trees.properties.has_value()) {
      throw InternalError("hir: a property was named where no tree of one is");
    }
    ForEachPropertyOperand(*trees.properties, id, *visit);
  }
  void ThroughConstraint(ConstraintId id) const {
    if (trees.constraints == nullptr) {
      throw InternalError(
          "hir: a constraint was named where no tree of one is");
    }
    ForEachConstraintOperand(*trees.constraints, id, *visit);
  }
};

}  // namespace lyra::hir
