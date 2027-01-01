#include "lyra/hir/verify.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/clocking_block.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/constraint_id.hpp"
#include "lyra/hir/continuous_assign.hpp"
#include "lyra/hir/coverage_library.hpp"
#include "lyra/hir/covergroup.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/delay3.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/gate_instance.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/scope_construction.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

namespace {

// What a summary of a body's accesses names.
void ReachSummary(const AccessSummary& summary, const auto& reach) {
  ReachSensitivity(summary.reads, reach);
  for (const WrittenPart& written : summary.writes) {
    ReachStaticPrefix(written.prefix, reach);
  }
  ReachSensitivity(summary.declared_statics, reach);
  for (const CallMade& made : summary.calls) {
    reach(made.call, OperandSlot::kReport);
  }
}

auto KindOf(const Primary& primary) -> std::string_view {
  return std::visit(
      Overloaded{
          [](const IntegerLiteral&) -> std::string_view {
            return "an integer literal";
          },
          [](const StringLiteral&) -> std::string_view {
            return "a string literal";
          },
          [](const RealLiteral&) -> std::string_view {
            return "a real literal";
          },
          [](const NullLiteral&) -> std::string_view {
            return "a null literal";
          },
          [](const ThisHandle&) -> std::string_view { return "a this handle"; },
          [](const RandomizedObject&) -> std::string_view {
            return "the object a randomize call randomizes";
          },
          [](const QueueLastIndex&) -> std::string_view {
            return "a queue's last index";
          },
          [](const ProceduralVarRef&) -> std::string_view {
            return "a local variable reference";
          },
          [](const ClassPropertyRef&) -> std::string_view {
            return "a property reference";
          },
          [](const StaticPropertyRef&) -> std::string_view {
            return "a static property reference";
          },
          [](const RoutedValueRef&) -> std::string_view {
            return "a routed value reference";
          },
          [](const RoutedViewPlaceRef&) -> std::string_view {
            return "a routed view place reference";
          },
          [](const RoutedObjectRef&) -> std::string_view {
            return "a routed object reference";
          },
          [](const ScopeArgumentRef&) -> std::string_view {
            return "a scope argument reference";
          },
          [](const IterationBindingRef&) -> std::string_view {
            return "an iteration binding reference";
          },
          [](const PatternVarRef&) -> std::string_view {
            return "a pattern variable reference";
          },
          [](const NamespaceValueRef&) -> std::string_view {
            return "a namespace variable reference";
          },
          [](const OpaqueValueRef&) -> std::string_view {
            return "a value evaluated elsewhere";
          }},
      primary);
}

// A call as a report names it. A builtin method is named by its entry: many
// constructs lower to one, and the entry is what says which construct this
// was.
auto DescribeCall(const SubroutineRef& callee) -> std::string {
  return std::visit(
      Overloaded{
          [](const StructuralSubroutineRef&) -> std::string {
            return "a subroutine call";
          },
          [](const MethodCallRef&) -> std::string { return "a method call"; },
          [](const StaticMethodCallRef&) -> std::string {
            return "a static method call";
          },
          [](const ResolvedMethodCallRef&) -> std::string {
            return "a call of a static method the specialization settles";
          },
          [](const SystemSubroutineRef&) -> std::string {
            return "a system subroutine call";
          },
          [](const BuiltinMethodRef& ref) -> std::string {
            return std::format(
                "a call of the builtin method '{}'",
                support::RuntimeEntryOf(ref.method).name);
          },
          [](const EnumMethodRef&) -> std::string {
            return "an enum method call";
          },
          [](const ArrayIteratorMethodRef&) -> std::string {
            return "an array iterator method call";
          },
          [](const PastValueRef&) -> std::string {
            return "a past value read";
          },
          [](const ValueChangeRef&) -> std::string {
            return "a value change read";
          },
          [](const ForeignImportRef&) -> std::string {
            return "a foreign import call";
          },
          [](const NamespaceSubroutineRef&) -> std::string {
            return "a namespace subroutine call";
          },
          [](const PublishedScopeMethodRef&) -> std::string {
            return "a call on another unit's scope";
          }},
      callee);
}

// What a node is, in the words a report of it uses.
auto Describe(const ExprData& data) -> std::string {
  return std::visit(
      Overloaded{
          [](const PrimaryExpr& e) -> std::string {
            return std::string{KindOf(e.data)};
          },
          [](const UnaryExpr&) -> std::string { return "a unary operation"; },
          [](const BinaryExpr&) -> std::string { return "a binary operation"; },
          [](const ConditionalExpr&) -> std::string { return "a conditional"; },
          [](const AssignExpr&) -> std::string { return "an assignment"; },
          [](const IncDecExpr&) -> std::string {
            return "an increment or decrement";
          },
          [](const CallExpr& e) -> std::string {
            return DescribeCall(e.callee);
          },
          [](const CalleeDefaultExpr&) -> std::string {
            return "an omitted argument's default";
          },
          [](const ConversionExpr&) -> std::string { return "a conversion"; },
          [](const ConstantExpr&) -> std::string { return "a constant"; },
          [](const ElaborationConstantExpr&) -> std::string {
            return "an elaboration constant";
          },
          [](const ResolvedValueExpr&) -> std::string {
            return "a specialization's value";
          },
          [](const ValueRangeExpr&) -> std::string { return "a value range"; },
          [](const InsideExpr&) -> std::string { return "a set membership"; },
          [](const ElementSelectExpr&) -> std::string {
            return "an element select";
          },
          [](const RangeSelectExpr&) -> std::string {
            return "a range select";
          },
          [](const MemberAccessExpr&) -> std::string {
            return "a member access";
          },
          [](const ClassPropertyAccessExpr&) -> std::string {
            return "a property access";
          },
          [](const StaticMemberAccessExpr&) -> std::string {
            return "a static member access";
          },
          [](const InterfaceMemberAccessExpr&) -> std::string {
            return "an interface member access";
          },
          [](const InterfaceInstanceAccessExpr&) -> std::string {
            return "an interface instance access";
          },
          [](const ConcatExpr&) -> std::string { return "a concatenation"; },
          [](const StreamingConcatExpr&) -> std::string {
            return "a streaming concatenation";
          },
          [](const ReplicationExpr&) -> std::string { return "a replication"; },
          [](const AssignmentPatternExpr&) -> std::string {
            return "an assignment pattern";
          },
          [](const AssignmentPatternReplicationExpr&) -> std::string {
            return "a replicated assignment pattern";
          },
          [](const DynamicArrayNewExpr&) -> std::string {
            return "a dynamic array construction";
          },
          [](const ClassNewExpr&) -> std::string {
            return "an object construction";
          },
          [](const CopyClassExpr&) -> std::string {
            return "a shallow copy of an object";
          },
          [](const AssociativeAssignmentPatternExpr&) -> std::string {
            return "an associative array pattern";
          },
          [](const AssignmentPatternKeyedExpr&) -> std::string {
            return "a keyed assignment pattern";
          },
          [](const TaggedUnionExpr&) -> std::string {
            return "a tagged union expression";
          },
          [](const DynamicCastExpr&) -> std::string {
            return "a dynamic cast";
          },
          [](const CovergroupNewExpr&) -> std::string {
            return "a covergroup construction";
          },
          [](const CovergroupMethodCallExpr&) -> std::string {
            return "a covergroup method call";
          },
          [](const CovergroupOptionsExpr&) -> std::string {
            return "a covergroup's options";
          },
          [](const RandomizeExpr&) -> std::string {
            return "a randomize call";
          },
          [](const RandModeSetExpr&) -> std::string {
            return "a rand_mode call";
          },
          [](const RandModeGetExpr&) -> std::string {
            return "a rand_mode query";
          },
          [](const ConstraintModeSetExpr&) -> std::string {
            return "a constraint_mode call";
          },
          [](const ConstraintModeGetExpr&) -> std::string {
            return "a constraint_mode query";
          }},
      data);
}

auto KindOf(const StmtData& data) -> std::string_view {
  return std::visit(
      Overloaded{
          [](const EmptyStmt&) -> std::string_view {
            return "an empty statement";
          },
          [](const VarDeclStmt&) -> std::string_view {
            return "a variable declaration statement";
          },
          [](const ExprStmt&) -> std::string_view {
            return "an expression statement";
          },
          [](const BlockStmt&) -> std::string_view { return "a block"; },
          [](const ForkStmt&) -> std::string_view { return "a fork"; },
          [](const IfStmt&) -> std::string_view { return "an if statement"; },
          [](const CaseStmt&) -> std::string_view {
            return "a case statement";
          },
          [](const PatternCaseStmt&) -> std::string_view {
            return "a pattern case statement";
          },
          [](const RandCaseStmt&) -> std::string_view {
            return "a randcase statement";
          },
          [](const AssertStmt&) -> std::string_view {
            return "an immediate assertion";
          },
          [](const CoverStmt&) -> std::string_view {
            return "an immediate cover";
          },
          [](const ConcurrentAssertStmt&) -> std::string_view {
            return "a concurrent assertion";
          },
          [](const ConcurrentCoverStmt&) -> std::string_view {
            return "a concurrent cover";
          },
          [](const ExpectStmt&) -> std::string_view {
            return "an expect statement";
          },
          [](const ForStmt&) -> std::string_view { return "a for statement"; },
          [](const ForeachStmt&) -> std::string_view {
            return "a foreach statement";
          },
          [](const WhileStmt&) -> std::string_view {
            return "a while statement";
          },
          [](const RepeatStmt&) -> std::string_view {
            return "a repeat statement";
          },
          [](const DoWhileStmt&) -> std::string_view {
            return "a do-while statement";
          },
          [](const ForeverStmt&) -> std::string_view {
            return "a forever statement";
          },
          [](const BreakStmt&) -> std::string_view { return "a break"; },
          [](const ContinueStmt&) -> std::string_view { return "a continue"; },
          [](const ReturnStmt&) -> std::string_view {
            return "a return statement";
          },
          [](const TimedStmt&) -> std::string_view {
            return "a timed statement";
          },
          [](const DelayedAssignStmt&) -> std::string_view {
            return "a delayed assignment";
          },
          [](const EventTriggerStmt&) -> std::string_view {
            return "an event trigger statement";
          },
          [](const WaitStmt&) -> std::string_view {
            return "a wait statement";
          },
          [](const WaitOrderStmt&) -> std::string_view {
            return "a wait_order statement";
          },
          [](const WaitForkStmt&) -> std::string_view { return "a wait fork"; },
          [](const DisableForkStmt&) -> std::string_view {
            return "a disable fork";
          },
          [](const DisableStmt&) -> std::string_view {
            return "a disable statement";
          },
          [](const ProceduralContinuousAssignStmt&) -> std::string_view {
            return "a procedural continuous assignment";
          },
          [](const ProceduralContinuousEndStmt&) -> std::string_view {
            return "a deassign or release statement";
          },
          [](const ConstraintStmt&) -> std::string_view {
            return "a constraint block's constraints";
          }},
      data);
}

// One reach of an expression: the expression holding it, or the name of a
// holder that is none, and how that holder reaches it.
struct Reach {
  std::optional<ExprId> from;
  std::string_view holder;
  OperandSlot slot;
};

auto DescribeReach(const base::Arena<Expr, ExprId>& exprs, const Reach& reach)
    -> std::string {
  const std::string holder = reach.from.has_value()
                                 ? Describe(exprs.Get(*reach.from).data)
                                 : std::string{reach.holder};
  switch (reach.slot) {
    case OperandSlot::kOperand:
      return holder;
    case OperandSlot::kReport:
      return std::format("the report of {}", holder);
    case OperandSlot::kSensitivity:
      return std::format("the sensitivity of {}", holder);
    case OperandSlot::kShared:
      return std::format("the value {} shares", holder);
    case OperandSlot::kHistory:
      return std::format("the clock of {}", holder);
  }
  throw InternalError("hir::DescribeReach: unknown OperandSlot");
}

// The reaches of each expression of one arena. `where` names the body or scope
// the arena is of, and is asked only once there is something to report: the
// verifier runs over every body of every unit, and composing a name for each
// costs more than the count itself.
struct ArenaReaches {
  std::function<std::string()> where;
  const base::Arena<Expr, ExprId>* exprs;
  const base::Arena<Pattern, PatternId>* patterns;
  // The trees a property is written in, which only a procedural body has.
  std::optional<PropertyTrees> properties;
  // The constraints written in it (LRM 18.5, 18.7).
  const base::Arena<Constraint, ConstraintId>* constraints;
  std::vector<std::vector<Reach>> at;

  ArenaReaches(
      const ExpressionArenas& code, std::optional<PropertyTrees> properties,
      std::function<std::string()> where)
      : where(std::move(where)),
        exprs(&code.exprs),
        patterns(&code.patterns),
        properties(properties),
        constraints(&code.constraints),
        at(code.exprs.size()) {
  }
};

// What records the expressions one holder names: the expression `from`, or the
// holder named `holder` where there is none. An expression is evaluated at
// every reach of it, and what it holds is evaluated when it is, so its own
// operands are followed on its first reach and not again. An expression
// nothing holds is never reached, and so is no reach of its operands: nothing
// evaluates it. An id is a position in the arena of the body that minted it, so
// one carried into another body lands outside it or on an unrelated node, and
// one outside is refused where its holder is.
struct Reacher {
  ArenaReaches* reaches;
  std::optional<ExprId> from;
  std::string_view holder;

  void operator()(ExprId id, OperandSlot slot) const {
    const Reach reach{.from = from, .holder = holder, .slot = slot};
    if (id.value >= reaches->at.size()) {
      throw InternalError(
          std::format(
              "hir verify: {} in {} names expression {}, which the arena it "
              "indexes does not hold",
              DescribeReach(*reaches->exprs, reach), reaches->where(),
              id.value));
    }
    switch (slot) {
      case OperandSlot::kReport:
      case OperandSlot::kSensitivity:
      case OperandSlot::kShared:
        return;
      // A sampled value function's clock is evaluated by what keeps its
      // history, which is one reach as an operand is.
      case OperandSlot::kOperand:
      case OperandSlot::kHistory:
        break;
    }
    std::vector<Reach>& reached = reaches->at.at(id.value);
    reached.push_back(reach);
    if (reached.size() > 1) {
      return;
    }
    const Expr& expr = reaches->exprs->Get(id);
    const diag::FailureContext standing_at(expr.span);
    ForEachOperand(
        expr.data, Reacher{.reaches = reaches, .from = id, .holder = {}});
  }

  void ThroughPattern(PatternId id) const {
    const Reacher from_pattern{
        .reaches = reaches,
        .from = std::nullopt,
        .holder = "a constant pattern"};
    ForEachPatternOperand(*reaches->patterns, id, [&](ExprId e) {
      from_pattern(e, OperandSlot::kOperand);
    });
  }

  void ThroughProperty(PropertyExprId id) const {
    if (!reaches->properties.has_value()) {
      throw InternalError(
          "hir verify: a property was written where no body holds its tree");
    }
    const Reacher from_property{
        .reaches = reaches, .from = std::nullopt, .holder = "a property"};
    ForEachPropertyOperand(*reaches->properties, id, [&](ExprId e) {
      from_property(e, OperandSlot::kOperand);
    });
  }

  void ThroughConstraint(ConstraintId id) const {
    const Reacher from_constraint{
        .reaches = reaches, .from = std::nullopt, .holder = "a constraint"};
    ForEachConstraintOperand(*reaches->constraints, id, [&](ExprId e) {
      from_constraint(e, OperandSlot::kOperand);
    });
  }
};

auto ReachFrom(
    ArenaReaches& reaches, std::optional<ExprId> from, std::string_view holder)
    -> Reacher {
  return Reacher{.reaches = &reaches, .from = from, .holder = holder};
}

// Reaches what the statement `id` of `body` holds, and what every statement
// under it does.
void ReachFromStmt(
    const ProceduralBody& body, ArenaReaches& reaches, StmtId id) {
  const Stmt& stmt = body.stmts.Get(id);
  const diag::FailureContext at(stmt.span);
  ForEachExpr(stmt.data, ReachFrom(reaches, std::nullopt, KindOf(stmt.data)));
  ForEachChildStmt(
      stmt.data, [&](StmtId child) { ReachFromStmt(body, reaches, child); });
}

// The expression `id` is reached at most once.
void VerifyReachedOnce(
    const ArenaReaches& reaches, ExprId id, const Expr& expr) {
  const std::vector<Reach>& reached = reaches.at.at(id.value);
  if (reached.size() < 2) {
    return;
  }
  std::string standing;
  for (const Reach& reach : reached | std::views::take(3)) {
    if (!standing.empty()) {
      standing += ", ";
    }
    standing += DescribeReach(*reaches.exprs, reach);
  }
  throw InternalError(
      std::format(
          "hir verify: {} (expression {}) in {} is reached {} times: {}",
          Describe(expr.data), id.value, reaches.where(), reached.size(),
          standing));
}

void ForEachClassRead(const Primary& primary, const auto& read) {
  std::visit(
      Overloaded{
          [](const IntegerLiteral&) {}, [](const StringLiteral&) {},
          [](const RealLiteral&) {}, [](const NullLiteral&) {},
          [](const ThisHandle&) {}, [](const RandomizedObject&) {},
          [](const QueueLastIndex&) {}, [](const ProceduralVarRef&) {},
          [&](const ClassPropertyRef& r) { read(r.target.owner); },
          [&](const StaticPropertyRef& r) {
            std::visit(
                Overloaded{
                    [&](const RunTimeClassStaticTarget& t) {
                      read(t.property.owner);
                    },
                    [&](const ClassStaticPropertyTarget& t) { read(t.owner); },
                    [](const ResolvedStaticTarget&) {}},
                r.target);
          },
          [](const RoutedValueRef&) {}, [](const RoutedViewPlaceRef&) {},
          [](const RoutedObjectRef&) {}, [](const ScopeArgumentRef&) {},
          [](const IterationBindingRef&) {}, [](const PatternVarRef&) {},
          [](const NamespaceValueRef&) {}, [](const OpaqueValueRef&) {}},
      primary);
}

void ForEachClassRead(const SubroutineRef& callee, const auto& read) {
  std::visit(
      Overloaded{
          [](const StructuralSubroutineRef&) {},
          [&](const MethodCallRef& ref) {
            std::visit(
                Overloaded{
                    [&](const ClassMethodTarget& target) {
                      read(target.owner);
                    },
                    [&](const BuiltinHookCallee& hook) { read(hook.cls); }},
                ref.callee);
          },
          [&](const StaticMethodCallRef& ref) { read(ref.callee.owner); },
          [](const ResolvedMethodCallRef&) {},
          [](const SystemSubroutineRef&) {}, [](const BuiltinMethodRef&) {},
          [](const EnumMethodRef&) {}, [](const ArrayIteratorMethodRef&) {},
          [](const PastValueRef&) {}, [](const ValueChangeRef&) {},
          [](const ForeignImportRef&) {}, [](const NamespaceSubroutineRef&) {},
          [](const PublishedScopeMethodRef&) {}},
      callee);
}

// Calls `read` with each class `data` reads: the class whose declaration says
// what the node means. A method call reads the class declaring the method, and
// a call of a hook a class has without declaring it reads that class, whose
// lineage says which body runs (LRM 18.6.2); a property reads the class
// declaring it; and a construction reads the class it builds. A handle's type
// and a cast only name their class, and what the specialization the code runs
// as settles is read off the class of that code.
void ForEachClassRead(const ExprData& data, const auto& read) {
  std::visit(
      Overloaded{
          [&](const PrimaryExpr& e) { ForEachClassRead(e.data, read); },
          [](const UnaryExpr&) {},
          [](const BinaryExpr&) {},
          [](const ConditionalExpr&) {},
          [](const AssignExpr&) {},
          [](const IncDecExpr&) {},
          [&](const CallExpr& e) { ForEachClassRead(e.callee, read); },
          [](const CalleeDefaultExpr&) {},
          [](const ConversionExpr&) {},
          [](const ConstantExpr&) {},
          [](const ElaborationConstantExpr&) {},
          [](const ResolvedValueExpr&) {},
          [](const ValueRangeExpr&) {},
          [](const InsideExpr&) {},
          [](const ElementSelectExpr&) {},
          [](const RangeSelectExpr&) {},
          [](const MemberAccessExpr&) {},
          [&](const ClassPropertyAccessExpr& e) { read(e.target.owner); },
          [](const StaticMemberAccessExpr&) {},
          [](const InterfaceMemberAccessExpr&) {},
          [](const InterfaceInstanceAccessExpr&) {},
          [](const ConcatExpr&) {},
          [](const StreamingConcatExpr&) {},
          [](const ReplicationExpr&) {},
          [](const AssignmentPatternExpr&) {},
          [](const AssignmentPatternReplicationExpr&) {},
          [](const DynamicArrayNewExpr&) {},
          [&](const ClassNewExpr& e) {
            if (const auto* named =
                    std::get_if<NamedConstruction>(&e.construction)) {
              read(named->class_id);
            }
          },
          [](const CopyClassExpr&) {},
          [](const AssociativeAssignmentPatternExpr&) {},
          [](const AssignmentPatternKeyedExpr&) {},
          [](const TaggedUnionExpr&) {},
          [](const DynamicCastExpr&) {},
          [](const CovergroupNewExpr&) {},
          [](const CovergroupMethodCallExpr&) {},
          [](const CovergroupOptionsExpr&) {},
          [](const RandomizeExpr&) {},
          [](const RandModeSetExpr&) {},
          [](const RandModeGetExpr&) {},
          [](const ConstraintModeSetExpr&) {},
          [](const ConstraintModeGetExpr&) {}},
      data);
}

// `unit` holds a declaration of `cls`, which `reader` names something reading.
// A unit holds what another unit published of every class it reads, and nothing
// below HIR reads a signature.
void RequireDeclaration(
    const CompilationUnit& unit, ClassId cls, const auto& reader) {
  if (unit.classes.HasDeclaration(cls)) return;
  throw InternalError(
      std::format(
          "hir verify: {} reads class '{}' of unit '{}', of which unit '{}' "
          "holds no declaration",
          reader(), support::DisplayOf(unit.classes.PathOf(cls)),
          unit.classes.KeyOf(cls).unit_name, unit.name));
}

// The unit holds a declaration of each class the expression `id` reads.
void VerifyClassReads(
    const CompilationUnit& unit, const ArenaReaches& reaches, ExprId id,
    const Expr& expr) {
  ForEachClassRead(expr.data, [&](ClassId cls) {
    RequireDeclaration(unit, cls, [&] {
      return std::format(
          "{} (expression {}) in {}", Describe(expr.data), id.value,
          reaches.where());
    });
  });
}

// What a report says of a reference to the namespace `owner` where the unit
// holds no declaration of it, and nothing where it holds one.
auto UnheldNamespace(const CompilationUnit& unit, NamespaceId owner)
    -> std::optional<std::string> {
  if (owner.value < unit.namespaces.size() &&
      unit.namespaces.HasDeclaration(owner)) {
    return std::nullopt;
  }
  return std::format(
      "namespace {}, which unit '{}' holds no declaration of", owner.value,
      unit.name);
}

// What a report says of a reference to the `kind` at `position` of the
// namespace `owner`, which declares `count` of them, and nothing where it
// declares one there.
auto UndeclaredNamespaceMember(
    const CompilationUnit& unit, NamespaceId owner, std::string_view kind,
    std::uint32_t position, std::size_t count) -> std::optional<std::string> {
  if (position < count) return std::nullopt;
  return std::format(
      "{} {} of namespace '{}', which declares {}", kind, position,
      unit.namespaces.KeyOf(owner).unit_name, count);
}

auto MissingNamespaceVariable(
    const CompilationUnit& unit, const NamespaceValueRef& ref)
    -> std::optional<std::string> {
  if (auto unheld = UnheldNamespace(unit, ref.owner)) return unheld;
  return UndeclaredNamespaceMember(
      unit, ref.owner, "variable", ref.variable.value,
      unit.namespaces.Declaration(ref.owner).variables.size());
}

auto MissingNamespaceSubroutine(
    const CompilationUnit& unit, NamespaceId owner,
    NamespaceSubroutineId subroutine) -> std::optional<std::string> {
  if (auto unheld = UnheldNamespace(unit, owner)) return unheld;
  return UndeclaredNamespaceMember(
      unit, owner, "subroutine", subroutine.value,
      unit.namespaces.Declaration(owner).subroutines.size());
}

// A member of a namespace the expression `id` names is one the unit holds a
// declaration of the namespace of, and one that namespace declares. What a read
// set or a sampled cell names is a read one of these expressions makes, so it
// is checked here.
void VerifyNamespaceMembers(
    const CompilationUnit& unit, const ArenaReaches& reaches, ExprId id,
    const Expr& expr) {
  const auto require = [&](const std::optional<std::string>& missing) {
    if (missing.has_value()) {
      throw InternalError(
          std::format(
              "hir verify: {} (expression {}) in {} names {}",
              Describe(expr.data), id.value, reaches.where(), *missing));
    }
  };
  if (const auto* primary = std::get_if<PrimaryExpr>(&expr.data)) {
    if (const auto* r = std::get_if<NamespaceValueRef>(&primary->data)) {
      require(MissingNamespaceVariable(unit, *r));
    }
  }
  const auto* call = std::get_if<CallExpr>(&expr.data);
  if (call == nullptr) return;
  if (const auto* r = std::get_if<NamespaceSubroutineRef>(&call->callee)) {
    require(MissingNamespaceSubroutine(unit, r->owner, r->subroutine));
  }
  const auto* imported = std::get_if<ForeignImportRef>(&call->callee);
  if (imported == nullptr || !imported->declaring_scope.has_value()) return;
  const auto* space =
      std::get_if<NamespaceDeclaringScope>(&*imported->declaring_scope);
  if (space == nullptr) return;
  for (const std::optional<NamespaceSubroutineId>& evaluator :
       space->defaults) {
    if (evaluator.has_value()) {
      require(MissingNamespaceSubroutine(unit, space->owner, *evaluator));
    }
  }
}

// The unit holds each namespace's variable a formal of `subroutine` is bound
// to.
void VerifyNamespaceFormals(
    const CompilationUnit& unit, const SubroutineDecl& subroutine,
    const auto& where) {
  for (std::size_t position = 0; position < subroutine.params.size();
       ++position) {
    const auto* kept =
        std::get_if<NamespaceValueRef>(&subroutine.params[position].variable);
    if (kept == nullptr) continue;
    if (const std::optional<std::string> reported =
            MissingNamespaceVariable(unit, *kept)) {
      throw InternalError(
          std::format(
              "hir verify: formal {} of {} binds {}", position, where(),
              *reported));
    }
  }
}

// What a namespace unit defines matches what its entry for itself declares: a
// variable at every position defined, a subroutine of its scope for every
// subroutine.
void VerifyNamespaceDefinition(const CompilationUnit& unit) {
  const bool is_namespace = !hir::RootsAnObject(unit.definition);
  if (unit.namespace_definition.has_value() != is_namespace) {
    throw InternalError(
        std::format(
            "hir verify: unit '{}' {} what a namespace defines, and {} one",
            unit.name,
            unit.namespace_definition.has_value() ? "holds" : "lacks",
            is_namespace ? "is" : "is not"));
  }
  if (!unit.namespace_definition.has_value()) return;
  const NamespaceDefinition& defined = *unit.namespace_definition;
  if (const std::optional<std::string> unheld =
          UnheldNamespace(unit, defined.entry)) {
    throw InternalError(
        std::format("hir verify: unit '{}' defines {}", unit.name, *unheld));
  }
  if (!unit.namespaces.IsOwn(defined.entry)) {
    throw InternalError(
        std::format(
            "hir verify: unit '{}' defines namespace '{}', another unit",
            unit.name, unit.namespaces.KeyOf(defined.entry).unit_name));
  }
  const NamespaceDeclaration& declared =
      unit.namespaces.Declaration(defined.entry);
  if (defined.variables.size() != declared.variables.size() ||
      defined.subroutines.size() != declared.subroutines.size()) {
    throw InternalError(
        std::format(
            "hir verify: unit '{}' defines {} variables and {} subroutines of "
            "a namespace declaring {} and {}",
            unit.name, defined.variables.size(), defined.subroutines.size(),
            declared.variables.size(), declared.subroutines.size()));
  }
  for (const NamespaceVariableId id : defined.variables.Ids()) {
    if (defined.variables.IsDefined(id)) continue;
    throw InternalError(
        std::format(
            "hir verify: unit '{}' defines no variable '{}' its namespace "
            "declares",
            unit.name, support::DisplayOf(declared.variables.Get(id).name)));
  }
  // The scope's subroutine a declared subroutine is evaluates its defaults by
  // the subroutines the declaration names for them.
  const auto& subroutines = unit.root_scope.structural_subroutines;
  for (const NamespaceSubroutineId id : defined.subroutines.Ids()) {
    const StructuralSubroutineId body = defined.subroutines.Get(id);
    if (body.value >= subroutines.size()) continue;
    const SubroutineDecl& decl = subroutines.Get(body);
    const diag::FailureContext at(decl.span);
    const NamespaceSubroutine& listed = declared.subroutines.Get(id);
    if (decl.params.size() != listed.defaults.size()) continue;
    for (std::size_t j = 0; j < decl.params.size(); ++j) {
      const std::optional<StructuralSubroutineId> stated =
          listed.defaults[j].transform([&](NamespaceSubroutineId evaluator) {
            return defined.subroutines.Get(evaluator);
          });
      if (stated == decl.params[j].default_evaluator) continue;
      throw InternalError(
          std::format(
              "hir verify: subroutine '{}' of namespace '{}' names another "
              "evaluator for formal {} than its scope's subroutine does",
              listed.prototype.name, unit.name, j));
    }
  }
}

// A behavior `declared` names -- one a method overrides, or one of an interface
// class and what answers it -- is a method of a class the unit holds that
// introduces a behavior (LRM 8.20). A behavior is named by the introducing
// method's position, which nothing but this checks against what that class
// declares.
void VerifyBehaviorsOf(
    const CompilationUnit& unit, const ClassDeclaration& declared,
    const auto& by) {
  const auto require = [&](const ClassMethodTarget& behavior) {
    RequireDeclaration(unit, behavior.owner, by);
    const DeclaredMethods& methods =
        unit.classes.Declaration(behavior.owner).methods;
    if (behavior.method.value >= methods.size() ||
        !std::holds_alternative<IntroducesVirtual>(
            methods.Get(behavior.method).dispatch)) {
      throw InternalError(
          std::format(
              "hir verify: {} names method {} of class '{}' as a behavior, "
              "which introduces none",
              by(), behavior.method.value,
              support::DisplayOf(unit.classes.PathOf(behavior.owner))));
    }
  };
  for (const DeclaredMethod& method : declared.methods) {
    if (const auto* overriding =
            std::get_if<OverridesVirtual>(&method.dispatch)) {
      require(overriding->overridden);
    }
  }
  for (const ConformingBehavior& answered : declared.conforming) {
    require(answered.interface_behavior);
    if (answered.answered_by.has_value()) require(*answered.answered_by);
  }
}

// `defaults` states one evaluator per formal of `interface`, and names none
// past the `count` callables of whatever declares it: the two lists are read
// side by side, and nothing else holds them in step.
template <typename Id>
void VerifyDefaults(
    const CalleeInterface& interface,
    const std::vector<std::optional<Id>>& defaults, std::size_t count,
    const auto& what) {
  if (defaults.size() != interface.params.size()) {
    throw InternalError(
        std::format(
            "hir verify: {} states {} defaults for {} formals", what(),
            defaults.size(), interface.params.size()));
  }
  for (const std::optional<Id>& evaluator : defaults) {
    if (evaluator.has_value() && evaluator->value >= count) {
      throw InternalError(
          std::format(
              "hir verify: {} names evaluator {} of a declarer of {}", what(),
              evaluator->value, count));
    }
  }
}

// A constructor's evaluators are one per formal, each a method of the class it
// names. That is the class that wrote the default, which may be one this class
// extends (LRM 8.17), so the unit holds its declaration as it holds that of
// every class it reads.
void VerifyConstructorDefaults(
    const CompilationUnit& unit, ClassId of,
    const DeclaredConstructor& entered) {
  const auto what = [&] {
    return std::format(
        "the constructor of class '{}'",
        support::DisplayOf(unit.classes.PathOf(of)));
  };
  if (entered.defaults.size() != entered.interface.params.size()) {
    throw InternalError(
        std::format(
            "hir verify: {} states {} defaults for {} formals", what(),
            entered.defaults.size(), entered.interface.params.size()));
  }
  for (const std::optional<ClassMethodTarget>& evaluator : entered.defaults) {
    if (!evaluator.has_value()) continue;
    RequireDeclaration(unit, evaluator->owner, what);
    const std::size_t count =
        unit.classes.Declaration(evaluator->owner).methods.size();
    if (evaluator->method.value >= count) {
      throw InternalError(
          std::format(
              "hir verify: {} names evaluator {} of a declarer of {}", what(),
              evaluator->method.value, count));
    }
  }
}

// Every list of evaluators the unit holds, of each class, scope class and
// namespace it holds the declaration of.
void VerifyDeclaredDefaults(const CompilationUnit& unit) {
  for (const ClassId id : unit.classes.Ids()) {
    if (!unit.classes.HasDeclaration(id)) continue;
    const ClassDeclaration& declared = unit.classes.Declaration(id);
    const std::size_t count = declared.methods.size();
    for (const MethodId at : declared.methods.Ids()) {
      const DeclaredMethod& method = declared.methods.Get(at);
      VerifyDefaults(method.prototype.interface, method.defaults, count, [&] {
        return std::format(
            "method '{}' of class '{}'", method.prototype.name,
            support::DisplayOf(unit.classes.PathOf(id)));
      });
    }
    if (declared.constructor.has_value()) {
      VerifyConstructorDefaults(unit, id, *declared.constructor);
    }
  }
  for (const ScopeClassId id : unit.scope_classes.Ids()) {
    if (!unit.scope_classes.HasSignature(id)) continue;
    const ScopeClassSignature& scope = unit.scope_classes.Signature(id);
    for (const ScopeCallable& callable : scope.callables) {
      VerifyDefaults(
          callable.prototype.interface, callable.defaults,
          scope.callables.size(), [&] {
            return std::format(
                "subroutine '{}' of scope class '{}'", callable.prototype.name,
                support::DisplayOf(unit.scope_classes.KeyOf(id).class_path));
          });
    }
  }
  for (const NamespaceId id : unit.namespaces.Ids()) {
    if (!unit.namespaces.HasDeclaration(id)) continue;
    const NamespaceDeclaration& declared = unit.namespaces.Declaration(id);
    for (const NamespaceSubroutine& subroutine : declared.subroutines) {
      VerifyDefaults(
          subroutine.prototype.interface, subroutine.defaults,
          declared.subroutines.size(), [&] {
            return std::format(
                "subroutine '{}' of namespace '{}'", subroutine.prototype.name,
                unit.namespaces.KeyOf(id).unit_name);
          });
    }
  }
}

// Whether `ancestor` is `of` or a covergroup `of` extends, along what the unit
// holds of each (LRM 19.4.1).
auto IsOrExtends(
    const CompilationUnit& unit, CovergroupId of, CovergroupId ancestor)
    -> bool {
  for (std::optional<CovergroupId> at = of; at.has_value();) {
    if (*at == ancestor) return true;
    if (at->value >= unit.covergroups.size() ||
        !unit.covergroups.IsPublished(*at)) {
      return false;
    }
    at = unit.covergroups.Published(*at).base;
  }
  return false;
}

// The covergroup declaring the item `item` names.
auto CovergroupOf(const CoverageItemRef& item) -> CovergroupId {
  return std::visit(
      Overloaded{
          [](const CoverpointRef& point) { return point.covergroup; },
          [](const CrossRef& cross) { return cross.covergroup; }},
      item);
}

// `item` names a covergroup the unit holds a declaration of, and a coverpoint
// or cross that declaration has.
void RequireCoverageItem(
    const CompilationUnit& unit, const CoverageItemRef& item, const auto& by) {
  const CovergroupId covergroup = CovergroupOf(item);
  const std::string_view kind = std::visit(
      Overloaded{
          [](const CoverpointRef&) -> std::string_view { return "coverpoint"; },
          [](const CrossRef&) -> std::string_view { return "cross"; }},
      item);
  if (covergroup.value >= unit.covergroups.size() ||
      !unit.covergroups.IsPublished(covergroup)) {
    throw InternalError(
        std::format(
            "hir verify: {} names a {} of covergroup {}, of which the unit "
            "holds no declaration",
            by(), kind, covergroup.value));
  }
  const PublishedCovergroup& published = unit.covergroups.Published(covergroup);
  struct Place {
    std::size_t position;
    std::size_t declared;
  };
  const auto [position, declared] = std::visit(
      Overloaded{
          [&](const CoverpointRef& point) {
            return Place{
                .position = point.coverpoint.value,
                .declared = published.coverpoints.size()};
          },
          [&](const CrossRef& cross) {
            return Place{
                .position = cross.cross.value,
                .declared = published.cross_count};
          }},
      item);
  if (position >= declared) {
    throw InternalError(
        std::format(
            "hir verify: {} names {} {} of covergroup '{}', which declares no "
            "such {}",
            by(), kind, position,
            support::DisplayOf(unit.covergroups.PathOf(covergroup)), kind));
  }
}

// `item` is one `through` declares, or one a covergroup it extends does, which
// is how it reaches the items it names (LRM 19.4.1).
void RequireItemThrough(
    const CompilationUnit& unit, CovergroupId through,
    const CoverageItemRef& item, const auto& by) {
  RequireCoverageItem(unit, item, by);
  const CovergroupId owner = CovergroupOf(item);
  if (!IsOrExtends(unit, through, owner)) {
    throw InternalError(
        std::format(
            "hir verify: {} names an item of covergroup {} through covergroup "
            "{}, which neither is nor extends it",
            by(), owner.value, through.value));
  }
}

// An item `expr` names of a covergroup it uses is one of that covergroup or of
// one it extends.
void VerifyCoverageItems(
    const CompilationUnit& unit, const ArenaReaches& reaches,
    const Expr& expr) {
  const auto check = [&](CovergroupId covergroup,
                         const std::optional<CoverageItemRef>& item) {
    if (item.has_value()) {
      RequireItemThrough(unit, covergroup, *item, reaches.where);
    }
  };
  if (const auto* call = std::get_if<CovergroupMethodCallExpr>(&expr.data)) {
    check(call->covergroup, call->item);
  } else if (
      const auto* options = std::get_if<CovergroupOptionsExpr>(&expr.data)) {
    check(options->covergroup, options->item);
  }
}

// The unit holds a declaration of each class of the coverage library it
// resolved members of; a read of a class closes over the classes it extends,
// which declare the rest of its members.
void VerifyCoverageLibrary(
    const CompilationUnit& unit, const CoverageLibraryMembers& library) {
  const auto by = [] { return std::string{"the coverage library"}; };
  for (const ClassId cls :
       {library.registry.cls, library.group_type.cls,
        library.group_instance.cls, library.item.cls, library.coverpoint.cls,
        library.cross.cls, library.selection.cls}) {
    RequireDeclaration(unit, cls, by);
  }
  for (const auto& entry : library.coverpoint_classes) {
    RequireDeclaration(unit, entry.first, by);
  }
}

// What a class declares is read with what it extends and the interface classes
// it names, since its layout and its tables read theirs. A covergroup is laid
// out from the class embedding it and is counted by its coverpoints' classes,
// and a unit lowering a covergroup makes and calls the coverage library's
// classes.
void VerifyClassReadsOfDeclarations(const CompilationUnit& unit) {
  for (const ClassId id : unit.classes.Ids()) {
    if (!unit.classes.HasDeclaration(id)) continue;
    const ClassDeclaration& declared = unit.classes.Declaration(id);
    const auto by = [&] {
      return std::format(
          "the declaration of class '{}'",
          support::DisplayOf(unit.classes.PathOf(id)));
    };
    if (declared.base.has_value()) {
      RequireDeclaration(unit, *declared.base, by);
    }
    for (const ClassId iface : declared.implements) {
      RequireDeclaration(unit, iface, by);
    }
    VerifyBehaviorsOf(unit, declared, by);
  }
  for (const CovergroupId id : unit.covergroups.Ids()) {
    if (!unit.covergroups.IsPublished(id)) continue;
    const PublishedCovergroup& published = unit.covergroups.Published(id);
    const auto by = [&] {
      return std::format(
          "covergroup '{}'", support::DisplayOf(unit.covergroups.PathOf(id)));
    };
    if (published.factory.has_value()) {
      RequireDeclaration(unit, published.factory->owner, by);
    }
    for (const PublishedCoverpoint& point : published.coverpoints) {
      RequireDeclaration(unit, point.library_class, by);
    }
  }
  if (unit.coverage_library.has_value()) {
    VerifyCoverageLibrary(unit, *unit.coverage_library);
  }
}

// A synchronous drive landed on the instance its target is reached on names the
// member access of the target that reaches it, under the selects the drive
// wrote: the one expression evaluating the instance for both (LRM 14.16).
void VerifyDriveReceiver(
    const ArenaReaches& reaches, ExprId id, const Expr& expr) {
  const auto* assign = std::get_if<AssignExpr>(&expr.data);
  if (assign == nullptr) return;
  const auto* deferred = std::get_if<NonBlockingEffect>(&assign->timing);
  if (deferred == nullptr || !deferred->control.has_value()) return;
  const auto* drive = std::get_if<ClockingDriveControl>(&*deferred->control);
  if (drive == nullptr) return;
  const auto* published = std::get_if<PublishedLanding>(&drive->landing);
  if (published == nullptr) return;
  const auto* target = std::get_if<InstanceOfTarget>(&published->receiver);
  if (target == nullptr) return;
  ExprId written = assign->lhs;
  for (;;) {
    const ExprData& data = reaches.exprs->Get(written).data;
    if (const auto* sel = std::get_if<ElementSelectExpr>(&data)) {
      written = sel->base_value;
    } else if (const auto* range = std::get_if<RangeSelectExpr>(&data)) {
      written = range->base_value;
    } else {
      break;
    }
  }
  if (written != target->access ||
      !std::holds_alternative<InterfaceMemberAccessExpr>(
          reaches.exprs->Get(written).data)) {
    throw InternalError(
        std::format(
            "hir verify: the drive (expression {}) in {} is landed on the "
            "instance expression {} reaches, which is not the member access of "
            "its target",
            id.value, reaches.where(), target->access.value));
  }
}

// Each expression of one arena holds what one node states by itself, once every
// reach into the arena is counted. An expression nothing reaches is evaluated
// by nothing, so what it would read is read by nothing.
void VerifyNodes(const CompilationUnit& unit, const ArenaReaches& reaches) {
  diag::FailureContext at(source::SpanId{});
  for (const ExprId id : reaches.exprs->Ids()) {
    const Expr& expr = reaches.exprs->Get(id);
    at.MoveTo(expr.span);
    VerifyReachedOnce(reaches, id, expr);
    if (!reaches.at.at(id.value).empty()) {
      VerifyClassReads(unit, reaches, id, expr);
      VerifyNamespaceMembers(unit, reaches, id, expr);
    }
    VerifyDriveReceiver(reaches, id, expr);
    VerifyCoverageItems(unit, reaches, expr);
  }
}

// Counts the reaches into one body's expressions. `entered_at` is the
// statements execution enters the body at, which whatever owns the body
// states, and `reach_from_owner` adds the reaches that owner makes itself,
// holding expressions of the body outside any statement of it.
void VerifyBody(
    const CompilationUnit& unit, const ProceduralBody& body,
    std::span<const StmtId> entered_at, const auto& reach_from_owner,
    const auto& where) {
  ArenaReaches reaches{body.code, body.Trees().properties, where};
  for (const StmtId id : entered_at) {
    ReachFromStmt(body, reaches, id);
  }
  const auto from_variable =
      ReachFrom(reaches, std::nullopt, "a variable's declaration");
  for (const ProceduralVarId id : body.code.procedural_vars.Ids()) {
    // A variable declared and never defined holds no expression, and saying so
    // is not this check's to do.
    if (!body.code.procedural_vars.IsDefined(id)) {
      continue;
    }
    const ProceduralVarDecl& variable = body.code.procedural_vars.Get(id);
    if (variable.init.has_value()) {
      from_variable(*variable.init, OperandSlot::kOperand);
    }
  }
  reach_from_owner(reaches);
  VerifyNodes(unit, reaches);
}

void VerifySubroutine(
    const CompilationUnit& unit, const SubroutineDecl& subroutine,
    const auto& reach_from_owner, const auto& where) {
  const diag::FailureContext at(subroutine.span);
  // A prototype states a signature and has no statement to enter at (LRM
  // 8.21).
  const std::vector<StmtId> entered_at =
      subroutine.root_stmt.has_value()
          ? std::vector<StmtId>{*subroutine.root_stmt}
          : std::vector<StmtId>{};
  VerifyBody(
      unit, subroutine.body, entered_at,
      [&](ArenaReaches& reaches) {
        ReachSummary(
            subroutine.summary,
            ReachFrom(reaches, std::nullopt, "a subroutine"));
        reach_from_owner(reaches);
      },
      where);
  VerifyNamespaceFormals(unit, subroutine, where);
}

void VerifyClass(
    const CompilationUnit& unit, const ReplicatedClass& replicated) {
  const ClassId id = replicated.id;
  const ClassDecl& cls = replicated.code;
  const diag::FailureContext at(cls.span);
  const auto owner = [&] {
    return std::format(
        "class '{}' in unit '{}'", support::DisplayOf(unit.classes.PathOf(id)),
        unit.name);
  };
  for (const MethodId method : cls.methods.Ids()) {
    const SubroutineDecl& decl = cls.methods.Get(method);
    VerifySubroutine(
        unit, decl, [](ArenaReaches&) {},
        [&] { return std::format("method '{}' of {}", decl.name, owner()); });
  }
  VerifySubroutine(
      unit, cls.constructor,
      [&](ArenaReaches& reaches) {
        const auto from_base =
            ReachFrom(reaches, std::nullopt, "a base constructor call");
        {
          const diag::FailureContext in_base_call(cls.base_call.span);
          for (const ExprId argument : cls.base_call.arguments) {
            from_base(argument, OperandSlot::kOperand);
          }
        }
        // The constructor runs each initializer, and the class is where it is
        // written.
        const diag::FailureContext in_class(cls.span);
        const auto from_init =
            ReachFrom(reaches, std::nullopt, "a property initializer");
        for (const FieldInit& init : cls.field_inits) {
          from_init(init.value, OperandSlot::kOperand);
        }
      },
      [&] { return std::format("the constructor of {}", owner()); });
  VerifyBody(
      unit, cls.static_init, {},
      [&](ArenaReaches& reaches) {
        const auto from_init =
            ReachFrom(reaches, std::nullopt, "a static property initializer");
        for (const StaticPropertyInit& init : cls.static_property_inits) {
          from_init(init.value, OperandSlot::kOperand);
        }
      },
      [&] { return std::format("the static initializers of {}", owner()); });
}

void ReachBinElements(std::span<const ExprId> elements, const auto& reach) {
  for (const ExprId element : elements) {
    reach(element, OperandSlot::kOperand);
  }
}

void ReachOptions(std::span<const OptionSetting> options, const auto& reach) {
  for (const OptionSetting& option : options) {
    reach(option.value, OperandSlot::kOperand);
  }
}

void ReachMatches(const MatchesRequired& matches, const auto& reach) {
  std::visit(
      Overloaded{
          [](const OneMatch&) {}, [](const EveryMatch&) {},
          [&](ExprId count) { reach(count, OperandSlot::kOperand); }},
      matches);
}

void ReachBin(const BinConstruct& bin, const auto& reach) {
  if (bin.iff.has_value()) reach(*bin.iff, OperandSlot::kOperand);
  std::visit(
      Overloaded{
          [&](const ValueBins& values) {
            std::visit(
                Overloaded{
                    [](const OneBin&) {}, [](const BinPerValue&) {},
                    [&](const FixedBins& fixed) {
                      reach(fixed.count, OperandSlot::kOperand);
                    }},
                values.array);
            ReachBinElements(values.elements, reach);
            if (values.set.has_value())
              reach(*values.set, OperandSlot::kOperand);
            if (values.filter.has_value()) {
              reach(values.filter->keeps, OperandSlot::kOperand);
            }
          },
          [&](const TransitionBins& transitions) {
            for (const auto& sequence : transitions.sequences) {
              for (const TransitionStep& step : sequence) {
                ReachBinElements(step.values, reach);
                if (step.least.has_value())
                  reach(*step.least, OperandSlot::kOperand);
                if (step.most.has_value())
                  reach(*step.most, OperandSlot::kOperand);
              }
            }
          },
          [](const DefaultBins&) {}, [](const DefaultSequenceBins&) {}},
      bin.form);
}

void ReachCross(const Cross& cross, const auto& reach) {
  if (cross.iff.has_value()) reach(*cross.iff, OperandSlot::kOperand);
  ReachOptions(cross.options, reach);
  for (const CrossBin& bin : cross.bins) {
    if (bin.iff.has_value()) reach(*bin.iff, OperandSlot::kOperand);
  }
  for (const CrossSelectId id : cross.selects.Ids()) {
    std::visit(
        Overloaded{
            [](const SelectAll&) {},
            [&](const SelectBinsOf& select) {
              ReachBinElements(select.intersect, reach);
            },
            [](const SelectNot&) {}, [](const SelectAnd&) {},
            [](const SelectOr&) {},
            [&](const SelectWith& select) {
              reach(select.filter, OperandSlot::kOperand);
              ReachMatches(select.matches, reach);
            },
            [&](const SelectSet& select) {
              reach(select.tuples, OperandSlot::kOperand);
              ReachMatches(select.matches, reach);
            }},
        cross.selects.Get(id));
  }
}

// Each item `group` names is one its declaration or a covergroup it extends
// has: a cross's coverpoints, a coverpoint `binsof` selects and the construct
// whose bins it selects, and what an item replaces, which is an item of the
// same kind of a covergroup it extends (LRM 19.4.1). Its own declaration
// publishes as many items as it declares.
void VerifyCovergroupItems(
    const CompilationUnit& unit, CovergroupId id, const CovergroupDecl& group) {
  const auto by = [&] {
    return std::format(
        "covergroup '{}' in unit '{}'",
        support::DisplayOf(unit.covergroups.PathOf(id)), unit.name);
  };
  const PublishedCovergroup& published = unit.covergroups.Published(id);
  if (published.coverpoints.size() != group.coverpoints.size() ||
      published.cross_count != group.crosses.size()) {
    throw InternalError(
        std::format(
            "hir verify: {} publishes {} coverpoints and {} crosses and "
            "declares {} and {}",
            by(), published.coverpoints.size(), published.cross_count,
            group.coverpoints.size(), group.crosses.size()));
  }
  const auto named = [&](const CoverageItemRef& item) {
    RequireItemThrough(unit, id, item, by);
  };
  const auto replaced = [&](const CoverageItemRef& item) {
    named(item);
    if (CovergroupOf(item) == id) {
      throw InternalError(
          std::format(
              "hir verify: {} replaces an item of its own declaration", by()));
    }
  };
  for (const Coverpoint& point : group.coverpoints) {
    if (point.replaces.has_value()) replaced(*point.replaces);
  }
  for (const Cross& cross : group.crosses) {
    if (cross.replaces.has_value()) replaced(*cross.replaces);
    for (const CoverpointRef& target : cross.targets) named(target);
    for (const CrossSelectId select : cross.selects.Ids()) {
      const auto* binsof =
          std::get_if<SelectBinsOf>(&cross.selects.Get(select));
      if (binsof == nullptr) continue;
      named(binsof->point);
      if (!std::ranges::contains(cross.targets, binsof->point)) {
        throw InternalError(
            std::format(
                "hir verify: {} selects the bins of a coverpoint its cross "
                "does not cross",
                by()));
      }
      if (binsof->construct.has_value() && binsof->point.covergroup == id &&
          binsof->point.coverpoint.value < group.coverpoints.size() &&
          binsof->construct->value >=
              group.coverpoints.Get(binsof->point.coverpoint).bins.size()) {
        throw InternalError(
            std::format(
                "hir verify: {} selects the bins of construct {}, which its "
                "coverpoint lacks",
                by(), binsof->construct->value));
      }
    }
  }
}

// A covergroup that is sampled has an expression for each of its coverpoints,
// and one never sampled has none, nor any guard, since only a sample evaluates
// them (LRM 19.5, 19.6).
void VerifyWhatASampleEvaluates(
    const CompilationUnit& unit, CovergroupId id, const CovergroupDecl& group) {
  const bool sampled = IsSampled(group.sampling);
  const auto guarded = [](const auto& item) { return item.iff.has_value(); };
  const bool expressions_agree =
      std::ranges::all_of(group.coverpoints, [&](const Coverpoint& point) {
        return point.expression.has_value() == sampled;
      });
  const bool any_guard =
      std::ranges::any_of(
          group.coverpoints,
          [&](const Coverpoint& point) {
            return guarded(point) || std::ranges::any_of(point.bins, guarded);
          }) ||
      std::ranges::any_of(group.crosses, [&](const Cross& cross) {
        return guarded(cross) || std::ranges::any_of(cross.bins, guarded);
      });
  if (expressions_agree && (sampled || !any_guard)) return;
  throw InternalError(
      std::format(
          "hir verify: covergroup '{}' in unit '{}' is {} and holds {}",
          support::DisplayOf(unit.covergroups.PathOf(id)), unit.name,
          sampled ? "sampled" : "never sampled",
          sampled ? "a coverpoint with no expression"
                  : "an expression only a sample evaluates"));
}

// A covergroup holds every expression it evaluates in its own body, outside any
// statement: what it samples, its bins, its options and its sampling event.
void VerifyCovergroup(
    const CompilationUnit& unit, const ReplicatedCovergroup& replicated) {
  const CovergroupId id = replicated.id;
  const CovergroupDecl& group = replicated.code;
  const diag::FailureContext at(group.span);
  VerifyBody(
      unit, group.body, {},
      [&](ArenaReaches& reaches) {
        const auto from_group =
            ReachFrom(reaches, std::nullopt, "a covergroup");
        ReachOptions(group.options, from_group);
        std::visit(
            Overloaded{
                [](const SampledByCall&) {},
                [&](const SampledOnEvent& on) {
                  ReachEventControl(
                      on.event, OperandSlot::kOperand, from_group);
                },
                [](const SampledAtBlocks&) {}, [](const NeverSampled&) {}},
            group.sampling);
        const auto from_coverpoint =
            ReachFrom(reaches, std::nullopt, "a coverpoint");
        for (const Coverpoint& point : group.coverpoints) {
          if (point.expression.has_value()) {
            from_coverpoint(*point.expression, OperandSlot::kOperand);
          }
          if (point.iff.has_value()) {
            from_coverpoint(*point.iff, OperandSlot::kOperand);
          }
          ReachOptions(point.options, from_coverpoint);
          for (const BinConstruct& bin : point.bins) {
            ReachBin(bin, from_coverpoint);
          }
        }
        const auto from_cross = ReachFrom(reaches, std::nullopt, "a cross");
        for (const Cross& cross : group.crosses) {
          ReachCross(cross, from_cross);
        }
      },
      [&] {
        return std::format(
            "covergroup '{}' in unit '{}'",
            support::DisplayOf(unit.covergroups.PathOf(id)), unit.name);
      });

  VerifyCovergroupItems(unit, id, group);
  VerifyWhatASampleEvaluates(unit, id, group);
}

void ReachFromDataObjects(ArenaReaches& reaches, const StructuralScope& scope) {
  const auto from_variable =
      ReachFrom(reaches, std::nullopt, "a variable's declaration");
  const auto from_parameter =
      ReachFrom(reaches, std::nullopt, "a parameter's declaration");
  for (const StructuralDataObjectDecl& object : scope.structural_data_objects) {
    std::visit(
        Overloaded{
            [&](const StructuralVariableDecl& decl) {
              if (decl.initializer.has_value()) {
                from_variable(*decl.initializer, OperandSlot::kOperand);
              }
            },
            [](const StructuralDrivenVariableDecl&) {},
            [](const StructuralNetDecl&) {},
            [](const StructuralReferenceDecl&) {},
            [](const StructuralGenvarDecl&) {},
            [](const StructuralConstructionValueDecl&) {},
            [&](const StructuralParameterDecl& decl) {
              if (decl.default_value.has_value()) {
                from_parameter(*decl.default_value, OperandSlot::kOperand);
              }
            },
            [&](const StructuralLocalparamDecl& decl) {
              from_parameter(decl.initializer, OperandSlot::kOperand);
            }},
        object.kind);
  }
}

// The expressions a generate construct holds live in the scope holding the
// construct, whose construction evaluates them.
void ReachFromGenerate(ArenaReaches& reaches, const Generate& generate) {
  const auto from_loop = ReachFrom(reaches, std::nullopt, "a loop generate");
  const auto from_choice =
      ReachFrom(reaches, std::nullopt, "a conditional generate");
  const auto from_block =
      ReachFrom(reaches, std::nullopt, "a generate block's construction");
  std::visit(
      Overloaded{
          [](const SingleBlock&) {},
          [&](const BlocksRepeat& loop) {
            from_loop(loop.initial, OperandSlot::kOperand);
            from_loop(loop.condition, OperandSlot::kOperand);
            from_loop(loop.step, OperandSlot::kOperand);
            from_block(loop.index, OperandSlot::kOperand);
          },
          [&](const BlocksChoose& chosen) {
            for (const SelectionChoice& choice : chosen.choices) {
              std::visit(
                  Overloaded{
                      [&](const ChoiceOnCondition& on) {
                        from_choice(on.condition, OperandSlot::kOperand);
                      },
                      [&](const ChoiceOnLabel& on) {
                        from_choice(on.selector, OperandSlot::kOperand);
                        for (const LabeledItem& item : on.items) {
                          for (const ExprId label : item.labels) {
                            from_choice(label, OperandSlot::kOperand);
                          }
                        }
                      }},
                  choice);
            }
          }},
      generate.counting);
}

void ReachFromConnections(ArenaReaches& reaches, const StructuralScope& scope) {
  const auto from_instance =
      ReachFrom(reaches, std::nullopt, "an instance's construction");
  for (const InstanceMemberDecl& instance : scope.instance_members) {
    for (const InstanceAlternative& alternative : instance.alternatives) {
      for (const ParameterValueAssignment& assigned : alternative.assignments) {
        if (assigned.value.has_value()) {
          from_instance(*assigned.value, OperandSlot::kOperand);
        }
      }
    }
  }
  const auto from_port = ReachFrom(reaches, std::nullopt, "a port connection");
  for (const PortConnection& connection : scope.port_connections) {
    const diag::FailureContext at(connection.span);
    std::visit(
        Overloaded{
            [&](const DataPortConnection& data) {
              std::visit(
                  Overloaded{
                      [&](const PortCellEndpoint& endpoint) {
                        from_port(endpoint.cell, OperandSlot::kOperand);
                      },
                      [](const ValueRoute&) {}},
                  data.endpoint);
              std::visit(
                  Overloaded{
                      [&](ExprId peer) {
                        from_port(peer, OperandSlot::kOperand);
                      },
                      [](const LeftUnconnected&) {}},
                  data.peer);
              ReachSensitivity(data.sensitivity, from_port);
              ReachSensitivity(data.writes, from_port);
            },
            [](const InterfacePortConnection&) {}},
        connection.kind);
  }
  const auto from_join = ReachFrom(reaches, std::nullopt, "a net join");
  for (const NetJoin& join : scope.net_joins) {
    const diag::FailureContext at(join.span);
    for (const ExprId side : join.sides) {
      from_join(side, OperandSlot::kOperand);
    }
  }
}

// Every object an instance declaration stands for is built one of the ways the
// declaration states, so it names one of its alternatives, and there is one
// such entry per object its dimensions count out.
void VerifyInstanceMembers(
    const StructuralScope& scope, const std::string& label) {
  for (const InstanceMemberId id : scope.instance_members.Ids()) {
    const InstanceMemberDecl& instance = scope.instance_members.Get(id);
    std::size_t objects = 1;
    for (const UnpackedRange& dim : instance.array_dims) {
      objects *= dim.ElementCount();
    }
    const bool every_one_built =
        instance.taken.size() == objects &&
        std::ranges::all_of(instance.taken, [&](std::uint32_t alternative) {
          return alternative < instance.alternatives.size();
        });
    if (!every_one_built) {
      throw InternalError(
          std::format(
              "hir verify: instance member '{}' of {} says how {} of its {} "
              "objects are built, from {} alternatives",
              instance.instance_name, label, instance.taken.size(), objects,
              instance.alternatives.size()));
    }
  }
}

// How many values whoever builds `scope` hands it: one per declaration a
// construction fills.
auto ValuesHandedTo(const StructuralScope& scope) -> std::size_t {
  std::size_t handed = 0;
  for (const StructuralDataObjectId id : scope.structural_data_objects.Ids()) {
    std::visit(
        Overloaded{
            [&](const StructuralConstructionValueDecl&) { ++handed; },
            [&](const StructuralParameterDecl&) { ++handed; },
            [](const StructuralVariableDecl&) {},
            [](const StructuralDrivenVariableDecl&) {},
            [](const StructuralNetDecl&) {},
            [](const StructuralReferenceDecl&) {},
            [](const StructuralGenvarDecl&) {},
            [](const StructuralLocalparamDecl&) {}},
        scope.structural_data_objects.Get(id).kind);
  }
  return handed;
}

// What an object builds of each child says which specialization stands at each
// object of each instance member, and of each construct, position by position,
// which body stands there: a block standing on its own at its one position, a
// conditional at most one of the alternatives the source wrote, each at its
// position (LRM 27.5), and a loop one body per block it counted out (LRM
// 27.4).
void VerifyConstruction(
    const CompilationUnit& unit, const StructuralScope& scope,
    const ScopeConstruction& built, const std::string& label) {
  const diag::FailureContext at(scope.span);
  bool makes_each_object =
      built.instances.size() == scope.instance_members.size();
  for (const InstanceMemberId m : scope.instance_members.Ids()) {
    makes_each_object =
        makes_each_object && built.instances[m.value].size() ==
                                 scope.instance_members.Get(m).taken.size();
  }
  if (!makes_each_object) {
    throw InternalError(
        std::format(
            "hir verify: the construction of {} makes other than one child "
            "per object of each instance member",
            label));
  }
  if (built.generates.size() != scope.generates.size()) {
    throw InternalError(
        std::format(
            "hir verify: the construction of {} builds {} generates of its {}",
            label, built.generates.size(), scope.generates.size()));
  }
  for (const GenerateId id : scope.generates.Ids()) {
    const std::vector<BlockConstruction>& constructions =
        built.generates[id.value];
    const auto refuse = [&](std::string_view what) {
      throw InternalError(
          std::format(
              "hir verify: the construction of generate {} of {} {}", id.value,
              label, what));
    };
    // A block is handed the index its loop stands at and nothing else (LRM
    // 27.4; a block has no parameter ports, Syntax 27-1), so a loop's bodies
    // each declare that one value and every other block's declare none.
    std::size_t handed = 0;
    std::visit(
        Overloaded{
            [&](const SingleBlock&) {
              if (constructions.size() != 1 ||
                  !constructions.front().body.has_value()) {
                refuse("builds other than its one block");
              }
            },
            [&](const BlocksRepeat&) {
              handed = 1;
              if (std::ranges::any_of(
                      constructions, [](const BlockConstruction& p) {
                        return !p.body.has_value();
                      })) {
                refuse("counts out a block of no body");
              }
            },
            [&](const BlocksChoose& chosen) {
              if (constructions.size() != chosen.alternatives.size() ||
                  std::ranges::count_if(
                      constructions, [](const BlockConstruction& p) {
                        return p.body.has_value();
                      }) > 1) {
                refuse("builds other than one of the alternatives written");
              }
            }},
        scope.generates.Get(id).counting);
    for (const BlockConstruction& construction : constructions) {
      if (!construction.body.has_value()) continue;
      if (construction.body->value >= unit.block_bodies.size()) {
        refuse("builds a body the unit does not hold");
      }
      const StructuralScope& body =
          unit.block_bodies.Get(*construction.body).scope;
      if (ValuesHandedTo(body) != handed) {
        refuse("builds a body handed other than its loop's index");
      }
      VerifyConstruction(
          unit, body, construction.built,
          std::format("block body {}", construction.body->value));
    }
  }
}

// A route names a scope's own identity for what it reaches -- a data object, a
// static, a disable target -- only where it reaches the reader's own scope:
// climbing nothing and stepping nowhere. Anything another scope holds is
// named by what that scope published, so the reader's code states nothing of
// which body that scope is.
void VerifyRoutesStayOrPublish(
    const StructuralScope& scope, const std::string& label) {
  const auto in_own_scope = [](const auto& route) {
    const auto* base = std::get_if<InUnitBase>(&route.base);
    return base != nullptr && base->hops.value == 0 && route.steps.empty();
  };
  for (const ValueRoute& route : scope.routes.values) {
    const bool own_identity = std::visit(
        Overloaded{
            [](const StructuralDataObjectLeaf&) { return true; },
            [](const PublishedMemberLeaf&) { return false; }},
        route.leaf);
    if (own_identity && !in_own_scope(route)) {
      throw InternalError(
          std::format(
              "hir verify: a route of {} names a declaration by its own "
              "scope's identity, from outside that scope",
              label));
    }
  }
  for (const DisableTargetRoute& route : scope.routes.disable_targets) {
    const bool own_identity = std::visit(
        Overloaded{
            [](const DisableTargetLeaf&) { return true; },
            [](const PublishedDisableTargetLeaf&) { return false; }},
        route.leaf);
    if (own_identity && !in_own_scope(route)) {
      throw InternalError(
          std::format(
              "hir verify: a disable route of {} names a target by its own "
              "scope's identity, from outside that scope",
              label));
    }
  }
}

// `label` names the scope eagerly, unlike a body: a scope's name is part of
// the name of every scope and body under it, and there are few scopes.
void VerifyScope(
    const CompilationUnit& unit, const StructuralScope& scope,
    const std::string& label) {
  const diag::FailureContext at(scope.span);
  ArenaReaches reaches{scope.code, std::nullopt, [&] { return label; }};
  ReachFromDataObjects(reaches, scope);
  const auto reach_delay3 = [](const Delay3& delay, const auto& from) {
    std::visit(
        Overloaded{
            [&](const SingleDelay& d) {
              from(d.amount, OperandSlot::kOperand);
            },
            [&](const RiseFallDelay& d) {
              from(d.rise, OperandSlot::kOperand);
              from(d.fall, OperandSlot::kOperand);
            },
            [&](const RiseFallTurnOffDelay& d) {
              from(d.rise, OperandSlot::kOperand);
              from(d.fall, OperandSlot::kOperand);
              from(d.turn_off, OperandSlot::kOperand);
            }},
        delay);
  };
  const auto from_assign =
      ReachFrom(reaches, std::nullopt, "a continuous assignment");
  for (const ContinuousAssign& assign : scope.continuous_assigns) {
    const diag::FailureContext at_assign(assign.span);
    from_assign(assign.lhs, OperandSlot::kOperand);
    from_assign(assign.rhs, OperandSlot::kOperand);
    if (assign.delay.has_value()) {
      reach_delay3(*assign.delay, from_assign);
    }
    ReachSensitivity(assign.sensitivity_list, from_assign);
    ReachSensitivity(assign.writes, from_assign);
  }
  const auto from_gate = ReachFrom(reaches, std::nullopt, "a gate instance");
  const auto from_output = [&](const GateOutput& output) {
    from_gate(output.target, OperandSlot::kOperand);
    ReachSensitivity(output.writes, from_gate);
  };
  for (const GateInstance& gate : scope.gate_instances) {
    const diag::FailureContext at_gate(gate.span);
    std::visit(
        Overloaded{
            [&](const NInputGate& g) {
              from_output(g.output);
              for (const ExprId input : g.inputs) {
                from_gate(input, OperandSlot::kOperand);
              }
            },
            [&](const NOutputGate& g) {
              for (const GateOutput& output : g.outputs) {
                from_output(output);
              }
              from_gate(g.input, OperandSlot::kOperand);
            },
            [&](const EnableGate& g) {
              from_output(g.output);
              from_gate(g.data, OperandSlot::kOperand);
              from_gate(g.control, OperandSlot::kOperand);
            },
            [&](const PullGate& g) { from_output(g.output); }},
        gate.kind);
    if (gate.delay.has_value()) {
      reach_delay3(*gate.delay, from_gate);
    }
    ReachSensitivity(gate.sensitivity_list, from_gate);
  }
  for (const Generate& generate : scope.generates) {
    ReachFromGenerate(reaches, generate);
  }
  ReachFromConnections(reaches, scope);
  const auto from_clocking =
      ReachFrom(reaches, std::nullopt, "a clocking block");
  const auto reach_delay = [&](const DelayControl& delay) {
    from_clocking(delay.duration, OperandSlot::kOperand);
  };
  for (const ClockingBlockDecl& clocking : scope.clocking_blocks) {
    const diag::FailureContext at_clocking(clocking.span);
    ReachEventControl(clocking.event, OperandSlot::kOperand, from_clocking);
    for (const Clockvar& clockvar : clocking.clockvars) {
      const diag::FailureContext at_clockvar(clockvar.span);
      from_clocking(clockvar.signal, OperandSlot::kOperand);
      ReachSensitivity(clockvar.signal_reads, from_clocking);
      if (clockvar.input.has_value()) {
        std::visit(
            Overloaded{
                [](const OneStepSkew&) {},
                [&](const DelaySkew& skew) { reach_delay(skew.delay); }},
            clockvar.input->skew);
      }
      if (clockvar.output.has_value()) {
        std::visit(
            Overloaded{
                [](const NoSkew&) {},
                [&](const DelaySkew& skew) { reach_delay(skew.delay); },
                [&](const EdgeSkew& skew) {
                  if (skew.delay.has_value()) reach_delay(*skew.delay);
                }},
            clockvar.output->skew);
        std::visit(
            Overloaded{
                [&](const NetSignal& nets) {
                  from_clocking(nets.driving, OperandSlot::kOperand);
                  ReachSensitivity(nets.reads, from_clocking);
                  ReachSensitivity(nets.writes, from_clocking);
                },
                [](const VariableSignal&) {}},
            clockvar.output->signal);
      }
    }
  }
  VerifyNodes(unit, reaches);
  VerifyInstanceMembers(scope, label);
  VerifyRoutesStayOrPublish(scope, label);

  for (const ProcessId id : scope.processes.Ids()) {
    const Process& process = scope.processes.Get(id);
    const diag::FailureContext at_process(process.span);
    const std::vector<StmtId> entered_at{process.root_stmt};
    VerifyBody(
        unit, process.body, entered_at,
        [&](ArenaReaches& body_reaches) {
          const auto from_process =
              ReachFrom(body_reaches, std::nullopt, "a process");
          std::visit(
              Overloaded{
                  [&](const InitialProcess& initial) {
                    ReachSummary(initial.summary, from_process);
                  },
                  [](const FinalProcess&) {},
                  [&](const AlwaysProcess& always) {
                    ReachSummary(always.summary, from_process);
                  },
                  [&](const AlwaysFfProcess& always_ff) {
                    ReachSummary(always_ff.summary, from_process);
                  },
                  [&](const AlwaysCombProcess& comb) {
                    ReachSummary(comb.summary, from_process);
                  },
                  [&](const AlwaysLatchProcess& latch) {
                    ReachSummary(latch.summary, from_process);
                  }},
              process.kind);
        },
        [&] { return std::format("process {} of {}", id.value, label); });
  }
  for (const SubroutineDecl& subroutine : scope.structural_subroutines) {
    VerifySubroutine(
        unit, subroutine, [](ArenaReaches&) {},
        [&] {
          return std::format("subroutine '{}' of {}", subroutine.name, label);
        });
  }
  for (const ConcurrentAssertionId id : scope.concurrent_assertions.Ids()) {
    const ConcurrentAssertionDecl& declared =
        scope.concurrent_assertions.Get(id);
    const diag::FailureContext at_assertion(declared.span);
    // The action is entered at whichever arm an outcome selects (LRM 16.14).
    std::vector<StmtId> entered_at;
    const auto arm = [&](const std::optional<ActionStatement>& action) {
      if (action.has_value()) {
        entered_at.push_back(action->stmt);
      }
    };
    std::visit(
        Overloaded{
            [&](const ConcurrentAssertStmt& s) {
              arm(s.pass_stmt);
              arm(s.fail_stmt);
            },
            [&](const ConcurrentCoverStmt& s) { arm(s.pass_stmt); }},
        declared.assertion);
    VerifyBody(
        unit, declared.action, entered_at,
        [&](ArenaReaches& body_reaches) {
          const auto from_assertion =
              ReachFrom(body_reaches, std::nullopt, "a concurrent assertion");
          std::visit(
              Overloaded{
                  [&](const ConcurrentAssertStmt& s) {
                    ReachPropertySpec(s.spec, from_assertion);
                  },
                  [&](const ConcurrentCoverStmt& s) {
                    ReachPropertySpec(s.spec, from_assertion);
                  }},
              declared.assertion);
        },
        [&] {
          return std::format("concurrent assertion {} of {}", id.value, label);
        });
  }
}

}  // namespace

void Verify(
    const CompilationUnit& unit, const ScopeConstruction& construction) {
  // What the unit holds of other units' declarations is written nowhere in it,
  // so a fault in that stands at the unit.
  const diag::FailureContext at(unit.root_scope.span);
  const std::string root =
      std::format("the root scope of unit '{}'", unit.name);
  VerifyScope(unit, unit.root_scope, root);
  for (const BlockBodyId id : unit.block_bodies.Ids()) {
    VerifyScope(
        unit, unit.block_bodies.Get(id).scope,
        std::format("block body {} of unit '{}'", id.value, unit.name));
  }
  VerifyConstruction(unit, unit.root_scope, construction, root);
  const auto verify_replicated = [&](const StructuralScope& scope) {
    for (const ReplicatedClass& cls : scope.replicated_classes) {
      VerifyClass(unit, cls);
    }
    for (const ReplicatedCovergroup& covergroup :
         scope.replicated_covergroups) {
      VerifyCovergroup(unit, covergroup);
    }
  };
  verify_replicated(unit.root_scope);
  for (const BlockBodyId id : unit.block_bodies.Ids()) {
    verify_replicated(unit.block_bodies.Get(id).scope);
  }
  VerifyClassReadsOfDeclarations(unit);
  VerifyNamespaceDefinition(unit);
  VerifyDeclaredDefaults(unit);
}

}  // namespace lyra::hir
