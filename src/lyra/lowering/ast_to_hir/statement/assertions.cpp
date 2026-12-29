#include "lyra/lowering/ast_to_hir/statement/assertions.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/ASTVisitor.h>
#include <slang/ast/Expression.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/Statement.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/expressions/AssertionExpr.h>
#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/expressions/Operator.h>
#include <slang/ast/expressions/OperatorExpressions.h>
#include <slang/ast/statements/MiscStatements.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/types/Type.h>
#include <slang/parsing/KnownSystemName.h>

#include "lyra/base/arena.hpp"
#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/assertion_clock.hpp"
#include "lyra/hir/clocking_event_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/ast_to_hir/accesses.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_access.hpp"
#include "lyra/lowering/ast_to_hir/expression/calls.hpp"
#include "lyra/lowering/ast_to_hir/expression/evaluates_argument.hpp"
#include "lyra/lowering/ast_to_hir/inferred_clocking.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/statement/timing.hpp"
#include "lyra/lowering/ast_to_hir/std_classes.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/assertion_policy.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// Whether a statement can stop the process running it before it ends (LRM
// 9.4, 9.6, 13.3). A fork stops it even where the parent goes on at once,
// since the branches it starts are the process's children and outlive the
// statement. A deferred or concurrent assertion written inside queues its
// action as an execution of its own, so what that action does stops nothing
// here.
class StopsBeforeItsEnd
    : public slang::ast::ASTVisitor<
          StopsBeforeItsEnd, slang::ast::VisitFlags::AllGood> {
 public:
  [[nodiscard]] auto Stops() const -> bool {
    return stops_;
  }

  void handle([[maybe_unused]] const slang::ast::TimedStatement& timed) {
    stops_ = true;
  }
  void handle([[maybe_unused]] const slang::ast::WaitStatement& wait) {
    stops_ = true;
  }
  void handle([[maybe_unused]] const slang::ast::WaitForkStatement& wait) {
    stops_ = true;
  }
  void handle([[maybe_unused]] const slang::ast::WaitOrderStatement& wait) {
    stops_ = true;
  }
  void handle(const slang::ast::BlockStatement& block) {
    if (block.blockKind != slang::ast::StatementBlockKind::Sequential) {
      stops_ = true;
      return;
    }
    visitDefault(block);
  }
  void handle(const slang::ast::AssignmentExpression& assignment) {
    if (assignment.timingControl != nullptr && !assignment.isNonBlocking()) {
      stops_ = true;
    }
    visitDefault(assignment);
  }
  void handle(const slang::ast::CallExpression& call) {
    if (!call.isSystemCall() &&
        call.getSubroutineKind() == slang::ast::SubroutineKind::Task) {
      stops_ = true;
    }
    visitDefault(call);
  }
  void handle(const slang::ast::ConcurrentAssertionStatement& assertion) {
    if (assertion.assertionKind == slang::ast::AssertionKind::Expect) {
      stops_ = true;
    }
  }
  void handle(const slang::ast::ImmediateAssertionStatement& assertion) {
    if (!assertion.isDeferred) {
      visitDefault(assertion);
    }
  }

 private:
  bool stops_ = false;
};

// Whether a `randomize` assigns random values. Given `null`, or as the scope
// randomize given no variable, it only checks its constraints (LRM 18.11.1,
// 18.12).
auto AssignsRandomValues(const slang::ast::CallExpression& randomize) -> bool {
  const auto arguments = randomize.arguments();
  if (arguments.empty()) return IsClassRandomize(randomize);
  return std::ranges::none_of(
      arguments, [](const slang::ast::Expression* argument) {
        return argument->type->isNull();
      });
}

// Whether a call changes the design, as far as what it calls is declared to:
// an argument it writes, the object it is made on, a random variable, or a
// state the simulator keeps.
auto HasSideEffect(const slang::ast::CallExpression& call) -> bool {
  if (!call.isSystemCall()) {
    const auto& callee =
        *std::get<const slang::ast::SubroutineSymbol*>(call.subroutine);
    if (IsCovergroupMember(callee)) return CountsWereGiven(call);
    return call.hasOutputArgs() || StdMethodChangesItsObject(callee);
  }
  if (call.hasOutputArgs()) return true;
  if (call.getKnownSystemName() == slang::parsing::KnownSystemName::Randomize) {
    return AssignsRandomValues(call);
  }
  const support::SystemSubroutineDesc* desc =
      support::FindSystemSubroutine(call.getSubroutineName());
  return desc != nullptr && desc->changes_simulator_state;
}

// Warns of each side effect an expression that is not evaluated would have
// had, the outermost alone where one is written inside another, since moving
// that one out of the assertion keeps both.
class SkippedSideEffects
    : public slang::ast::ASTVisitor<
          SkippedSideEffects, slang::ast::VisitFlags::Expressions> {
 public:
  SkippedSideEffects(ProcessLowerer& proc, const WalkFrame& frame)
      : proc_(&proc), frame_(&frame) {
  }

  void handle(const slang::ast::AssignmentExpression& assignment) {
    WarnOfAssignment(assignment);
  }

  // An increment or a decrement is an assignment (LRM 11.4.2).
  void handle(const slang::ast::UnaryExpression& unary) {
    if (slang::ast::OpInfo::isLValue(unary.op)) {
      WarnOfAssignment(unary);
      return;
    }
    visitDefault(unary);
  }

  void handle(const slang::ast::CallExpression& call) {
    if (HasSideEffect(call)) {
      Warn(
          diag::Make(
              PlaceOf(call), diag::DiagCode::kWarningAssertSideEffect,
              "the call to '{}' is skipped with its assertion",
              call.getSubroutineName()));
      return;
    }
    call.visitExprsNoArgs(*this);
    const auto arguments = call.arguments();
    for (std::size_t i = 0; i < arguments.size(); ++i) {
      if (EvaluatesArgument(call, i)) arguments[i]->visit(*this);
    }
  }

 private:
  [[nodiscard]] auto PlaceOf(const slang::ast::Expression& effect) const
      -> source::SpanId {
    return frame_->InternSpan(frontend::SpanOf(effect.sourceRange));
  }

  void WarnOfAssignment(const slang::ast::Expression& assignment) {
    Warn(
        diag::Make(
            PlaceOf(assignment), diag::DiagCode::kWarningAssertSideEffect,
            "this assignment is skipped with its assertion"));
  }

  void Warn(diag::Diagnostic warning) {
    proc_->Owner().Report(
        std::move(warning).WithNote(
            "write it outside the assertion to keep it"));
  }

  ProcessLowerer* proc_;
  const WalkFrame* frame_;
};

// One arm of an action block (LRM 16.3), added to `body`. An absent arm is
// what the source wrote, not a failure to lower one.
auto LowerActionArm(
    ProcessLowerer& proc, WalkFrame frame, hir::ProceduralBody& body,
    const slang::ast::Statement* action)
    -> diag::Result<std::optional<hir::ActionStatement>> {
  if (action == nullptr) {
    return std::optional<hir::ActionStatement>{};
  }
  auto stmt_or = proc.LowerStmt(*action, frame);
  if (!stmt_or) return std::unexpected(std::move(stmt_or.error()));
  StopsBeforeItsEnd stops;
  action->visit(stops);
  return std::optional<hir::ActionStatement>(hir::ActionStatement{
      .stmt = body.stmts.Add(*std::move(stmt_or)), .can_stop = stops.Stops()});
}

auto AssertStmtOf(
    hir::AssertionDirective directive, hir::AssertionTiming timing,
    hir::ExprId condition, std::optional<hir::ActionStatement> pass_stmt,
    std::optional<hir::ActionStatement> fail_stmt,
    hir::ControlledAssertionId control, source::SpanId span) -> hir::Stmt {
  return hir::Stmt{
      .data =
          hir::AssertStmt{
              .directive = directive,
              .timing = timing,
              .condition = condition,
              .pass_stmt = pass_stmt,
              .fail_stmt = fail_stmt,
              .control = control},
      .span = span};
}

// LRM 16.4: `#0` defers the action to the Observed region and matures it in
// Reactive, `final` defers it to Postponed; an assertion with no qualifier runs
// its action inline.
auto TimingOf(const slang::ast::ImmediateAssertionStatement& as)
    -> hir::AssertionTiming {
  if (!as.isDeferred) return hir::AssertionTiming::kSimple;
  return as.isFinal ? hir::AssertionTiming::kFinal
                    : hir::AssertionTiming::kObserved;
}

// The type an immediate assertion is selected by (LRM Table 20-6), which its
// timing decides.
auto ImmediateTypeOf(hir::AssertionTiming timing) -> support::AssertionType {
  switch (timing) {
    case hir::AssertionTiming::kSimple:
      return support::AssertionType::kSimpleImmediate;
    case hir::AssertionTiming::kObserved:
      return support::AssertionType::kObservedDeferredImmediate;
    case hir::AssertionTiming::kFinal:
      return support::AssertionType::kFinalDeferredImmediate;
  }
  throw InternalError("ImmediateTypeOf: unknown assertion timing");
}

// Where a sequence or property node was written, so a refusal underlines the
// operator rather than the whole assertion -- including inside the body the
// front end expanded a named instance into. A node the front end made with no
// text behind it was written nowhere, and the nearest enclosing span answers
// for it.
auto NodeSpan(const slang::ast::AssertionExpr& expr, source::Span enclosing)
    -> source::Span {
  if (!expr.sourceRange.start().valid()) {
    return enclosing;
  }
  return frontend::SpanOf(expr.sourceRange);
}

auto RefuseAssertionForm(source::SpanId span, base::DiagFormat<> what)
    -> std::unexpected<diag::Diagnostic> {
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedStatementForm,
      "{} is not yet supported in a concurrent assertion",
      base::DiagMessage(what).Text());
}

auto TickRangeOf(const slang::ast::SequenceRange& range) -> hir::TickRange {
  return hir::TickRange{.min = range.min, .max = range.max};
}

// The named sequence or property instance a node stands at (LRM 16.8, 16.12),
// and nothing where it stands at anything else. Only a `Simple` node stands at
// one, so a caller holding an answer may read that form off the node.
auto InstanceOf(const slang::ast::AssertionExpr& expr)
    -> const slang::ast::AssertionInstanceExpression* {
  if (expr.kind != slang::ast::AssertionExprKind::Simple) {
    return nullptr;
  }
  const auto& simple = expr.as<slang::ast::SimpleAssertionExpr>();
  if (simple.expr.kind != slang::ast::ExpressionKind::AssertionInstance) {
    return nullptr;
  }
  return &simple.expr.as<slang::ast::AssertionInstanceExpression>();
}

// The body an instance stands for, which the front end has already expanded
// with the actual arguments substituted for the formals, so nothing here
// re-performs the substitution. Absent where a repetition is written on the
// instance, since that repetition belongs to the sequence standing here, which
// is then more than the body; and absent for a recursive instance, whose body
// the front end leaves unexpanded (LRM 16.12.17).
auto InstanceBodyOf(const slang::ast::AssertionExpr& expr)
    -> const slang::ast::AssertionExpr* {
  const auto* instance = InstanceOf(expr);
  if (instance == nullptr || instance->isRecursiveProperty ||
      expr.as<slang::ast::SimpleAssertionExpr>().repetition.has_value()) {
    return nullptr;
  }
  return &instance->body;
}

// Whether `instance` stands for a property rather than for a sequence, which is
// one wherever it stands (LRM 16.12.2): an instance of a named property, or a
// formal argument written in place of a property (LRM 16.12).
auto NamesProperty(const slang::ast::AssertionInstanceExpression& instance)
    -> bool {
  return instance.type->isPropertyType();
}

// The expanded body of an instance that stands for a property at `expr`.
auto PropertyInstanceBodyOf(const slang::ast::AssertionExpr& expr)
    -> const slang::ast::AssertionExpr* {
  const auto* instance = InstanceOf(expr);
  if (instance == nullptr || !NamesProperty(*instance)) return nullptr;
  return InstanceBodyOf(expr);
}

// The clocking event of the clocking block the declaration of `instance` stands
// in, which clocks the sequence or property it declares (LRM 16.16 b), as
// `frame`, the one its body is lowered in, reaches it; nothing for a
// declaration standing anywhere else. The declaration is reached by a
// hierarchical name, by a name a body reached that way wrote, or plainly; a
// block such a name finds outside the reader's own instance clocks by what the
// instance declaring it publishes.
auto DeclaredClockOf(
    UnitLowerer& owner, const slang::ast::AssertionInstanceExpression& instance,
    const WalkFrame& frame, source::Span span)
    -> diag::Result<std::optional<ClockingEvent>> {
  const slang::ast::Scope* scope = instance.symbol.getParentScope();
  if (scope == nullptr ||
      scope->asSymbol().kind != slang::ast::SymbolKind::ClockingBlock) {
    return std::nullopt;
  }
  const auto& block = scope->asSymbol().as<slang::ast::ClockingBlockSymbol>();
  if (!NamesOwnDeclaration(owner.StartOf(frame, block, {}))) {
    return ClockingEvent{ClockEntry{
        .event = ClockOfAnotherInstance{.block = &block},
        .written_within = frame.expansion_stack,
        .gate = std::nullopt}};
  }
  auto event = ResolvedClockingEvent(frame, block.getEvent(), span);
  if (!event) return std::unexpected(std::move(event.error()));
  return *std::move(event);
}

// The clock `event` is among those the property being lowered has named, as
// one of them where it is identical to it (LRM 16.13.3) and as another one
// otherwise. What the event reads is lowered as of no clock.
auto DeclareAssertionClock(
    ProcessLowerer& proc, const WalkFrame& frame, const ClockingEvent& event,
    source::Span span) -> diag::Result<hir::AssertionClockId> {
  OpenAssertion& assertion = *frame.open_assertion;
  const hir::ClockingEventId id =
      proc.Owner().NumberClockingEvent(frame.Current(), event);
  if (const auto named = assertion.clock_of_event.find(id);
      named != assertion.clock_of_event.end()) {
    return named->second;
  }
  auto control = LowerEventControl(
      proc, frame.WithAssertionClock(std::nullopt), event, span);
  if (!control) return std::unexpected(std::move(control.error()));
  const hir::AssertionClockId added = assertion.clocks.Add(
      hir::ClockingEvent{.control = *std::move(control), .id = id});
  assertion.clock_of_event.emplace(id, added);
  return added;
}

// The clock in force where `frame` stands in a property, or nothing where none
// is, in which case what stands there names its own (LRM 16.16).
auto AssertionClockOf(
    ProcessLowerer& proc, const WalkFrame& frame, source::Span span)
    -> diag::Result<std::optional<hir::AssertionClockId>> {
  if (!frame.assertion_clock.has_value()) return std::nullopt;
  auto clock = DeclareAssertionClock(proc, frame, *frame.assertion_clock, span);
  if (!clock) return std::unexpected(std::move(clock.error()));
  return *clock;
}

// The part of a property a clocking event is written over: the frame it is
// lowered in, and the clock that begins there, or nothing where the event is
// the clock already in force, which changes nothing (LRM 16.13.3).
struct ClockedPart {
  WalkFrame frame;
  std::optional<hir::AssertionClockId> begins;
};

// The part `event` is written over, entered from `frame`; no event leaves the
// clock flowing on.
auto EnterClockedPart(
    ProcessLowerer& proc, const WalkFrame& frame,
    const std::optional<ClockingEvent>& event, source::Span span)
    -> diag::Result<ClockedPart> {
  if (!event.has_value()) {
    return ClockedPart{.frame = frame, .begins = std::nullopt};
  }
  auto in_force = AssertionClockOf(proc, frame, span);
  if (!in_force) return std::unexpected(std::move(in_force.error()));
  auto clock = DeclareAssertionClock(proc, frame, *event, span);
  if (!clock) return std::unexpected(std::move(clock.error()));
  return ClockedPart{
      .frame = frame.WithAssertionClock(event),
      .begins = *in_force == *clock ? std::nullopt : std::optional{*clock}};
}

// The body of `instance` entered where it stands within a property, which the
// clock its declaration is under begins (LRM 16.16 b).
auto EnterNestedInstance(
    ProcessLowerer& proc,
    const slang::ast::AssertionInstanceExpression& instance,
    const WalkFrame& frame, source::Span span) -> diag::Result<ClockedPart> {
  const WalkFrame entered =
      frame.WithExpansionInstance(instance, frame.assertion_clock);
  auto declared = DeclaredClockOf(proc.Owner(), instance, entered, span);
  if (!declared) return std::unexpected(std::move(declared.error()));
  return EnterClockedPart(proc, entered, *declared, span);
}

// `sequence` as what the clock `begins` is written over, where one begins.
auto UnderClock(
    const WalkFrame& frame, std::optional<hir::AssertionClockId> begins,
    hir::SequenceExpr sequence) -> hir::SequenceExpr {
  if (!begins.has_value()) return sequence;
  const source::SpanId span = sequence.span;
  return hir::SequenceExpr{
      .data =
          hir::SequenceClocking{
              .clock = *begins,
              .operand = frame.SequenceExprs().Add(std::move(sequence))},
      .span = span};
}

// `property` as what the clock `begins` is written over, where one begins.
auto UnderClock(
    const WalkFrame& frame, std::optional<hir::AssertionClockId> begins,
    hir::PropertyExpr property) -> hir::PropertyExpr {
  if (!begins.has_value()) return property;
  const source::SpanId span = property.span;
  return hir::PropertyExpr{
      .data =
          hir::PropertyClocking{
              .clock = *begins,
              .operand = frame.PropertyExprs().Add(std::move(property))},
      .span = span};
}

auto AddSequence(const WalkFrame& frame, hir::SequenceExpr expr)
    -> hir::SequenceExprId {
  return frame.SequenceExprs().Add(std::move(expr));
}

auto AddProperty(const WalkFrame& frame, hir::PropertyExpr expr)
    -> hir::PropertyExprId {
  return frame.PropertyExprs().Add(std::move(expr));
}

auto PropertyAt(
    const WalkFrame& frame, hir::PropertyExprData data, source::Span span)
    -> hir::PropertyExpr {
  return hir::PropertyExpr{
      .data = std::move(data), .span = frame.InternSpan(span)};
}

// LRM 16.9.2: a consecutive repetition written on a sequence element.
auto ApplyRepetition(
    const WalkFrame& frame, hir::SequenceExpr body,
    const std::optional<slang::ast::SequenceRepetition>& repetition,
    source::Span span) -> hir::SequenceExpr {
  if (!repetition.has_value()) {
    return body;
  }
  switch (repetition->kind) {
    case slang::ast::SequenceRepetition::Consecutive:
      return hir::SequenceExpr{
          .data =
              hir::SequenceRepetition{
                  .body = AddSequence(frame, std::move(body)),
                  .count = TickRangeOf(repetition->range)},
          .span = frame.InternSpan(span)};
    case slang::ast::SequenceRepetition::GoTo:
    case slang::ast::SequenceRepetition::Nonconsecutive:
      break;
  }
  throw InternalError(
      "ApplyRepetition: a goto or nonconsecutive repetition is written only on "
      "a Boolean (LRM 16.9.2)");
}

auto BooleanRepetitionOf(slang::ast::SequenceRepetition::Kind kind)
    -> std::optional<hir::BooleanRepetition> {
  switch (kind) {
    case slang::ast::SequenceRepetition::Consecutive:
      return std::nullopt;
    case slang::ast::SequenceRepetition::GoTo:
      return hir::BooleanRepetition::kGoto;
    case slang::ast::SequenceRepetition::Nonconsecutive:
      return hir::BooleanRepetition::kNonconsecutive;
  }
  throw InternalError("BooleanRepetitionOf: unknown repetition kind");
}

auto LowerSequenceExpr(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::AssertionExpr& expr, source::Span enclosing)
    -> diag::Result<hir::SequenceExpr>;

// The local variables an instance declares (LRM 16.10), declared for the body
// it is entered into: the declaration assignments that run where a thread
// enters the instance, and what each `inout` or `output` formal hands back to
// the actual written for it at the end of each match.
struct InstanceLocals {
  std::vector<hir::ProceduralVarId> locals;
  std::vector<hir::ExprId> initializers;
  std::vector<hir::ExprId> outputs;
};

// Those variables as one instance enters them, its formals among them set to
// the actuals written for it.
struct EnteredLocals {
  InstanceLocals declared;
  std::vector<hir::LocalArgument> arguments;
};

// `value` as a value of `type`.
auto ConvertedTo(
    const WalkFrame& frame, hir::ExprId value, hir::TypeId type,
    source::SpanId span) -> hir::ExprId {
  base::Arena<hir::Expr, hir::ExprId>& exprs = frame.Exprs();
  if (exprs.Get(value).type == type) return value;
  return exprs.Add(hir::MakeImplicitConversionExpr(value, type, span));
}

// `target = value`, as a blocking assignment of `target`'s type.
auto AddAssignment(
    const WalkFrame& frame, hir::ExprId target, hir::ExprId value,
    source::SpanId span) -> hir::ExprId {
  base::Arena<hir::Expr, hir::ExprId>& exprs = frame.Exprs();
  const hir::TypeId type = exprs.Get(target).type;
  value = ConvertedTo(frame, value, type, span);
  return exprs.Add(
      hir::Expr{
          .type = type,
          .data =
              hir::AssignExpr{
                  .timing = hir::ImmediateEffect{},
                  .lhs = target,
                  .rhs = value},
          .span = span});
}

// The variable declared for `formal` of `expansion`, whose local variables are
// declared.
auto LocalOfFormal(
    const ProcessLowerer& proc,
    const slang::ast::AssertionInstanceExpression& expansion,
    const slang::ast::AssertionPortSymbol& formal) -> hir::ProceduralVarId {
  const auto declared = std::ranges::find_if(
      expansion.localVars, [&](const slang::ast::LocalAssertionVarSymbol* var) {
        return var->formalPort == &formal;
      });
  const std::optional<hir::ProceduralVarId> local =
      declared == expansion.localVars.end()
          ? std::nullopt
          : proc.LookupProceduralVar(**declared);
  if (!local.has_value()) {
    throw InternalError(
        "LocalOfFormal: the front end declares a local variable for every "
        "formal that is one (LRM 16.10)");
  }
  return *local;
}

// The actual `caller` reads for each formal of `instance` that is a local
// variable and an input, as of where the instance starts (LRM 16.10), each for
// the variable of `expansion`, the body `instance` enters.
auto LowerLocalArguments(
    ProcessLowerer& proc, const WalkFrame& caller,
    const slang::ast::AssertionInstanceExpression& instance,
    const slang::ast::AssertionInstanceExpression& expansion, source::Span span)
    -> diag::Result<std::vector<hir::LocalArgument>> {
  const source::SpanId at = caller.InternSpan(span);
  std::vector<hir::LocalArgument> arguments;
  for (const auto& [formal, bound] : instance.arguments) {
    if (!formal->isLocalVar() ||
        formal->direction == slang::ast::ArgumentDirection::Out) {
      continue;
    }
    const auto* const* actual =
        std::get_if<const slang::ast::Expression*>(&bound);
    if (actual == nullptr) {
      throw InternalError(
          "LowerLocalArguments: the front end binds an expression to every "
          "formal that is a local variable (LRM 16.8.2)");
    }
    const hir::ProceduralVarId local = LocalOfFormal(proc, expansion, *formal);
    auto value = proc.LowerExpr(**actual, caller.ReadingSampledValues());
    if (!value) return std::unexpected(std::move(value.error()));
    arguments.push_back(
        hir::LocalArgument{
            .formal = local,
            .actual = ConvertedTo(
                caller, caller.Exprs().Add(*std::move(value)),
                caller.current_procedural_body->procedural_vars.Get(local).type,
                at)});
  }
  return arguments;
}

// The local variables `instance` declares, for the body `entered` lowers, with
// what each hands back to an actual `caller` reads.
auto DeclareInstanceLocals(
    ProcessLowerer& proc, const WalkFrame& caller, const WalkFrame& entered,
    const slang::ast::AssertionInstanceExpression& instance, source::Span span)
    -> diag::Result<InstanceLocals> {
  const source::SpanId at = caller.InternSpan(span);
  InstanceLocals declared;
  for (const slang::ast::LocalAssertionVarSymbol* var : instance.localVars) {
    auto type = proc.Owner().InternType(var->getType(), span);
    if (!type) return std::unexpected(std::move(type.error()));
    const hir::ProceduralVarId local =
        proc.AddAssertionLocal(*entered.current_procedural_body, *var, *type);
    declared.locals.push_back(local);
    const hir::ExprId reference = entered.Exprs().Add(
        hir::MakeRefExpr(hir::ProceduralVarRef{.var = local}, *type, at));
    if (var->formalPort == nullptr) {
      const slang::ast::Expression* init = var->getInitializer();
      if (init == nullptr) continue;
      auto value = proc.LowerExpr(*init, entered.ReadingSampledValues());
      if (!value) return std::unexpected(std::move(value.error()));
      declared.initializers.push_back(AddAssignment(
          entered, reference, entered.Exprs().Add(*std::move(value)), at));
      continue;
    }
    if (var->formalPort->direction == slang::ast::ArgumentDirection::In) {
      continue;
    }
    const auto argument =
        std::ranges::find_if(instance.arguments, [&](const auto& bound) {
          return std::get<0>(bound) == var->formalPort;
        });
    const auto* const* actual =
        argument == instance.arguments.end()
            ? nullptr
            : std::get_if<const slang::ast::Expression*>(
                  &std::get<1>(*argument));
    if (actual == nullptr) {
      throw InternalError(
          "DeclareInstanceLocals: the front end binds an expression to every "
          "formal that is a local variable (LRM 16.8.2)");
    }
    auto target = proc.LowerExpr(**actual, caller);
    if (!target) return std::unexpected(std::move(target.error()));
    declared.outputs.push_back(AddAssignment(
        entered, caller.Exprs().Add(*std::move(target)), reference, at));
  }
  return declared;
}

// The local variables `instance` declares, for the body `entered` lowers, and
// the actuals `caller` sets its formals from: a formal that is a local variable
// is set as of the instance's start, before any declaration assignment runs
// (LRM 16.10).
auto EnterInstanceLocals(
    ProcessLowerer& proc, const WalkFrame& caller, const WalkFrame& entered,
    const slang::ast::AssertionInstanceExpression& instance, source::Span span)
    -> diag::Result<EnteredLocals> {
  auto declared = DeclareInstanceLocals(proc, caller, entered, instance, span);
  if (!declared) return std::unexpected(std::move(declared.error()));
  auto arguments = LowerLocalArguments(proc, caller, instance, instance, span);
  if (!arguments) return std::unexpected(std::move(arguments.error()));
  return EnteredLocals{
      .declared = *std::move(declared), .arguments = *std::move(arguments)};
}

// An instance of a named sequence entering `body`, its declaration
// instantiated, with the local variables `entered_with` there.
auto InstantiateSequence(
    const WalkFrame& frame, EnteredLocals entered_with,
    hir::SequenceExprId body, source::Span span) -> hir::SequenceExpr {
  InstanceLocals& declared = entered_with.declared;
  const hir::SequenceInstantiationId entered =
      frame.current_procedural_body->sequence_instantiations.Add(
          hir::SequenceInstantiation{
              .locals = std::move(declared.locals),
              .initializers = std::move(declared.initializers),
              .body = body});
  return hir::SequenceExpr{
      .data =
          hir::SequenceInstance{
              .instantiation = entered,
              .arguments = std::move(entered_with.arguments),
              .outputs = std::move(declared.outputs)},
      .span = frame.InternSpan(span)};
}

// The items attached to a sequence's match (LRM 16.10, 16.11), each read as
// of the match.
auto LowerMatchItems(
    ProcessLowerer& proc, const WalkFrame& frame,
    std::span<const slang::ast::Expression* const> written)
    -> diag::Result<std::vector<hir::MatchItem>> {
  std::vector<hir::MatchItem> items;
  items.reserve(written.size());
  for (const slang::ast::Expression* item : written) {
    auto lowered = proc.LowerExpr(*item, frame.ReadingSampledValues());
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    StopsBeforeItsEnd stops;
    item->visit(stops);
    items.push_back(
        hir::MatchItem{
            .expr = frame.Exprs().Add(*std::move(lowered)),
            .can_stop = stops.Stops()});
  }
  return items;
}

// `sequence` with `items` attached to its match; none attached leaves it as
// it is.
auto WithMatchItems(
    const WalkFrame& frame, hir::SequenceExpr sequence,
    std::vector<hir::MatchItem> items, source::Span span) -> hir::SequenceExpr {
  if (items.empty()) return sequence;
  return hir::SequenceExpr{
      .data =
          hir::SequenceMatchItems{
              .sequence = frame.SequenceExprs().Add(std::move(sequence)),
              .items = std::move(items)},
      .span = frame.InternSpan(span)};
}

auto LowerSequenceConcat(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::SequenceConcatExpr& concat, source::Span span)
    -> diag::Result<hir::SequenceExpr> {
  if (concat.elements.empty()) {
    throw InternalError(
        "LowerSequenceConcat: a sequence concatenation with no elements "
        "matches nothing the grammar admits (LRM 16.7)");
  }
  const auto& first = concat.elements.front();
  auto head_or = LowerSequenceExpr(proc, frame, *first.sequence, span);
  if (!head_or) return std::unexpected(std::move(head_or.error()));
  hir::SequenceExpr result = *std::move(head_or);
  // A leading delay measures from the tick the sequence begins at (LRM 16.7);
  // a zero-length one is the same sequence written either way, so it needs no
  // case.
  if (first.delay.min != 0 || first.delay.max != 0) {
    result = hir::SequenceExpr{
        .data =
            hir::SequenceDelay{
                .head = std::nullopt,
                .tail = AddSequence(frame, std::move(result)),
                .delay = TickRangeOf(first.delay)},
        .span = frame.InternSpan(span)};
  }

  for (const auto& element : concat.elements.subspan(1)) {
    auto tail_or = LowerSequenceExpr(proc, frame, *element.sequence, span);
    if (!tail_or) return std::unexpected(std::move(tail_or.error()));
    result = hir::SequenceExpr{
        .data =
            hir::SequenceDelay{
                .head = AddSequence(frame, std::move(result)),
                .tail = AddSequence(frame, *std::move(tail_or)),
                .delay = TickRangeOf(element.delay)},
        .span = frame.InternSpan(span)};
  }
  return result;
}

auto LowerSequenceBinary(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::BinaryAssertionExpr& binary, hir::SequenceOperator op,
    source::Span span) -> diag::Result<hir::SequenceExpr> {
  auto lhs_or = LowerSequenceExpr(proc, frame, binary.left, span);
  if (!lhs_or) return std::unexpected(std::move(lhs_or.error()));
  auto rhs_or = LowerSequenceExpr(proc, frame, binary.right, span);
  if (!rhs_or) return std::unexpected(std::move(rhs_or.error()));
  return hir::SequenceExpr{
      .data =
          hir::SequenceBinary{
              .op = op,
              .lhs = AddSequence(frame, *std::move(lhs_or)),
              .rhs = AddSequence(frame, *std::move(rhs_or))},
      .span = frame.InternSpan(span)};
}

// `b throughout s` (LRM 16.9.9), whose left operand the grammar admits only as
// an expression.
auto LowerThroughout(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::BinaryAssertionExpr& binary, source::Span span)
    -> diag::Result<hir::SequenceExpr> {
  if (binary.left.kind != slang::ast::AssertionExprKind::Simple ||
      InstanceOf(binary.left) != nullptr) {
    throw InternalError(
        "LowerThroughout: the left operand of 'throughout' is an expression "
        "(LRM 16.9.9)");
  }
  auto condition_or = proc.LowerExpr(
      binary.left.as<slang::ast::SimpleAssertionExpr>().expr,
      frame.ReadingSampledValues());
  if (!condition_or) return std::unexpected(std::move(condition_or.error()));
  auto sequence_or = LowerSequenceExpr(proc, frame, binary.right, span);
  if (!sequence_or) return std::unexpected(std::move(sequence_or.error()));
  return hir::SequenceExpr{
      .data =
          hir::SequenceThroughout{
              .condition = frame.Exprs().Add(*std::move(condition_or)),
              .sequence = AddSequence(frame, *std::move(sequence_or))},
      .span = frame.InternSpan(span)};
}

// An expression standing as a sequence, which matches over the tick it holds
// (LRM 16.7), with the repetition written on it (LRM 16.9.2).
auto LowerBooleanSequence(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::SimpleAssertionExpr& simple, source::Span span)
    -> diag::Result<hir::SequenceExpr> {
  auto condition_or = proc.LowerExpr(simple.expr, frame.ReadingSampledValues());
  if (!condition_or) return std::unexpected(std::move(condition_or.error()));
  const hir::ExprId condition = frame.Exprs().Add(*std::move(condition_or));
  if (simple.repetition.has_value()) {
    if (const std::optional<hir::BooleanRepetition> kind =
            BooleanRepetitionOf(simple.repetition->kind)) {
      return hir::SequenceExpr{
          .data =
              hir::SequenceBooleanRepetition{
                  .condition = condition,
                  .kind = *kind,
                  .count = TickRangeOf(simple.repetition->range)},
          .span = frame.InternSpan(span)};
    }
  }
  return ApplyRepetition(
      frame,
      hir::SequenceExpr{
          .data = hir::SequenceBoolean{.condition = condition},
          .span = frame.InternSpan(span)},
      simple.repetition, span);
}

auto LowerSequenceExpr(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::AssertionExpr& expr, source::Span enclosing)
    -> diag::Result<hir::SequenceExpr> {
  const source::Span span = NodeSpan(expr, enclosing);
  const diag::FailureContext at(frame.InternSpan(span));
  switch (expr.kind) {
    case slang::ast::AssertionExprKind::Simple: {
      const auto& simple = expr.as<slang::ast::SimpleAssertionExpr>();
      const slang::ast::AssertionInstanceExpression* instance =
          InstanceOf(expr);
      if (instance == nullptr) {
        return LowerBooleanSequence(proc, frame, simple, span);
      }
      auto entered_or = EnterNestedInstance(proc, *instance, frame, span);
      if (!entered_or) return std::unexpected(std::move(entered_or.error()));
      auto locals_or =
          EnterInstanceLocals(proc, frame, entered_or->frame, *instance, span);
      if (!locals_or) return std::unexpected(std::move(locals_or.error()));
      auto body_or =
          LowerSequenceExpr(proc, entered_or->frame, instance->body, span);
      if (!body_or) return std::unexpected(std::move(body_or.error()));
      const hir::SequenceExprId body = AddSequence(
          frame, UnderClock(frame, entered_or->begins, *std::move(body_or)));
      return ApplyRepetition(
          frame, InstantiateSequence(frame, *std::move(locals_or), body, span),
          simple.repetition, span);
    }
    case slang::ast::AssertionExprKind::SequenceConcat:
      return LowerSequenceConcat(
          proc, frame, expr.as<slang::ast::SequenceConcatExpr>(), span);
    case slang::ast::AssertionExprKind::SequenceWithMatch: {
      const auto& with = expr.as<slang::ast::SequenceWithMatchExpr>();
      auto inner_or = LowerSequenceExpr(proc, frame, with.expr, span);
      if (!inner_or) return std::unexpected(std::move(inner_or.error()));
      auto items_or = LowerMatchItems(proc, frame, with.matchItems);
      if (!items_or) return std::unexpected(std::move(items_or.error()));
      return ApplyRepetition(
          frame,
          WithMatchItems(
              frame, *std::move(inner_or), *std::move(items_or), span),
          with.repetition, span);
    }
    // `and` and `or` compose sequences here and properties where a property
    // stands, and the front end spells both with this node; standing here, they
    // are the composition of sequences (LRM 16.9.5, 16.9.7).
    case slang::ast::AssertionExprKind::Binary: {
      const auto& binary = expr.as<slang::ast::BinaryAssertionExpr>();
      switch (binary.op) {
        case slang::ast::BinaryAssertionOperator::And:
          return LowerSequenceBinary(
              proc, frame, binary, hir::SequenceOperator::kAnd, span);
        case slang::ast::BinaryAssertionOperator::Intersect:
          return LowerSequenceBinary(
              proc, frame, binary, hir::SequenceOperator::kIntersect, span);
        case slang::ast::BinaryAssertionOperator::Or:
          return LowerSequenceBinary(
              proc, frame, binary, hir::SequenceOperator::kOr, span);
        case slang::ast::BinaryAssertionOperator::Within:
          return LowerSequenceBinary(
              proc, frame, binary, hir::SequenceOperator::kWithin, span);
        case slang::ast::BinaryAssertionOperator::Throughout:
          return LowerThroughout(proc, frame, binary, span);
        case slang::ast::BinaryAssertionOperator::Iff:
        case slang::ast::BinaryAssertionOperator::Until:
        case slang::ast::BinaryAssertionOperator::SUntil:
        case slang::ast::BinaryAssertionOperator::UntilWith:
        case slang::ast::BinaryAssertionOperator::SUntilWith:
        case slang::ast::BinaryAssertionOperator::Implies:
        case slang::ast::BinaryAssertionOperator::OverlappedImplication:
        case slang::ast::BinaryAssertionOperator::NonOverlappedImplication:
        case slang::ast::BinaryAssertionOperator::OverlappedFollowedBy:
        case slang::ast::BinaryAssertionOperator::NonOverlappedFollowedBy:
          break;
      }
      break;
    }
    case slang::ast::AssertionExprKind::FirstMatch: {
      const auto& first = expr.as<slang::ast::FirstMatchAssertionExpr>();
      auto operand_or = LowerSequenceExpr(proc, frame, first.seq, span);
      if (!operand_or) return std::unexpected(std::move(operand_or.error()));
      // The items run at the matches `first_match` keeps (LRM 16.9.8).
      auto items_or = LowerMatchItems(proc, frame, first.matchItems);
      if (!items_or) return std::unexpected(std::move(items_or.error()));
      return WithMatchItems(
          frame,
          hir::SequenceExpr{
              .data =
                  hir::SequenceFirstMatch{
                      .sequence = AddSequence(frame, *std::move(operand_or))},
              .span = frame.InternSpan(span)},
          *std::move(items_or), span);
    }
    case slang::ast::AssertionExprKind::Clocking: {
      const auto& clocking = expr.as<slang::ast::ClockingAssertionExpr>();
      auto event = ResolvedClockingEvent(frame, clocking.clocking, span);
      if (!event) return std::unexpected(std::move(event.error()));
      auto part_or = EnterClockedPart(proc, frame, *event, span);
      if (!part_or) return std::unexpected(std::move(part_or.error()));
      auto operand_or =
          LowerSequenceExpr(proc, part_or->frame, clocking.expr, span);
      if (!operand_or) return std::unexpected(std::move(operand_or.error()));
      return UnderClock(frame, part_or->begins, *std::move(operand_or));
    }

    // The property-only operators. The front end holds a sequence position to
    // sequence forms, so one of these arriving here means what it accepts has
    // moved rather than that a program wrote one.
    case slang::ast::AssertionExprKind::Unary:
    case slang::ast::AssertionExprKind::StrongWeak:
    case slang::ast::AssertionExprKind::Abort:
    case slang::ast::AssertionExprKind::Conditional:
    case slang::ast::AssertionExprKind::Case:
    case slang::ast::AssertionExprKind::DisableIff:
    case slang::ast::AssertionExprKind::Invalid:
      break;
  }
  throw InternalError(
      "LowerSequenceExpr: a property operator stands where the grammar admits "
      "only a sequence (LRM 16.7)");
}

auto LowerPropertyExpr(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::AssertionExpr& expr, hir::Strength strength,
    source::Span enclosing) -> diag::Result<hir::PropertyExpr>;

// The property `expr`, stored where the operator holding it names it.
auto AddPropertyOperand(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionExpr& expr, hir::Strength strength,
    source::Span span) -> diag::Result<hir::PropertyExprId> {
  auto lowered = LowerPropertyExpr(proc, frame, expr, strength, span);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return AddProperty(frame, *std::move(lowered));
}

// The sequence an implication or a followed-by is triggered by and the
// property it then asks of (LRM 16.12.7, 16.12.9).
struct AntecedentAndConsequent {
  hir::SequenceExprId antecedent;
  hir::PropertyExprId consequent;
};

auto LowerAntecedentAndConsequent(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::BinaryAssertionExpr& binary, hir::Strength strength,
    source::Span span) -> diag::Result<AntecedentAndConsequent> {
  auto antecedent_or = LowerSequenceExpr(proc, frame, binary.left, span);
  if (!antecedent_or) return std::unexpected(std::move(antecedent_or.error()));
  // A clock written in the antecedent flows across the operator (LRM 16.13.3).
  std::optional<ClockingEvent> flows_on;
  if (const auto* clocking = binary.left.getOutflowingClock();
      clocking != nullptr) {
    auto event = ResolvedClockingEvent(frame, *clocking, span);
    if (!event) return std::unexpected(std::move(event.error()));
    flows_on = *std::move(event);
  }
  auto part_or = EnterClockedPart(proc, frame, flows_on, span);
  if (!part_or) return std::unexpected(std::move(part_or.error()));
  auto consequent_or =
      LowerPropertyExpr(proc, part_or->frame, binary.right, strength, span);
  if (!consequent_or) return std::unexpected(std::move(consequent_or.error()));
  return AntecedentAndConsequent{
      .antecedent = AddSequence(frame, *std::move(antecedent_or)),
      .consequent = AddProperty(
          frame,
          UnderClock(frame, part_or->begins, *std::move(consequent_or)))};
}

auto LowerImplication(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::BinaryAssertionExpr& binary, hir::ConsequentStart start,
    hir::Strength strength, source::Span span)
    -> diag::Result<hir::PropertyExpr> {
  auto joined_or =
      LowerAntecedentAndConsequent(proc, frame, binary, strength, span);
  if (!joined_or) return std::unexpected(std::move(joined_or.error()));
  return PropertyAt(
      frame,
      hir::PropertyImplication{
          .antecedent = joined_or->antecedent,
          .consequent = joined_or->consequent,
          .start = start},
      span);
}

auto LowerFollowedBy(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::BinaryAssertionExpr& binary, hir::ConsequentStart start,
    hir::Strength strength, source::Span span)
    -> diag::Result<hir::PropertyExpr> {
  auto joined_or =
      LowerAntecedentAndConsequent(proc, frame, binary, strength, span);
  if (!joined_or) return std::unexpected(std::move(joined_or.error()));
  return PropertyAt(
      frame,
      hir::PropertyFollowedBy{
          .antecedent = joined_or->antecedent,
          .consequent = joined_or->consequent,
          .start = start},
      span);
}

// The two properties a binary property operator applies to, each evaluated
// from where the operator is.
struct PropertyOperands {
  hir::PropertyExprId lhs;
  hir::PropertyExprId rhs;
};

auto LowerPropertyOperands(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::BinaryAssertionExpr& binary, hir::Strength strength,
    source::Span span) -> diag::Result<PropertyOperands> {
  auto lhs_or = AddPropertyOperand(proc, frame, binary.left, strength, span);
  if (!lhs_or) return std::unexpected(std::move(lhs_or.error()));
  auto rhs_or = AddPropertyOperand(proc, frame, binary.right, strength, span);
  if (!rhs_or) return std::unexpected(std::move(rhs_or.error()));
  return PropertyOperands{.lhs = *lhs_or, .rhs = *rhs_or};
}

// `until` and its forms (LRM 16.12.12).
auto LowerUntil(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::BinaryAssertionExpr& binary, hir::Strength until_strength,
    bool overlapping, hir::Strength strength, source::Span span)
    -> diag::Result<hir::PropertyExpr> {
  auto operands_or = LowerPropertyOperands(proc, frame, binary, strength, span);
  if (!operands_or) return std::unexpected(std::move(operands_or.error()));
  return PropertyAt(
      frame,
      hir::PropertyUntil{
          .lhs = operands_or->lhs,
          .rhs = operands_or->rhs,
          .strength = until_strength,
          .overlapping = overlapping},
      span);
}

// Both operands are properties evaluated from the same start, a sequence among
// them standing as a property at the strength the statement gives it. Where
// both are sequences the front end spells the node as it spells sequence
// composition; standing as a property, `s1 and s2` holds exactly where both
// sequences do and `s1 or s2` where either does, so it is this connective
// (LRM 16.12.4, 16.12.5).
auto LowerConnective(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::BinaryAssertionExpr& binary,
    hir::PropertyConnective connective, hir::Strength strength,
    source::Span span) -> diag::Result<hir::PropertyExpr> {
  auto operands_or = LowerPropertyOperands(proc, frame, binary, strength, span);
  if (!operands_or) return std::unexpected(std::move(operands_or.error()));
  return PropertyAt(
      frame,
      hir::PropertyBinary{
          .connective = connective,
          .lhs = operands_or->lhs,
          .rhs = operands_or->rhs},
      span);
}

// A property standing where the source may write none, such as an if
// property's else arm.
auto AddOptionalPropertyOperand(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionExpr* expr, hir::Strength strength,
    source::Span span) -> diag::Result<std::optional<hir::PropertyExprId>> {
  if (expr == nullptr) {
    return std::optional<hir::PropertyExprId>{};
  }
  auto property_or = AddPropertyOperand(proc, frame, *expr, strength, span);
  if (!property_or) return std::unexpected(std::move(property_or.error()));
  return std::optional<hir::PropertyExprId>{*property_or};
}

auto LowerConditionalProperty(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::ConditionalAssertionExpr& conditional,
    hir::Strength strength, source::Span span)
    -> diag::Result<hir::PropertyExpr> {
  auto condition_or =
      proc.LowerExpr(conditional.condition, frame.ReadingSampledValues());
  if (!condition_or) return std::unexpected(std::move(condition_or.error()));
  auto then_or =
      AddPropertyOperand(proc, frame, conditional.ifExpr, strength, span);
  if (!then_or) return std::unexpected(std::move(then_or.error()));
  auto else_or = AddOptionalPropertyOperand(
      proc, frame, conditional.elseExpr, strength, span);
  if (!else_or) return std::unexpected(std::move(else_or.error()));
  return PropertyAt(
      frame,
      hir::PropertyConditional{
          .condition = frame.Exprs().Add(*std::move(condition_or)),
          .then_property = *then_or,
          .else_property = *else_or},
      span);
}

auto LowerCaseProperty(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::CaseAssertionExpr& case_property, hir::Strength strength,
    source::Span span) -> diag::Result<hir::PropertyExpr> {
  auto subject_or =
      proc.LowerExpr(case_property.expr, frame.ReadingSampledValues());
  if (!subject_or) return std::unexpected(std::move(subject_or.error()));
  std::vector<hir::PropertyCaseItem> items;
  items.reserve(case_property.items.size());
  for (const auto& group : case_property.items) {
    hir::PropertyCaseItem item{.labels = {}, .property = {}};
    item.labels.reserve(group.expressions.size());
    for (const slang::ast::Expression* label : group.expressions) {
      auto label_or = proc.LowerExpr(*label, frame.ReadingSampledValues());
      if (!label_or) return std::unexpected(std::move(label_or.error()));
      item.labels.push_back(frame.Exprs().Add(*std::move(label_or)));
    }
    auto property_or =
        AddPropertyOperand(proc, frame, *group.body, strength, span);
    if (!property_or) return std::unexpected(std::move(property_or.error()));
    item.property = *property_or;
    items.push_back(std::move(item));
  }
  auto default_or = AddOptionalPropertyOperand(
      proc, frame, case_property.defaultCase, strength, span);
  if (!default_or) return std::unexpected(std::move(default_or.error()));
  return PropertyAt(
      frame,
      hir::PropertyCase{
          .subject = frame.Exprs().Add(*std::move(subject_or)),
          .items = std::move(items),
          .default_property = *default_or},
      span);
}

auto LowerSequenceAsProperty(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::AssertionExpr& expr, hir::Strength strength,
    source::Span span) -> diag::Result<hir::PropertyExpr> {
  auto sequence_or = LowerSequenceExpr(proc, frame, expr, span);
  if (!sequence_or) return std::unexpected(std::move(sequence_or.error()));
  return PropertyAt(
      frame,
      hir::PropertySequence{
          .sequence = AddSequence(frame, *std::move(sequence_or)),
          .strength = strength},
      span);
}

// The property the sequence `id` states, `in_force` flowing into it. An `and`
// or an `or` whose operands read at more than one clock is the property
// operator over them, since no sequence operator joins operands of different
// clocks (LRM 16.13.1, 16.13.2); anything else is the sequence itself.
auto PropertyOfSequence(
    const WalkFrame& frame, hir::SequenceExprId id,
    hir::AssertionClockId in_force, hir::Strength strength)
    -> hir::PropertyExpr {
  const hir::SequenceExpr sequence = frame.SequenceExprs().Get(id);
  const auto stated = [&](hir::PropertyExprData data) {
    return hir::PropertyExpr{.data = std::move(data), .span = sequence.span};
  };
  const auto operand = [&](hir::SequenceExprId of,
                           hir::AssertionClockId clock) {
    return AddProperty(frame, PropertyOfSequence(frame, of, clock, strength));
  };
  const auto joined = [&](const hir::SequenceBinary& binary,
                          hir::PropertyConnective connective) {
    return stated(
        hir::PropertyBinary{
            .connective = connective,
            .lhs = operand(binary.lhs, in_force),
            .rhs = operand(binary.rhs, in_force)});
  };
  if (hir::ClocksRead(
          *frame.current_procedural_body->Trees().properties, id, in_force)
          .size() > 1) {
    if (const auto* clocking =
            std::get_if<hir::SequenceClocking>(&sequence.data)) {
      return stated(
          hir::PropertyClocking{
              .clock = clocking->clock,
              .operand = operand(clocking->operand, clocking->clock)});
    }
    if (const auto* binary = std::get_if<hir::SequenceBinary>(&sequence.data)) {
      switch (binary->op) {
        case hir::SequenceOperator::kAnd:
          return joined(*binary, hir::PropertyConnective::kAnd);
        case hir::SequenceOperator::kOr:
          return joined(*binary, hir::PropertyConnective::kOr);
        case hir::SequenceOperator::kIntersect:
        case hir::SequenceOperator::kWithin:
          break;
      }
    }
  }
  return stated(hir::PropertySequence{.sequence = id, .strength = strength});
}

// `and` or `or` between two sequences standing where a property does.
auto LowerJoinedSequences(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionExpr& expr, hir::Strength strength,
    source::Span span) -> diag::Result<hir::PropertyExpr> {
  auto sequence_or = LowerSequenceExpr(proc, frame, expr, span);
  if (!sequence_or) return std::unexpected(std::move(sequence_or.error()));
  auto in_force_or = AssertionClockOf(proc, frame, span);
  if (!in_force_or) return std::unexpected(std::move(in_force_or.error()));
  // Where no clock is in force, every part is under one written over it, so
  // which this names is never read.
  return PropertyOfSequence(
      frame, AddSequence(frame, *std::move(sequence_or)),
      in_force_or->value_or(hir::AssertionClockId{0}), strength);
}

// `nexttime`, `always` and `eventually` and their strong forms (LRM 16.12.10,
// 16.12.11, 16.12.13). A count the source leaves out is one tick for
// `nexttime`, and every tick from the first on for `always` and
// `s_eventually`; the weak `eventually` and `s_always` have one written.
auto LowerUnaryOverTime(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::UnaryAssertionExpr& unary, hir::Strength strength,
    source::Span span) -> diag::Result<hir::PropertyExpr> {
  auto operand_or = AddPropertyOperand(proc, frame, unary.expr, strength, span);
  if (!operand_or) return std::unexpected(std::move(operand_or.error()));
  const hir::TickRange every_tick{.min = 0, .max = std::nullopt};
  const hir::TickRange range =
      unary.range.has_value() ? TickRangeOf(*unary.range) : every_tick;
  const auto next_time = [&](hir::Strength written) {
    return PropertyAt(
        frame,
        hir::PropertyNextTime{
            .operand = *operand_or,
            .count = unary.range.has_value() ? unary.range->min : 1,
            .strength = written},
        span);
  };
  const auto over_range = [&](hir::PropertyRangeOperator op,
                              hir::Strength written) {
    return PropertyAt(
        frame,
        hir::PropertyRange{
            .op = op,
            .operand = *operand_or,
            .range = range,
            .strength = written},
        span);
  };
  switch (unary.op) {
    case slang::ast::UnaryAssertionOperator::NextTime:
      return next_time(hir::Strength::kWeak);
    case slang::ast::UnaryAssertionOperator::SNextTime:
      return next_time(hir::Strength::kStrong);
    case slang::ast::UnaryAssertionOperator::Always:
      return over_range(
          hir::PropertyRangeOperator::kAlways, hir::Strength::kWeak);
    case slang::ast::UnaryAssertionOperator::SAlways:
      return over_range(
          hir::PropertyRangeOperator::kAlways, hir::Strength::kStrong);
    case slang::ast::UnaryAssertionOperator::Eventually:
      return over_range(
          hir::PropertyRangeOperator::kEventually, hir::Strength::kWeak);
    case slang::ast::UnaryAssertionOperator::SEventually:
      return over_range(
          hir::PropertyRangeOperator::kEventually, hir::Strength::kStrong);
    case slang::ast::UnaryAssertionOperator::Not:
      break;
  }
  throw InternalError(
      "LowerUnaryOverTime: 'not' is no operator over time (LRM 16.12.3)");
}

auto StrengthOf(slang::ast::StrongWeakAssertionExpr::Strength strength)
    -> hir::Strength {
  switch (strength) {
    case slang::ast::StrongWeakAssertionExpr::Strong:
      return hir::Strength::kStrong;
    case slang::ast::StrongWeakAssertionExpr::Weak:
      return hir::Strength::kWeak;
  }
  throw InternalError("StrengthOf: unknown sequence strength");
}

auto AbortOutcomeOf(slang::ast::AbortAssertionExpr::Action action)
    -> hir::AbortOutcome {
  switch (action) {
    case slang::ast::AbortAssertionExpr::Accept:
      return hir::AbortOutcome::kAccept;
    case slang::ast::AbortAssertionExpr::Reject:
      return hir::AbortOutcome::kReject;
  }
  throw InternalError("AbortOutcomeOf: unknown abort action");
}

// `accept_on`, `reject_on` and their synchronous forms (LRM 16.12.14). The
// condition is read from sampled values; an asynchronous one at every time
// step, so what it reads is watched for change, as a disable condition's is.
auto LowerAbort(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AbortAssertionExpr& abort, hir::Strength strength,
    source::Span span) -> diag::Result<hir::PropertyExpr> {
  auto condition_or =
      proc.LowerExpr(abort.condition, frame.ReadingSampledValues());
  if (!condition_or) return std::unexpected(std::move(condition_or.error()));
  const hir::ExprId condition = frame.Exprs().Add(*std::move(condition_or));
  std::vector<hir::StaticPrefix> sensitivity;
  if (!abort.isSync) {
    auto watched_or = CellsOfWaitedExpression(
        proc, frame, abort.condition, condition,
        support::EventEdge::kAnyChange);
    if (!watched_or) return std::unexpected(std::move(watched_or.error()));
    sensitivity = *std::move(watched_or);
  }
  auto operand_or = AddPropertyOperand(proc, frame, abort.expr, strength, span);
  if (!operand_or) return std::unexpected(std::move(operand_or.error()));
  return PropertyAt(
      frame,
      hir::PropertyAbort{
          .condition = condition,
          .sensitivity = std::move(sensitivity),
          .outcome = AbortOutcomeOf(abort.action),
          .synchronous = abort.isSync,
          .operand = *operand_or},
      span);
}

// The condition `written` of a `disable iff`. LRM 16.12 tests it across the
// whole interval from the start of an attempt to its end, not at that
// interval's ticks, so what it reads is watched for change; one that rises and
// falls between two ticks is visible no other way. It is read outside the
// assertion's clocks: a sampled value function there counts ticks of a clock it
// writes, which the front end requires (LRM 16.9.3).
auto LowerDisableCondition(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::Expression& written)
    -> diag::Result<hir::DisableCondition> {
  const WalkFrame unclocked = frame.WithAssertionClock(std::nullopt);
  auto condition_or = proc.LowerExpr(written, unclocked);
  if (!condition_or) return std::unexpected(std::move(condition_or.error()));
  const hir::ExprId condition = frame.Exprs().Add(*std::move(condition_or));
  auto sensitivity_or = CellsOfWaitedExpression(
      proc, unclocked, written, condition, support::EventEdge::kAnyChange);
  if (!sensitivity_or) {
    return std::unexpected(std::move(sensitivity_or.error()));
  }
  return hir::DisableCondition{
      .condition = condition, .sensitivity = *std::move(sensitivity_or)};
}

// Whether two instances of one declaration were given the same actual for each
// formal that is not a local variable, compared as the front end compares two
// expressions. Such an actual is substituted into the body where the
// declaration is expanded, so two instances agreeing on all of them expand to
// the same body.
auto SameSubstitutedActuals(
    const slang::ast::AssertionInstanceExpression& first,
    const slang::ast::AssertionInstanceExpression& second) -> bool {
  using Actual = slang::ast::AssertionInstanceExpression::ActualArg;
  const auto substituted = [](const auto& bound) {
    return !std::get<0>(bound)->isLocalVar();
  };
  const auto same = [](const auto& lhs, const auto& rhs) {
    const Actual& other = std::get<1>(rhs);
    return std::get<0>(lhs) == std::get<0>(rhs) &&
           std::visit(
               Overloaded{
                   [&](const slang::ast::Expression* written) {
                     const auto* const* compared =
                         std::get_if<const slang::ast::Expression*>(&other);
                     return compared != nullptr &&
                            written->isEquivalentTo(**compared);
                   },
                   [&](const slang::ast::AssertionExpr* written) {
                     const auto* const* compared =
                         std::get_if<const slang::ast::AssertionExpr*>(&other);
                     return compared != nullptr &&
                            written->isEquivalentTo(**compared);
                   },
                   [&](const slang::ast::TimingControl* written) {
                     const auto* const* compared =
                         std::get_if<const slang::ast::TimingControl*>(&other);
                     return compared != nullptr &&
                            written->isEquivalentTo(**compared);
                   }},
               std::get<1>(lhs));
  };
  return &first.symbol == &second.symbol &&
         std::ranges::equal(
             first.arguments | std::views::filter(substituted),
             second.arguments | std::views::filter(substituted), same);
}

// The declaration of a named property instantiated as `entered`, with the local
// variables `declared` there and the body `body`.
void DefineInstantiation(
    const WalkFrame& frame, hir::PropertyInstantiationId entered,
    InstanceLocals declared, hir::PropertyExpr body) {
  if (!declared.outputs.empty()) {
    throw InternalError(
        "DefineInstantiation: a property's formal that is a local variable is "
        "an input (LRM A.2.10)");
  }
  frame.current_procedural_body->property_instantiations.Define(
      entered, hir::PropertyInstantiation{
                   .locals = std::move(declared.locals),
                   .initializers = std::move(declared.initializers),
                   .body = AddProperty(frame, std::move(body))});
}

// What an instance standing where `frame` stands enters: the expansion
// `expansion` of a named property, whose body the clock in force there flows
// into (LRM 16.13.3). An expansion a recursive instance reaches again under the
// same clocks is the one already instantiated.
auto InstantiateProperty(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionInstanceExpression& expansion,
    hir::Strength strength, source::Span span)
    -> diag::Result<hir::PropertyInstantiationId> {
  auto part_or = EnterNestedInstance(proc, expansion, frame, span);
  if (!part_or) return std::unexpected(std::move(part_or.error()));
  const std::span<const ExpansionInstance> standing =
      part_or->frame.expansion_stack;
  if (const auto instantiated = proc.PropertyInstantiationOf(standing)) {
    return *instantiated;
  }
  auto locals_or =
      DeclareInstanceLocals(proc, frame, part_or->frame, expansion, span);
  if (!locals_or) return std::unexpected(std::move(locals_or.error()));
  const hir::PropertyInstantiationId entered =
      proc.DeclarePropertyInstantiation(
          *frame.current_procedural_body, standing);
  auto body_or =
      LowerPropertyExpr(proc, part_or->frame, expansion.body, strength, span);
  if (!body_or) return std::unexpected(std::move(body_or.error()));
  DefineInstantiation(
      frame, entered, *std::move(locals_or),
      UnderClock(frame, part_or->begins, *std::move(body_or)));
  return entered;
}

// A recursive instance (LRM 16.12.17), which the front end leaves unexpanded
// where it repeats a recursive expansion enclosing it on every actual
// substituted into the body or where the recursion has gone on for as many
// steps as it expands, binding that instance's arguments where it stands. One
// that repeats an expansion stands for the nearest such one, entered again from
// where that expansion stands under the clock in force here, with each formal
// that is a local variable set to the actual written here (LRM 16.10). One that
// repeats none has no body to enter: an actual reading a local variable names a
// different variable at every step, so its steps never come to an equal one.
auto LowerRecursiveInstance(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionInstanceExpression& recursive,
    hir::Strength strength, source::Span span)
    -> diag::Result<hir::PropertyExpr> {
  WalkFrame outside = frame;
  std::vector<ExpansionInstance>& enclosing = outside.expansion_stack;
  while (!enclosing.empty() &&
         !SameSubstitutedActuals(*enclosing.back().instance, recursive)) {
    enclosing.pop_back();
  }
  if (enclosing.empty()) {
    return RefuseAssertionForm(
        frame.InternSpan(span),
        "a recursive property whose arguments do not repeat within a few "
        "steps");
  }
  const slang::ast::AssertionInstanceExpression& expansion =
      *enclosing.back().instance;
  enclosing.pop_back();
  auto entered = InstantiateProperty(proc, outside, expansion, strength, span);
  if (!entered) return std::unexpected(std::move(entered.error()));
  auto arguments = LowerLocalArguments(proc, frame, recursive, expansion, span);
  if (!arguments) return std::unexpected(std::move(arguments.error()));
  return PropertyAt(
      frame,
      hir::PropertyInstance{
          .instantiation = *entered, .arguments = *std::move(arguments)},
      span);
}

auto LowerPropertyInstance(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionInstanceExpression& instance,
    hir::Strength strength, source::Span span)
    -> diag::Result<hir::PropertyExpr> {
  auto entered = InstantiateProperty(proc, frame, instance, strength, span);
  if (!entered) return std::unexpected(std::move(entered.error()));
  auto arguments = LowerLocalArguments(proc, frame, instance, instance, span);
  if (!arguments) return std::unexpected(std::move(arguments.error()));
  return PropertyAt(
      frame,
      hir::PropertyInstance{
          .instantiation = *entered, .arguments = *std::move(arguments)},
      span);
}

auto LowerPropertyExpr(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::AssertionExpr& expr, hir::Strength strength,
    source::Span enclosing) -> diag::Result<hir::PropertyExpr> {
  const source::Span span = NodeSpan(expr, enclosing);
  const diag::FailureContext at(frame.InternSpan(span));
  if (const slang::ast::AssertionInstanceExpression* instance =
          InstanceOf(expr)) {
    if (instance->isRecursiveProperty) {
      return LowerRecursiveInstance(proc, frame, *instance, strength, span);
    }
    if (PropertyInstanceBodyOf(expr) != nullptr) {
      return LowerPropertyInstance(proc, frame, *instance, strength, span);
    }
  }

  switch (expr.kind) {
    case slang::ast::AssertionExprKind::Binary: {
      const auto& binary = expr.as<slang::ast::BinaryAssertionExpr>();
      switch (binary.op) {
        case slang::ast::BinaryAssertionOperator::OverlappedImplication:
          return LowerImplication(
              proc, frame, binary, hir::ConsequentStart::kSameTick, strength,
              span);
        case slang::ast::BinaryAssertionOperator::NonOverlappedImplication:
          return LowerImplication(
              proc, frame, binary, hir::ConsequentStart::kNextTick, strength,
              span);
        case slang::ast::BinaryAssertionOperator::OverlappedFollowedBy:
          return LowerFollowedBy(
              proc, frame, binary, hir::ConsequentStart::kSameTick, strength,
              span);
        case slang::ast::BinaryAssertionOperator::NonOverlappedFollowedBy:
          return LowerFollowedBy(
              proc, frame, binary, hir::ConsequentStart::kNextTick, strength,
              span);
        // Between two sequences of one clock these are the sequence operators
        // (LRM 16.9.5, 16.9.7). Read as properties, each operand would be a
        // sequential property, which may not admit an empty match (LRM
        // 16.12.2); wherever that reading is legal the two mean the same.
        case slang::ast::BinaryAssertionOperator::And:
          if (expr.isSequence()) {
            return LowerJoinedSequences(proc, frame, expr, strength, span);
          }
          return LowerConnective(
              proc, frame, binary, hir::PropertyConnective::kAnd, strength,
              span);
        case slang::ast::BinaryAssertionOperator::Or:
          if (expr.isSequence()) {
            return LowerJoinedSequences(proc, frame, expr, strength, span);
          }
          return LowerConnective(
              proc, frame, binary, hir::PropertyConnective::kOr, strength,
              span);
        case slang::ast::BinaryAssertionOperator::Implies:
          return LowerConnective(
              proc, frame, binary, hir::PropertyConnective::kImplies, strength,
              span);
        case slang::ast::BinaryAssertionOperator::Iff:
          return LowerConnective(
              proc, frame, binary, hir::PropertyConnective::kIff, strength,
              span);
        case slang::ast::BinaryAssertionOperator::Until:
          return LowerUntil(
              proc, frame, binary, hir::Strength::kWeak, false, strength, span);
        case slang::ast::BinaryAssertionOperator::SUntil:
          return LowerUntil(
              proc, frame, binary, hir::Strength::kStrong, false, strength,
              span);
        case slang::ast::BinaryAssertionOperator::UntilWith:
          return LowerUntil(
              proc, frame, binary, hir::Strength::kWeak, true, strength, span);
        case slang::ast::BinaryAssertionOperator::SUntilWith:
          return LowerUntil(
              proc, frame, binary, hir::Strength::kStrong, true, strength,
              span);

        // Composition the grammar admits only on sequences, which the
        // sequence path names.
        case slang::ast::BinaryAssertionOperator::Intersect:
        case slang::ast::BinaryAssertionOperator::Throughout:
        case slang::ast::BinaryAssertionOperator::Within:
          break;
      }
      return LowerSequenceAsProperty(proc, frame, expr, strength, span);
    }
    case slang::ast::AssertionExprKind::StrongWeak: {
      const auto& named = expr.as<slang::ast::StrongWeakAssertionExpr>();
      return LowerSequenceAsProperty(
          proc, frame, named.expr, StrengthOf(named.strength), span);
    }
    case slang::ast::AssertionExprKind::Unary: {
      const auto& unary = expr.as<slang::ast::UnaryAssertionExpr>();
      switch (unary.op) {
        // The operand's sequences keep the strength written for them or the
        // statement's; what `not` exchanges is what a strength asks (LRM
        // 16.12.3).
        case slang::ast::UnaryAssertionOperator::Not: {
          auto operand_or =
              AddPropertyOperand(proc, frame, unary.expr, strength, span);
          if (!operand_or) {
            return std::unexpected(std::move(operand_or.error()));
          }
          return PropertyAt(
              frame, hir::PropertyNot{.operand = *operand_or}, span);
        }
        case slang::ast::UnaryAssertionOperator::NextTime:
        case slang::ast::UnaryAssertionOperator::SNextTime:
        case slang::ast::UnaryAssertionOperator::Always:
        case slang::ast::UnaryAssertionOperator::SAlways:
        case slang::ast::UnaryAssertionOperator::Eventually:
        case slang::ast::UnaryAssertionOperator::SEventually:
          return LowerUnaryOverTime(proc, frame, unary, strength, span);
      }
      break;
    }
    case slang::ast::AssertionExprKind::Conditional:
      return LowerConditionalProperty(
          proc, frame, expr.as<slang::ast::ConditionalAssertionExpr>(),
          strength, span);
    case slang::ast::AssertionExprKind::Case:
      return LowerCaseProperty(
          proc, frame, expr.as<slang::ast::CaseAssertionExpr>(), strength,
          span);
    case slang::ast::AssertionExprKind::Abort:
      return LowerAbort(
          proc, frame, expr.as<slang::ast::AbortAssertionExpr>(), strength,
          span);
    case slang::ast::AssertionExprKind::Clocking: {
      const auto& clocking = expr.as<slang::ast::ClockingAssertionExpr>();
      auto event = ResolvedClockingEvent(frame, clocking.clocking, span);
      if (!event) return std::unexpected(std::move(event.error()));
      auto part_or = EnterClockedPart(proc, frame, *event, span);
      if (!part_or) return std::unexpected(std::move(part_or.error()));
      auto operand_or = LowerPropertyExpr(
          proc, part_or->frame, clocking.expr, strength, span);
      if (!operand_or) return std::unexpected(std::move(operand_or.error()));
      return UnderClock(frame, part_or->begins, *std::move(operand_or));
    }
    case slang::ast::AssertionExprKind::DisableIff: {
      const auto& clause = expr.as<slang::ast::DisableIffAssertionExpr>();
      if (&clause != frame.open_assertion->disable_clause) {
        return RefuseAssertionForm(
            frame.InternSpan(span),
            "a 'disable iff' clause anywhere but on the property itself");
      }
      if (const slang::ast::Expression* condition =
              ResolveWrittenDisable(frame, clause.condition)) {
        auto disable = LowerDisableCondition(proc, frame, *condition);
        if (!disable) return std::unexpected(std::move(disable.error()));
        frame.open_assertion->disable = *std::move(disable);
      }
      return LowerPropertyExpr(proc, frame, clause.expr, strength, span);
    }

    // A sequence standing where a property does, which LRM 16.12.2 reads at
    // the strength the statement gives it.
    case slang::ast::AssertionExprKind::Simple:
    case slang::ast::AssertionExprKind::SequenceConcat:
    case slang::ast::AssertionExprKind::SequenceWithMatch:
    case slang::ast::AssertionExprKind::FirstMatch:
      return LowerSequenceAsProperty(proc, frame, expr, strength, span);

    case slang::ast::AssertionExprKind::Invalid:
      break;
  }
  throw InternalError(
      "LowerPropertyExpr: the front end reports a malformed assertion "
      "expression rather than handing one on");
}

// The `disable iff` clause of the assertion whose property is `spec` (LRM
// 16.12), or nothing where it states none: one written over the whole property,
// in the statement or in a declaration an instance alone there names.
auto DisableClauseOf(const slang::ast::AssertionExpr& spec)
    -> const slang::ast::DisableIffAssertionExpr* {
  const slang::ast::AssertionExpr* whole = &spec;
  while (whole != nullptr) {
    switch (whole->kind) {
      case slang::ast::AssertionExprKind::Clocking:
        whole = &whole->as<slang::ast::ClockingAssertionExpr>().expr;
        continue;
      case slang::ast::AssertionExprKind::DisableIff:
        return &whole->as<slang::ast::DisableIffAssertionExpr>();
      case slang::ast::AssertionExprKind::Simple:
        whole = InstanceBodyOf(*whole);
        continue;
      case slang::ast::AssertionExprKind::SequenceConcat:
      case slang::ast::AssertionExprKind::SequenceWithMatch:
      case slang::ast::AssertionExprKind::Unary:
      case slang::ast::AssertionExprKind::Binary:
      case slang::ast::AssertionExprKind::FirstMatch:
      case slang::ast::AssertionExprKind::StrongWeak:
      case slang::ast::AssertionExprKind::Abort:
      case slang::ast::AssertionExprKind::Conditional:
      case slang::ast::AssertionExprKind::Case:
      case slang::ast::AssertionExprKind::Invalid:
        return nullptr;
    }
  }
  return nullptr;
}

// A property as the assertion written over it evaluates it, and the clock that
// leads it (LRM 16.16.1), whose ticks a sampled value function in the action
// block counts (LRM 16.9.3).
struct AssertedProperty {
  hir::PropertySpec spec;
  ClockingEvent leading_clock;
};

// The property_spec `spec` (LRM 16.12), lowered from the clock in force where
// the statement stands. `inherited_disable` is the condition the statement
// takes where its property states none. A property under no clocking event has
// no ticks to be evaluated at, and is refused.
auto LowerPropertySpec(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionExpr& spec,
    const slang::ast::Expression* inherited_disable, hir::Strength strength,
    source::Span span) -> diag::Result<AssertedProperty> {
  auto clock_or = ClockInForce(proc, frame, span);
  if (!clock_or) return std::unexpected(std::move(clock_or.error()));
  OpenAssertion assertion;
  assertion.disable_clause = DisableClauseOf(spec);
  const WalkFrame standing =
      frame.WithOpenAssertion(&assertion).WithAssertionClock(*clock_or);
  // The clock in force at the property is the first of its clocks.
  auto in_force = AssertionClockOf(proc, standing, span);
  if (!in_force) return std::unexpected(std::move(in_force.error()));
  if (assertion.disable_clause == nullptr && inherited_disable != nullptr) {
    auto disable = LowerDisableCondition(proc, frame, *inherited_disable);
    if (!disable) return std::unexpected(std::move(disable.error()));
    assertion.disable = *std::move(disable);
  }
  auto body_or = LowerPropertyExpr(proc, standing, spec, strength, span);
  if (!body_or) return std::unexpected(std::move(body_or.error()));
  const hir::PropertyExprId body = AddProperty(frame, *std::move(body_or));
  if (assertion.clocks.empty()) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedStatementForm,
        "this concurrent assertion names no clocking event and none is settled "
        "where it is written, so there are no ticks for it to be evaluated at");
  }
  const std::set<hir::AssertionClockId> leading = hir::LeadingClocks(
      *frame.current_procedural_body->Trees().properties, body,
      hir::AssertionClockId{0});
  if (leading.size() != 1) {
    throw InternalError(
        "LowerPropertySpec: the front end holds an assertion to one leading "
        "clock (LRM 16.16.1)");
  }
  const hir::ClockingEventId leading_event =
      assertion.clocks.Get(*leading.begin()).id;
  return AssertedProperty{
      .spec =
          hir::PropertySpec{
              .clocks = std::move(assertion.clocks),
              .disable = std::move(assertion.disable),
              .body = body},
      .leading_clock =
          proc.Owner().ClockingEventNumbered(frame.Current(), leading_event)};
}

// LRM 16.17: the process reaching an expect waits for one evaluation of its
// property, read as a cover property reads its sequence (Annex F.3.4.3.1), and
// a failure with no else clause is the tool's own `$error` (LRM 20.10). An
// expect is no concurrent assertion statement, so it inherits no default
// disable condition (LRM 16.15).
auto LowerExpectStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ConcurrentAssertionStatement& as, source::Span span)
    -> diag::Result<hir::Stmt> {
  auto property_or = LowerPropertySpec(
      proc, frame, as.propertySpec, nullptr, hir::Strength::kStrong, span);
  if (!property_or) return std::unexpected(std::move(property_or.error()));

  const WalkFrame clocked =
      frame.WithAssertionClock(property_or->leading_clock);
  hir::ProceduralBody& body = *frame.current_procedural_body;
  auto pass_or = LowerActionArm(proc, clocked, body, as.ifTrue);
  if (!pass_or) return std::unexpected(std::move(pass_or.error()));

  auto fail_or = LowerActionArm(proc, clocked, body, as.ifFalse);
  if (!fail_or) return std::unexpected(std::move(fail_or.error()));

  return hir::Stmt{
      .data =
          hir::ExpectStmt{
              .spec = std::move(property_or->spec),
              .pass_stmt = *pass_or,
              .fail_stmt = *fail_or,
              .control = DeclareControlledAssertion(
                  frame, as, support::AssertionType::kExpect, std::nullopt,
                  span)},
      .span = frame.InternSpan(span)};
}

}  // namespace

auto DeclareControlledAssertion(
    const WalkFrame& frame, const slang::ast::Statement& statement,
    support::AssertionType type,
    std::optional<support::AssertionDirectiveType> directive, source::Span span)
    -> hir::ControlledAssertionId {
  // A label is the named block the front end puts around the statement alone
  // (LRM 9.3.5), so the statement's name is that block's.
  const OpenProceduralScope& standing = frame.OpenScope();
  const hir::ControlledAssertionId id =
      frame.current_procedural_body->controlled_assertions.Add(
          hir::ControlledAssertionDecl{
              .type = type,
              .directive = directive,
              .span = frame.InternSpan(span),
              .name = standing.labelled == &statement
                          ? standing.source_name.value_or(std::string{})
                          : std::string{}});
  frame.OpenScope().controlled_assertions.push_back(id);
  return id;
}

auto EvaluatedInSimulation(
    const slang::ast::ConcurrentAssertionStatement& assertion,
    support::AssertionPolicy policy) -> bool {
  switch (assertion.assertionKind) {
    // LRM 16.14.4: `restrict` is the one directive simulation does not
    // verify, so no policy value makes it evaluate.
    case slang::ast::AssertionKind::Restrict:
      return false;
    // LRM 16.17: the process waits at an expect for its answer, and no
    // assertion control reaches one (LRM 20.11), so no policy value removes it.
    case slang::ast::AssertionKind::Expect:
      return true;
    case slang::ast::AssertionKind::Assert:
    case slang::ast::AssertionKind::Assume:
    case slang::ast::AssertionKind::CoverProperty:
    case slang::ast::AssertionKind::CoverSequence:
      break;
  }
  return !support::AssertionsDisabled(policy);
}

auto RefusalTheUncheckedBuildGetsPast(diag::Diagnostic refusal)
    -> std::unexpected<diag::Diagnostic> {
  return std::unexpected(
      std::move(refusal).WithNote(
          "pass '--assertions skip' to leave the assertion out"));
}

void WarnOfSkippedSideEffects(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::ImmediateAssertionStatement& as) {
  SkippedSideEffects effects(proc, frame);
  as.cond.visit(effects);
}

auto StaticConcurrentAssertionOf(const slang::ast::ProceduralBlockSymbol& proc)
    -> StaticConcurrentAssertion {
  if (proc.procedureKind != slang::ast::ProceduralBlockKind::Always) {
    return {};
  }
  // The front end hoists a procedure's outermost block and may wrap a lone
  // statement in a list, so the shape is read through those rather than off the
  // body node.
  StaticConcurrentAssertion found;
  const slang::ast::Statement* stmt = &proc.getBody();
  while (true) {
    if (stmt->kind == slang::ast::StatementKind::Block) {
      const auto& block = stmt->as<slang::ast::BlockStatement>();
      if (block.blockSymbol != nullptr && !block.blockSymbol->name.empty()) {
        found.named_block = block.blockSymbol;
      }
      stmt = &block.body;
      continue;
    }
    if (stmt->kind == slang::ast::StatementKind::List) {
      const auto& list = stmt->as<slang::ast::StatementList>();
      if (list.list.size() != 1) {
        return {};
      }
      stmt = list.list.front();
      continue;
    }
    break;
  }
  if (stmt->kind != slang::ast::StatementKind::ConcurrentAssertion) {
    return {};
  }
  // An `always` around an expect waits at it on every pass, which is a
  // procedure and not the equivalence LRM 16.14.5 states for assert, assume
  // and cover.
  const auto& assertion = stmt->as<slang::ast::ConcurrentAssertionStatement>();
  if (assertion.assertionKind == slang::ast::AssertionKind::Expect) {
    return {};
  }
  found.assertion = &assertion;
  return found;
}

auto LowerImmediateAssertionStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ImmediateAssertionStatement& as, source::Span span)
    -> diag::Result<hir::Stmt> {
  const hir::AssertionTiming timing = TimingOf(as);

  auto cond_or = proc.LowerExpr(as.cond, frame);
  if (!cond_or) return std::unexpected(std::move(cond_or.error()));
  const hir::ExprId condition = frame.Exprs().Add(*std::move(cond_or));

  hir::ProceduralBody& body = *frame.current_procedural_body;
  auto pass_or = LowerActionArm(proc, frame, body, as.ifTrue);
  if (!pass_or) return std::unexpected(std::move(pass_or.error()));
  const std::optional<hir::ActionStatement> pass_stmt = *pass_or;

  auto fail_or = LowerActionArm(proc, frame, body, as.ifFalse);
  if (!fail_or) return std::unexpected(std::move(fail_or.error()));
  const std::optional<hir::ActionStatement> fail_stmt = *fail_or;

  const auto control = [&](support::AssertionDirectiveType directive) {
    return DeclareControlledAssertion(
        frame, as, ImmediateTypeOf(timing), directive, span);
  };
  switch (as.assertionKind) {
    case slang::ast::AssertionKind::Assert:
      return AssertStmtOf(
          hir::AssertionDirective::kAssert, timing, condition, pass_stmt,
          fail_stmt, control(support::AssertionDirectiveType::kAssert),
          frame.InternSpan(span));
    case slang::ast::AssertionKind::Assume:
      return AssertStmtOf(
          hir::AssertionDirective::kAssume, timing, condition, pass_stmt,
          fail_stmt, control(support::AssertionDirectiveType::kAssume),
          frame.InternSpan(span));
    case slang::ast::AssertionKind::CoverProperty:
      return hir::Stmt{
          .data =
              hir::CoverStmt{
                  .timing = timing,
                  .condition = condition,
                  .pass_stmt = pass_stmt,
                  .control = control(support::AssertionDirectiveType::kCover)},
          .span = frame.InternSpan(span)};
    case slang::ast::AssertionKind::CoverSequence:
    case slang::ast::AssertionKind::Restrict:
    case slang::ast::AssertionKind::Expect:
      break;
  }
  throw InternalError(
      "LowerImmediateAssertionStmt: an immediate assertion statement carried "
      "a directive that has no immediate form (LRM 16.2)");
}

auto LowerConcurrentAssertion(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ConcurrentAssertionStatement& as, source::Span span)
    -> diag::Result<hir::ConcurrentAssertion> {
  // LRM 16.12.2: a sequence standing as the property is read weakly where the
  // statement states an obligation and strongly where it names a coverage goal.
  const hir::Strength strength =
      as.assertionKind == slang::ast::AssertionKind::CoverProperty
          ? hir::Strength::kStrong
          : hir::Strength::kWeak;

  // A concurrent assertion inherits its scope's default disable condition
  // where its property states none (LRM 16.15).
  auto property_or = LowerPropertySpec(
      proc, frame, as.propertySpec,
      DefaultDisableCondition(*frame.reader_scope), strength, span);
  if (!property_or) return std::unexpected(std::move(property_or.error()));

  const WalkFrame clocked =
      frame.WithAssertionClock(property_or->leading_clock);
  hir::ProceduralBody& body = *frame.current_procedural_body;
  auto pass_or = LowerActionArm(proc, clocked, body, as.ifTrue);
  if (!pass_or) return std::unexpected(std::move(pass_or.error()));
  const std::optional<hir::ActionStatement> pass_stmt = *pass_or;

  auto fail_or = LowerActionArm(proc, clocked, body, as.ifFalse);
  if (!fail_or) return std::unexpected(std::move(fail_or.error()));
  const std::optional<hir::ActionStatement> fail_stmt = *fail_or;

  const auto control = [&](support::AssertionDirectiveType directive) {
    return DeclareControlledAssertion(
        frame, as, support::AssertionType::kConcurrent, directive, span);
  };
  const auto assert_form = [&](hir::AssertionDirective directive,
                               support::AssertionDirectiveType selected_by)
      -> hir::ConcurrentAssertion {
    return hir::ConcurrentAssertStmt{
        .directive = directive,
        .spec = std::move(property_or->spec),
        .pass_stmt = pass_stmt,
        .fail_stmt = fail_stmt,
        .control = control(selected_by)};
  };

  switch (as.assertionKind) {
    case slang::ast::AssertionKind::Assert:
      return assert_form(
          hir::AssertionDirective::kAssert,
          support::AssertionDirectiveType::kAssert);
    case slang::ast::AssertionKind::Assume:
      return assert_form(
          hir::AssertionDirective::kAssume,
          support::AssertionDirectiveType::kAssume);
    case slang::ast::AssertionKind::CoverProperty:
      return hir::ConcurrentAssertion{hir::ConcurrentCoverStmt{
          .spec = std::move(property_or->spec),
          .pass_stmt = pass_stmt,
          .control = control(support::AssertionDirectiveType::kCover)}};
    // A cover sequence counts every match of an attempt rather than the
    // attempt (LRM 16.14.3).
    case slang::ast::AssertionKind::CoverSequence:
      return RefuseAssertionForm(
          frame.InternSpan(span), "a 'cover sequence' statement");
    case slang::ast::AssertionKind::Restrict:
      throw InternalError(
          "LowerConcurrentAssertion: a restrict is not checked in simulation, "
          "so it is left out where the statement is read and never reaches a "
          "lowering of the property it states");
    case slang::ast::AssertionKind::Expect:
      break;
  }
  throw InternalError(
      "LowerConcurrentAssertion: an expect statement is a wait rather than a "
      "concurrent assertion item, and is lowered as the statement it is (LRM "
      "16.17)");
}

auto LowerConcurrentAssertionStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ConcurrentAssertionStatement& as, source::Span span)
    -> diag::Result<hir::Stmt> {
  if (as.assertionKind == slang::ast::AssertionKind::Expect) {
    return LowerExpectStmt(proc, frame, as, span);
  }
  auto assertion_or = LowerConcurrentAssertion(proc, frame, as, span);
  if (!assertion_or) return std::unexpected(std::move(assertion_or.error()));
  return std::visit(
      [&](auto form) {
        return hir::Stmt{
            .data = hir::StmtData{std::move(form)},
            .span = frame.InternSpan(span)};
      },
      *std::move(assertion_or));
}

}  // namespace lyra::lowering::ast_to_hir
