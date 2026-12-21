#include "lyra/lowering/ast_to_hir/statement/assertions.hpp"

#include <algorithm>
#include <expected>
#include <map>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/ASTVisitor.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/Statement.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/expressions/AssertionExpr.h>
#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/statements/MiscStatements.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/lowering/ast_to_hir/accesses.hpp"
#include "lyra/lowering/ast_to_hir/inferred_clocking.hpp"
#include "lyra/lowering/ast_to_hir/sampled_reads.hpp"
#include "lyra/lowering/ast_to_hir/statement/timing.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/event_edge.hpp"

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
      .label = std::nullopt,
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
  return std::unexpected(
      diag::Make(
          span, diag::DiagCode::kUnsupportedStatementForm,
          "{} is not yet supported in a concurrent assertion",
          base::DiagMessage(what).Text())
          .WithNote("pass '--assertions skip' to leave the assertion out"));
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

// Whether `instance` is of a named property rather than of a named sequence,
// which is a sequence wherever it stands (LRM 16.12.2).
auto NamesProperty(const slang::ast::AssertionInstanceExpression& instance)
    -> bool {
  return instance.symbol.kind == slang::ast::SymbolKind::Property;
}

// The expanded body of an instance of a named property standing at `expr`.
auto PropertyInstanceBodyOf(const slang::ast::AssertionExpr& expr)
    -> const slang::ast::AssertionExpr* {
  const auto* instance = InstanceOf(expr);
  if (instance == nullptr || !NamesProperty(*instance)) return nullptr;
  return InstanceBodyOf(expr);
}

// The clocking event of the clocking block an instance's declaration stands
// in, which clocks the sequence or property it declares (LRM 16.16 b), as
// `frame` reaches it; nothing for any other node. The declaration is reached by
// a hierarchical name, by a name a body reached that way wrote, or plainly; a
// block such a name finds outside the reader's own instance clocks by what the
// instance declaring it publishes.
auto DeclaredClockOf(
    UnitLowerer& owner, const slang::ast::AssertionExpr& expr,
    const WalkFrame& frame) -> std::optional<ClockingEvent> {
  const auto* instance = InstanceOf(expr);
  if (instance == nullptr) {
    return std::nullopt;
  }
  const slang::ast::Scope* scope = instance->symbol.getParentScope();
  if (scope == nullptr ||
      scope->asSymbol().kind != slang::ast::SymbolKind::ClockingBlock) {
    return std::nullopt;
  }
  const auto& block = scope->asSymbol().as<slang::ast::ClockingBlockSymbol>();
  ClockOfAnotherInstance reach{
      .block = &block,
      .declaration = &instance->symbol,
      .reached_through = ReachedThrough(*instance)};
  if (reach.reached_through == nullptr) {
    if (const ExpansionInstance* through =
            ExpansionDeclaringBeside(frame, instance->symbol)) {
      reach.declaration = &through->instance->symbol;
      reach.reached_through = ReachedThrough(*through->instance);
    }
  }
  if (reach.reached_through != nullptr &&
      !NamesOwnDeclaration(
          owner.StartOf(frame, *reach.declaration, *reach.reached_through))) {
    return ClockingEvent{reach};
  }
  return ClockingEvent{&block.getEvent()};
}

// Whether a clocking event met inside an assertion's body is another clock
// than the one in force there, which makes the assertion multiclocked (LRM
// 16.13). One identical to it changes nothing (LRM 16.13.3).
auto BeginsAnotherClock(
    const ClockingEvent& event, const WalkFrame& frame, source::Span span)
    -> diag::Result<bool> {
  if (!frame.assertion_clock.has_value()) {
    throw InternalError(
        "BeginsAnotherClock: an assertion's body lowered with no clock");
  }
  auto same = IsSameClock(frame, *frame.assertion_clock, event, span);
  if (!same) return std::unexpected(std::move(same.error()));
  return !*same;
}

// An instance standing inside an assertion's body: the body it stands for, and
// the frame that body is lowered in, which records where the instance stood.
struct EnteredInstance {
  const slang::ast::AssertionExpr* body;
  WalkFrame frame;
};

// The body of `instance`, which `expr` stands at, entered. An instance whose
// declaration is clocked otherwise than the assertion is refused rather than
// read under the wrong clock.
auto EnterNestedInstance(
    UnitLowerer& owner, const slang::ast::AssertionExpr& expr,
    const slang::ast::AssertionInstanceExpression& instance,
    const WalkFrame& frame, source::Span span)
    -> diag::Result<EnteredInstance> {
  if (const std::optional<ClockingEvent> declared =
          DeclaredClockOf(owner, expr, frame)) {
    auto another = BeginsAnotherClock(*declared, frame, span);
    if (!another) return std::unexpected(std::move(another.error()));
    if (*another) {
      return RefuseAssertionForm(
          frame.InternSpan(span),
          "a sequence or property clocked by a clocking block other than "
          "the assertion's clock");
    }
  }
  return EnteredInstance{
      .body = &instance.body,
      .frame = frame.WithExpansionInstance(instance, frame.assertion_clock)};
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

// LRM 16.5.1: an expression an assertion reads is evaluated over the sampled
// value of each variable it names, so what it reads is armed where the
// assertion is read, as a sampled value function arms what its operand reads.
auto LowerSampledExpr(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::Expression& expr, source::Span span)
    -> diag::Result<hir::Expr> {
  auto armed = ArmSampledReads(proc.Owner(), frame, expr, span);
  if (!armed) return std::unexpected(std::move(armed.error()));
  return proc.LowerExpr(expr, frame);
}

// The local variables an instance declares (LRM 16.10), declared for the body
// it is entered into: what sets them where a thread enters the instance, and
// what each `inout` or `output` formal hands back to the actual written for it
// at the end of each match.
struct InstanceLocals {
  std::vector<hir::ProceduralVarId> locals;
  std::vector<hir::LocalArgument> arguments;
  std::vector<hir::ExprId> initializers;
  std::vector<hir::ExprId> outputs;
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

// The actual `caller` reads for each formal of `formals` that is a local
// variable and an input, as of where the instance it is written for starts
// (LRM 16.10), with the variable `local_of` gives that formal.
auto LowerLocalArguments(
    ProcessLowerer& proc, const WalkFrame& caller,
    std::span<const std::tuple<
        const slang::ast::AssertionPortSymbol*,
        slang::ast::AssertionInstanceExpression::ActualArg>>
        formals,
    const auto& local_of, source::Span span)
    -> diag::Result<std::vector<hir::LocalArgument>> {
  const source::SpanId at = caller.InternSpan(span);
  std::vector<hir::LocalArgument> arguments;
  for (const auto& [formal, bound] : formals) {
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
    const hir::ProceduralVarId local = local_of(*formal);
    auto value = LowerSampledExpr(proc, caller, **actual, span);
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

// The local variables `instance` declares, for the body `entered` lowers. A
// formal that is a local variable is set from the actual `caller` reads, as of
// the instance's start, before any declaration assignment runs (LRM 16.10).
auto DeclareInstanceLocals(
    ProcessLowerer& proc, const WalkFrame& caller, const WalkFrame& entered,
    const slang::ast::AssertionInstanceExpression& instance, source::Span span)
    -> diag::Result<InstanceLocals> {
  const source::SpanId at = caller.InternSpan(span);
  InstanceLocals declared;
  std::map<const slang::ast::AssertionPortSymbol*, hir::ProceduralVarId>
      formals;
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
      auto value = LowerSampledExpr(proc, entered, *init, span);
      if (!value) return std::unexpected(std::move(value.error()));
      declared.initializers.push_back(AddAssignment(
          entered, reference, entered.Exprs().Add(*std::move(value)), at));
      continue;
    }
    formals.emplace(var->formalPort, local);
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
  auto arguments = LowerLocalArguments(
      proc, caller, instance.arguments,
      [&](const slang::ast::AssertionPortSymbol& formal) {
        const auto found = formals.find(&formal);
        if (found == formals.end()) {
          throw InternalError(
              "DeclareInstanceLocals: the front end declares a local variable "
              "for every formal that is one (LRM 16.10)");
        }
        return found->second;
      },
      span);
  if (!arguments) return std::unexpected(std::move(arguments.error()));
  declared.arguments = *std::move(arguments);
  return declared;
}

// An instance of a named sequence entering `body`, its declaration
// instantiated, with the local variables `declared` there.
auto InstantiateSequence(
    const WalkFrame& frame, InstanceLocals declared, hir::SequenceExprId body,
    source::Span span) -> hir::SequenceExpr {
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
              .arguments = std::move(declared.arguments),
              .outputs = std::move(declared.outputs)},
      .span = frame.InternSpan(span)};
}

// The items attached to a sequence's match (LRM 16.10, 16.11), each read as
// of the match.
auto LowerMatchItems(
    ProcessLowerer& proc, const WalkFrame& frame,
    std::span<const slang::ast::Expression* const> written, source::Span span)
    -> diag::Result<std::vector<hir::MatchItem>> {
  std::vector<hir::MatchItem> items;
  items.reserve(written.size());
  for (const slang::ast::Expression* item : written) {
    auto lowered = LowerSampledExpr(proc, frame, *item, span);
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
  auto condition_or = LowerSampledExpr(
      proc, frame, binary.left.as<slang::ast::SimpleAssertionExpr>().expr,
      span);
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
  auto condition_or = LowerSampledExpr(proc, frame, simple.expr, span);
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
  switch (expr.kind) {
    case slang::ast::AssertionExprKind::Simple: {
      const auto& simple = expr.as<slang::ast::SimpleAssertionExpr>();
      const slang::ast::AssertionInstanceExpression* instance =
          InstanceOf(expr);
      if (instance == nullptr) {
        return LowerBooleanSequence(proc, frame, simple, span);
      }
      auto entered_or =
          EnterNestedInstance(proc.Owner(), expr, *instance, frame, span);
      if (!entered_or) return std::unexpected(std::move(entered_or.error()));
      auto locals_or = DeclareInstanceLocals(
          proc, frame, entered_or->frame, *instance, span);
      if (!locals_or) return std::unexpected(std::move(locals_or.error()));
      auto body_or =
          LowerSequenceExpr(proc, entered_or->frame, *entered_or->body, span);
      if (!body_or) return std::unexpected(std::move(body_or.error()));
      return ApplyRepetition(
          frame,
          InstantiateSequence(
              frame, *std::move(locals_or),
              AddSequence(entered_or->frame, *std::move(body_or)), span),
          simple.repetition, span);
    }
    case slang::ast::AssertionExprKind::SequenceConcat:
      return LowerSequenceConcat(
          proc, frame, expr.as<slang::ast::SequenceConcatExpr>(), span);
    case slang::ast::AssertionExprKind::SequenceWithMatch: {
      const auto& with = expr.as<slang::ast::SequenceWithMatchExpr>();
      auto inner_or = LowerSequenceExpr(proc, frame, with.expr, span);
      if (!inner_or) return std::unexpected(std::move(inner_or.error()));
      auto items_or = LowerMatchItems(proc, frame, with.matchItems, span);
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
      auto items_or = LowerMatchItems(proc, frame, first.matchItems, span);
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
      // LRM 16.13.
      auto another =
          BeginsAnotherClock(ClockingEvent{&clocking.clocking}, frame, span);
      if (!another) return std::unexpected(std::move(another.error()));
      if (*another) {
        return RefuseAssertionForm(
            frame.InternSpan(span),
            "a sequence carrying a clocking event of its own");
      }
      return LowerSequenceExpr(proc, frame, clocking.expr, span);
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
  auto consequent_or =
      AddPropertyOperand(proc, frame, binary.right, strength, span);
  if (!consequent_or) return std::unexpected(std::move(consequent_or.error()));
  return AntecedentAndConsequent{
      .antecedent = AddSequence(frame, *std::move(antecedent_or)),
      .consequent = *consequent_or};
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
      LowerSampledExpr(proc, frame, conditional.condition, span);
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
  auto subject_or = LowerSampledExpr(proc, frame, case_property.expr, span);
  if (!subject_or) return std::unexpected(std::move(subject_or.error()));
  std::vector<hir::PropertyCaseItem> items;
  items.reserve(case_property.items.size());
  for (const auto& group : case_property.items) {
    hir::PropertyCaseItem item{.labels = {}, .property = {}};
    item.labels.reserve(group.expressions.size());
    for (const slang::ast::Expression* label : group.expressions) {
      auto label_or = LowerSampledExpr(proc, frame, *label, span);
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
  auto condition_or = LowerSampledExpr(proc, frame, abort.condition, span);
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

// A recursive instance (LRM 16.12.17), which the front end leaves unexpanded
// where it repeats a recursive expansion enclosing it on every actual
// substituted into the body, binding that instance's arguments where it
// stands. It enters the instantiation of the nearest such enclosing
// expansion, since that instantiation is the one it stands for, with each
// formal that is a local variable set to the actual written here (LRM 16.10).
auto LowerRecursiveInstance(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionInstanceExpression& recursive, source::Span span)
    -> diag::Result<hir::PropertyExpr> {
  const auto enclosing = frame.expansion_stack | std::views::reverse;
  const auto repeated =
      std::ranges::find_if(enclosing, [&](const ExpansionInstance& expansion) {
        return SameSubstitutedActuals(*expansion.instance, recursive);
      });
  if (repeated == enclosing.end()) {
    throw InternalError(
        "LowerRecursiveInstance: a recursive instance stood outside every "
        "expansion it repeats");
  }
  const slang::ast::AssertionInstanceExpression& target = *repeated->instance;
  auto arguments = LowerLocalArguments(
      proc, frame, recursive.arguments,
      [&](const slang::ast::AssertionPortSymbol& formal) {
        const auto declared = std::ranges::find_if(
            target.localVars,
            [&](const slang::ast::LocalAssertionVarSymbol* var) {
              return var->formalPort == &formal;
            });
        const std::optional<hir::ProceduralVarId> local =
            declared == target.localVars.end()
                ? std::nullopt
                : proc.LookupProceduralVar(**declared);
        if (!local.has_value()) {
          throw InternalError(
              "LowerRecursiveInstance: the expansion a recursive instance "
              "repeats declares a local variable for each formal that is one");
        }
        return *local;
      },
      span);
  if (!arguments) return std::unexpected(std::move(arguments.error()));
  return PropertyAt(
      frame,
      hir::PropertyInstance{
          .instantiation = proc.PropertyInstantiationOf(target),
          .arguments = *std::move(arguments)},
      span);
}

// An instance of a named property entering `body`, its declaration
// instantiated as `entered`, with the local variables `declared` there.
auto InstantiateProperty(
    const WalkFrame& frame, hir::PropertyInstantiationId entered,
    InstanceLocals declared, hir::PropertyExpr body, source::Span span)
    -> hir::PropertyExpr {
  if (!declared.outputs.empty()) {
    throw InternalError(
        "InstantiateProperty: a property's formal that is a local variable is "
        "an input (LRM A.2.10)");
  }
  frame.current_procedural_body->property_instantiations.Define(
      entered, hir::PropertyInstantiation{
                   .locals = std::move(declared.locals),
                   .initializers = std::move(declared.initializers),
                   .body = AddProperty(frame, std::move(body))});
  return PropertyAt(
      frame,
      hir::PropertyInstance{
          .instantiation = entered, .arguments = std::move(declared.arguments)},
      span);
}

auto LowerPropertyInstance(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionExpr& expr,
    const slang::ast::AssertionInstanceExpression& instance,
    hir::Strength strength, source::Span span)
    -> diag::Result<hir::PropertyExpr> {
  auto entered_or =
      EnterNestedInstance(proc.Owner(), expr, instance, frame, span);
  if (!entered_or) return std::unexpected(std::move(entered_or.error()));
  auto locals_or =
      DeclareInstanceLocals(proc, frame, entered_or->frame, instance, span);
  if (!locals_or) return std::unexpected(std::move(locals_or.error()));
  const hir::PropertyInstantiationId entered =
      proc.DeclarePropertyInstantiation(
          *frame.current_procedural_body, instance);
  auto body_or = LowerPropertyExpr(
      proc, entered_or->frame, *entered_or->body, strength, span);
  if (!body_or) return std::unexpected(std::move(body_or.error()));
  return InstantiateProperty(
      frame, entered, *std::move(locals_or), *std::move(body_or), span);
}

auto LowerPropertyExpr(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::AssertionExpr& expr, hir::Strength strength,
    source::Span enclosing) -> diag::Result<hir::PropertyExpr> {
  const source::Span span = NodeSpan(expr, enclosing);
  if (const slang::ast::AssertionInstanceExpression* instance =
          InstanceOf(expr)) {
    if (instance->isRecursiveProperty) {
      return LowerRecursiveInstance(proc, frame, *instance, span);
    }
    if (PropertyInstanceBodyOf(expr) != nullptr) {
      return LowerPropertyInstance(
          proc, frame, expr, *instance, strength, span);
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
        // Between two sequences these are the sequence operators (LRM 16.9.5,
        // 16.9.7). Read as properties, each operand would be a sequential
        // property, which may not admit an empty match (LRM 16.12.2); wherever
        // that reading is legal the two mean the same.
        case slang::ast::BinaryAssertionOperator::And:
          if (expr.isSequence()) break;
          return LowerConnective(
              proc, frame, binary, hir::PropertyConnective::kAnd, strength,
              span);
        case slang::ast::BinaryAssertionOperator::Or:
          if (expr.isSequence()) break;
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
      // LRM 16.13.
      auto another =
          BeginsAnotherClock(ClockingEvent{&clocking.clocking}, frame, span);
      if (!another) return std::unexpected(std::move(another.error()));
      if (*another) {
        return RefuseAssertionForm(
            frame.InternSpan(span),
            "a property carrying more than one clocking event");
      }
      return LowerPropertyExpr(proc, frame, clocking.expr, strength, span);
    }
    case slang::ast::AssertionExprKind::DisableIff:
      return RefuseAssertionForm(
          frame.InternSpan(span),
          "a 'disable iff' clause anywhere but on the property itself");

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

// LRM 16.12 property_spec, unwrapped from the outside in: the clocking event,
// then the disable condition, then the property, with what the source left
// unwritten resolved. A named sequence or property instance is unwrapped
// alongside them, because the clocking event it declares -- in its body, or by
// being declared in a clocking block (LRM 16.16 b) -- leads the assertion, and
// is read where it is written. Each is then instantiated as what it names.
struct UnwrappedInstance {
  const slang::ast::AssertionInstanceExpression* instance;
  // Where its actuals are read, and where its body is.
  WalkFrame caller;
  WalkFrame entered;
};

struct PropertySpecParts {
  // A statement left with no clock is refused before its parts exist. One the
  // source wrote is resolved where the instances it may name are recorded.
  ClockingEvent clock;
  const slang::ast::Expression* disable_condition;
  const slang::ast::AssertionExpr* body;
  // The frame the clock, the disable condition, the body and the action blocks
  // are lowered in, which records the instances unwrapped on the way to the
  // body, each where it stood.
  WalkFrame body_frame;
  // Each instance unwrapped, outermost first, whose instantiation the body is
  // within.
  std::vector<UnwrappedInstance> unwrapped;
};

// The leading clock starts as the clock in force where the statement stands,
// and each clocking event met replaces it (LRM 16.13.3). `inherited_disable` is
// the condition the statement takes where its property states none. A statement
// left with no clock has no ticks to be evaluated at, and is refused.
auto SplitPropertySpec(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionExpr& spec,
    const slang::ast::Expression* inherited_disable, source::Span span)
    -> diag::Result<PropertySpecParts> {
  std::optional<ClockingEvent> clock = ClockInForce(proc, frame);
  const slang::ast::Expression* written_disable = nullptr;
  WalkFrame body_frame = frame;
  std::vector<UnwrappedInstance> unwrapped;
  const slang::ast::AssertionExpr* cursor = &spec;
  while (true) {
    if (cursor->kind == slang::ast::AssertionExprKind::Clocking) {
      const auto& clocking = cursor->as<slang::ast::ClockingAssertionExpr>();
      clock = ClockingEvent{&clocking.clocking};
      cursor = &clocking.expr;
      continue;
    }
    if (cursor->kind == slang::ast::AssertionExprKind::DisableIff &&
        written_disable == nullptr) {
      const auto& disable = cursor->as<slang::ast::DisableIffAssertionExpr>();
      written_disable = &disable.condition;
      cursor = &disable.expr;
      continue;
    }
    if (const auto* body = InstanceBodyOf(*cursor); body != nullptr) {
      const slang::ast::AssertionInstanceExpression& instance =
          *InstanceOf(*cursor);
      WalkFrame caller = body_frame;
      body_frame = body_frame.WithExpansionInstance(instance, clock);
      unwrapped.push_back(
          UnwrappedInstance{
              .instance = &instance,
              .caller = std::move(caller),
              .entered = body_frame});
      if (std::optional<ClockingEvent> declared =
              DeclaredClockOf(proc.Owner(), *cursor, body_frame)) {
        clock = *std::move(declared);
      }
      cursor = body;
      continue;
    }
    break;
  }
  if (!clock.has_value()) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedStatementForm,
        "this concurrent assertion names no clocking event and none is settled "
        "where it is written, so there are no ticks for it to be evaluated at");
  }
  const slang::ast::Expression* disable =
      written_disable != nullptr
          ? ResolveWrittenDisable(*frame.reader_scope, *written_disable)
          : inherited_disable;
  return PropertySpecParts{
      .clock = *std::move(clock),
      .disable_condition = disable,
      .body = cursor,
      .body_frame = std::move(body_frame),
      .unwrapped = std::move(unwrapped)};
}

// The property `body` states inside the sequence instances unwrapped on the
// way to it, whose local variables `sequences` holds outermost first. Where
// there are any, `body` is the sequence they enter, which stands as a property
// at `strength` (LRM 16.12.2).
auto LowerUnwrappedBody(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::AssertionExpr& body, std::span<InstanceLocals> sequences,
    hir::Strength strength, source::Span span)
    -> diag::Result<hir::PropertyExpr> {
  if (sequences.empty()) {
    return LowerPropertyExpr(proc, frame, body, strength, span);
  }
  auto sequence_or = LowerSequenceExpr(proc, frame, body, span);
  if (!sequence_or) return std::unexpected(std::move(sequence_or.error()));
  hir::SequenceExpr sequence = *std::move(sequence_or);
  for (InstanceLocals& locals : sequences | std::views::reverse) {
    sequence = InstantiateSequence(
        frame, std::move(locals), AddSequence(frame, std::move(sequence)),
        span);
  }
  return PropertyAt(
      frame,
      hir::PropertySequence{
          .sequence = AddSequence(frame, std::move(sequence)),
          .strength = strength},
      span);
}

// The disable condition is read outside the assertion's clock: a sampled
// value function there counts ticks of a clock it writes, which the front end
// requires (LRM 16.9.3).
auto LowerPropertySpec(
    ProcessLowerer& proc, const PropertySpecParts& parts,
    hir::Strength strength, source::Span span)
    -> diag::Result<hir::PropertySpec> {
  const WalkFrame& frame = parts.body_frame;
  auto event_or = LowerEventControl(proc, frame, parts.clock, span);
  if (!event_or) return std::unexpected(std::move(event_or.error()));

  // LRM 16.12 tests the disable condition across the whole interval from the
  // start of an attempt to its end, not at that interval's ticks, so what it
  // reads is carried here the way every other construct sensitive to a value
  // carries it. A condition that rises and falls between two ticks is visible
  // no other way.
  std::optional<hir::DisableCondition> disable;
  if (parts.disable_condition != nullptr) {
    auto cond_or = proc.LowerExpr(*parts.disable_condition, frame);
    if (!cond_or) return std::unexpected(std::move(cond_or.error()));
    const hir::ExprId condition = frame.Exprs().Add(*std::move(cond_or));
    auto sensitivity_or = CellsOfWaitedExpression(
        proc, frame, *parts.disable_condition, condition,
        support::EventEdge::kAnyChange);
    if (!sensitivity_or) {
      return std::unexpected(std::move(sensitivity_or.error()));
    }
    disable = hir::DisableCondition{
        .condition = condition, .sensitivity = *std::move(sensitivity_or)};
  }

  // The local variables each unwrapped instance declares are named in the body
  // and in the actuals of the instances within it, and what a property instance
  // enters is named by a recursive instance in the body, so all are declared
  // before the body is lowered, and the body is entered by each instance,
  // innermost nearest.
  std::vector<InstanceLocals> declared;
  std::vector<hir::PropertyInstantiationId> instantiations;
  for (const UnwrappedInstance& unwrapped : parts.unwrapped) {
    auto locals_or = DeclareInstanceLocals(
        proc, unwrapped.caller.WithAssertionClock(parts.clock),
        unwrapped.entered.WithAssertionClock(parts.clock), *unwrapped.instance,
        span);
    if (!locals_or) return std::unexpected(std::move(locals_or.error()));
    declared.push_back(*std::move(locals_or));
    if (NamesProperty(*unwrapped.instance)) {
      instantiations.push_back(proc.DeclarePropertyInstantiation(
          *frame.current_procedural_body, *unwrapped.instance));
    }
  }
  // A sequence holds no property instance (LRM 16.8), so every instance
  // unwrapped from the first sequence instance on is of a sequence.
  auto body_or = LowerUnwrappedBody(
      proc, frame.WithAssertionClock(parts.clock), *parts.body,
      std::span(declared).subspan(instantiations.size()), strength, span);
  if (!body_or) return std::unexpected(std::move(body_or.error()));
  hir::PropertyExpr body = *std::move(body_or);
  for (auto&& [entered, locals] :
       std::views::zip(instantiations, declared) | std::views::reverse) {
    body = InstantiateProperty(
        frame, entered, std::move(locals), std::move(body), span);
  }

  return hir::PropertySpec{
      .clock = *std::move(event_or),
      .disable = std::move(disable),
      .body = AddProperty(frame, std::move(body))};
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
  auto parts_or =
      SplitPropertySpec(proc, frame, as.propertySpec, nullptr, span);
  if (!parts_or) return std::unexpected(std::move(parts_or.error()));
  auto spec_or =
      LowerPropertySpec(proc, *parts_or, hir::Strength::kStrong, span);
  if (!spec_or) return std::unexpected(std::move(spec_or.error()));

  // A sampled value function in an action block counts ticks of the
  // assertion's leading clock (LRM 16.9.3).
  const WalkFrame clocked =
      parts_or->body_frame.WithAssertionClock(parts_or->clock);
  hir::ProceduralBody& body = *frame.current_procedural_body;
  auto pass_or = LowerActionArm(proc, clocked, body, as.ifTrue);
  if (!pass_or) return std::unexpected(std::move(pass_or.error()));

  auto fail_or = LowerActionArm(proc, clocked, body, as.ifFalse);
  if (!fail_or) return std::unexpected(std::move(fail_or.error()));

  return hir::Stmt{
      .label = std::nullopt,
      .data =
          hir::ExpectStmt{
              .spec = *std::move(spec_or),
              .pass_stmt = *pass_or,
              .fail_stmt = *fail_or,
              .control = DeclareControlledAssertion(
                  frame, support::AssertionType::kExpect, std::nullopt, span)},
      .span = frame.InternSpan(span)};
}

}  // namespace

auto DeclareControlledAssertion(
    const WalkFrame& frame, support::AssertionType type,
    std::optional<support::AssertionDirectiveType> directive, source::Span span)
    -> hir::ControlledAssertionId {
  const hir::ControlledAssertionId id =
      frame.current_procedural_body->controlled_assertions.Add(
          hir::ControlledAssertionDecl{
              .type = type,
              .directive = directive,
              .span = frame.InternSpan(span)});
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
    // LRM 16.17: the process waits at an expect for its answer, so no policy
    // value removes it.
    case slang::ast::AssertionKind::Expect:
      return true;
    case slang::ast::AssertionKind::Assert:
    case slang::ast::AssertionKind::Assume:
    case slang::ast::AssertionKind::CoverProperty:
    case slang::ast::AssertionKind::CoverSequence:
      break;
  }
  return !support::ElidesAssertions(policy);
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

namespace {

// The outermost blocks a statement opens: one the front end made a scope of,
// and below a block it made none of, the ones inside. What a block holds is
// left out with it, so nothing below one is listed.
class OpenedBlocks : public slang::ast::ASTVisitor<
                         OpenedBlocks, slang::ast::VisitFlags::Statements> {
 public:
  explicit OpenedBlocks(
      std::unordered_set<const slang::ast::StatementBlockSymbol*>& blocks)
      : blocks_(&blocks) {
  }

  void handle(const slang::ast::BlockStatement& block) {
    if (block.blockSymbol != nullptr) {
      blocks_->insert(block.blockSymbol);
      return;
    }
    visitDefault(block);
  }

 private:
  std::unordered_set<const slang::ast::StatementBlockSymbol*>* blocks_;
};

// The blocks each statement of a body the build leaves out opens.
class StatementsLeftOut
    : public slang::ast::ASTVisitor<
          StatementsLeftOut, slang::ast::VisitFlags::Statements> {
 public:
  explicit StatementsLeftOut(support::AssertionPolicy policy)
      : policy_(policy) {
  }

  // An assertion simulation does not evaluate (LRM 16.14.4) or the policy
  // elides (LRM 16), as its own statement's lowering leaves it out. A checker
  // it drops (LRM 17) opens no block of the body: what the checker declares is
  // its instance's (LRM 17.3).
  void handle(const slang::ast::ConcurrentAssertionStatement& stmt) {
    Visit(stmt, !EvaluatedInSimulation(stmt, policy_));
  }
  void handle(const slang::ast::ImmediateAssertionStatement& stmt) {
    Visit(stmt, support::ElidesAssertions(policy_));
  }

  auto
  Take() && -> std::unordered_set<const slang::ast::StatementBlockSymbol*> {
    return std::move(blocks_);
  }

 private:
  template <typename S>
  void Visit(const S& stmt, bool left_out) {
    if (!left_out) {
      visitDefault(stmt);
      return;
    }
    OpenedBlocks opened(blocks_);
    stmt.visitStmts(opened);
  }

  support::AssertionPolicy policy_;
  std::unordered_set<const slang::ast::StatementBlockSymbol*> blocks_;
};

}  // namespace

auto BlocksLeftOut(
    const slang::ast::Statement& body, support::AssertionPolicy policy)
    -> std::unordered_set<const slang::ast::StatementBlockSymbol*> {
  StatementsLeftOut left_out(policy);
  body.visit(left_out);
  return std::move(left_out).Take();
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
        frame, ImmediateTypeOf(timing), directive, span);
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
          .label = std::nullopt,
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
  auto parts_or = SplitPropertySpec(
      proc, frame, as.propertySpec,
      DefaultDisableCondition(*frame.reader_scope), span);
  if (!parts_or) return std::unexpected(std::move(parts_or.error()));
  auto spec_or = LowerPropertySpec(proc, *parts_or, strength, span);
  if (!spec_or) return std::unexpected(std::move(spec_or.error()));

  // A sampled value function in an action block counts ticks of the
  // assertion's leading clock (LRM 16.9.3).
  const WalkFrame clocked =
      parts_or->body_frame.WithAssertionClock(parts_or->clock);
  hir::ProceduralBody& body = *frame.current_procedural_body;
  auto pass_or = LowerActionArm(proc, clocked, body, as.ifTrue);
  if (!pass_or) return std::unexpected(std::move(pass_or.error()));
  const std::optional<hir::ActionStatement> pass_stmt = *pass_or;

  auto fail_or = LowerActionArm(proc, clocked, body, as.ifFalse);
  if (!fail_or) return std::unexpected(std::move(fail_or.error()));
  const std::optional<hir::ActionStatement> fail_stmt = *fail_or;

  const auto control = [&](support::AssertionDirectiveType directive) {
    return DeclareControlledAssertion(
        frame, support::AssertionType::kConcurrent, directive, span);
  };
  const auto assert_form = [&](hir::AssertionDirective directive,
                               support::AssertionDirectiveType selected_by)
      -> hir::ConcurrentAssertion {
    return hir::ConcurrentAssertStmt{
        .directive = directive,
        .spec = *std::move(spec_or),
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
          .spec = *std::move(spec_or),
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
            .label = std::nullopt,
            .data = hir::StmtData{std::move(form)},
            .span = frame.InternSpan(span)};
      },
      *std::move(assertion_or));
}

}  // namespace lyra::lowering::ast_to_hir
