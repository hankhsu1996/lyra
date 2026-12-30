#include "lyra/lowering/ast_to_hir/expression/calls.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/ASTVisitor.h>
#include <slang/ast/Compilation.h>
#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/SystemSubroutine.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/expressions/SelectExpressions.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/numeric/SVInt.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/array_iterator_method.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/constraint_id.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/randomization_hook.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_hops.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/lowering/ast_to_hir/constraint_block.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_access.hpp"
#include "lyra/lowering/ast_to_hir/expression/assertion_control_target.hpp"
#include "lyra/lowering/ast_to_hir/expression/dynamic_cast.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/expression/query.hpp"
#include "lyra/lowering/ast_to_hir/expression/references.hpp"
#include "lyra/lowering/ast_to_hir/expression/selects.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/expression/timescale.hpp"
#include "lyra/lowering/ast_to_hir/expression/virtual_interface.hpp"
#include "lyra/lowering/ast_to_hir/inferred_clocking.hpp"
#include "lyra/lowering/ast_to_hir/statement/timing.hpp"
#include "lyra/lowering/ast_to_hir/std_classes.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// What a call wrote at each position: the value it passed, nothing where it
// elided one or wrote a clocking event, and the positions where it left a
// formal to the callee's default (LRM 13.5.3). The callee's declaration settles
// the type of a default, so it is built only once the callee is known.
struct WrittenActuals {
  std::vector<std::optional<hir::ExprId>> values;
  std::vector<std::size_t> omitted;

  // The arguments of a call made through `interface`.
  auto Through(
      const hir::CalleeInterface& interface, WalkFrame frame,
      source::Span span) && -> std::vector<std::optional<hir::ExprId>> {
    for (const std::size_t position : omitted) {
      if (position >= interface.params.size()) {
        throw InternalError(
            "AST->HIR call: a call omits a formal its callee does not state");
      }
      values[position] = frame.Exprs().Add(
          hir::Expr{
              .type = interface.params[position].type,
              .data = hir::CalleeDefaultExpr{},
              .span = frame.InternSpan(span)});
    }
    return std::move(values);
  }

  // The arguments of a call of `callee`, each omitted one of the type its
  // default is evaluated at: an open array's formal has none to give it
  // (LRM 35.6.1.1).
  auto Omitting(
      const slang::ast::SubroutineSymbol& callee, UnitLowerer& unit_lowerer,
      WalkFrame frame,
      source::Span
          span) && -> diag::Result<std::vector<std::optional<hir::ExprId>>> {
    for (const std::size_t position : omitted) {
      auto type = unit_lowerer.InternDefaultType(
          *callee.getArguments()[position], span);
      if (!type) return std::unexpected(std::move(type.error()));
      values[position] = frame.Exprs().Add(
          hir::Expr{
              .type = *type,
              .data = hir::CalleeDefaultExpr{},
              .span = frame.InternSpan(span)});
    }
    return std::move(values);
  }

  // The arguments of a call of a callee that evaluates no default of its own,
  // where the front end stood every default the call omitted as an argument.
  auto WithNoDefault() && -> std::vector<std::optional<hir::ExprId>> {
    if (!omitted.empty()) {
      throw InternalError(
          "AST->HIR call: a callee evaluating no default of its own was left "
          "one to evaluate");
    }
    return std::move(values);
  }
};

// What a call of the method `target` passes and awaits, as the class declaring
// it declared the method, whichever unit that is.
auto MethodInterfaceOf(
    UnitLowerer& unit_lowerer, const hir::ClassMethodTarget& target)
    -> const hir::CalleeInterface& {
  return unit_lowerer.DeclarationOf(target.owner)
      .methods.Get(target.method)
      .prototype.interface;
}

// The same of a static method a body at `frame` names, one the specialization
// it runs as settles by what the class of the body states of it.
auto InterfaceOf(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::StaticMethodRef& named) -> const hir::CalleeInterface& {
  return *std::visit(
      Overloaded{
          [&](const hir::StaticMethodCallRef& method) {
            return &MethodInterfaceOf(unit_lowerer, method.callee);
          },
          [&](const hir::ResolvedMethodCallRef& method) {
            return &frame.resolved_by_specialization->relied_on.methods
                        .Get(method.method)
                        .prototype.interface;
          }},
      named);
}

// The method evaluating each default of `method`, of the class `declaring`, at
// the positions `omitted`, where that class is an interface class (LRM 8.26.8);
// none for any other class, whose defaults the object the call is made on
// reaches.
auto InterfaceDefaultsOf(
    UnitLowerer& unit_lowerer, const slang::ast::ClassType& declaring,
    const hir::ClassMethodTarget& method, std::span<const std::size_t> omitted,
    const WalkFrame& frame, source::Span span)
    -> diag::Result<std::vector<std::optional<hir::StaticMethodRef>>> {
  std::vector<std::optional<hir::StaticMethodRef>> evaluators;
  if (!declaring.isInterface || omitted.empty()) return evaluators;
  const std::vector<std::optional<hir::MethodId>> defaults =
      unit_lowerer.DeclarationOf(method.owner)
          .methods.Get(method.method)
          .defaults;
  evaluators.resize(defaults.size());
  for (const std::size_t position : omitted) {
    const std::optional<hir::MethodId>& evaluator = defaults.at(position);
    if (!evaluator.has_value()) {
      throw InternalError(
          "InterfaceDefaultsOf: a call omits a formal with no default -- "
          "please report this as a bug");
    }
    auto named =
        unit_lowerer.StaticMethodOf(declaring, *evaluator, frame, span);
    if (!named) return std::unexpected(std::move(named.error()));
    evaluators[position] = *std::move(named);
  }
  return evaluators;
}

// The class whose body is being lowered, which `this` is a handle of (LRM
// 8.11).
auto RunningClass(const WalkFrame& frame) -> const slang::ast::ClassType& {
  const auto* cls =
      frame.ProceduralScopeOwner().asSymbol().as_if<slang::ast::ClassType>();
  if (cls == nullptr) {
    throw InternalError(
        "AST->HIR: a call naming no object stands outside a class's body");
  }
  return *cls;
}

// The object a call is made on: the one `handle` names, and `this` where the
// call named none (LRM 8.6, 8.11).
auto ObjectOfCall(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::Expression* handle, source::Span span)
    -> diag::Result<hir::ExprId> {
  if (handle != nullptr) {
    auto lowered = lowerer.LowerExpr(*handle, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return frame.Exprs().Add(*std::move(lowered));
  }
  auto type = lowerer.Owner().InternType(RunningClass(frame), span);
  if (!type) return std::unexpected(std::move(type.error()));
  return frame.Exprs().Add(
      hir::MakeRefExpr(hir::ThisHandle{}, *type, frame.InternSpan(span)));
}

// The object an instance-method call runs on. A covergroup a class embeds calls
// the embedding object's methods as if it were that object (LRM 19.4).
auto ObjectOfMethodCall(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::CallExpression& call) -> diag::Result<hir::ExprId> {
  const auto span = frontend::SpanOf(call.sourceRange);
  const auto* this_class = call.thisClass();
  const auto* const* method =
      std::get_if<const slang::ast::SubroutineSymbol*>(&call.subroutine);
  if ((this_class == nullptr || NamesCurrentInstance(*this_class)) &&
      method != nullptr && ReachedThroughEmbedding(frame, **method)) {
    return EmbeddingObject(frame, span);
  }
  return ObjectOfCall(lowerer, frame, this_class, span);
}

// A call of a static method (LRM 8.10) as the source wrote it: where it is
// written through an object, that object is still an operand, evaluated before
// the call and its value discarded (LRM 11.3.5).
auto BuildStaticMemberCall(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::CallExpression& call, hir::Expr called)
    -> diag::Result<hir::Expr> {
  const slang::ast::Expression* base = call.thisClass();
  if (base == nullptr || NamesCurrentInstance(*base)) return called;
  auto lowered = lowerer.LowerExpr(*base, frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  const hir::ExprId base_id = frame.Exprs().Add(*std::move(lowered));
  const hir::TypeId type = called.type;
  const source::SpanId span = called.span;
  return hir::MakeStaticMemberAccessExpr(
      base_id, frame.Exprs().Add(std::move(called)), type, span);
}

// How a call made on `receiver` finds the method that runs. A name qualified by
// a superclass of the object, through `super` or `::`, reaches that class's
// member, and the call runs it (LRM 8.15, 8.23); one qualified by the object's
// own class names the member an unqualified name would, and dispatches as that
// one does (LRM 8.20), as Java's `super` and `this` forms of a call do.
auto InvocationModeOf(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::CallExpression& call, hir::ExprId receiver,
    source::Span span) -> diag::Result<hir::InvocationMode> {
  if (call.classQualifier == nullptr) return hir::InvocationMode::kVirtual;
  auto named = lowerer.Owner().InternType(*call.classQualifier, span);
  if (!named) return std::unexpected(std::move(named.error()));
  if (*named == frame.Exprs().Get(receiver).type) {
    return hir::InvocationMode::kVirtual;
  }
  // A pure virtual method has no body for such a call to run (LRM 8.21), and
  // the front end refuses the call unless a tolerant reading relaxed that,
  // which lends it no meaning either.
  if (const auto* const* method =
          std::get_if<const slang::ast::SubroutineSymbol*>(&call.subroutine);
      method != nullptr &&
      (*method)->flags.has(slang::ast::MethodFlags::Pure)) {
    return std::unexpected(
        diag::Make(
            frame.InternSpan(span),
            diag::DiagCode::kErrorInvalidFrontendSemantics,
            base::DiagMessage(
                "pure virtual method '{}' has no implementation for a call "
                "through 'super' or a superclass scope to run",
                (*method)->name))
            .WithNote(
                "call it without the qualifier to run the override the "
                "object's class gives"));
  }
  return hir::InvocationMode::kSuper;
}

// The argument the source wrote at `position`, or nothing where it wrote none.
// A sampled value function's optional arguments are positional, so one elided
// in the middle arrives as an empty argument rather than shortening the list,
// and one elided at the end shortens it -- both mean the source wrote nothing
// there.
auto WrittenArgument(
    const slang::ast::CallExpression& call, std::size_t position)
    -> const slang::ast::Expression* {
  const auto arguments = call.arguments();
  if (arguments.size() <= position ||
      arguments[position]->kind == slang::ast::ExpressionKind::EmptyArgument) {
    return nullptr;
  }
  return arguments[position];
}

// The clocking event a sampled value function counts ticks of: the one written
// at the call, or else the clock in force where it is called (LRM 16.9.3). The
// front end infers a procedure's clock without reading the action of a deferred
// assertion, so a call there may have a clock nothing has settled, and is
// refused: sampling against a guess would answer wrongly.
auto CountedClockingEvent(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::CallExpression& call, std::size_t clock_arg,
    source::Span span) -> diag::Result<ClockingEvent> {
  if (const slang::ast::Expression* written = WrittenArgument(call, clock_arg);
      written != nullptr) {
    return ResolvedClockingEvent(
        frame, written->as<slang::ast::ClockingEventExpression>().timingControl,
        span);
  }
  auto clock_or = ClockInForce(lowerer, frame, span);
  if (!clock_or) return std::unexpected(std::move(clock_or.error()));
  if (clock_or->has_value()) return **std::move(clock_or);
  return std::unexpected(
      diag::Make(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
          base::DiagMessage(
              "inferring the clocking event of '{}' here is not yet supported",
              call.getSubroutineName()))
          .WithNote(
              "write the clocking event as the function's last argument"));
}

// How far back `$past` reaches: the expression the source wrote, or the 1 the
// standard defaults it to (LRM 16.9.3).
auto LowerTicksBack(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::Expression* ticks_back, source::Span span)
    -> diag::Result<hir::Expr> {
  if (ticks_back == nullptr) {
    return hir::MakeIntLiteral(
        1, lowerer.Owner().Unit().builtins.int_type, frame.InternSpan(span));
  }
  return lowerer.LowerExpr(*ticks_back, frame);
}

// The event a sampled value function counts the ticks of, written at
// `clock_arg` or settled where the call is, gated by `gate` where `$past` was
// given one: which ticks count is part of which event it is.
auto LowerSampledClock(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::CallExpression& call, std::size_t clock_arg,
    const slang::ast::Expression* gate, source::Span span)
    -> diag::Result<hir::ClockingEvent> {
  auto clock_or = CountedClockingEvent(lowerer, frame, call, clock_arg, span);
  if (!clock_or) return std::unexpected(std::move(clock_or.error()));
  if (gate != nullptr) {
    for (ClockEntry& entry : *clock_or) {
      entry.gate = ClockGate{
          .expression = gate, .written_within = frame.expansion_stack};
    }
  }
  auto control_or = LowerEventControl(lowerer, frame, *clock_or, span);
  if (!control_or) return std::unexpected(std::move(control_or.error()));
  return hir::ClockingEvent{
      .control = *std::move(control_or),
      .id = lowerer.Owner().NumberClockingEvent(frame.Current(), *clock_or)};
}

// A sampled value function that reaches across the ticks of a clocking event
// (LRM 16.9.3), where the call is one. Absent for everything else.
//
// The call holds its operand, lowered where the call is, whose names it reads,
// and the event whose
// ticks it counts, which is evaluated at each tick by what keeps the values of
// those ticks rather than where the call stands. `$past` states its operand,
// how far back, the gate and the event; a value change function its operand
// and the event (LRM 16.9.3). So this resolves before the generic argument
// loop, for the same reason the LRM 20.6 / 20.7 queries do.
auto LowerSampledHistoryExpr(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::CallExpression& call, source::Span span)
    -> diag::Result<std::optional<hir::Expr>> {
  if (!call.isSystemCall()) {
    return std::optional<hir::Expr>{std::nullopt};
  }
  const auto* desc = support::FindSystemSubroutine(call.getSubroutineName());
  if (desc == nullptr) {
    return std::optional<hir::Expr>{std::nullopt};
  }
  const bool past =
      std::holds_alternative<support::PastValueSystemSubroutineInfo>(
          desc->semantic);
  const auto* change =
      std::get_if<support::ValueChangeSystemSubroutineInfo>(&desc->semantic);
  if (!past && change == nullptr) {
    return std::optional<hir::Expr>{std::nullopt};
  }

  const slang::ast::Expression& written = *call.arguments()[0];
  if (change != nullptr && support::ReadsLeastSignificantBit(change->reading) &&
      !written.type->isIntegral()) {
    return diag::Fail(
        frame.InternSpan(frontend::SpanOf(written.sourceRange)),
        diag::DiagCode::kErrorEdgeOfAValueWithoutBits,
        "'{}' reports a change of the least significant bit, which a value of "
        "type '{}' does not have",
        support::ValueChangeReadingName(change->reading),
        written.type->toString());
  }

  auto operand_or = lowerer.LowerExpr(written, frame.ReadingSampledValues());
  if (!operand_or) return std::unexpected(std::move(operand_or.error()));
  const hir::ExprId operand = frame.Exprs().Add(*std::move(operand_or));

  if (change != nullptr) {
    auto clock_or = LowerSampledClock(lowerer, frame, call, 1, nullptr, span);
    if (!clock_or) return std::unexpected(std::move(clock_or.error()));
    return std::optional<hir::Expr>{hir::Expr{
        .type = lowerer.Owner().Unit().builtins.scalar_bit,
        .data =
            hir::CallExpr{
                .callee =
                    hir::ValueChangeRef{
                        .clock = *std::move(clock_or),
                        .reading = change->reading},
                .arguments = {operand},
            },
        .span = frame.InternSpan(span),
    }};
  }
  auto ticks_or =
      LowerTicksBack(lowerer, frame, WrittenArgument(call, 1), span);
  if (!ticks_or) return std::unexpected(std::move(ticks_or.error()));
  const hir::ExprId ticks = frame.Exprs().Add(*std::move(ticks_or));
  auto clock_or = LowerSampledClock(
      lowerer, frame, call, 3, WrittenArgument(call, 2), span);
  if (!clock_or) return std::unexpected(std::move(clock_or.error()));
  // The result follows the operand's type.
  return std::optional<hir::Expr>{hir::Expr{
      .type = frame.Exprs().Get(operand).type,
      .data =
          hir::CallExpr{
              .callee = hir::PastValueRef{.clock = *std::move(clock_or)},
              .arguments = {operand, ticks}},
      .span = frame.InternSpan(span),
  }};
}

// A call to a built-in runtime entry, out of the operands the source wrote with
// the object first. The value the entry acts on becomes the call's receiver
// and the rest its arguments, so no layer below has to know which operand
// position it was written in. An entry that acts on none -- a factory
// answering with the value it builds -- takes every operand as an argument,
// and so does one acting on a class object, which is handed whatever reaches
// that object as its first operand and opens it there.
auto BuiltinCall(
    support::BuiltinFn method, std::vector<std::optional<hir::ExprId>> operands)
    -> hir::CallExpr {
  const support::RuntimeEntry entry = support::RuntimeEntryOf(method);
  if (!support::ActsOnAnObject(entry.declaration) ||
      entry.acts_on_object_as.has_value()) {
    return hir::CallExpr{
        .callee =
            hir::BuiltinMethodRef{.method = method, .receiver = std::nullopt},
        .arguments = std::move(operands)};
  }
  if (operands.empty() || !operands.front().has_value()) {
    throw InternalError(
        "AST->HIR call: a built-in entry acting on an object reached lowering "
        "without one");
  }
  const hir::ExprId receiver = *operands.front();
  return hir::CallExpr{
      .callee = hir::BuiltinMethodRef{.method = method, .receiver = receiver},
      .arguments = {operands.begin() + 1, operands.end()}};
}

// The object of the scope declaring a subroutine, as a call reaches it, and the
// class that scope was published as.
struct ObjectOfScope {
  hir::UnitObjectReceiver receiver;
  hir::ScopeClassId scope_class;
};

// That object where a virtual interface holds it: the scope declaring `sym` of
// the instance `held` evaluates to, or of an interface that instance
// instantiates (LRM 25.9). The front end carries the virtual interface where a
// method call carries its handle and resolves the name in the interface
// declaring the subroutine.
auto ObjectHeld(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::Expression& held,
    const slang::ast::VirtualInterfaceType& handle_type,
    const slang::ast::SubroutineSymbol& sym, source::Span span)
    -> diag::Result<ObjectOfScope> {
  auto handle = lowerer.LowerExpr(held, frame);
  if (!handle) return std::unexpected(std::move(handle.error()));
  auto descent = DescendThroughHandle(
      lowerer.Owner(), frame, frame.Exprs().Add(*std::move(handle)),
      handle_type, *sym.getParentScope(), sym.name, span);
  if (!descent) return std::unexpected(std::move(descent.error()));
  return ObjectOfScope{
      .receiver = std::move(descent->instance),
      .scope_class = descent->place.scope_class};
}

// That object where a route from `origin`, where the call's name started,
// reaches it.
auto ObjectDeclaring(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, RouteOrigin origin,
    const slang::ast::SubroutineSymbol& sym, source::Span span)
    -> diag::Result<ObjectOfScope> {
  const slang::ast::Scope* owner = sym.getParentScope();
  if (owner == nullptr) {
    throw InternalError(
        "ObjectDeclaring: a subroutine a call names is declared by a scope -- "
        "please report this as a bug");
  }
  auto walked = unit_lowerer.RouteToScopeOrRefuse(
      frame, *owner, std::move(origin), sym.name, span);
  if (!walked) return std::unexpected(std::move(walked.error()));
  ScopeRoute route = *std::move(walked);
  const auto* on = std::get_if<InPublishedScope>(&route.place);
  if (on == nullptr || !on->within.empty()) {
    return NotReachedFromHere(frame.InternSpan(span), sym.name);
  }
  const hir::ScopeClassId scope_class = on->scope_class;
  return ObjectOfScope{
      .receiver = unit_lowerer.MakeRoutedObjectRef(
          frame.Current(), std::move(route),
          unit_lowerer.ScopeClassTypeOf(scope_class)),
      .scope_class = scope_class};
}

// Enables a subroutine of another instance or of a generate block inside one,
// or of a block of a loop of this one (LRM 25.7, 23.6, 27.4), reached from
// `origin`, where the call's name started. The
// route to that scope is the same walk a read of a declaration there takes,
// and the scope published every subroutine it declares, so the call is made on
// what the route lands on and what it passes and awaits is counted out of that
// publication.
auto LowerObjectSubroutineCall(
    UnitLowerer& unit_lowerer, WalkFrame frame, RouteOrigin origin,
    const slang::ast::SubroutineSymbol& sym, WrittenActuals actuals,
    source::Span span) -> diag::Result<hir::Expr> {
  auto on = ObjectDeclaring(unit_lowerer, frame, std::move(origin), sym, span);
  if (!on) return std::unexpected(std::move(on.error()));
  const hir::ScopeClassId scope_class = on->scope_class;
  const hir::ScopeClassSignature& published =
      unit_lowerer.Unit().scope_classes.Signature(scope_class);
  const auto callable = published.callables.IdOf(std::string{sym.name});
  if (!callable.has_value()) {
    return NotReachedFromHere(frame.InternSpan(span), sym.name);
  }
  const hir::SubroutinePrototype& prototype =
      published.callables.Get(*callable).prototype;
  return hir::Expr{
      .type = prototype.result_type,
      .data =
          hir::CallExpr{
              .callee =
                  hir::PublishedScopeMethodRef{
                      .receiver = std::move(on->receiver),
                      .scope_class = scope_class,
                      .callable = *callable,
                      .view_name = std::nullopt},
              .arguments =
                  std::move(actuals).Through(prototype.interface, frame, span)},
      .span = frame.InternSpan(span),
  };
}

// What the import `sym` states of the scope declaring it for one call: how the
// call reaches it, where the import observes it (LRM 35.5.3) or a default it
// evaluates is left to it (LRM 13.5.3), with what evaluates each default left
// to it, named as that scope names its subroutines (LRM 35.5.4). `held` is that
// scope's object where the call names it through a virtual interface, whose use
// alone needs it to hold an instance (LRM 25.9). Nothing where the call needs
// none of these.
auto ReachImportScope(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::CallExpression& call,
    const slang::ast::SubroutineSymbol& sym, std::optional<ObjectOfScope> held,
    std::span<const std::size_t> omitted, source::Span span)
    -> diag::Result<std::optional<hir::ImportDeclaringScope>> {
  const auto formals = sym.getArguments();
  const auto evaluator_name = [&](std::size_t position) {
    return ArgumentDefaultName(sym.name, formals[position]->name);
  };
  const bool observes = sym.flags.has(slang::ast::MethodFlags::DPIContext);
  if (const auto* unit = DeclaringNamespaceUnit(sym)) {
    if (!observes && omitted.empty()) return std::nullopt;
    const hir::NamespaceId owner = unit_lowerer.NamespaceOf(*unit);
    const hir::NamespaceDeclaration& declared =
        unit_lowerer.Unit().namespaces.Declaration(owner);
    hir::NamespaceDeclaringScope space{
        .owner = owner,
        .defaults = std::vector<std::optional<hir::NamespaceSubroutineId>>(
            formals.size())};
    for (const std::size_t position : omitted) {
      space.defaults[position] =
          declared.subroutines.IdOf(evaluator_name(position));
      if (!space.defaults[position].has_value()) {
        throw InternalError(
            "ReachImportScope: a namespace declaring an import with a default "
            "publishes the function evaluating it -- please report this as a "
            "bug");
      }
    }
    return hir::ImportDeclaringScope{std::move(space)};
  }
  if (!held.has_value()) {
    RouteOrigin start = unit_lowerer.StartOf(frame, sym, call.hierRef);
    const auto declaring_frame =
        NamesOwnDeclaration(start) ? unit_lowerer.LookupForeignImportScope(sym)
                                   : std::nullopt;
    const std::optional<hir::StructuralHops> hops =
        declaring_frame.has_value() ? frame.HopsTo(*declaring_frame)
                                    : std::nullopt;
    if (hops.has_value() && (hops->value == 0 || omitted.empty())) {
      hir::OwnDeclaringScope own{
          .hops = *hops,
          .defaults = std::vector<std::optional<hir::StructuralSubroutineId>>(
              formals.size())};
      for (const std::size_t position : omitted) {
        own.defaults[position] =
            unit_lowerer.EvaluatorOf(*formals[position]->getDefaultValue());
      }
      return hir::ImportDeclaringScope{std::move(own)};
    }
    if (!observes && omitted.empty()) return std::nullopt;
    auto routed =
        ObjectDeclaring(unit_lowerer, frame, std::move(start), sym, span);
    if (!routed) return std::unexpected(std::move(routed.error()));
    held = *std::move(routed);
  }
  hir::PublishedDeclaringScope published{
      .receiver = std::move(held->receiver),
      .scope_class = held->scope_class,
      .defaults =
          std::vector<std::optional<hir::PublishedCallableId>>(formals.size())};
  const hir::ScopeClassSignature& signature =
      unit_lowerer.Unit().scope_classes.Signature(published.scope_class);
  for (const std::size_t position : omitted) {
    const auto callable = signature.callables.IdOf(evaluator_name(position));
    if (!callable.has_value()) {
      throw InternalError(
          "ReachImportScope: a scope publishes the function evaluating a "
          "default of each import it declares");
    }
    published.defaults[position] = *callable;
  }
  return hir::ImportDeclaringScope{std::move(published)};
}

// A DPI-C import is a bodyless external callable whose symbol is
// program-global (LRM 35.4), so this unit reaches it through its own record
// and never across a unit boundary -- which is why a declaration in a package,
// at `$unit` scope or in another instance resolves here exactly as one written
// in this unit's own scope does. `held` is the object of the scope declaring
// it where the call names it through a virtual interface.
auto LowerForeignImportCall(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::CallExpression& call,
    const slang::ast::SubroutineSymbol& sym, std::optional<ObjectOfScope> held,
    WrittenActuals actuals, source::Span span) -> diag::Result<hir::Expr> {
  auto import_id = unit_lowerer.EnsureForeignImport(sym);
  if (!import_id) return std::unexpected(std::move(import_id.error()));
  auto scope = ReachImportScope(
      unit_lowerer, frame, call, sym, std::move(held), actuals.omitted, span);
  if (!scope) return std::unexpected(std::move(scope.error()));
  auto arguments = std::move(actuals).Omitting(sym, unit_lowerer, frame, span);
  if (!arguments) return std::unexpected(std::move(arguments.error()));
  auto result_type = unit_lowerer.InternExpressionType(call, span);
  if (!result_type) return std::unexpected(std::move(result_type.error()));
  return hir::Expr{
      .type = *result_type,
      .data =
          hir::CallExpr{
              .callee =
                  hir::ForeignImportRef{
                      .id = *import_id, .declaring_scope = *std::move(scope)},
              .arguments = *std::move(arguments)},
      .span = frame.InternSpan(span)};
}

// A subroutine of the interface instance a virtual interface holds, or of an
// interface that instance instantiates (LRM 25.9), which the call is made on:
// what it passes and awaits is counted out of what that interface published.
auto LowerHeldInterfaceCall(
    UnitLowerer& unit_lowerer, WalkFrame frame, ObjectOfScope held,
    const slang::ast::SubroutineSymbol& sym, WrittenActuals actuals,
    source::Span span) -> diag::Result<hir::Expr> {
  const hir::ScopeClassSignature& published =
      unit_lowerer.Unit().scope_classes.Signature(held.scope_class);
  const auto callable = published.callables.IdOf(std::string{sym.name});
  if (!callable.has_value()) {
    throw InternalError(
        "LowerHeldInterfaceCall: a scope publishes every subroutine it "
        "declares with a body, and this one is not among them");
  }
  const hir::SubroutinePrototype& prototype =
      published.callables.Get(*callable).prototype;
  return hir::Expr{
      .type = prototype.result_type,
      .data =
          hir::CallExpr{
              .callee =
                  hir::PublishedScopeMethodRef{
                      .receiver = std::move(held.receiver),
                      .scope_class = held.scope_class,
                      .callable = *callable,
                      .view_name = std::nullopt},
              .arguments =
                  std::move(actuals).Through(prototype.interface, frame, span)},
      .span = frame.InternSpan(span)};
}

// Whether `call` is a `$dumpports` naming no module, which dumps the one it is
// called from (LRM 21.7.3.1).
auto DumpsPortsOfTheCallingModule(const slang::ast::CallExpression& call)
    -> bool {
  const auto& info =
      std::get<slang::ast::CallExpression::SystemCallInfo>(call.subroutine);
  return info.subroutine->knownNameId ==
             slang::parsing::KnownSystemName::DumpPorts &&
         std::ranges::none_of(
             call.arguments(), [](const slang::ast::Expression* argument) {
               const auto* named =
                   argument->as_if<slang::ast::ArbitrarySymbolExpression>();
               return named != nullptr &&
                      named->symbol->kind == slang::ast::SymbolKind::Instance;
             });
}

// Whether `call` reads the triggered state of an event (LRM 15.5.3), whose one
// argument is the event.
auto IsTriggeredStateOfEvent(const slang::ast::CallExpression& call) -> bool {
  return call.isSystemCall() && call.getSubroutineName() == "triggered" &&
         call.arguments().size() == 1 && call.arguments()[0]->type->isEvent();
}

// Whether an expression asks an event for its triggered state.
class TriggeredStateFinder
    : public slang::ast::ASTVisitor<
          TriggeredStateFinder, slang::ast::VisitFlags::Expressions> {
 public:
  void handle(const slang::ast::CallExpression& call) {
    found_ = found_ || IsTriggeredStateOfEvent(call);
    visitDefault(call);
  }

  [[nodiscard]] auto Found() const -> bool {
    return found_;
  }

 private:
  bool found_ = false;
};

// A call to a system task or function (LRM 20, 21), or to a method the
// language defines on a value of a built-in type, which the front end spells
// as a system call on that value. `receiver_type` is the type of the first
// operand where it has one, which is what picks a built-in type's method.
auto LowerSystemCall(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::CallExpression& call,
    std::vector<std::optional<hir::ExprId>> arg_ids,
    std::optional<hir::TypeId> receiver_type, source::Span span)
    -> diag::Result<hir::Expr> {
  auto& unit_lowerer = lowerer.Owner();
  const hir::TypePool& types = unit_lowerer.Unit().types;
  const auto& info =
      std::get<slang::ast::CallExpression::SystemCallInfo>(call.subroutine);
  const std::string_view name = info.subroutine->name;

  if (receiver_type.has_value() &&
      types.Get(*receiver_type).Is<hir::EnumType>()) {
    if (auto enum_method = LowerEnumMethodName(name); enum_method.has_value()) {
      // `next` / `prev` have an optional `int unsigned step = 1` (LRM
      // 6.19.5.3/4). When the user omits the step, the call keeps the one
      // argument the source wrote and the default is supplied where the
      // method is answered, so no literal is injected here.
      auto type_id = unit_lowerer.InternExpressionType(call, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return hir::Expr{
          .type = *type_id,
          .data =
              hir::CallExpr{
                  .callee = hir::EnumMethodRef{.method = *enum_method},
                  .arguments = std::move(arg_ids),
              },
          .span = frame.InternSpan(span),
      };
    }
  }

  if (receiver_type.has_value() &&
      types.Get(*receiver_type).Is<hir::StringType>()) {
    if (auto kind = LowerStringMethodName(name); kind.has_value()) {
      // LRM 6.16.1 through 6.16.15 -- string intrinsic methods, each acting
      // on the string; the remaining operands are the SV method parameters
      // (e.g. substr's `i, j`).
      auto type_id = unit_lowerer.InternExpressionType(call, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return hir::Expr{
          .type = *type_id,
          .data = BuiltinCall(*kind, std::move(arg_ids)),
          .span = frame.InternSpan(span),
      };
    }
  }

  if (IsTriggeredStateOfEvent(call)) {
    auto type_id = unit_lowerer.InternExpressionType(call, span);
    if (!type_id) return std::unexpected(std::move(type_id.error()));
    return hir::Expr{
        .type = *type_id,
        .data = BuiltinCall(support::BuiltinFn::kTriggered, std::move(arg_ids)),
        .span = frame.InternSpan(span),
    };
  }

  if (receiver_type.has_value() &&
      types.Get(*receiver_type).Is<hir::QueueType>()) {
    // LRM 7.10.2 queue-native methods, each acting on the queue; the method
    // parameters (insert's index and item, push's item) follow. These take no
    // `with` clause and are tried before the array-manipulation family so
    // `size` / `delete` resolve to the queue-native form rather than the LRM
    // 7.12 one.
    if (auto kind = LowerQueueMethodName(name, arg_ids.size() - 1);
        kind.has_value()) {
      auto type_id = unit_lowerer.InternExpressionType(call, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return hir::Expr{
          .type = *type_id,
          .data = BuiltinCall(*kind, std::move(arg_ids)),
          .span = frame.InternSpan(span),
      };
    }
  }

  // LRM 7.9 associative-array native methods, each acting on the array; the
  // index (`exists`, the delete that names one entry) follows. Like the
  // queue's, these are tried before the LRM 7.12 family so a name both define
  // resolves to the one the receiver's own clause states.
  if (receiver_type.has_value() &&
      unit_lowerer.Unit()
          .types.Get(*receiver_type)
          .template Is<hir::AssociativeArrayType>()) {
    if (auto kind = LowerAssociativeMethodName(name, arg_ids.size() - 1);
        kind.has_value()) {
      auto type_id = unit_lowerer.InternExpressionType(call, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return hir::Expr{
          .type = *type_id,
          .data = BuiltinCall(*kind, std::move(arg_ids)),
          .span = frame.InternSpan(span),
      };
    }
  }

  // LRM 7.12 array-manipulation family, defined for any unpacked array: a
  // fixed-size unpacked array (LRM 7.12.1 / 7.12.2 operate on "any unpacked
  // array"), a dynamic array, a queue (LRM 7.10.1 gives it the same
  // operations as an unpacked array), and an associative array (LRM 7.12.1 /
  // 7.12.3 / 7.12.5 reduction / locator / map; the ordering family is
  // rejected on it by slang). A receiver whose own clause names a method --
  // the queue's LRM 7.10.2 set, the associative array's LRM 7.9 set --
  // resolved it above, so only the 7.12 names reach this dispatch. A method
  // that evaluates an expression at each entry binds an iterator and that
  // expression where the source writes a `with` clause (LRM 7.12, Syntax 7-5),
  // and the call's callee carries it.
  const auto receives_array_method = [&] {
    if (!receiver_type.has_value()) return false;
    const hir::Type& ty = unit_lowerer.Unit().types.Get(*receiver_type);
    return ty.Is<hir::UnpackedArrayType>() || ty.Is<hir::DynamicArrayType>() ||
           ty.Is<hir::QueueType>() || ty.Is<hir::AssociativeArrayType>();
  };
  if (receives_array_method()) {
    if (auto kind = LowerArrayMethodName(name); kind.has_value()) {
      auto type_id = unit_lowerer.InternExpressionType(call, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return hir::Expr{
          .type = *type_id,
          .data = BuiltinCall(*kind, std::move(arg_ids)),
          .span = frame.InternSpan(span),
      };
    }
    if (auto iterator_method = LowerArrayIteratorMethodName(name);
        iterator_method.has_value()) {
      auto type_id = unit_lowerer.InternExpressionType(call, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      std::optional<hir::WithClause> with_clause;
      if (std::holds_alternative<slang::ast::CallExpression::IteratorCallInfo>(
              info.extraInfo)) {
        const auto& iter_info =
            std::get<slang::ast::CallExpression::IteratorCallInfo>(
                info.extraInfo);
        const auto& iter_var =
            iter_info.iterVar->as<slang::ast::VariableSymbol>();
        // The clause's element and index references resolve to this depth
        // while the body is lowered; marking the iterator on the frame
        // distinguishes it from a foreach loop variable (also a slang
        // Iterator symbol) and lets a clause nested in the body name this
        // outer one.
        const hir::WithClauseDepth depth = frame.NestedClauseDepth();
        auto body_or = lowerer.LowerExpr(
            *iter_info.iterExpr, frame.WithIterationClause(iter_var));
        if (!body_or) return std::unexpected(std::move(body_or.error()));
        const auto body_expr_id = frame.Exprs().Add(*std::move(body_or));
        with_clause = hir::WithClause{
            .depth = depth,
            .element_name = std::string{iter_var.name},
            .expr = body_expr_id};
      }
      const slang::ast::Expression& array = *call.arguments().front();
      std::optional<hir::ExprId> lowest_index;
      if (IsNumberedFromZero(array)) {
        lowest_index = frame.Exprs().Add(ElaborationConstant(
            frame, unit_lowerer.Unit().builtins,
            array.type->getFixedRange().lower(), span));
      }
      return hir::Expr{
          .type = *type_id,
          .data =
              hir::CallExpr{
                  .callee =
                      hir::ArrayIteratorMethodRef{
                          .method = *iterator_method,
                          .with_clause = std::move(with_clause),
                          .lowest_index = lowest_index},
                  .arguments = std::move(arg_ids)},
          .span = frame.InternSpan(span),
      };
    }
  }

  // LRM 20.8.1 `$clog2`: ceil(log2) of the operand read as unsigned. A
  // type-agnostic value query -- every value type exposes it -- so it lowers
  // to the generic instance builtin call on its operand. A constant argument
  // is folded by the downstream optimizer, never in lowering.
  if (info.subroutine != nullptr &&
      info.subroutine->knownNameId == slang::parsing::KnownSystemName::Clog2) {
    auto type_id = unit_lowerer.InternExpressionType(call, span);
    if (!type_id) return std::unexpected(std::move(type_id.error()));
    return hir::Expr{
        .type = *type_id,
        .data = BuiltinCall(support::BuiltinFn::kClog2, std::move(arg_ids)),
        .span = frame.InternSpan(span),
    };
  }

  // LRM 20.8.2 real mathematics and the LRM 20.5 conversions that read a
  // real's bits or truncate its value. Both families are operations on the
  // operand, so they lower to the generic instance builtin call on it; the
  // result type is slang's, which is what fixes the width a bit pattern
  // lands in and the precision a pattern is read back as. A constant
  // argument is folded before lowering sees the call at all.
  if (info.subroutine != nullptr) {
    const auto known = info.subroutine->knownNameId;
    auto real_fn = LowerRealMathName(known);
    if (!real_fn.has_value()) real_fn = LowerRealConversionName(known);
    if (real_fn.has_value()) {
      auto type_id = unit_lowerer.InternExpressionType(call, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return hir::Expr{
          .type = *type_id,
          .data = BuiltinCall(*real_fn, std::move(arg_ids)),
          .span = frame.InternSpan(span),
      };
    }
  }

  // LRM 20.5 `$itor` asks for the LRM 6.12.1 integral-to-real conversion the
  // result type already names, so it is a value conversion rather than a
  // runtime call.
  if (info.subroutine != nullptr &&
      info.subroutine->knownNameId == slang::parsing::KnownSystemName::Itor) {
    auto type_id = unit_lowerer.InternExpressionType(call, span);
    if (!type_id) return std::unexpected(std::move(type_id.error()));
    return hir::Expr{
        .type = *type_id,
        .data =
            hir::ConversionExpr{
                .kind = hir::ConversionKind::kExplicit,
                .operand = *arg_ids.front()},
        .span = frame.InternSpan(span),
    };
  }

  // LRM 7.12.4 `item.index`: slang dresses the iteration index as a method on
  // the iterator (a SystemSubroutine with `KnownSystemName::Index`) whose
  // receiver value is discarded. It is the index iteration parameter -- a
  // value co-equal with the element -- so it lowers to an
  // `IterationBindingRef` value reference, not a call. Its clause is the one
  // whose iterator is the receiver, so a nested clause's `item.index` still
  // names the right clause.
  if (info.subroutine != nullptr &&
      info.subroutine->knownNameId == slang::parsing::KnownSystemName::Index) {
    const auto& receiver = *call.arguments()[0];
    if (receiver.kind != slang::ast::ExpressionKind::NamedValue) {
      throw InternalError("item.index receiver is not a named iterator");
    }
    const auto clause = frame.FindIterationClause(
        receiver.as<slang::ast::NamedValueExpression>().symbol);
    if (!clause) {
      throw InternalError(
          "item.index receiver is not an active with-clause iterator");
    }
    auto type_id = unit_lowerer.InternExpressionType(call, span);
    if (!type_id) return std::unexpected(std::move(type_id.error()));
    return hir::Expr{
        .type = *type_id,
        .data =
            hir::PrimaryExpr{
                .data =
                    hir::IterationBindingRef{
                        .clause = *clause,
                        .role = hir::IterationBindingRole::kIndex}},
        .span = frame.InternSpan(span),
    };
  }

  // `$signed` / `$unsigned` reinterpret the operand under the named
  // signedness. The result type already carries that signedness, so this is a
  // value conversion to the result type, not a runtime call.
  if (info.subroutine != nullptr &&
      (info.subroutine->knownNameId ==
           slang::parsing::KnownSystemName::Signed ||
       info.subroutine->knownNameId ==
           slang::parsing::KnownSystemName::Unsigned)) {
    auto type_id = unit_lowerer.InternExpressionType(call, span);
    if (!type_id) return std::unexpected(std::move(type_id.error()));
    return hir::MakeImplicitConversionExpr(
        *arg_ids.front(), *type_id, frame.InternSpan(span));
  }

  const auto* desc = support::FindSystemSubroutine(name);
  if (desc == nullptr) {
    // slang resolved a system task / function that Lyra's registry does not
    // carry: a legitimate but unimplemented construct, not a compiler bug.
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
        "the system subroutine '{}' is not yet supported", name);
  }
  const auto frontend_kind = FromSlangSubroutineKind(info.subroutine->kind);
  if (desc->kind != frontend_kind) {
    throw InternalError(
        std::string{"AST->HIR call: registry/frontend kind mismatch for '"} +
        std::string{name} + "'");
  }
  if (!desc->arg_policy.Accepts(arg_ids.size())) {
    throw InternalError(
        std::string{
            "AST->HIR call: arg count outside descriptor policy for '"} +
        std::string{name} + "'");
  }

  // The coverage database is the coverage library's (LRM 19.9).
  if (std::holds_alternative<support::CoverageDatabaseSystemSubroutineInfo>(
          desc->semantic)) {
    if (auto named = unit_lowerer.NameCoverageLibrary(span); !named) {
      return std::unexpected(std::move(named.error()));
    }
  }

  // The unit's scope decides and not the one the text stands in, since a named
  // sequence's body is part of the assertion naming it (LRM 16.8).
  if (DumpsPortsOfTheCallingModule(call) &&
      unit_lowerer.SourceScope().getContainingInstance() == nullptr) {
    return std::unexpected(
        diag::Make(
            frame.InternSpan(span), diag::DiagCode::kErrorDumpPortsOfNoModule,
            base::DiagMessage(
                "'$dumpports' names no module and is called from code that no "
                "module contains"))
            .WithNote("call it in the module whose ports it dumps"));
  }

  // The task states all four settings or none of them (LRM 20.4.3).
  if (std::holds_alternative<support::TimeFormatSystemSubroutineInfo>(
          desc->semantic) &&
      !arg_ids.empty() && arg_ids.size() != 4) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kErrorTimeFormatArguments,
        "'$timeformat' takes either no arguments or exactly four");
  }

  // The call is of the type the front end gave it, which is the standard's
  // type for the function and, for one whose result follows its operand (LRM
  // 16.9.3 `$sampled`), that operand's.
  auto result_type = unit_lowerer.InternExpressionType(call, span);
  if (!result_type) return std::unexpected(std::move(result_type.error()));
  return hir::Expr{
      .type = *result_type,
      .data =
          hir::CallExpr{
              .callee = hir::SystemSubroutineRef{.id = desc->id},
              .arguments = std::move(arg_ids),
          },
      .span = frame.InternSpan(span),
  };
}

// A call of a method every class has (LRM 18.6.2, 18.8, 18.9, 18.13.3 --
// 18.13.5), on the object the call reaches or the running method's own.
auto LowerBuiltinClassMethodCall(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::CallExpression& call,
    const slang::ast::SubroutineSymbol& sym,
    const slang::ast::ClassType& declaring,
    std::vector<std::optional<hir::ExprId>> arg_ids, source::Span span)
    -> diag::Result<hir::Expr> {
  auto type = lowerer.Owner().InternExpressionType(call, span);
  if (!type) return std::unexpected(std::move(type.error()));
  const auto expr = [&](hir::ExprData data) {
    return hir::Expr{
        .type = *type, .data = std::move(data), .span = frame.InternSpan(span)};
  };
  const std::optional<hir::RandomizationHook> hook =
      LowerRandomizationHookName(sym.name);
  // A hook is a method of the class whether or not the class declares it (LRM
  // 18.6.2), so a call naming one is a method call like any other, whose body
  // is the one the nearest class of the lineage declaring it gives. That makes
  // the call read the class, not only name it. A class the runtime library
  // defines has no lineage of the source's and is extended by none, so the
  // body is the one every object starts with, which does nothing.
  if (hook.has_value() && !ImportedLibraryClassOf(declaring).has_value()) {
    auto cls = lowerer.Owner().ResolveClass(declaring, span);
    if (!cls) return std::unexpected(std::move(cls.error()));
    lowerer.Owner().DeclarationOf(*cls);
    auto receiver = ObjectOfMethodCall(lowerer, frame, call);
    if (!receiver) return std::unexpected(std::move(receiver.error()));
    auto mode = InvocationModeOf(lowerer, frame, call, *receiver, span);
    if (!mode) return std::unexpected(std::move(mode.error()));
    return expr(
        hir::CallExpr{
            .callee =
                hir::MethodCallRef{
                    .receiver = lowerer.Owner().ObjectHavingMembersOf(
                        *cls, *receiver, frame, span),
                    .callee =
                        hir::BuiltinHookCallee{.cls = *cls, .hook = *hook},
                    .mode = *mode,
                    .interface_defaults = {}},
            .arguments = std::move(arg_ids)});
  }
  auto object = ObjectOfCall(lowerer, frame, call.thisClass(), span);
  if (!object) return std::unexpected(std::move(object.error()));
  const auto on_object = [&](support::BuiltinFn fn) {
    std::vector<std::optional<hir::ExprId>> operands{*object};
    operands.insert(operands.end(), arg_ids.begin(), arg_ids.end());
    return expr(BuiltinCall(fn, std::move(operands)));
  };
  if (hook.has_value()) {
    switch (*hook) {
      case hir::RandomizationHook::kPreRandomize:
        return on_object(support::BuiltinFn::kObjectPreRandomize);
      case hir::RandomizationHook::kPostRandomize:
        return on_object(support::BuiltinFn::kObjectPostRandomize);
    }
    throw InternalError("AST->HIR: unknown randomization hook");
  }
  if (sym.name == "srandom") {
    return on_object(support::BuiltinFn::kObjectSrandom);
  }
  if (sym.name == "get_randstate") {
    return on_object(support::BuiltinFn::kObjectGetRandstate);
  }
  if (sym.name == "set_randstate") {
    return on_object(support::BuiltinFn::kObjectSetRandstate);
  }
  if ((sym.name == "rand_mode" || sym.name == "constraint_mode") &&
      arg_ids.size() == 1 && arg_ids.front().has_value()) {
    const hir::ObjectModes target{.object = *object};
    if (sym.name == "rand_mode") {
      return expr(
          hir::RandModeSetExpr{.target = target, .on = *arg_ids.front()});
    }
    return expr(
        hir::ConstraintModeSetExpr{.target = target, .on = *arg_ids.front()});
  }
  throw InternalError(
      "LowerBuiltinClassMethodCall: the call names none of the methods every "
      "class has -- please report this as a bug");
}

// A call to a subroutine the source declared: a method of a class or one the
// runtime carries out, one of an interface instance, a DPI-C
// import, one another unit's namespace declares, or one of this unit's scopes.
auto LowerSubroutineCall(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::CallExpression& call, WrittenActuals actuals,
    source::Span span) -> diag::Result<hir::Expr> {
  auto& unit_lowerer = lowerer.Owner();
  const auto* sym =
      std::get<const slang::ast::SubroutineSymbol*>(call.subroutine);
  if (sym == nullptr) {
    throw InternalError(
        "AST->HIR call: user call missing resolved SubroutineSymbol");
  }
  const slang::ast::ClassType* declaring = DeclaringClassOf(*sym);

  // A method the runtime carries out routes to the library entry. A static
  // method acts on no object, though a handle the call is written through is
  // still evaluated (LRM 8.10, 11.3.5); an instance method acts on the object
  // the call reaches, or on the running method's own where it names none.
  if (const auto carried = RuntimeCarriedMethodOf(*sym)) {
    auto result_type = unit_lowerer.InternExpressionType(call, span);
    if (!result_type) return std::unexpected(std::move(result_type.error()));
    const bool is_static = sym->flags.has(slang::ast::MethodFlags::Static);
    std::optional<hir::ExprId> receiver;
    if (!is_static) {
      auto object = ObjectOfCall(lowerer, frame, call.thisClass(), span);
      if (!object) return std::unexpected(std::move(object.error()));
      receiver = *object;
    }
    hir::Expr called{
        .type = *result_type,
        .data =
            hir::CallExpr{
                .callee =
                    hir::BuiltinMethodRef{
                        .method = *carried, .receiver = receiver},
                .arguments = std::move(actuals).WithNoDefault(),
            },
        .span = frame.InternSpan(span),
    };
    if (!is_static) return called;
    return BuildStaticMemberCall(lowerer, frame, call, std::move(called));
  }

  // A covergroup's, a coverpoint's or a cross's built-in method (LRM 19.8).
  if (IsCovergroupMember(*sym)) {
    return LowerCovergroupMethodCall(
        lowerer, frame, call, std::move(actuals).WithNoDefault(), span);
  }

  // A class method the front end supplies itself has no body, so there is no
  // declaration of this unit for the call to name. Every class has such
  // methods for its generator, its constraints and the hooks `randomize()`
  // runs (LRM 18.6, 18.8, 18.9, 18.13.3 -- 18.13.5), whoever defines the
  // class. A method of a `std` class Lyra defines is that definition's method,
  // so it is one of these exactly when the definition's is.
  if (declaring != nullptr) {
    const slang::ast::SubroutineSymbol& defining = *unit_lowerer.Defining(*sym);
    if (IsBuiltInMethod(defining)) {
      return LowerBuiltinClassMethodCall(
          lowerer, frame, call, defining, *DeclaringClassOf(defining),
          std::move(actuals).WithNoDefault(), span);
    }
  }

  // A static class method call (LRM 8.10) is made on no object. An inherited
  // method is the one of the class declaring it (LRM 8.13).
  if (declaring != nullptr && sym->flags.has(slang::ast::MethodFlags::Static)) {
    auto callee = unit_lowerer.StaticMethodOf(
        *declaring, unit_lowerer.MethodPositionIn(*declaring, *sym), frame,
        span);
    if (!callee) return std::unexpected(std::move(callee.error()));
    auto result_type = unit_lowerer.InternExpressionType(call, span);
    if (!result_type) return std::unexpected(std::move(result_type.error()));
    auto arguments = std::move(actuals).Through(
        InterfaceOf(unit_lowerer, frame, *callee), frame, span);
    return std::visit(
        [&](auto& named) {
          return BuildStaticMemberCall(
              lowerer, frame, call,
              hir::Expr{
                  .type = *result_type,
                  .data =
                      hir::CallExpr{
                          .callee = std::move(named),
                          .arguments = std::move(arguments)},
                  .span = frame.InternSpan(span)});
        },
        *callee);
  }

  if (const slang::ast::Expression* this_class = call.thisClass();
      this_class != nullptr) {
    if (const auto* handle_type =
            this_class->type->getCanonicalType()
                .as_if<slang::ast::VirtualInterfaceType>()) {
      auto held =
          ObjectHeld(lowerer, frame, *this_class, *handle_type, *sym, span);
      if (!held) return std::unexpected(std::move(held.error()));
      if (sym->flags.has(slang::ast::MethodFlags::DPIImport)) {
        return LowerForeignImportCall(
            unit_lowerer, frame, call, *sym, *std::move(held),
            std::move(actuals), span);
      }
      return LowerHeldInterfaceCall(
          unit_lowerer, frame, *std::move(held), *sym, std::move(actuals),
          span);
    }
  }

  // Instance-method call (LRM 8.6): every source shape -- `h.foo()`, an
  // unqualified `foo()` from inside a class body, `this.foo()`, `super.foo()`
  // and `C::foo()` -- lowers to one `MethodCallRef`, distinguished by the
  // object it runs on and its invocation mode. The declaring class is the one
  // declaring the method the call runs, an inherited one included.
  if (IsMadeOnAnObject(call, *sym)) {
    if (declaring == nullptr) {
      throw InternalError(
          "AST->HIR call: a method called on an object is declared by no "
          "class");
    }
    const auto& declaring_class = *declaring;
    auto receiver = ObjectOfMethodCall(lowerer, frame, call);
    if (!receiver) return std::unexpected(std::move(receiver.error()));
    auto mode = InvocationModeOf(lowerer, frame, call, *receiver, span);
    if (!mode) return std::unexpected(std::move(mode.error()));
    // A formal left to its default takes the default of the method the source
    // names (LRM 13.5.3), which an override may give another of, so such a call
    // names that method whatever runs.
    const bool dispatches =
        *mode == hir::InvocationMode::kVirtual && actuals.omitted.empty();
    auto callee = dispatches ? unit_lowerer.BehaviorNamedBy(*sym, span)
                             : unit_lowerer.MakeClassMethodTarget(
                                   declaring_class, *sym, span);
    if (!callee) return std::unexpected(std::move(callee.error()));
    auto method_result_type = unit_lowerer.InternExpressionType(call, span);
    if (!method_result_type) {
      return std::unexpected(std::move(method_result_type.error()));
    }
    auto interface_defaults = InterfaceDefaultsOf(
        unit_lowerer, declaring_class, *callee, actuals.omitted, frame, span);
    if (!interface_defaults) {
      return std::unexpected(std::move(interface_defaults.error()));
    }
    auto arguments = std::move(actuals).Through(
        MethodInterfaceOf(unit_lowerer, *callee), frame, span);
    return hir::Expr{
        .type = *method_result_type,
        .data =
            hir::CallExpr{
                .callee =
                    hir::MethodCallRef{
                        .receiver = unit_lowerer.ObjectHavingMembersOf(
                            callee->owner, *receiver, frame, span),
                        .callee = *callee,
                        .mode = *mode,
                        .interface_defaults = *std::move(interface_defaults)},
                .arguments = std::move(arguments),
            },
        .span = frame.InternSpan(span),
    };
  }

  if (sym->flags.has(slang::ast::MethodFlags::DPIImport)) {
    return LowerForeignImportCall(
        unit_lowerer, frame, call, *sym, std::nullopt, std::move(actuals),
        span);
  }

  // A subroutine declared in a package or the `$unit` scope (LRM 26.3 /
  // 3.12.1) is reached by the namespace and its position in what the namespace
  // declares, from the namespace's own bodies as from any other's, rather than
  // through an enclosing-scope binding. Each formal's direction and type is
  // what marshals an output / inout / ref actual at that boundary (LRM 13.5),
  // and the namespace's declaration of it is where it is stated. The call's
  // result type is the enclosing expression's own type and is not recorded
  // again here.
  if (DeclaringNamespaceUnit(*sym) != nullptr) {
    const hir::NamespaceSubroutineRef callee =
        unit_lowerer.NamespaceSubroutineOf(*sym);
    const hir::CalleeInterface& interface =
        unit_lowerer.Unit()
            .namespaces.SubroutineOf(callee.owner, callee.subroutine)
            .prototype.interface;
    auto result_type = unit_lowerer.InternExpressionType(call, span);
    if (!result_type) return std::unexpected(std::move(result_type.error()));
    auto arguments = std::move(actuals).Through(interface, frame, span);
    return hir::Expr{
        .type = *result_type,
        .data =
            hir::CallExpr{.callee = callee, .arguments = std::move(arguments)},
        .span = frame.InternSpan(span),
    };
  }

  // A name leaving the caller's instance starts where it lands or at the port
  // it went through (LRM 23.8, 25.3), and one passing a generate block reaches
  // the block its object built (LRM 27.4, 27.5), whatever declaration the
  // front end resolved it to in the elaboration being lowered. Only a name
  // that does neither may enable a subroutine this unit declares as its own.
  RouteOrigin start = unit_lowerer.StartOf(frame, *sym, call.hierRef);
  const auto binding = NamesOwnDeclaration(start)
                           ? unit_lowerer.LookupSubroutineBinding(*sym)
                           : std::nullopt;
  // What is left is a subroutine of another object -- one an interface offers
  // across a port (LRM 25.7), or one a hierarchical name enables (LRM 23.6),
  // a generate block of this unit included -- and the route to the object it
  // is enabled on starts where the name does. So is one an enclosing scope
  // declares: what the caller states of that scope is what it published, as
  // of any other (LRM 23.9).
  if (!binding.has_value() ||
      !unit_lowerer.IsOwnScope(frame, *sym->getParentScope())) {
    return LowerObjectSubroutineCall(
        unit_lowerer, frame, std::move(start), *sym, std::move(actuals), span);
  }
  auto result_type = unit_lowerer.InternExpressionType(call, span);
  if (!result_type) return std::unexpected(std::move(result_type.error()));
  auto interface = unit_lowerer.MakeCalleeInterface(*sym, span);
  if (!interface) return std::unexpected(std::move(interface.error()));
  return hir::Expr{
      .type = *result_type,
      .data =
          hir::CallExpr{
              .callee =
                  hir::StructuralSubroutineRef{
                      .subroutine = binding->subroutine_id},
              .arguments = std::move(actuals).Through(*interface, frame, span),
          },
      .span = frame.InternSpan(span),
  };
}

}  // namespace

auto ReadsTriggeredState(const slang::ast::Expression& expr) -> bool {
  TriggeredStateFinder finder;
  expr.visit(finder);
  return finder.Found();
}

// The front end makes a class's `randomize()` and the scope randomize each a
// call of a system subroutine of that name, and keeps only the class's on class
// types.
auto IsClassRandomize(const slang::ast::CallExpression& call) -> bool {
  const auto& info =
      std::get<slang::ast::CallExpression::SystemCallInfo>(call.subroutine);
  const slang::ast::Scope* scope = info.scope;
  const slang::ast::SystemSubroutine* class_randomize =
      scope == nullptr ? nullptr
                       : scope->getCompilation().getSystemMethod(
                             slang::ast::SymbolKind::ClassType, "randomize");
  return info.subroutine == class_randomize;
}

namespace {

// The handle a call of a class's `randomize()` was made on, which the front
// end lists ahead of the variables the call names; nothing where the call is
// bare in a method, or `super.randomize()`, and acts on the object the method
// runs on (LRM 18.6.1). The front end gives the call a variable for the object
// exactly when the handle is not `this`, and a listed variable is never
// `this`, which cannot be assigned.
auto HandleOfClassRandomize(
    std::span<const slang::ast::Expression* const> args,
    const slang::ast::CallExpression::RandomizeCallInfo* details)
    -> const slang::ast::Expression* {
  if (args.empty()) return nullptr;
  const bool named_an_object =
      details != nullptr && details->thisVar != nullptr;
  return named_an_object || args.front()->isThisHandle() ? args.front()
                                                         : nullptr;
}

// The constraint block a `constraint_mode()` call names, and the handle it is
// reached through, absent where the call names it bare in a method of its
// class.
struct NamedConstraintBlock {
  const slang::ast::ConstraintBlockSymbol* block;
  const slang::ast::Expression* handle;
};

auto ConstraintBlockOf(const slang::ast::Expression& named)
    -> std::optional<NamedConstraintBlock> {
  if (const auto* bare = named.as_if<slang::ast::ArbitrarySymbolExpression>()) {
    if (const auto* block =
            bare->symbol->as_if<slang::ast::ConstraintBlockSymbol>()) {
      return NamedConstraintBlock{.block = block, .handle = nullptr};
    }
    return std::nullopt;
  }
  if (const auto* member = named.as_if<slang::ast::MemberAccessExpression>()) {
    if (const auto* block =
            member->member.as_if<slang::ast::ConstraintBlockSymbol>()) {
      return NamedConstraintBlock{.block = block, .handle = &member->value()};
    }
  }
  return std::nullopt;
}

// LRM 18.6 -- 18.12: `randomize()`, `rand_mode()` and `constraint_mode()`,
// whose arguments name variables and blocks rather than values, so they are
// recognized before the arguments are lowered as values are. Nothing where the
// call is none of them.
auto LowerRandomizationCall(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::CallExpression& call, source::Span span)
    -> diag::Result<std::optional<hir::Expr>> {
  if (!call.isSystemCall()) {
    return std::nullopt;
  }
  const auto& info =
      std::get<slang::ast::CallExpression::SystemCallInfo>(call.subroutine);
  const auto known = info.subroutine->knownNameId;
  auto& unit_lowerer = lowerer.Owner();
  const auto result_type = [&] {
    return unit_lowerer.InternExpressionType(call, span);
  };
  const auto place = [&](const slang::ast::Expression& arg,
                         const WalkFrame& at) -> diag::Result<hir::ExprId> {
    const slang::ast::Expression* variable = ArgLValue(arg);
    auto lowered = lowerer.LowerExpr(variable != nullptr ? *variable : arg, at);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return at.Exprs().Add(*std::move(lowered));
  };
  const auto make =
      [&](hir::ExprData data) -> diag::Result<std::optional<hir::Expr>> {
    auto type = result_type();
    if (!type) return std::unexpected(std::move(type.error()));
    return hir::Expr{
        .type = *type, .data = std::move(data), .span = frame.InternSpan(span)};
  };

  if (known == slang::parsing::KnownSystemName::Randomize) {
    const bool on_class = IsClassRandomize(call);
    const auto* details =
        std::get_if<slang::ast::CallExpression::RandomizeCallInfo>(
            &info.extraInfo);
    std::span<const slang::ast::Expression* const> args = call.arguments();
    const slang::ast::Expression* handle =
        on_class ? HandleOfClassRandomize(args, details) : nullptr;
    if (handle != nullptr) args = args.subspan(1);
    // The names a call lists, and those its inline constraints read, reach the
    // object it randomizes through the variable the front end gives that
    // object (LRM 18.7, 18.11).
    const WalkFrame within = frame.WithRandomizedObject(
        details != nullptr ? details->thisVar : nullptr);
    std::vector<hir::ExprId> listed;
    for (const slang::ast::Expression* arg : args) {
      // `randomize(null)` lists no variable (LRM 18.11.1).
      if (arg->type->isNull()) {
        continue;
      }
      auto variable = place(*arg, within);
      if (!variable) return std::unexpected(std::move(variable.error()));
      listed.push_back(*variable);
    }
    hir::RandomizeTarget target;
    if (on_class) {
      auto object = ObjectOfCall(lowerer, frame, handle, span);
      if (!object) return std::unexpected(std::move(object.error()));
      hir::RandomVariables variables = hir::DeclaredRandomVariables{};
      if (!args.empty()) {
        variables = hir::ListedRandomVariables{.variables = std::move(listed)};
      }
      target = hir::RandomizedClassObject{
          .object = *object, .variables = std::move(variables)};
    } else {
      target = hir::RandomizedScopeVariables{.variables = std::move(listed)};
    }
    std::optional<hir::ConstraintId> constraints;
    if (details != nullptr && details->inlineConstraints != nullptr) {
      auto lowered =
          lowerer.LowerConstraint(*details->inlineConstraints, within);
      if (!lowered) return std::unexpected(std::move(lowered.error()));
      constraints = within.Code().constraints.Add(*std::move(lowered));
    }
    return make(
        hir::RandomizeExpr{.target = std::move(target), .with = constraints});
  }

  if (known == slang::parsing::KnownSystemName::RandMode) {
    const auto args = call.arguments();
    auto variable = place(*args.front(), frame);
    if (!variable) return std::unexpected(std::move(variable.error()));
    const hir::RandomVariableMode target{.variable = *variable};
    if (args.size() == 1) {
      return make(hir::RandModeGetExpr{.target = target});
    }
    auto on = lowerer.LowerExpr(*args[1], frame);
    if (!on) return std::unexpected(std::move(on.error()));
    return make(
        hir::RandModeSetExpr{
            .target = target, .on = frame.Exprs().Add(*std::move(on))});
  }

  if (known == slang::parsing::KnownSystemName::ConstraintMode) {
    const auto args = call.arguments();
    const std::optional<NamedConstraintBlock> named =
        ConstraintBlockOf(*args.front());
    if (!named.has_value()) {
      throw InternalError(
          "AST->HIR constraint_mode: the call names no constraint block");
    }
    std::variant<hir::ConstraintBlockMode, hir::StaticConstraintBlockMode>
        block_target;
    // Whether a block's mode is the object's or the class's is decided where
    // the block was introduced, whose randomization checks it (LRM 18.5.2).
    const slang::ast::ConstraintBlockSymbol& introducing =
        IntroducingConstraintBlock(*named->block);
    if (introducing.flags.has(slang::ast::ConstraintBlockFlags::Static)) {
      lowerer.Owner().StateSpecialization();
      auto introducer = lowerer.Owner().ResolveClass(
          introducing.getParentScope()->asSymbol().as<slang::ast::ClassType>(),
          span);
      if (!introducer) return std::unexpected(std::move(introducer.error()));
      block_target = hir::StaticConstraintBlockMode{
          .introducer = *introducer, .block = std::string{introducing.name}};
    } else {
      auto object = ObjectOfCall(lowerer, frame, named->handle, span);
      if (!object) return std::unexpected(std::move(object.error()));
      block_target = hir::ConstraintBlockMode{
          .object = *object, .name = std::string{named->block->name}};
    }
    if (args.size() == 1) {
      return make(
          hir::ConstraintModeGetExpr{.target = std::move(block_target)});
    }
    auto on = lowerer.LowerExpr(*args[1], frame);
    if (!on) return std::unexpected(std::move(on.error()));
    auto set_target = std::visit(
        [](auto& t) -> decltype(hir::ConstraintModeSetExpr::target) {
          return std::move(t);
        },
        block_target);
    return make(
        hir::ConstraintModeSetExpr{
            .target = std::move(set_target),
            .on = frame.Exprs().Add(*std::move(on))});
  }
  return std::nullopt;
}

}  // namespace

auto LowerCallExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::CallExpression& call, source::Span span)
    -> diag::Result<hir::Expr> {
  // The LRM 20.6 / 20.7 queries are resolved before the argument loop: their
  // operand is never evaluated and may be a data type, which has no value form
  // to lower.
  auto query = LowerQueryExpr(lowerer, frame, call, span);
  if (!query) return std::unexpected(std::move(query.error()));
  if (query->has_value()) return *std::move(*query);

  auto sampled = LowerSampledHistoryExpr(lowerer, frame, call, span);
  if (!sampled) return std::unexpected(std::move(sampled.error()));
  if (sampled->has_value()) return *std::move(*sampled);

  // So are the LRM 20.4 timescale functions and task: their argument names a
  // design element, and what they answer the elaboration settles.
  auto timescale = LowerTimescaleCall(lowerer.Owner(), frame, call, span);
  if (!timescale) return std::unexpected(std::move(timescale.error()));
  if (timescale->has_value()) return *std::move(*timescale);

  // LRM 6.24.2: the first actual of a dynamic cast is the destination rather
  // than an operand, so it is resolved before the argument loop.
  if (IsDynamicCast(call)) {
    return LowerDynamicCastExpr(lowerer, frame, call, span);
  }

  auto randomization = LowerRandomizationCall(lowerer, frame, call, span);
  if (!randomization) return std::unexpected(std::move(randomization.error()));
  if (randomization->has_value()) return *std::move(*randomization);

  WrittenActuals actuals;
  actuals.values.reserve(call.arguments().size());
  std::optional<hir::TypeId> receiver_type;
  const bool names_controlled_scopes = IsAssertionControlCall(call);
  // `$sampled` reads its operand for its sampled value (LRM 16.9.3).
  const support::SystemSubroutineDesc* system =
      call.isSystemCall()
          ? support::FindSystemSubroutine(call.getSubroutineName())
          : nullptr;
  const bool reads_sampled_operand =
      system != nullptr &&
      std::holds_alternative<support::SampledValueSystemSubroutineInfo>(
          system->semantic);
  for (std::size_t i = 0; i < call.arguments().size(); ++i) {
    // LRM 13.5: HIR carries an `output` / `inout` actual as the lvalue it is.
    // What passes between it and the formal follows from the formal's
    // direction and the two types, where MIR is built.
    const slang::ast::Expression* arg = &ActualAsWritten(*call.arguments()[i]);
    // LRM 21.3.4.4 form 2d: a standalone EmptyArgument marks a positional
    // elision (`$fread(mem, fd, , count)`). Surface as `std::nullopt` so the
    // per-subroutine HIR-to-MIR handler can decide whether elision is valid
    // at this position; positions stay aligned with slang's arg list.
    if (arg->kind == slang::ast::ExpressionKind::EmptyArgument) {
      actuals.values.emplace_back(std::nullopt);
      continue;
    }
    // A clocking event names an event rather than standing for a value, so
    // there is nothing here to read (LRM 16.9.3). What it settles -- which
    // event's ticks a sampled value function counts -- is taken from the call
    // itself, where the rest of the rule for finding it also applies.
    if (arg->kind == slang::ast::ExpressionKind::ClockingEvent) {
      actuals.values.emplace_back(std::nullopt);
      continue;
    }
    if (OmitsArgument(call, i)) {
      actuals.values.emplace_back(std::nullopt);
      actuals.omitted.push_back(i);
      continue;
    }
    // A scope an assertion control task names is no value, and what it
    // stands for is the control task's own reading (LRM 20.11).
    if (names_controlled_scopes &&
        arg->kind == slang::ast::ExpressionKind::ArbitrarySymbol) {
      auto target = LowerAssertionControlTarget(
          lowerer.Owner(), frame,
          arg->as<slang::ast::ArbitrarySymbolExpression>(), span);
      if (!target) return std::unexpected(std::move(target.error()));
      actuals.values.emplace_back(
          target->has_value()
              ? std::optional{frame.Exprs().Add(**std::move(target))}
              : std::nullopt);
      continue;
    }
    WalkFrame arg_frame = frame;
    if (reads_sampled_operand && i == 0) {
      arg_frame = frame.ReadingSampledValues();
    } else if (IsTriggeredStateOfEvent(call)) {
      arg_frame = frame.ReadingCurrentValues();
    }
    auto arg_or = lowerer.LowerExpr(*arg, arg_frame);
    if (!arg_or) return std::unexpected(std::move(arg_or.error()));
    if (i == 0) {
      receiver_type = arg_or->type;
    }
    actuals.values.emplace_back(frame.Exprs().Add(*std::move(arg_or)));
  }

  if (call.isSystemCall()) {
    return LowerSystemCall(
        lowerer, frame, call, std::move(actuals).WithNoDefault(), receiver_type,
        span);
  }
  return LowerSubroutineCall(lowerer, frame, call, std::move(actuals), span);
}

}  // namespace lyra::lowering::ast_to_hir
