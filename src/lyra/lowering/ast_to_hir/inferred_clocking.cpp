#include "lyra/lowering/ast_to_hir/inferred_clocking.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <iterator>
#include <ranges>
#include <span>
#include <variant>
#include <vector>

#include <slang/analysis/ClockInference.h>
#include <slang/ast/Compilation.h>
#include <slang/ast/Expression.h>
#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/parsing/KnownSystemName.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// The scope a name declared beside `declared` stands in: its own, or the one
// holding the clocking block it is declared in, which declares no storage of
// its own a name could stand for.
auto ScopeBeside(const slang::ast::Symbol& declared)
    -> const slang::ast::Scope* {
  const slang::ast::Scope* scope = declared.getParentScope();
  if (scope != nullptr &&
      scope->asSymbol().kind == slang::ast::SymbolKind::ClockingBlock) {
    return scope->asSymbol().getParentScope();
  }
  return scope;
}

}  // namespace

auto ReachedThrough(const slang::ast::AssertionInstanceExpression& instance)
    -> const slang::ast::HierarchicalReference* {
  return instance.hierRef.target != nullptr ? &instance.hierRef : nullptr;
}

auto ExpansionDeclaringBeside(
    const WalkFrame& frame, const slang::ast::Symbol& declared)
    -> const ExpansionInstance* {
  for (const ExpansionInstance& expansion :
       std::views::reverse(frame.expansion_stack)) {
    const slang::ast::Symbol& declaration = expansion.instance->symbol;
    if (ReachedThrough(*expansion.instance) == nullptr ||
        &declared == &declaration ||
        ScopeBeside(declared) != ScopeBeside(declaration)) {
      continue;
    }
    return &expansion;
  }
  return nullptr;
}

auto ClockingEventsOf(const slang::ast::ClockingBlockSymbol& block)
    -> std::vector<const slang::ast::SignalEventControl*> {
  // An event the front end could not bind is still the event the source wrote,
  // around an operand or a qualifier that resolves to nothing: in what stands
  // for a virtual interface's type, a name outside the interface lands nowhere
  // (LRM 25.9).
  const auto written = [](const slang::ast::TimingControl* control)
      -> const slang::ast::TimingControl* {
    const auto* unbound = control->as_if<slang::ast::InvalidTimingControl>();
    if (unbound == nullptr || unbound->child == nullptr) return control;
    return unbound->child;
  };
  const slang::ast::TimingControl& event = *written(&block.getEvent());
  if (event.kind == slang::ast::TimingControlKind::SignalEvent) {
    return {&event.as<slang::ast::SignalEventControl>()};
  }
  if (event.kind != slang::ast::TimingControlKind::EventList) {
    throw InternalError(
        "ClockingEventsOf: a clocking event is an event or a list of them "
        "(LRM 14.3)");
  }
  std::vector<const slang::ast::SignalEventControl*> events;
  for (const slang::ast::TimingControl* listed :
       event.as<slang::ast::EventListControl>().events) {
    const slang::ast::TimingControl* entry = written(listed);
    if (entry->kind != slang::ast::TimingControlKind::SignalEvent) {
      throw InternalError(
          "ClockingEventsOf: an entry of a clocking event's list is an event "
          "(LRM 9.4.2.1)");
    }
    events.push_back(&entry->as<slang::ast::SignalEventControl>());
  }
  return events;
}

auto DefaultClockingEvent(const slang::ast::Scope& scope)
    -> const slang::ast::TimingControl* {
  const slang::ast::Symbol* clocking =
      scope.getCompilation().getDefaultClocking(scope);
  if (clocking == nullptr) {
    return nullptr;
  }
  return &clocking->as<slang::ast::ClockingBlockSymbol>().getEvent();
}

auto ResolvedClockingEvent(
    const WalkFrame& frame, const slang::ast::TimingControl& written,
    source::Span span) -> diag::Result<ClockingEvent> {
  if (written.kind == slang::ast::TimingControlKind::EventList) {
    ClockingEvent entries;
    for (const slang::ast::TimingControl* event :
         written.as<slang::ast::EventListControl>().events) {
      auto resolved = ResolvedClockingEvent(frame, *event, span);
      if (!resolved) return resolved;
      std::ranges::copy(*resolved, std::back_inserter(entries));
    }
    return entries;
  }
  if (written.kind != slang::ast::TimingControlKind::SignalEvent) {
    throw InternalError(
        "ResolvedClockingEvent: a clocking event reached lowering that is "
        "neither an event nor a list of them");
  }
  const auto& event = written.as<slang::ast::SignalEventControl>();
  if (!slang::analysis::ClockInference::isInferredClockCall(event.expr)) {
    return ClockingEvent{
        ClockEntry{.event = &event, .written_within = frame.expansion_stack}};
  }
  // The call is bound in the declaration whose formal it is the default of,
  // which is how the instance it stands for is found among those enclosing it.
  const slang::ast::Symbol& declaration =
      std::get<slang::ast::CallExpression::SystemCallInfo>(
          event.expr.as<slang::ast::CallExpression>().subroutine)
          .scope->asSymbol();
  const auto innermost_first = frame.expansion_stack | std::views::reverse;
  const auto instance = std::ranges::find_if(
      innermost_first, [&](const ExpansionInstance& expansion) {
        return &expansion.instance->symbol == &declaration;
      });
  if (instance == innermost_first.end()) {
    throw InternalError(
        "ResolvedClockingEvent: an '$inferred_clock' stood outside every "
        "instance of the declaration whose formal it defaults");
  }
  if (!instance->clock.has_value()) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedTimingControlKind,
        "this '$inferred_clock' names no clocking event, because none is in "
        "force where its sequence or property is instantiated");
  }
  return *instance->clock;
}

namespace {

// Whether two names reach one instance: the same steps to the scope holding
// what each names last.
auto ReachOneInstance(
    const slang::ast::HierarchicalReference& first,
    const slang::ast::HierarchicalReference& second) -> bool {
  if (first.path.size() != second.path.size() || first.path.empty()) {
    return false;
  }
  for (std::size_t at = 0; at + 1 < first.path.size(); ++at) {
    if (first.path[at].symbol != second.path[at].symbol ||
        first.path[at].selector != second.path[at].selector) {
      return false;
    }
  }
  return true;
}

auto IsSameEntry(const ClockEntry& first, const ClockEntry& second) -> bool {
  return std::visit(
      Overloaded{
          [](const slang::ast::SignalEventControl* written,
             const slang::ast::SignalEventControl* other) {
            return written->isEquivalentTo(*other);
          },
          [](const ClockOfAnotherInstance& published,
             const ClockOfAnotherInstance& other) {
            return published.block == other.block &&
                   ReachOneInstance(
                       *published.reached_through, *other.reached_through);
          },
          [](const auto&, const auto&) { return false; }},
      first.event, second.event);
}

}  // namespace

auto IsSameClock(const ClockingEvent& first, const ClockingEvent& second)
    -> bool {
  const auto covers = [](const ClockingEvent& outer,
                         const ClockingEvent& inner) {
    return std::ranges::all_of(inner, [&](const ClockEntry& entry) {
      return std::ranges::any_of(outer, [&](const ClockEntry& other) {
        return IsSameEntry(other, entry);
      });
    });
  };
  return covers(first, second) && covers(second, first);
}

auto ClockLookupKey(const ClockingEvent& event) -> const slang::ast::Symbol* {
  // One clock may list its events in any order and one of them twice, so the
  // least of what they name is the same however it was written.
  const auto named =
      event | std::views::transform([](const ClockEntry& entry) {
        return std::visit(
            Overloaded{
                [](const slang::ast::SignalEventControl* written)
                    -> const slang::ast::Symbol* {
                  return written->expr.getSymbolReference();
                },
                [](const ClockOfAnotherInstance& published)
                    -> const slang::ast::Symbol* { return published.block; }},
            entry.event);
      });
  return std::ranges::min(named);
}

auto IsSameExpansion(
    std::span<const ExpansionInstance> first,
    std::span<const ExpansionInstance> second) -> bool {
  return std::ranges::equal(
      first, second,
      [](const ExpansionInstance& instance, const ExpansionInstance& other) {
        if (instance.instance != other.instance ||
            instance.clock.has_value() != other.clock.has_value()) {
          return false;
        }
        return !instance.clock.has_value() ||
               IsSameClock(*instance.clock, *other.clock);
      });
}

auto DefaultDisableCondition(const slang::ast::Scope& scope)
    -> const slang::ast::Expression* {
  return scope.getCompilation().getDefaultDisable(scope);
}

auto ResolveWrittenDisable(
    const slang::ast::Scope& assertion_scope,
    const slang::ast::Expression& written) -> const slang::ast::Expression* {
  if (written.kind != slang::ast::ExpressionKind::Call) {
    return &written;
  }
  const auto& call = written.as<slang::ast::CallExpression>();
  if (call.getKnownSystemName() !=
      slang::parsing::KnownSystemName::InferredDisable) {
    return &written;
  }
  return DefaultDisableCondition(assertion_scope);
}

}  // namespace lyra::lowering::ast_to_hir
