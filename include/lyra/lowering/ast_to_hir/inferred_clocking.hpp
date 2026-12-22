#pragma once

// What the source leaves unwritten about where it is written: the clock in
// force (LRM 16.9.3, 16.16), the default clocking of a scope it falls back to
// (LRM 14.12), the default disable condition (LRM 16.15), and the two
// functions that name the clock or the condition as a formal's default (LRM
// 16.14.7).

#include <concepts>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace slang::ast {
class AssertionInstanceExpression;
class ClockingBlockSymbol;
class Expression;
class HierarchicalReference;
class Scope;
class SignalEventControl;
class Symbol;
class TimingControl;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// The hierarchical name a sequence or property instance reached its
// declaration by, or nothing where it named one of its own scope.
auto ReachedThrough(const slang::ast::AssertionInstanceExpression& instance)
    -> const slang::ast::HierarchicalReference*;

// The innermost sequence or property instance being expanded whose declaration
// was reached by a hierarchical name or through an interface port and stands
// where `declared` stands, out of any clocking block: a name the body writes
// binds where the declaration is (LRM 16.8, 11.12), so `declared` is a
// declaration of the instance that name led to. Nothing where no such instance
// encloses what is being lowered.
auto ExpansionDeclaringBeside(
    const WalkFrame& frame, const slang::ast::Symbol& declared)
    -> const ExpansionInstance*;

// The events of a clocking block's clocking event, in the order its event list
// wrote them (LRM 14.3, 9.4.2.1); one written alone is a list of one.
auto ClockingEventsOf(const slang::ast::ClockingBlockSymbol& block)
    -> std::vector<const slang::ast::SignalEventControl*>;

// The event of the default clocking in force at `scope`, or nothing where no
// default clocking is declared there.
auto DefaultClockingEvent(const slang::ast::Scope& scope)
    -> const slang::ast::TimingControl*;

// What the clocking event the source wrote as `written` stands for: a list
// flattened into its entries, and each `$inferred_clock` replaced by the clock
// in force where the sequence or property whose formal it defaults is
// instantiated (LRM 16.14.7), found among the instances `frame` records. One
// whose instance stands where no clock is in force is refused, as a construct
// no rule gives a clock is.
auto ResolvedClockingEvent(
    const WalkFrame& frame, const slang::ast::TimingControl& written,
    source::Span span) -> diag::Result<ClockingEvent>;

// The clock in force where an expression is lowered, by LRM 16.9.3's ordered
// rules: the clock of the assertion whose property or action block holds it,
// then the clock an enclosing procedure settles (LRM 16.14.6), and otherwise
// the default clocking of the scope it is written in (LRM 14.12). Nothing where
// no rule yields one.
template <typename Lowerer>
auto ClockInForce(Lowerer& lowerer, const WalkFrame& frame, source::Span span)
    -> diag::Result<std::optional<ClockingEvent>> {
  if (frame.assertion_clock.has_value()) {
    return frame.assertion_clock;
  }
  const slang::ast::TimingControl* written = nullptr;
  if constexpr (std::same_as<Lowerer, ProcessLowerer>) {
    written =
        lowerer.Owner().InferredProcedureClock(lowerer.ContainingSymbol());
  }
  if (written == nullptr) written = DefaultClockingEvent(*frame.reader_scope);
  if (written == nullptr) return std::nullopt;
  auto clock = ResolvedClockingEvent(frame, *written, span);
  if (!clock) return std::unexpected(std::move(clock.error()));
  return *std::move(clock);
}

// Whether two clocking events are one clock: the same entries, two the source
// wrote compared as the front end compares two events (LRM 16.13.3), and two of
// another instance's clocking blocks the same where they are one block of one
// instance.
auto IsSameClock(const ClockingEvent& first, const ClockingEvent& second)
    -> bool;

// A declaration `event` names, the same one for every event that is the same
// clock, by which a clock is looked up among many; null for one whose events
// are of expressions naming none.
auto ClockLookupKey(const ClockingEvent& event) -> const slang::ast::Symbol*;

// Whether two nestings of sequence and property instances are one: the same
// instances, each standing under the same clock.
auto IsSameExpansion(
    std::span<const ExpansionInstance> first,
    std::span<const ExpansionInstance> second) -> bool;

// The condition of the `default disable iff` in force at `scope`: the
// innermost one among it and the scopes it is declared in, which reaches into
// a generate block and a nested declaration and never into an instance.
// Nothing where none is in force.
auto DefaultDisableCondition(const slang::ast::Scope& scope)
    -> const slang::ast::Expression*;

// The condition a disable condition the source wrote stands for: itself, or,
// for `$inferred_disable`, the default disable condition in force at
// `assertion_scope`, the scope the assertion stands in however deep the
// instance whose formal it defaults, and nothing where none is in force there
// (LRM 16.14.7).
auto ResolveWrittenDisable(
    const slang::ast::Scope& assertion_scope,
    const slang::ast::Expression& written) -> const slang::ast::Expression*;

}  // namespace lyra::lowering::ast_to_hir
