#pragma once

// What the source leaves unwritten about where it is written: the clock in
// force (LRM 16.9.3, 16.16), the default clocking of a scope it falls back to
// (LRM 14.12), the default disable condition (LRM 16.15), and the two
// functions that name the clock or the condition as a formal's default (LRM
// 16.14.7).

#include <concepts>
#include <cstddef>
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

// The scope a name declared beside `declared` stands in: its own, or the one
// holding the clocking block it is declared in, which declares no storage of
// its own a name could stand for.
auto ScopeBeside(const slang::ast::Symbol& declared)
    -> const slang::ast::Scope*;

// Whether `scope` is `within` or one of the scopes around it inside the
// instance `within` belongs to.
auto EnclosesInOneInstance(
    const slang::ast::Scope& scope, const slang::ast::Scope& within) -> bool;

// The declaration a name is looked up by: what it wrote first, or `found`
// itself where it was written with no path and `written` is empty.
auto HeadOfName(
    const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written)
    -> const slang::ast::Symbol*;

// The innermost of `enclosing`, the sequence and property instances around a
// name whose head is `head`, whose body wrote the name and whose declaration
// was reached by a hierarchical name or through an interface port. A body's
// names bind where its declaration is (LRM 16.8, 11.12), so `head` is then a
// declaration of the instance that name led to. Nothing where the name was
// written outside every such body.
auto ExpansionWriting(
    std::span<const ExpansionInstance> enclosing,
    const slang::ast::Symbol& head) -> const ExpansionInstance*;

// The instances around `expansion`, one of `enclosing`, which are those around
// the name it reached its declaration by.
auto ExpansionsAround(
    std::span<const ExpansionInstance> enclosing,
    const ExpansionInstance& expansion) -> std::span<const ExpansionInstance>;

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

// Whether two expressions, each written within its own sequence and property
// instances, read the same in every instance of the code holding both.
auto IsSameExpression(
    const slang::ast::Expression* first,
    std::span<const ExpansionInstance> first_within,
    const slang::ast::Expression* second,
    std::span<const ExpansionInstance> second_within) -> bool;

// A hash of what `expr` is written with, equal for expressions that read the
// same, so one is looked up among many without comparing it with each.
auto HashOfExpression(const slang::ast::Expression& expr) -> std::size_t;

// Whether two clocking events are one clock (LRM 16.13.3) in every instance the
// code being lowered serves: the same entries, with the same qualifiers, each
// of whose names is written along the same path. Two paths that lead to one
// declaration in the elaboration the front end read may part in another
// instance of the same body, whose interface ports are connected otherwise.
auto IsSameClock(const ClockingEvent& first, const ClockingEvent& second)
    -> bool;

// A hash of what `event` is written with, equal for events that are one clock,
// so a clock is looked up among many without comparing it with each.
auto HashOfClock(const ClockingEvent& event) -> std::size_t;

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
// for `$inferred_disable`, the default disable condition in force where the
// sequence or property whose formal it defaults is instantiated (LRM 16.14.7),
// found among the instances `frame` records, and nothing where none is in
// force there.
auto ResolveWrittenDisable(
    const WalkFrame& frame, const slang::ast::Expression& written)
    -> const slang::ast::Expression*;

}  // namespace lyra::lowering::ast_to_hir
