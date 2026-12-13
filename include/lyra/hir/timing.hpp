#pragma once

#include <compare>
#include <cstdint>
#include <optional>
#include <string>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/clocking_block_id.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::hir {

struct DelayControl {
  ExprId duration;

  auto operator==(const DelayControl&) const -> bool = default;
};

// The prefix is the cell's name alone, so the access reaches all of it.
struct WholeCell {
  auto operator<=>(const WholeCell&) const -> std::strong_ordering = default;
};

// The prefix is the part of its cell the source selected: the longest static
// prefix the source wrote (LRM 11.5.3), a select whose indices are constants,
// over the cell or over a name a view defines for storage the cell is part of;
// or, for a variable the reading body declares, the name itself where the read
// takes all of it, since what a `ref` formal names may be a part whose change
// only its value tells (LRM 13.5.2). An index may be a genvar or a parameter,
// and each construction is given its own, so the part is evaluated where the
// leaf is.
//
// A name a view defines may join several declarations (LRM 25.5.4), and a
// prefix over it reaches one place in each; `place` says which of them this
// leaf is about, counted from the most significant as the view's expression
// joins them. A prefix reaching one place has only the first.
struct PrefixSelect {
  ExprId prefix;
  base::ComponentIndex place;

  auto operator<=>(const PrefixSelect&) const -> std::strong_ordering = default;
};

using PrefixPart = std::variant<WholeCell, PrefixSelect>;

// The cell a static prefix starts at, fixed for as long as a wait on it lasts:
// one elaboration sealed; or a variable the running body declares, which lives
// as long as a call or a block and so has no place on the design hierarchy to
// be routed to (LRM 6.21) -- where it is a `ref` formal, what it watches is
// whatever its actual reports to (LRM 13.5.2).
using PrefixCell = std::variant<ValueTarget, ProceduralVarRef>;

// The longest static prefix of an access (LRM 11.5.3): the cell it names, and
// the part of that cell its constant selects reach.
struct StaticPrefix {
  PrefixCell cell;
  PrefixPart part;

  auto operator<=>(const StaticPrefix&) const -> std::strong_ordering = default;
};

// When a write a body makes lands: as the body runs, or as the update a
// nonblocking assignment schedules, in a region of its own (LRM 4.4.2.4,
// 10.4.2).
enum class WriteLands : std::uint8_t { kAsTheBodyRuns, kInTheNbaRegion };

// How much of the part it names a write reaches: all of it, or somewhere
// inside it -- past its longest static prefix into a value whose parts only a
// select states, at an index the body computes.
enum class WriteReach : std::uint8_t { kWhole, kSomewhereInside };

// The static prefix of a write a body makes, when the write lands and how much
// of the part the prefix names it reaches.
struct WrittenPart {
  StaticPrefix prefix;
  WriteLands lands{};
  WriteReach reach{};

  auto operator<=>(const WrittenPart&) const -> std::strong_ordering = default;
};

// Why what a body accesses cannot be stated, and the part of it that cannot,
// which is where the refusal is made.
struct UnreportableAccesses {
  std::string why;
  diag::SourceSpan span;

  auto operator==(const UnreportableAccesses&) const -> bool = default;
};

// The static prefixes of what a body's text reads and writes, which are the
// same however it runs, and so are stated where it is entered.
//
// A waited evaluation is handed `read_parts` from every function and
// construction it runs, beside what the body reaches through a handle, which
// it states as it reaches it (LRM 9.4.2). An `always_comb` / `always_latch`
// collects its implicit list from them once, before it first runs (LRM
// 9.2.2.2.1): it follows `calls` without running any body, and takes out what
// the body writes, `written_parts`, where a write reaches all of its part
// (exception b), and every static variable it declares, `declared_statics`
// (exception a). `calls` are the calls of functions the clause analyzes as
// functions -- never one made on a class object, which adds nothing to the
// list but its arguments, nor one through a virtual interface.
//
// A static process states to the run, before it runs, the writes of
// `written_parts` that land as its body runs, following the same calls, so the
// run can order the reactions those writes wake after it. A procedure that
// collects no implicit list states only those.
//
// `unreportable` says why the set cannot be stated, where the body reads,
// writes, declares or calls something no wait can watch yet. A body is
// compiled whether or not a wait reaches it, so that is not an error of the
// body's; it is raised where a wait or an implicit list asks what it reads,
// and what a process states of its writes then leaves the body out.
struct Accesses {
  std::vector<StaticPrefix> read_parts;
  std::vector<WrittenPart> written_parts;
  std::vector<StaticPrefix> declared_statics;
  std::vector<ExprId> calls;
  std::optional<UnreportableAccesses> unreportable;

  auto operator==(const Accesses&) const -> bool = default;
};

// What an entry of an explicit `@(...)` event control (LRM 9.4.2) waits for
// when its operand is a value: a change in it. `signal` is the expression the
// event is a change in the value of, `edge` the direction its least significant
// bit must take where one was written, and `cells` the storage elaboration
// sealed that it reads -- a change to any of which is a candidacy for the event
// rather than the event itself. What it reaches through a handle, an interface
// or a call is the expression's own nodes, found as an evaluation reaches them.
// Where the expression is itself the select naming a cell's part, that part's
// prefix is `signal`, so a reader can tell the part is the operand.
struct ValueChange {
  ExprId signal;
  support::EventEdge edge{};
  std::vector<StaticPrefix> cells;

  auto operator==(const ValueChange&) const -> bool = default;
};

// What an entry waits for when its operand is an event: a trigger of it (LRM
// 15.5.2), `@e` alone or `e` among the entries of a list. `event` is evaluated
// where the control is reached, and the wait is on the synchronization object
// it names then: an assignment to the event afterwards reaches only a later
// wait (LRM 15.5.5.1), and naming another element of an array of events is no
// occurrence (LRM 15.5.1).
struct NamedEventTrigger {
  ExprId event;

  auto operator==(const NamedEventTrigger&) const -> bool = default;
};

// One entry of an event control, `[edge] expression [iff condition]`, waiting
// for what the type of its operand makes an occurrence of it.
//
// `condition` is the LRM 9.4.2.3 `iff` qualifier: an occurrence is an event
// only while it holds. It is read where the occurrence happens, and what it
// reads is no part of what the entry is sensitive to, because the standard
// evaluates it then and not when the qualifier itself moves.
struct EventEntry {
  std::variant<ValueChange, NamedEventTrigger> occurrence;
  std::optional<ExprId> condition;

  auto operator==(const EventEntry&) const -> bool = default;
};

// `@(...)`: the wait ends at the first event of any entry, so the order the
// entries are written in means nothing.
struct EventControl {
  std::vector<EventEntry> entries;

  auto operator==(const EventControl&) const -> bool = default;
};

// LRM 9.4.2.2 `@*` / `@(*)`: the controlled statement waits on what its text
// reads.
struct ImplicitEventControl {
  std::vector<StaticPrefix> sensitivity_list;

  auto operator==(const ImplicitEventControl&) const -> bool = default;
};

// LRM 14.11 `##n`: wait for `count` occurrences of `event`, the event of the
// default clocking (LRM 14.12). Where `count` is zero the wait ends at once if
// the event has occurred in this time step and otherwise at its next
// occurrence.
struct CycleDelay {
  ExprId count;
  ExprId event;

  auto operator==(const CycleDelay&) const -> bool = default;
};

using TimingControl =
    std::variant<DelayControl, EventControl, ImplicitEventControl, CycleDelay>;

// LRM 9.4.5 `repeat (n) @(...)`: the effect waits for that many occurrences of
// the event. The grammar puts a repeat count only in front of an event control,
// and only where a whole `delay_or_event_control` may stand.
struct RepeatedEventControl {
  ExprId count;
  EventControl event;

  auto operator==(const RepeatedEventControl&) const -> bool = default;
};

// The landing is made on the instance the drive's target is reached on through
// a virtual interface (LRM 25.9): the one the member access `access` of the
// drive's target reaches, evaluated once, where the drive is reached, for both.
// `access` names that expression and does not hold it.
struct InstanceOfTarget {
  ExprId access;

  auto operator==(const InstanceOfTarget&) const -> bool = default;
};

using LandingReceiver = std::variant<RoutedObjectRef, InstanceOfTarget>;

// What lands a drive of an output of a block another scope published, on
// `receiver`.
struct PublishedLanding {
  ScopeClassId scope_class;
  PublishedCallableId callable;
  LandingReceiver receiver;

  auto operator==(const PublishedLanding&) const -> bool = default;
};

// What lands a synchronous drive: that of the reader's own scope, or one
// another scope published.
using ClockingLanding = std::variant<ClockingOutputLanding, PublishedLanding>;

// LRM 14.16 a synchronous drive, `cb.out[sel] <= [##n] value`: an effect due
// in the Re-NBA region of the slot the output's block names, once the drive
// has matured at the clocking event `cycles` occurrences on (none written is
// zero) and the output's skew has passed (LRM 14.4). The assignment's target is
// the output's driving variable, under whatever selects the drive wrote.
struct ClockingDriveControl {
  std::optional<ExprId> cycles;
  ClockingLanding landing;

  auto operator==(const ClockingDriveControl&) const -> bool = default;
};

// What names the slot an effect is due in, where the source wrote one: LRM
// A.6.5 `delay_or_event_control` -- the delay and event controls a statement
// may be prefixed with, plus the repeat form, which only this position admits
// -- or a synchronous drive's control. A nonblocking assignment (LRM 10.4.2)
// and a nonblocking event trigger (LRM 15.5.1) carry one of the first, and a
// synchronous drive is a nonblocking assignment carrying the second (LRM
// 14.16), which the standard writes alike.
using DelayOrEventControl = std::variant<
    DelayControl, EventControl, RepeatedEventControl, ClockingDriveControl>;

// The effect happens where the statement is reached.
struct ImmediateEffect {
  auto operator==(const ImmediateEffect&) const -> bool = default;
};

// The effect becomes a nonblocking update event, due in the NBA region of the
// slot `control` names, or its Re-NBA region for a synchronous drive (LRM
// 14.16) -- this one, where the source wrote none. Everything the
// effect needs is read where the statement is reached, and the procedure
// carries on without waiting for it (LRM 4.4.2.4, 9.4.5, 10.4.2, 15.5.1).
struct NonBlockingEffect {
  std::optional<DelayOrEventControl> control = std::nullopt;

  auto operator==(const NonBlockingEffect&) const -> bool = default;
};

// When an effect the source wrote as one statement actually happens. A
// procedural assignment and an event trigger each spell both alternatives, and
// the standard gives the second the same meaning in both.
using EffectTiming = std::variant<ImmediateEffect, NonBlockingEffect>;

}  // namespace lyra::hir
