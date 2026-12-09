#pragma once

#include <compare>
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

// A leaf reads the whole of its cell.
struct WatchedWhole {
  auto operator<=>(const WatchedWhole&) const -> std::strong_ordering = default;
};

// A leaf reads the part of its cell the source selected: the longest static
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
struct WatchedSelect {
  ExprId prefix;
  base::ComponentIndex place;

  auto operator<=>(const WatchedSelect&) const
      -> std::strong_ordering = default;
};

using WatchedPart = std::variant<WatchedWhole, WatchedSelect>;

// Where a read set's storage is, fixed for as long as a wait on it lasts: a
// cell elaboration sealed; or a variable the running body declares, which lives
// as long as a call or a block and so has no place on the design hierarchy to
// be routed to (LRM 6.21) -- where it is a `ref` formal, what it watches is
// whatever its actual reports to (LRM 13.5.2).
using WatchedStorage = std::variant<ValueTarget, ProceduralVarRef>;

// One cell of a read set, and which part of it the read reaches.
struct SensitivityEntry {
  WatchedStorage cell;
  WatchedPart part;

  auto operator<=>(const SensitivityEntry&) const
      -> std::strong_ordering = default;
};

// Why what a body reads cannot be stated, and the part of it that cannot, which
// is where the refusal is made.
struct UnreportableReads {
  std::string why;
  diag::SourceSpan span;

  auto operator==(const UnreportableReads&) const -> bool = default;
};

// The cells a body's text reads, which are the same however it runs, and so
// are stated where it is entered.
//
// A waited evaluation is handed these from every function and construction it
// runs, beside what the body reaches through a handle, which it states as it
// reaches it (LRM 9.4.2). An `always_comb` / `always_latch` collects its
// implicit list from them once, before it first runs (LRM 9.2.2.2.1): it
// follows `calls` without running any body, and takes out `excluded` -- what
// the body writes (exception b) and every static variable it declares
// (exception a). `calls` are the calls of functions the clause analyzes as
// functions -- never one made on a class object, which adds nothing to the
// list but its arguments, nor one through a virtual interface.
//
// `unreportable` says why the set cannot be stated, where the body reads,
// writes, declares or calls something no wait can watch yet. A body is
// compiled whether or not a wait reaches it, so that is not an error of the
// body's; it is raised where a wait asks.
struct Reads {
  std::vector<SensitivityEntry> cells;
  std::vector<SensitivityEntry> excluded;
  std::vector<ExprId> calls;
  std::optional<UnreportableReads> unreportable;

  auto operator==(const Reads&) const -> bool = default;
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
  std::vector<SensitivityEntry> cells;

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
  std::vector<SensitivityEntry> sensitivity_list;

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
