#pragma once

#include <cstdint>
#include <optional>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/id.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::hir {

struct SequenceExprIdTag {
  static constexpr bool kStableWithinBody = true;
};
using SequenceExprId = base::Id<SequenceExprIdTag>;

struct PropertyExprIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PropertyExprId = base::Id<PropertyExprIdTag>;

struct SequenceInstantiationIdTag {
  static constexpr bool kStableWithinBody = true;
};
using SequenceInstantiationId = base::Id<SequenceInstantiationIdTag>;

struct PropertyInstantiationIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PropertyInstantiationId = base::Id<PropertyInstantiationIdTag>;

// A clock of an assertion, by its place among the clocking events its property
// names.
struct AssertionClockIdTag {
  static constexpr bool kStableWithinBody = true;
};
using AssertionClockId = base::Id<AssertionClockIdTag>;

// A window of clock ticks, counted from the tick a sequence element is measured
// against (LRM 16.7). A window whose upper bound is `$` has no `max`: it is
// finite, but no number bounds it.
struct TickRange {
  std::uint32_t min = 1;
  std::optional<std::uint32_t> max = 1;

  auto operator==(const TickRange&) const -> bool = default;
};

// A Boolean expression, which matches over the single tick where it holds (LRM
// 16.7). What it is read against is the sampled value of each variable it names
// (LRM 16.5.1).
struct SequenceBoolean {
  ExprId condition;

  auto operator==(const SequenceBoolean&) const -> bool = default;
};

// `s1 ##[m:n] s2`: `s2` begins somewhere between m and n ticks after `s1` ends,
// where a delay of 0 makes the two share that tick (LRM 16.7). The form written
// with no left operand, `##[m:n] s2`, has no head, and measures the delay from
// the tick the sequence begins at.
struct SequenceDelay {
  std::optional<SequenceExprId> head;
  SequenceExprId tail;
  TickRange delay;

  auto operator==(const SequenceDelay&) const -> bool = default;
};

// `s[*m:n]`: the operand matches at successive ticks, end point to start point,
// between m and n times over (LRM 16.9.2).
struct SequenceRepetition {
  SequenceExprId body;
  TickRange count;

  auto operator==(const SequenceRepetition&) const -> bool = default;
};

// The two repetitions written only on a Boolean (LRM 16.9.2): `b[->m:n]` ends
// at a tick where b holds for the m-th to n-th time, and `b[=m:n]` at any tick
// from there until b holds once more.
enum class BooleanRepetition : std::uint8_t {
  kGoto,
  kNonconsecutive,
};

struct SequenceBooleanRepetition {
  ExprId condition;
  BooleanRepetition kind;
  TickRange count;

  auto operator==(const SequenceBooleanRepetition&) const -> bool = default;
};

// The operators composing two sequences that start at the same tick (LRM
// 16.9.5, 16.9.6, 16.9.7, 16.9.10).
enum class SequenceOperator : std::uint8_t {
  kAnd,
  kIntersect,
  kOr,
  kWithin,
};

struct SequenceBinary {
  SequenceOperator op;
  SequenceExprId lhs;
  SequenceExprId rhs;

  auto operator==(const SequenceBinary&) const -> bool = default;
};

// `b throughout s`: a match of s at every tick of which b holds (LRM 16.9.9).
struct SequenceThroughout {
  ExprId condition;
  SequenceExprId sequence;

  auto operator==(const SequenceThroughout&) const -> bool = default;
};

// `first_match(s)`: the matches of s that end at the first tick any does (LRM
// 16.9.8).
struct SequenceFirstMatch {
  SequenceExprId sequence;

  auto operator==(const SequenceFirstMatch&) const -> bool = default;
};

// One item attached to a sequence's match, and whether running it can stop, as
// a statement of an action block can: a call of a task can (LRM 13.3, 16.11).
struct MatchItem {
  ExprId expr;
  bool can_stop = false;

  auto operator==(const MatchItem&) const -> bool = default;
};

// `(s, item, ...)`: at the end of each match of s the items run in the order
// written, each an assignment or an increment of a local variable, or a
// subroutine call made in the Reactive region as an action block's is (LRM
// 16.10, 16.11). What an item reads is read as of the match.
struct SequenceMatchItems {
  SequenceExprId sequence;
  std::vector<MatchItem> items;

  auto operator==(const SequenceMatchItems&) const -> bool = default;
};

// A formal of a sequence or property that is a local variable, and the actual
// an instance writes for it, converted to the formal's type (LRM 16.10).
struct LocalArgument {
  ProceduralVarId formal;
  ExprId actual;

  auto operator==(const LocalArgument&) const -> bool = default;
};

// An instance of a named sequence (LRM 16.8): it enters the declaration
// instantiated with the actuals of its formals that are not local variables
// substituted (Annex F.4.1), each formal that is a local variable set to the
// actual written here, every actual read before any formal is set, as a call's
// arguments are (LRM 16.10). At the end of each match, `outputs` hand the value
// of each `inout` or `output` formal back to the actual written for it (LRM
// 16.8.2).
struct SequenceInstance {
  SequenceInstantiationId instantiation;
  std::vector<LocalArgument> arguments;
  std::vector<ExprId> outputs;

  auto operator==(const SequenceInstance&) const -> bool = default;
};

// `@(event) s`: the ticks s is read and counted at are those of `clock`, up to
// a clocking event within it (LRM 16.13.3). An event that is the clock already
// in force changes nothing and has no node.
struct SequenceClocking {
  AssertionClockId clock;
  SequenceExprId operand;

  auto operator==(const SequenceClocking&) const -> bool = default;
};

using SequenceExprData = std::variant<
    SequenceBoolean, SequenceDelay, SequenceRepetition,
    SequenceBooleanRepetition, SequenceBinary, SequenceThroughout,
    SequenceFirstMatch, SequenceMatchItems, SequenceInstance, SequenceClocking>;

struct SequenceExpr {
  SequenceExprData data;
  source::SpanId span;

  auto operator==(const SequenceExpr&) const -> bool = default;
};

// Whether a property needs what it waits for to come before the run ends, or
// holds where the run ends first (LRM 16.12.2, 16.12.10). The source may write
// neither for a sequence standing as a property, and then the assertion
// statement decides: an obligation reads its sequence weakly and a coverage
// goal reads it strongly.
enum class Strength : std::uint8_t {
  kWeak,
  kStrong,
};

struct PropertySequence {
  SequenceExprId sequence;
  Strength strength;

  auto operator==(const PropertySequence&) const -> bool = default;
};

// Where the consequent's evaluation starts, relative to the end point of the
// antecedent match that triggered it: at that same tick for `|->` and `#-#`,
// and at the next one for `|=>` and `#=#` (LRM 16.12.7, 16.12.9).
enum class ConsequentStart : std::uint8_t {
  kSameTick,
  kNextTick,
};

// `s |-> p` and `s |=> p`: the consequent is evaluated once for every match of
// the antecedent, and the implication holds when every one of those evaluations
// does -- including vacuously, when the antecedent never matches at all (LRM
// 16.12.7).
struct PropertyImplication {
  SequenceExprId antecedent;
  PropertyExprId consequent;
  ConsequentStart start;

  auto operator==(const PropertyImplication&) const -> bool = default;
};

// `s #-# p` and `s #=# p`: some match of the antecedent is followed by the
// consequent holding from where the match ends, or from the tick after (LRM
// 16.12.9). The dual of an implication, which asks it of every match.
struct PropertyFollowedBy {
  SequenceExprId antecedent;
  PropertyExprId consequent;
  ConsequentStart start;

  auto operator==(const PropertyFollowedBy&) const -> bool = default;
};

// `not p`: true where its operand is false (LRM 16.12.3). Each sequence under
// it keeps the strength written for it, and negation exchanges what that
// strength asks.
struct PropertyNot {
  PropertyExprId operand;

  auto operator==(const PropertyNot&) const -> bool = default;
};

// The connectives combining two properties evaluated from the same start (LRM
// 16.12.4, 16.12.5, 16.12.8).
enum class PropertyConnective : std::uint8_t {
  kAnd,
  kOr,
  kImplies,
  kIff,
};

struct PropertyBinary {
  PropertyConnective connective;
  PropertyExprId lhs;
  PropertyExprId rhs;

  auto operator==(const PropertyBinary&) const -> bool = default;
};

// `if (b) p1 else p2`: the condition is read where the property starts, and the
// property is then the arm it selects. With no else, a false condition makes
// it true (LRM 16.12.6).
struct PropertyConditional {
  ExprId condition;
  PropertyExprId then_property;
  std::optional<PropertyExprId> else_property;

  auto operator==(const PropertyConditional&) const -> bool = default;
};

struct PropertyCaseItem {
  std::vector<ExprId> labels;
  PropertyExprId property;

  auto operator==(const PropertyCaseItem&) const -> bool = default;
};

// `case (e) ... endcase` over properties: the subject is read where the
// property starts and compared with the labels as a case statement compares
// them (LRM 12.5), and the property is the first matching item's, otherwise
// the default's; with neither it is true (LRM 16.12.16).
struct PropertyCase {
  ExprId subject;
  std::vector<PropertyCaseItem> items;
  std::optional<PropertyExprId> default_property;

  auto operator==(const PropertyCase&) const -> bool = default;
};

// `nexttime[n] p` and `s_nexttime[n] p`: p, evaluated from n ticks on (LRM
// 16.12.10).
struct PropertyNextTime {
  PropertyExprId operand;
  std::uint32_t count;
  Strength strength;

  auto operator==(const PropertyNextTime&) const -> bool = default;
};

// The operators evaluating a property from the ticks of a range: `always[m:n]
// p` and `s_always[m:n] p` from every tick of it, `always p` being
// `always[0:$] p` (LRM 16.12.11); `eventually[m:n] p` and `s_eventually[m:n]
// p` from some tick of it, `s_eventually p` being `s_eventually[0:$] p` (LRM
// 16.12.13).
enum class PropertyRangeOperator : std::uint8_t {
  kAlways,
  kEventually,
};

struct PropertyRange {
  PropertyRangeOperator op;
  PropertyExprId operand;
  TickRange range;
  Strength strength;

  auto operator==(const PropertyRange&) const -> bool = default;
};

// `p until q` and its forms (LRM 16.12.12): p holds at every tick before the
// one at which q holds, and through that tick where the form overlaps
// (`until_with`, `s_until_with`).
struct PropertyUntil {
  PropertyExprId lhs;
  PropertyExprId rhs;
  Strength strength;
  bool overlapping;

  auto operator==(const PropertyUntil&) const -> bool = default;
};

// What an abort condition settles a property to (LRM 16.12.14): `accept_on`
// makes it hold, `reject_on` makes it fail.
enum class AbortOutcome : std::uint8_t {
  kAccept,
  kReject,
};

// `accept_on(b) p`, `reject_on(b) p` and their `sync_` forms (LRM 16.12.14):
// where b holds while p is evaluated, the property is settled at once. b is
// read from sampled values; an asynchronous one at every time step, so what it
// reads is watched for change, and a synchronous one only at the ticks of the
// clock, where nothing is watched.
struct PropertyAbort {
  ExprId condition;
  std::vector<StaticPrefix> sensitivity;
  AbortOutcome outcome;
  bool synchronous;
  PropertyExprId operand;

  auto operator==(const PropertyAbort&) const -> bool = default;
};

// An instance of a named property (LRM 16.12), entering its instantiation as
// a sequence instance does. A recursive property's own instances enter the
// instantiation they stand within, or where they stand under another clock, the
// one of that clock (LRM 16.12.17); its Restriction 4 keeps the actuals
// substituted along a recursion to finitely many, so the instantiations a
// recursion enters are finitely many too.
struct PropertyInstance {
  PropertyInstantiationId instantiation;
  std::vector<LocalArgument> arguments;

  auto operator==(const PropertyInstance&) const -> bool = default;
};

// `@(event) p`: a clocking event over a property, as one over a sequence is.
struct PropertyClocking {
  AssertionClockId clock;
  PropertyExprId operand;

  auto operator==(const PropertyClocking&) const -> bool = default;
};

using PropertyExprData = std::variant<
    PropertySequence, PropertyImplication, PropertyFollowedBy, PropertyNot,
    PropertyBinary, PropertyConditional, PropertyCase, PropertyNextTime,
    PropertyRange, PropertyUntil, PropertyAbort, PropertyInstance,
    PropertyClocking>;

struct PropertyExpr {
  PropertyExprData data;
  source::SpanId span;

  auto operator==(const PropertyExpr&) const -> bool = default;
};

// A declaration of a named sequence or property with the actuals of its
// formals that are not local variables substituted, as a template's
// specialization is its pattern with the template arguments substituted: what
// each instance entering it runs. The local variables it declares exist only
// inside it, and each entry has its own copy of them (LRM 16.10); their
// declaration assignments run on entry once the formals are set, then the body.
// The body is written under the clock in force where the instances entering it
// stand (LRM 16.13.3).
struct SequenceInstantiation {
  std::vector<ProceduralVarId> locals;
  std::vector<ExprId> initializers;
  SequenceExprId body;

  auto operator==(const SequenceInstantiation&) const -> bool = default;
};

struct PropertyInstantiation {
  std::vector<ProceduralVarId> locals;
  std::vector<ExprId> initializers;
  PropertyExprId body;

  auto operator==(const PropertyInstantiation&) const -> bool = default;
};

// The condition whose truth preempts an evaluation attempt (LRM 16.12), and
// what it is watched through. Two things separate it from everything else an
// assertion reads, and the second is what makes it carry a sensitivity of its
// own: it is read on current values rather than sampled ones, and it is tested
// across the whole interval from the start of an attempt to its end rather than
// at that interval's ticks. Watching for a change is the only way to see a
// condition that rises and falls between two ticks.
struct DisableCondition {
  ExprId condition;
  std::vector<StaticPrefix> sensitivity;

  auto operator==(const DisableCondition&) const -> bool = default;
};

// A property together with what it is evaluated against (LRM 16.12): the
// clocking events its parts are under, each distinct one once, and the
// condition that preempts an attempt. The first clock is the one flowing into
// the body, inferred where the source writes none over the whole of it (LRM
// 16.14.6, 14.12). Where a body has none flowing into it, every part of it is
// under a clock it names itself, and the first is only the first named.
struct PropertySpec {
  base::Arena<ClockingEvent, AssertionClockId> clocks;
  std::optional<DisableCondition> disable;
  PropertyExprId body;

  auto operator==(const PropertySpec&) const -> bool = default;
};

}  // namespace lyra::hir
