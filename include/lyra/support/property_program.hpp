#pragma once

#include <cstdint>
#include <optional>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/id.hpp"
#include "lyra/base/id_range.hpp"

namespace lyra::support {

// A concurrent assertion's property, as the program one library engine runs
// for every assertion (Annex F): what the compiler states of the property's
// text, every bound a constant in it, and nothing of the design's own
// expressions. A Boolean the property reads is a condition the program names
// by number, and an assignment of a local variable, a call on a match or the
// binding of a recursive instance's arguments is an action named the same
// way; the attempt's closure answers each (LRM 16.14.6). A regular-expression
// library compiles a pattern to such a program for the same reason: the
// pattern is data, and the matcher is written once.
//
// The compiler builds the program and encodes it as machine integers the
// design carries as a constant; the library decodes it once where the
// assertion is installed. Both read this one declaration.

// The upper bound `$` (LRM 16.7): finite, but no number bounds it.
inline constexpr std::uint32_t kUnbounded = 0xFFFF'FFFF;

// Each id below counts within one program, which the compiler builds from one
// assertion's body.

// A node of the program's sequences, by its place among them.
struct SequenceNodeIdTag {
  static constexpr bool kStableWithinBody = true;
};
using SequenceNodeId = base::Id<SequenceNodeIdTag>;

// A node of the program's properties, by its place among them.
struct PropertyNodeIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PropertyNodeId = base::Id<PropertyNodeIdTag>;

// A Boolean the property reads, by the number the attempt's closure answers
// it under.
struct ConditionIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ConditionId = base::Id<ConditionIdTag>;

// What the attempt's closure runs on a context, by the number it runs it
// under.
struct ActionIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ActionId = base::Id<ActionIdTag>;

// Where a thread keeps the count of one counted repetition of a sequence it
// stands inside.
struct CountSlotIdTag {
  static constexpr bool kStableWithinBody = true;
};
using CountSlotId = base::Id<CountSlotIdTag>;

// A clocking event whose ticks the property reads or counts at, by its place
// among them.
struct ClockIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ClockId = base::Id<ClockIdTag>;

// The clock an attempt of the property begins at a tick of (LRM 16.16.1).
inline constexpr ClockId kLeadingClock{0};

// A set of local variables two contexts are compared on, by the number the
// attempt's closure compares them under.
struct LiveLocalsIdTag {
  static constexpr bool kStableWithinBody = true;
};
using LiveLocalsId = base::Id<LiveLocalsIdTag>;

// A program runs over the time steps of the simulation. A node that reads or
// counts names the clock it does so at: a thread arriving at a step where that
// clock does not tick waits there for the first at which it does (Annex F.5.1),
// and what the node says of ticks is said of that clock's from there on. With
// one clock only its ticks are steps, so the step after a tick is the next tick
// (LRM 16.13.1).
//
// Where a thread goes once a node has passed it on: to `to`, at the step the
// node passed it at, or at the next (`##1`). A thread arriving at a match has
// matched at that step.
struct SequenceEdge {
  SequenceNodeId to;
  bool next_step = false;
};

// A Boolean, read at the tick a thread arrives (LRM 16.7).
struct TestNode {
  ClockId clock;
  ConditionId condition;
  std::vector<SequenceEdge> then;
};

// `##[min:max]` (LRM 16.7): the thread passes on at each tick from `min` to
// `max` after the tick it arrives, reading nothing of the letter there. A
// thread here holds the range of tick counts every way it reached the node
// has, which is what keeps a wide window one thread.
struct DelayNode {
  ClockId clock;
  std::uint32_t min = 0;
  std::uint32_t max = 0;
  std::vector<SequenceEdge> then;
};

// Which ticks a counted repetition of a Boolean counts, and when it passes
// the thread on (LRM 16.9.2). Each counts the ticks its condition holds and
// passes on after reading it: a consecutive repetition ends where it fails, a
// goto repetition passes on only at a tick it holds, and a nonconsecutive one
// at every tick its count is in range.
enum class CountKind : std::uint8_t {
  kConsecutive,
  kGoto,
  kNonconsecutive,
};

// A count of a Boolean's matches, from `min` to `max` (LRM 16.9.2), as one
// node whatever the bounds, `min` at least 1 for every kind but a
// nonconsecutive repetition. A thread here holds the range of counts every way
// it reached the node has, as a delay does.
struct CountNode {
  ClockId clock;
  CountKind kind = CountKind::kConsecutive;
  ConditionId condition;
  std::uint32_t min = 0;
  std::uint32_t max = 0;
  std::vector<SequenceEdge> then;
};

// Every way on from here, taken at once: an `or`, or a branch a nullable
// operand leaves open.
struct ForkNode {
  std::vector<SequenceEdge> then;
};

// A counted repetition of a sequence longer than one tick begins: its count
// slot starts at nothing.
struct RepeatStartNode {
  CountSlotId slot;
  std::vector<SequenceEdge> then;
};

// An iteration of a counted repetition has matched (LRM 16.9.2): its count
// rises, saturating at `min` where `max` is unbounded, and the thread leaves
// where `min` iterations are done and starts another where fewer than `max`
// are.
struct RepeatEndNode {
  CountSlotId slot;
  std::uint32_t min = 0;
  std::uint32_t max = 0;
  std::vector<SequenceEdge> leave;
  std::vector<SequenceEdge> again;
};

// A match item, or the setting of the local variables a sequence declares as a
// thread enters it, run on the thread's own context (LRM 16.10, 16.11).
struct ActionNode {
  ActionId action;
  std::vector<SequenceEdge> then;
};

// The sequence a thread follows has matched at this tick.
struct MatchNode {};

// `intersect` (LRM 16.9.6): both operands start at the tick a thread arrives,
// each on a copy of its context, and every pair of their matches at one tick
// goes on as one thread whose context joins the two, the left one's taking
// what the right one assigned (Annex F.5.5).
struct IntersectNode {
  SequenceNodeId left;
  SequenceNodeId right;
  std::optional<ActionId> join;
  std::vector<SequenceEdge> then;
};

// `and` (LRM 16.9.5): both operands start at the tick a thread arrives, each on
// a copy of its context, and a match of one waits for the other's, so every
// pair of their matches goes on at the later one's tick, joined as an
// `intersect` joins. An operand admitting an empty match stands matched from
// the moment the thread arrives.
struct AndNode {
  SequenceNodeId left;
  SequenceNodeId right;
  std::optional<ActionId> join;
  bool left_matches_empty = false;
  bool right_matches_empty = false;
  std::vector<SequenceEdge> then;
};

// `first_match` (LRM 16.9.8): its operand starts at the tick a thread arrives,
// and only the matches of the first tick it matches at go on.
struct FirstMatchNode {
  SequenceNodeId operand;
  std::vector<SequenceEdge> then;
};

using SequenceNode = std::variant<
    TestNode, DelayNode, CountNode, ForkNode, RepeatStartNode, RepeatEndNode,
    ActionNode, MatchNode, IntersectNode, AndNode, FirstMatchNode>;

// Where a thread can go on to from `node` within the sequence it is in. The
// operands of an `intersect`, an `and` or a `first_match` are sequences of
// their own, whose matches the operator takes, and a match goes on nowhere.
[[nodiscard]] auto SuccessorsOf(const SequenceNode& node)
    -> std::vector<SequenceEdge>;

// A sequence used as a property (LRM 16.12.2): it holds where it has matched,
// and a weak one also while a match may still come.
struct SequenceProperty {
  SequenceNodeId start;
  bool strong = false;
};

// `not` (LRM 16.12.3).
struct NotProperty {
  PropertyNodeId operand;
};

// `and`, `or`, `implies` and `iff` (LRM 16.12.4, 16.12.5, 16.12.8).
enum class Connective : std::uint8_t {
  kAnd,
  kOr,
  kImplies,
  kIff,
};

struct ConnectiveProperty {
  Connective connective = Connective::kAnd;
  PropertyNodeId lhs;
  PropertyNodeId rhs;
};

// `|->` (LRM 16.12.7): an instance of the consequent starts at each match of
// the antecedent, on that match's context. `|=>` is `|->` with the antecedent
// followed by one more tick, or where a clocking event stands in either
// operand, by one more step (Annex F.3.4.3.3).
struct ImplicationProperty {
  SequenceNodeId antecedent;
  PropertyNodeId consequent;
};

// `nexttime[count]` and `s_nexttime[count]` (LRM 16.12.10). An instance of it,
// as of a range and an `until`, starts at a tick of its clock.
struct NextTimeProperty {
  ClockId clock;
  PropertyNodeId operand;
  std::uint32_t count = 0;
  bool strong = false;
};

// How many of a range's instances have to hold: every one, as `always` asks,
// or one, as `eventually` does.
enum class Quantifier : std::uint8_t {
  kEvery,
  kSome,
};

// `always`, `always[min:max]` and `s_always[min:max]` (LRM 16.12.11), and
// `s_eventually`, `s_eventually[min:max]` and `eventually[min:max]` (LRM
// 16.12.13): an instance of the operand at every tick of the range, as many of
// which have to hold as `quantifier` says. Each is the other's dual (Annex
// F.3.4.3.9).
struct RangeProperty {
  ClockId clock;
  Quantifier quantifier = Quantifier::kEvery;
  PropertyNodeId operand;
  std::uint32_t min = 0;
  std::uint32_t max = 0;
  bool strong = false;
};

// `until` and `s_until` (LRM 16.12.12): an instance of each operand at every
// tick until the right one holds. `until_with` and `s_until_with` reach here
// with the right operand already the conjunction of both, and are nonvacuous
// by the left operand alone (LRM 16.14.8 x, y).
struct UntilProperty {
  ClockId clock;
  PropertyNodeId lhs;
  PropertyNodeId rhs;
  bool strong = false;
  bool nonvacuous_by_lhs = false;
};

// `accept_on`, `reject_on` and their synchronous forms (LRM 16.12.14): where
// the condition holds while the operand is evaluated, the property holds, or
// fails, at once. A synchronous one names a clock and reads the condition at
// each tick of it; an asynchronous one names none and reads it at every step
// and between them.
struct AbortProperty {
  std::optional<ClockId> clock;
  ConditionId condition;
  PropertyNodeId operand;
  bool accept = false;
};

// `if`-`else` (LRM 16.12.6): the condition, read at the step the property
// starts, selects an operand. It starts at a tick of the clock it is written
// under. Without `else`, a false condition holds vacuously. `case` reaches here
// as a chain of these (LRM 16.12.16).
struct IfProperty {
  ConditionId condition;
  PropertyNodeId then;
  std::optional<PropertyNodeId> otherwise;
};

// An instance of a property declaring local variables starts (LRM 16.10): the
// action sets them on a copy of the context it starts on, its formals from
// their actuals and then its declarations, and the operand is evaluated on
// that copy. A recursive instance (LRM 16.12.17) is this node with the
// property it repeats as the operand.
struct ActionProperty {
  ActionId action;
  PropertyNodeId operand;
};

using PropertyNode = std::variant<
    SequenceProperty, NotProperty, ConnectiveProperty, ImplicationProperty,
    NextTimeProperty, RangeProperty, UntilProperty, AbortProperty, IfProperty,
    ActionProperty>;

struct PropertyProgram {
  // The identities of the program's sequence nodes, each naming the node at
  // its place in `sequences`.
  [[nodiscard]] auto SequenceIds() const -> base::IdRange<SequenceNodeId> {
    return base::IdRange<SequenceNodeId>{
        static_cast<std::uint32_t>(sequences.size())};
  }

  std::vector<SequenceNode> sequences;
  std::vector<PropertyNode> properties;
  // How many clocks the property reads or counts at. The first is its leading
  // clock, at whose ticks attempts begin (LRM 16.16.1).
  std::uint32_t clock_count = 1;
  // For each condition, whether it reads only what every attempt of the
  // assertion reads alike -- no local variable and no value a procedural
  // assertion saved (LRM 16.14.6.1) -- so one answer at a tick serves them all.
  std::vector<bool> shared_conditions;
  // Whether the disable condition reads only what every attempt reads alike,
  // so one answer at a moment discards them all or none (LRM 16.12). A
  // property spec with no disable condition has one no attempt is disabled by.
  bool shared_disable = false;
  // The property the assertion states.
  PropertyNodeId root;
  // How many counted repetitions of a sequence a thread can stand inside at
  // once, each keeping its count in a slot of its own.
  std::uint32_t count_slots = 0;
  // Whether the property declares local variables (LRM 16.10), so each thread
  // and each instance holds a context of them.
  bool has_context = false;
  // For each sequence node, the set of local variables some later read can
  // still see from there, where there is any. Two partial matches at one node
  // are one where they agree on those (Annex F.5.2); a value no later read
  // sees keeps nothing apart.
  std::vector<std::optional<LiveLocalsId>> live_locals;
};

// Whether `program` is a one-tick property: every attempt has its answer at
// the tick it starts, since the property reads at one clock, no operator of it
// reaches past that tick and no local variable carries a value from one of its
// parts to another. Such a property is a test of one tick's sampled values, as
// an immediate assertion's expression is a test of the values it reads (LRM
// 16.3), so generated code answers it: a function its clock's process calls,
// for a static assertion, and otherwise the attempt's closure
// (`AttemptEvent::kOneTickOutcome`). The compiler that writes that code and the
// library that calls the closure both ask this.
[[nodiscard]] auto IsOneTickProperty(const PropertyProgram& program) -> bool;

// What every attempt of a property is where it is one obligation: the trigger
// read at the tick the attempt begins decides whether it binds, and a bound
// attempt holds at the first tick from `min` to `max` ticks after that one
// where the target holds (LRM 16.7), and fails at the window's end without
// one; `max` may be `kUnbounded`. A sequence with no trigger, `##[m:n] b`,
// binds every attempt. An unbound attempt of an implication, `a |-> ##[m:n]
// b`, succeeds vacuously (LRM 16.12.7); one of a sequence, `a ##[m:n] b`,
// fails (LRM 16.12.2). One still bound when the run ends holds where the
// window is weak and fails where it is strong (Annex F.5.3.1), unless the run
// ends before the tick its antecedent's match ends at, `antecedent_ends` after
// the trigger's -- the next for `a |=> b` (Annex F.3.4.3.3) -- where nothing
// has implied the target yet and it holds vacuously.
struct Obligation {
  std::optional<ConditionId> trigger;
  ConditionId target;
  std::uint32_t min = 0;
  std::uint32_t max = 0;
  bool implied = false;
  std::uint32_t antecedent_ends = 0;
  bool strong = false;
};

// The obligation every attempt of `program` is, where it is one whose
// Booleans every attempt reads alike at one clock, and whose window reaches
// past the tick the attempt begins (one that does not is a one-tick property,
// `IsOneTickProperty`). The attempts of such a property differ only by the
// tick each began at and what its control allowed then, so the library keeps
// them as that and nothing more.
[[nodiscard]] auto ObligationOf(const PropertyProgram& program)
    -> std::optional<Obligation>;

// The program as the machine integers a design carries, and back. Decoding
// refuses what no encoding wrote, as a compiler bug.
[[nodiscard]] auto EncodePropertyProgram(const PropertyProgram& program)
    -> std::vector<std::int64_t>;
[[nodiscard]] auto DecodePropertyProgram(std::span<const std::int64_t> encoded)
    -> PropertyProgram;

}  // namespace lyra::support
