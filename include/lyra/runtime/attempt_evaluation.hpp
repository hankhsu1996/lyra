#pragma once

#include <compare>
#include <cstdint>
#include <map>
#include <memory>
#include <vector>

#include "lyra/base/pool_id.hpp"
#include "lyra/support/property_answer.hpp"
#include "lyra/support/property_program.hpp"

namespace lyra::runtime {

// A local variable context of an evaluation, by the number the evaluation
// gives it while some thread or instance holds it.
struct ContextId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const ContextId&) const -> std::strong_ordering = default;
};

// What an evaluation asks of the code it evaluates a property of: the
// design's own Booleans and assignments, which only generated code can read
// and write (LRM 16.14.6). A local variable context is a value that code
// holds, numbered by the evaluation, which says when one starts, is copied,
// and is compared with another: two threads agreeing on every local variable a
// later read can see have the same future and are one (Annex F.5.2).
class PropertyHost {
 public:
  // Whether `condition` holds at this tick, read on `context` where it reads a
  // local variable.
  virtual auto Holds(support::ConditionId condition, ContextId context)
      -> bool = 0;
  // Runs `action` on `context`, reading `other` where it joins two contexts
  // or binds a recursive instance's arguments from its caller's.
  virtual void Act(
      support::ActionId action, ContextId context, ContextId other) = 0;
  // Context `context` starts with every local variable unassigned.
  virtual void StartContext(ContextId context) = 0;
  // Context `to` becomes a copy of context `from`.
  virtual void CopyContext(ContextId from, ContextId to) = 0;
  // Whether two contexts hold the same values, bit for bit, in each local
  // variable of the set `live` names.
  virtual auto SameContext(
      support::LiveLocalsId live, ContextId lhs, ContextId rhs) -> bool = 0;

 protected:
  PropertyHost() = default;
  PropertyHost(const PropertyHost&) = default;
  auto operator=(const PropertyHost&) -> PropertyHost& = default;
  PropertyHost(PropertyHost&&) = default;
  auto operator=(PropertyHost&&) -> PropertyHost& = default;
  ~PropertyHost() = default;
};

// What a property has come to (Annex F.5.3.2), and whether the evaluation is
// nonvacuous (LRM 16.14.8).
struct PropertyOutcome {
  support::PropertyAnswer answer = support::PropertyAnswer::kPending;
  bool nonvacuous = false;
};

// A property's program, with what every evaluation of it reads and none needs
// to work out again: for each node of its sequences, whether a partial match
// standing there reaches a match of the sequence it is in when the trace goes
// on with letters satisfying every Boolean (Annex F.5.3.1's T). That is what a
// sequence's answer reads before it has matched: a weak one holds on the trace
// so far only where one does. One that does not may still be running, ahead of
// an `intersect` whose operands cannot match at one tick (LRM 16.9.6).
//
// Whether an `intersect` entered and part way through still joins on such
// letters depends only on where the partial matches inside it stand, so the
// answer is kept by that description as evaluations find it, up to a budget.
// The evaluations of one property run on one thread, so they share it
// unguarded.
struct PreparedProperty {
  support::PropertyProgram program;
  std::vector<bool> can_end;
  mutable std::map<std::vector<std::uint32_t>, bool> frame_joins;
};

auto Prepare(support::PropertyProgram program) -> PreparedProperty;

// The evaluation one attempt of a property carries (LRM 16.14.1), run over
// the property's program from the tick the attempt starts at: the threads of
// every sequence in progress, each a place in a sequence with the counts and
// the context it holds (Annex F.5.5), and the instances of every property in
// progress, one per start where the property quantifies over starts -- each
// match of an implication's antecedent, each tick of `always` or `until` --
// whose answers combine as Annex F.5.3 combines them.
class AttemptEvaluation {
 public:
  explicit AttemptEvaluation(const PreparedProperty& property);

  AttemptEvaluation(const AttemptEvaluation&) = delete;
  auto operator=(const AttemptEvaluation&) -> AttemptEvaluation& = delete;
  AttemptEvaluation(AttemptEvaluation&&) noexcept;
  auto operator=(AttemptEvaluation&&) noexcept -> AttemptEvaluation&;
  ~AttemptEvaluation();

  // One tick of the clock: the first starts the property.
  void Tick(PropertyHost& host);

  // The time step moved between ticks: an asynchronous abort reads its
  // condition (LRM 16.12.14).
  void TestAborts(PropertyHost& host);

  // What the property has come to on the ticks so far.
  [[nodiscard]] auto Outcome() const -> PropertyOutcome;

 private:
  friend auto Prepare(support::PropertyProgram program) -> PreparedProperty;

  struct State;
  std::unique_ptr<State> state_;
};

}  // namespace lyra::runtime
