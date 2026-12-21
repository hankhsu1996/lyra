#pragma once

#include <compare>
#include <cstdint>
#include <map>
#include <memory>
#include <optional>
#include <vector>

#include "lyra/base/pool_id.hpp"
#include "lyra/support/property_answer.hpp"
#include "lyra/support/property_program.hpp"

namespace lyra::runtime {

// A local variable context, by the number the evaluations sharing its host
// give it while some thread or instance holds it.
struct ContextId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const ContextId&) const -> std::strong_ordering = default;
};

// What an evaluation asks of the code it evaluates a property of: the
// design's own Booleans and assignments, which only generated code can read
// and write (LRM 16.14.6). A local variable context is a value that code
// holds, numbered by the evaluations sharing it, which say when one starts, is
// copied, and is compared with another: two threads agreeing on every local
// variable a later read can see have the same future and are one (Annex F.5.2).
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

// The numbers of the local variable contexts live in the evaluations of one
// body's properties, with how many hold each. Generated code keeps each local
// variable's values in storage of the body indexed by these numbers (LRM
// 16.10), so a number means something only beside that storage, and the two
// live together, as long as the body's other static storage: every attempt of
// every assertion and expect statement of the body numbers its contexts here,
// whichever attempt it is and however the attempts overlap. A number freed is
// given out again, so the storage follows the contexts live at once and stops
// growing once that count has reached its largest, as a regular-expression
// engine's cache keeps its threads' storage from one search to the next.
class LocalContexts {
 public:
  // A number no thread holds, held by one.
  auto Allocate() -> ContextId {
    if (!free_.empty()) {
      const ContextId context = free_.back();
      free_.pop_back();
      holders_[context.value] = 1;
      return context;
    }
    const ContextId context{static_cast<std::uint32_t>(holders_.size())};
    holders_.push_back(1);
    return context;
  }

  void Share(ContextId context) {
    ++holders_[context.value];
  }

  void Release(ContextId context) {
    if (--holders_[context.value] == 0) free_.push_back(context);
  }

  // Whether `context` has one holder, who may write it in place.
  [[nodiscard]] auto HeldOnce(ContextId context) const -> bool {
    return holders_[context.value] == 1;
  }

 private:
  std::vector<std::uint32_t> holders_;
  std::vector<ContextId> free_;
};

// How one property's evaluations hold their local variable contexts: numbered
// in the pool of the body the property is written in, where it declares local
// variables, and otherwise not at all, every holder then holding one context,
// empty and never written, of which the host is never told. One held by a
// single holder is written in place, and one shared is copied first. It refers
// to the pool as a span refers to its elements, so what it changes is the
// pool's and never its own.
class ContextNumbering {
 public:
  // Numbers no context, for a property declaring no local variable.
  ContextNumbering() = default;

  explicit ContextNumbering(LocalContexts& pool) : pool_(&pool) {
  }

  // Each call that tells the host of a context is handed the host the
  // evaluation stepping now reaches through, which is none only where local
  // variables decide nothing.
  auto Start(PropertyHost* host) const -> ContextId {
    if (pool_ == nullptr) return kEmpty;
    const ContextId context = pool_->Allocate();
    host->StartContext(context);
    return context;
  }

  [[nodiscard]] auto Share(ContextId context) const -> ContextId {
    if (pool_ != nullptr) pool_->Share(context);
    return context;
  }

  void Release(ContextId context) const {
    if (pool_ != nullptr) pool_->Release(context);
  }

  // A context with the values of `context` that only its caller holds, for
  // the caller to write; the caller's share of `context` is given up.
  auto Own(PropertyHost* host, ContextId context) const -> ContextId {
    if (pool_ == nullptr || pool_->HeldOnce(context)) return context;
    const ContextId copy = pool_->Allocate();
    host->CopyContext(context, copy);
    pool_->Release(context);
    return copy;
  }

  // Whether `lhs` and `rhs` agree on the local variables of the set `live`,
  // where some later read sees any.
  [[nodiscard]] auto Same(
      PropertyHost* host, std::optional<support::LiveLocalsId> live,
      ContextId lhs, ContextId rhs) const -> bool {
    return pool_ == nullptr || !live.has_value() || lhs == rhs ||
           host->SameContext(*live, lhs, rhs);
  }

 private:
  static constexpr ContextId kEmpty{.value = 0};

  LocalContexts* pool_ = nullptr;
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
//
// Only what is still pending once a tick is over is held here: a sequence a
// route with one way through it matches or fails at the tick it starts is
// followed at once and leaves nothing, and the lists one tick works through
// are the worker's, lent to the tick. Every context the evaluation holds is
// numbered by `contexts`, which each call names, since the host keeping their
// values may be shared with other evaluations.
class AttemptEvaluation {
 public:
  explicit AttemptEvaluation(const PreparedProperty& property);

  AttemptEvaluation(const AttemptEvaluation&) = delete;
  auto operator=(const AttemptEvaluation&) -> AttemptEvaluation& = delete;
  AttemptEvaluation(AttemptEvaluation&&) noexcept;
  auto operator=(AttemptEvaluation&&) noexcept -> AttemptEvaluation&;
  ~AttemptEvaluation();

  // Back to where an evaluation stands before its first tick, keeping the
  // storage it grew, so the next attempt of the property runs in it. Every
  // context it still held is given back to `contexts`.
  void Restart(ContextNumbering contexts);

  // One tick of the clock: the first starts the property.
  void Tick(PropertyHost& host, ContextNumbering contexts);

  // The time step moved between ticks: an asynchronous abort reads its
  // condition (LRM 16.12.14).
  void TestAborts(PropertyHost& host, ContextNumbering contexts);

  // What the property has come to on the ticks so far.
  [[nodiscard]] auto Outcome() const -> PropertyOutcome;

 private:
  friend auto Prepare(support::PropertyProgram program) -> PreparedProperty;

  struct State;
  std::unique_ptr<State> state_;
};

}  // namespace lyra::runtime
