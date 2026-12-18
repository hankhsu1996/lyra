#include "lyra/runtime/attempt_evaluation.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/support/property_answer.hpp"
#include "lyra/support/property_program.hpp"

namespace lyra::runtime {

namespace {

using support::ConditionId;
using support::HoldsAsItStands;
using support::IsSettled;
using support::PropertyAnswer;
using support::PropertyNodeId;
using support::SequenceNodeId;
using Edges = std::vector<support::SequenceEdge>;
// Where the partial matches inside an `intersect` stand, in words naming no
// place in an evaluation's own tables.
using Description = std::vector<std::uint32_t>;
// How many answers on whether an `intersect` joins a property keeps. Where an
// `intersect` holds sets of partial matches, the ways they can stand grow
// exponentially with the program, so the answers kept are emptied when they
// reach this many and found again as evaluations need them.
constexpr std::size_t kFrameJoinsKept = 1U << 14U;

// The answer of `not p` where `p` answers `answer`: the order reversed
// (Annex F.5.3.2).
auto Reversed(PropertyAnswer answer) -> PropertyAnswer {
  switch (answer) {
    case PropertyAnswer::kFails:
      return PropertyAnswer::kHoldsStrongly;
    case PropertyAnswer::kPending:
      return PropertyAnswer::kHolds;
    case PropertyAnswer::kHolds:
      return PropertyAnswer::kPending;
    case PropertyAnswer::kHoldsStrongly:
      return PropertyAnswer::kFails;
  }
  throw InternalError("Reversed: an answer there is none of");
}

// What a property that has not come to its end answers for the part of the
// trace still to come: a weak one holds if the trace ends there, and a strong
// one does not (Annex F.5.3.1).
auto Unfinished(bool strong) -> PropertyAnswer {
  return strong ? PropertyAnswer::kPending : PropertyAnswer::kHolds;
}

auto Vacuous(PropertyAnswer answer) -> PropertyOutcome {
  return PropertyOutcome{.answer = answer, .nonvacuous = false};
}

// A place in a table whose entries are made and ended, named with the
// generation it was made in, so a name outliving its entry reaches nothing.
struct Ref {
  std::uint32_t index = 0;
  std::uint32_t generation = 0;

  friend auto operator==(const Ref&, const Ref&) -> bool = default;
};

template <typename T>
class Table {
 public:
  auto Add(T value) -> Ref {
    if (!free_.empty()) {
      const std::uint32_t index = free_.back();
      free_.pop_back();
      entries_[index].value.emplace(std::move(value));
      return Ref{.index = index, .generation = entries_[index].generation};
    }
    entries_.push_back(Entry{.value = std::move(value), .generation = 0});
    return Ref{
        .index = static_cast<std::uint32_t>(entries_.size() - 1),
        .generation = 0};
  }

  auto Get(Ref ref) -> T* {
    if (ref.index >= entries_.size()) return nullptr;
    Entry& entry = entries_[ref.index];
    if (entry.generation != ref.generation || !entry.value.has_value()) {
      return nullptr;
    }
    return &*entry.value;
  }

  // Ends the entry, answering what it held.
  auto Take(Ref ref) -> std::optional<T> {
    if (Get(ref) == nullptr) return std::nullopt;
    Entry& entry = entries_[ref.index];
    std::optional<T> taken = std::move(entry.value);
    entry.value.reset();
    ++entry.generation;
    free_.push_back(ref.index);
    return taken;
  }

 private:
  struct Entry {
    std::optional<T> value;
    std::uint32_t generation;
  };
  std::vector<Entry> entries_;
  std::vector<std::uint32_t> free_;
};

// A thread of a property instance's own sequence.
struct InstanceOwner {
  Ref instance;

  friend auto operator==(const InstanceOwner&, const InstanceOwner&)
      -> bool = default;
};

// A thread of one side of an `intersect` or `first_match` a thread entered.
struct SideOwner {
  Ref frame;
  std::uint8_t side = 0;

  friend auto operator==(const SideOwner&, const SideOwner&) -> bool = default;
};

// Whose thread one is.
using Owner = std::variant<InstanceOwner, SideOwner>;

// One partial match of a sequence (Annex F.5.5): where in the sequence it
// stands, whose it is, the count of each counted repetition it stands inside,
// its local variable context, and at a counted node the range of counts every
// way of reaching it holds.
struct Thread {
  SequenceNodeId node;
  Owner owner;
  ContextId context;
  std::uint32_t lo = 0;
  std::uint32_t hi = 0;
  std::vector<std::uint32_t> counts;
};

// The contexts every thread and instance holds, by the number this pool gives
// each, with how many hold each: one held by a single holder is written in
// place, and one shared is copied first. The host holding their values is the
// one stepping the evaluation. Where local variables decide nothing, every
// holder holds one context, empty and never written, of which the host is
// never told.
class Contexts {
 public:
  explicit Contexts(bool used) : used_(used) {
  }

  void HeldBy(PropertyHost& host) {
    host_ = &host;
  }

  auto Start() -> ContextId {
    if (!used_) return kEmpty;
    const ContextId context = Allocate();
    host_->StartContext(context);
    return context;
  }

  auto Share(ContextId context) -> ContextId {
    if (used_) ++holders_[context.value];
    return context;
  }

  void Release(ContextId context) {
    if (!used_) return;
    if (--holders_[context.value] == 0) free_.push_back(context);
  }

  // A context with the values of `context` that only its caller holds, for
  // the caller to write; the caller's share of `context` is given up.
  auto Own(ContextId context) -> ContextId {
    if (!used_ || holders_[context.value] == 1) return context;
    const ContextId copy = Allocate();
    host_->CopyContext(context, copy);
    Release(context);
    return copy;
  }

  // Whether `lhs` and `rhs` agree on the local variables of the set `live`,
  // where some later read sees any.
  [[nodiscard]] auto Same(
      std::optional<support::LiveLocalsId> live, ContextId lhs,
      ContextId rhs) const -> bool {
    return !used_ || !live.has_value() || lhs == rhs ||
           host_->SameContext(*live, lhs, rhs);
  }

 private:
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

  static constexpr ContextId kEmpty{.value = 0};

  bool used_;
  PropertyHost* host_ = nullptr;
  std::vector<std::uint32_t> holders_;
  std::vector<ContextId> free_;
};

// The operator a frame was entered for: an `intersect` pairs a match of each
// of its two sides at one tick, an `and` a match of each at any ticks, and
// either may run a join on the pair; a `first_match` has one side.
using FrameOperator = std::variant<
    const support::IntersectNode*, const support::AndNode*,
    const support::FirstMatchNode*>;

// How many operands the operator runs side by side.
auto SidesOf(const FrameOperator& entered) -> std::size_t {
  return std::visit(
      Overloaded{
          [](const support::IntersectNode*) -> std::size_t { return 2; },
          [](const support::AndNode*) -> std::size_t { return 2; },
          [](const support::FirstMatchNode*) -> std::size_t { return 1; }},
      entered);
}

// Where a thread goes once the operator has matched.
auto ThenOf(const FrameOperator& entered) -> const Edges& {
  return std::visit(
      Overloaded{
          [](const support::IntersectNode* intersect) -> const Edges& {
            return intersect->then;
          },
          [](const support::AndNode* both) -> const Edges& {
            return both->then;
          },
          [](const support::FirstMatchNode* first) -> const Edges& {
            return first->then;
          }},
      entered);
}

// Whether side `side` of the operator has matched as a thread enters it: an
// operand of `and` admitting an empty match has, and pairs with every match of
// the other (LRM 16.9.5).
auto MatchesOnEntry(const FrameOperator& entered, std::size_t side) -> bool {
  return std::visit(
      Overloaded{
          [](const support::IntersectNode*) { return false; },
          [&](const support::AndNode* both) {
            return side == 0 ? both->left_matches_empty
                             : both->right_matches_empty;
          },
          [](const support::FirstMatchNode*) { return false; }},
      entered);
}

// A match of one side of a frame: the context it ended on, and the set of its
// local variables a later read sees.
struct SideMatch {
  ContextId context;
  std::optional<support::LiveLocalsId> live;
};

// An `intersect`, an `and` or a `first_match` a thread entered (LRM 16.9.5,
// 16.9.6, 16.9.8): the node it entered at and the operator there, what the
// entering thread held, to go on with where the frame matches, what each side
// matched at this tick and how many of those an `intersect` has paired, what
// each side of an `and` matched before, one of each alike, and whether a match
// not yet joined waits.
// A side is marked live while a thread of it is due, and marked as able to end
// while one can still reach the side's match.
struct Frame {
  SequenceNodeId node;
  FrameOperator entered;
  Owner owner;
  std::vector<std::uint32_t> counts;
  std::array<std::vector<SideMatch>, 2> matched;
  std::array<std::size_t, 2> joined = {0, 0};
  std::array<std::vector<ContextId>, 2> held;
  bool waits_to_join = false;
  std::array<std::uint64_t, 2> live_mark = {0, 0};
  std::array<std::uint64_t, 2> can_end_mark = {0, 0};
  bool first_matched = false;
};

// Whether the sides of `frame` carrying `mark` in `marks` are enough for it
// to match again: every side, where it pairs matches of one tick or has one
// side; for an `and`, a side that can match again, and every side that has
// not matched yet.
auto SidesMarked(
    const Frame& frame, const std::array<std::uint64_t, 2>& marks,
    std::uint64_t mark) -> bool {
  const auto every_side = [&] {
    return std::ranges::all_of(
        std::span(marks).first(SidesOf(frame.entered)),
        [&](std::uint64_t marked) { return marked == mark; });
  };
  return std::visit(
      Overloaded{
          [&](const support::IntersectNode*) { return every_side(); },
          [&](const support::AndNode*) {
            bool again = false;
            for (std::size_t side = 0; side < 2; ++side) {
              const bool marked = marks.at(side) == mark;
              if (!marked && frame.held.at(side).empty()) return false;
              again = again || marked;
            }
            return again;
          },
          [&](const support::FirstMatchNode*) { return every_side(); }},
      frame.entered);
}

// A property instance not yet settled, as the property holding it reads it:
// through what a property it was forwarded through added to its vacuity --
// nonvacuous where the instance is and `keep` holds, or wherever `carry` does.
struct Running {
  Ref child;
  bool keep = true;
  bool carry = false;
};

// A property instance as the property holding it reads it, as futures-rs's
// `MaybeDone` holds a child future: the instance while it runs, and its
// outcome once settled.
using MaybeDone = std::variant<Running, PropertyOutcome>;

auto Pending(Ref child) -> MaybeDone {
  return Running{.child = child, .keep = true, .carry = false};
}

// `operand`, read through one more property that adds `keep` and `carry` to
// its vacuity.
auto Through(MaybeDone operand, bool keep, bool carry) -> MaybeDone {
  return std::visit(
      Overloaded{
          [&](Running running) -> MaybeDone {
            running.carry = (running.carry && keep) || carry;
            running.keep = running.keep && keep;
            return running;
          },
          [&](PropertyOutcome settled) -> MaybeDone {
            settled.nonvacuous = (settled.nonvacuous && keep) || carry;
            return settled;
          }},
      operand);
}

struct SequenceState {
  bool strong = false;
  bool matched = false;
  std::uint64_t can_end_mark = 0;
};
struct NotState {
  MaybeDone operand;
};
struct ConnectiveState {
  support::Connective connective = support::Connective::kAnd;
  MaybeDone lhs;
  MaybeDone rhs;
};
// An implication: the antecedent's matches at this tick, each starting an
// instance of the consequent once the tick's matching is done, and those
// instances.
struct ImplicationState {
  PropertyNodeId consequent;
  std::uint64_t antecedent_can_end_mark = 0;
  std::vector<ContextId> matched;
  std::vector<MaybeDone> consequents;
  PropertyOutcome settled = Vacuous(PropertyAnswer::kHoldsStrongly);
};
struct NextTimeState {
  PropertyNodeId operand;
  std::uint32_t count = 0;
  bool strong = false;
  std::optional<MaybeDone> started;
};
// An instance of an operand started `offset` ticks past its property's start.
struct StartedOperand {
  std::uint64_t offset = 0;
  MaybeDone operand;
};
// `always` and `eventually`: an instance of the operand at each tick of the
// range, the outcomes of those that have settled folded into the first tick a
// settled one failed (`always`) or held (`eventually`) and the first one was
// nonvacuous.
struct RangeState {
  support::Quantifier quantifier = support::Quantifier::kEvery;
  PropertyNodeId operand;
  std::uint32_t min = 0;
  std::uint32_t max = 0;
  bool strong = false;
  std::uint64_t next_offset = 0;
  std::vector<StartedOperand> live;
  std::optional<std::uint64_t> first_decided;
  std::optional<std::uint64_t> first_nonvacuous;
};
struct UntilPair {
  std::uint64_t offset = 0;
  MaybeDone lhs;
  MaybeDone rhs;
};
struct UntilState {
  PropertyNodeId lhs;
  PropertyNodeId rhs;
  bool strong = false;
  bool nonvacuous_by_lhs = false;
  std::uint64_t next_offset = 0;
  std::vector<UntilPair> pairs;
  bool stopped = false;
  bool nonvacuous = false;
};
struct AbortState {
  ConditionId condition;
  bool accept = false;
  bool sync = false;
  MaybeDone operand;
  std::optional<PropertyOutcome> fired;
};

using InstanceState = std::variant<
    SequenceState, NotState, ConnectiveState, ImplicationState, NextTimeState,
    RangeState, UntilState, AbortState>;

struct Instance {
  ContextId context;
  std::uint64_t start = 0;
  InstanceState state;
};

// Whether some count in [lo, hi] lies in [min, max].
auto Overlaps(
    std::uint32_t lo, std::uint32_t hi, std::uint32_t min, std::uint32_t max)
    -> bool {
  return lo <= max && hi >= min;
}

// A count one tick on, in a window of `min` to `max`. Past the window's lower
// end an unbounded count is the same at any value, so it stops growing there.
auto Grown(std::uint32_t value, std::uint32_t min, std::uint32_t max)
    -> std::uint32_t {
  return std::min(value + 1, max == support::kUnbounded ? min : max);
}

auto Least(PropertyAnswer lhs, PropertyAnswer rhs) -> PropertyAnswer {
  return std::min(lhs, rhs);
}

auto Greatest(PropertyAnswer lhs, PropertyAnswer rhs) -> PropertyAnswer {
  return std::max(lhs, rhs);
}

// How a range's instances answer for it: the answer of one instance that
// settles the whole range -- one failing settles `always`, and one holding
// strongly settles `eventually` -- and how their answers combine, as a
// conjunction or a disjunction does.
struct Quantification {
  PropertyAnswer decides;
  PropertyAnswer (*combine)(PropertyAnswer, PropertyAnswer);
};

auto QuantificationOf(support::Quantifier quantifier) -> Quantification {
  switch (quantifier) {
    case support::Quantifier::kEvery:
      return Quantification{
          .decides = PropertyAnswer::kFails, .combine = Least};
    case support::Quantifier::kSome:
      return Quantification{
          .decides = PropertyAnswer::kHoldsStrongly, .combine = Greatest};
  }
  throw InternalError("QuantificationOf: a quantifier there is none of");
}

// The window of counts a node passes a thread on within, where a thread there
// holds a range of counts: a delay's and a counted repetition's.
auto CountWindow(const support::SequenceNode& node)
    -> std::optional<std::pair<std::uint32_t, std::uint32_t>> {
  using Window = std::optional<std::pair<std::uint32_t, std::uint32_t>>;
  return std::visit(
      Overloaded{
          [](const support::DelayNode& delay) -> Window {
            return std::pair{delay.min, delay.max};
          },
          [](const support::CountNode& count) -> Window {
            return std::pair{count.min, count.max};
          },
          [](const support::TestNode&) -> Window { return std::nullopt; },
          [](const support::ForkNode&) -> Window { return std::nullopt; },
          [](const support::RepeatStartNode&) -> Window {
            return std::nullopt;
          },
          [](const support::RepeatEndNode&) -> Window { return std::nullopt; },
          [](const support::ActionNode&) -> Window { return std::nullopt; },
          [](const support::MatchNode&) -> Window { return std::nullopt; },
          [](const support::IntersectNode&) -> Window { return std::nullopt; },
          [](const support::AndNode&) -> Window { return std::nullopt; },
          [](const support::FirstMatchNode&) -> Window {
            return std::nullopt;
          }},
      node);
}

// What reading an instance of a property this tick came to, and, where its
// answer is now one operand's for good, that operand to read in its place.
struct Resolved {
  PropertyOutcome outcome;
  std::optional<MaybeDone> forward;
};

auto Answered(PropertyOutcome outcome) -> Resolved {
  return Resolved{.outcome = outcome, .forward = std::nullopt};
}

// Whether two threads stand at one place: the same node, for the same owner,
// inside the same counted repetitions at the same counts.
auto SamePlace(const Thread& lhs, const Thread& rhs) -> bool {
  return lhs.node == rhs.node && lhs.owner == rhs.owner &&
         lhs.counts == rhs.counts;
}

// A hash of where `thread` stands whose low bits are as spread as its high
// ones, since the table takes the low bits: each word is folded in and the
// sum finished by MurmurHash3's 64-bit mix.
auto PlaceHash(const Thread& thread) -> std::size_t {
  std::uint64_t hash = 0;
  const auto fold = [&](std::uint64_t value) {
    hash = (hash ^ value) * 0x9e37'79b9'7f4a'7c15U;
  };
  const auto fold_ref = [&](Ref ref) {
    fold((std::uint64_t{ref.index} << 32U) | ref.generation);
  };
  fold(thread.node.value);
  std::visit(
      Overloaded{
          [&](const InstanceOwner& owner) {
            fold(0);
            fold_ref(owner.instance);
          },
          [&](const SideOwner& owner) {
            fold(1 + std::uint64_t{owner.side});
            fold_ref(owner.frame);
          }},
      thread.owner);
  for (const std::uint32_t count : thread.counts) fold(count);
  hash ^= hash >> 33U;
  hash *= 0xff51'afd7'ed55'8ccdU;
  hash ^= hash >> 33U;
  hash *= 0xc4ce'b9fe'1a85'ec53U;
  hash ^= hash >> 33U;
  return hash;
}

// Threads found by their place in one hash lookup, so a thread arriving is
// held against the few standing where it stands rather than every one held,
// as a regular-expression engine keeps the states it has built. The table is
// open-addressed over the threads' indices, so holding a thread allocates
// nothing beyond the thread.
class ThreadSet {
 public:
  // A held thread standing where `thread` does that `alike` accepts.
  auto Find(const Thread& thread, const auto& alike) -> Thread* {
    if (buckets_.empty()) return nullptr;
    const std::size_t mask = buckets_.size() - 1;
    for (std::size_t at = PlaceHash(thread) & mask;; at = (at + 1) & mask) {
      const std::uint32_t index = buckets_[at];
      if (index == kEmpty) return nullptr;
      Thread& held = threads_[index];
      if (SamePlace(held, thread) && alike(held)) return &held;
    }
  }

  void Add(Thread thread) {
    if (2 * (threads_.size() + 1) > buckets_.size()) Grow();
    Index(static_cast<std::uint32_t>(threads_.size()), PlaceHash(thread));
    threads_.push_back(std::move(thread));
  }

  [[nodiscard]] auto Threads() const -> const std::vector<Thread>& {
    return threads_;
  }

  // Every thread held, leaving none.
  auto Take() -> std::vector<Thread> {
    std::ranges::fill(buckets_, kEmpty);
    return std::exchange(threads_, {});
  }

 private:
  static constexpr std::uint32_t kEmpty = 0xFFFF'FFFF;

  void Index(std::uint32_t index, std::size_t hash) {
    const std::size_t mask = buckets_.size() - 1;
    std::size_t at = hash & mask;
    while (buckets_[at] != kEmpty) at = (at + 1) & mask;
    buckets_[at] = index;
  }

  // Twice the buckets, so at most half are taken and a probe ends soon.
  void Grow() {
    buckets_.assign(std::max<std::size_t>(16, 2 * buckets_.size()), kEmpty);
    for (std::uint32_t index = 0; index < threads_.size(); ++index) {
      Index(index, PlaceHash(threads_[index]));
    }
  }

  std::vector<Thread> threads_;
  std::vector<std::uint32_t> buckets_;
};

}  // namespace

struct AttemptEvaluation::State {
  explicit State(const PreparedProperty& property)
      : property(&property),
        program(&property.program),
        contexts(property.program.has_context) {
  }

  // An evaluation run on letters every Boolean holds at (Annex F.5.3.1's top
  // letter): a continuation of the trace made of them gives a partial match
  // every match some continuation could, so it answers whether one can still
  // be had. A local variable's value then decides nothing, so no context is
  // kept and no host is read.
  static auto OnEveryBooleanHolding(const PreparedProperty& property) -> State {
    State state(property);
    state.contexts = Contexts(false);
    state.every_boolean_holds = true;
    return state;
  }

  const PreparedProperty* property;
  const support::PropertyProgram* program;
  Contexts contexts;
  bool every_boolean_holds = false;
  Table<Instance> instances;
  Table<Frame> frames;
  std::vector<Ref> open_frames;
  MaybeDone root;
  bool started = false;
  std::uint64_t tick = 0;
  std::uint64_t mark = 0;
  PropertyOutcome outcome = Vacuous(PropertyAnswer::kPending);
  PropertyHost* host = nullptr;

  // The threads due at the next tick, and those still to visit at this one.
  ThreadSet next;
  std::vector<Thread> work;
  // The threads visited at this tick, so a second way of reaching one goes no
  // further (Annex F.5.2: the ways are existential).
  ThreadSet visited;
  // The frames and the implications something matched for at this tick.
  std::vector<Ref> matched_frames;
  std::vector<Ref> matched_implications;
  // The instances that start operands at later ticks, and the aborts, each in
  // the order made, so an outer abort reads its condition before an inner one
  // (LRM 16.12.14).
  std::vector<Ref> starting;
  std::vector<Ref> aborts;

  void SteppedBy(PropertyHost& host_in) {
    host = &host_in;
    contexts.HeldBy(host_in);
  }

  [[nodiscard]] auto Holds(ConditionId condition, ContextId context) const
      -> bool {
    return every_boolean_holds || host->Holds(condition, context);
  }

  void Act(support::ActionId action, ContextId context, ContextId other) const {
    if (!every_boolean_holds) host->Act(action, context, other);
  }

  // Whether what `owner` names, and every frame it stands inside, still is.
  auto Alive(const Owner& owner) -> bool {
    return std::visit(
        Overloaded{
            [&](const InstanceOwner& by) {
              return instances.Get(by.instance) != nullptr;
            },
            [&](const SideOwner& by) {
              const Frame* frame = frames.Get(by.frame);
              return frame != nullptr && Alive(frame->owner);
            }},
        owner);
  }

  void Drop(const Thread& thread) {
    contexts.Release(thread.context);
  }

  auto Copy(const Thread& thread) -> Thread {
    Thread copy = thread;
    contexts.Share(copy.context);
    return copy;
  }

  // Whether two threads at one place agree on every local variable a later
  // read sees from there.
  [[nodiscard]] auto SameLiveLocals(const Thread& lhs, const Thread& rhs) const
      -> bool {
    return contexts.Same(
        program->live_locals[lhs.node.value], lhs.context, rhs.context);
  }

  [[nodiscard]] auto Sequence(SequenceNodeId node) const
      -> const support::SequenceNode& {
    return program->sequences[node.value];
  }

  // `thread`, sent on along `edges` from where it stands.
  void Pass(const Thread& thread, const Edges& edges) {
    for (const support::SequenceEdge& edge : edges) {
      Thread sent = Copy(thread);
      sent.node = edge.to;
      sent.lo = 0;
      sent.hi = 0;
      if (edge.next_tick) {
        Schedule(std::move(sent));
      } else {
        work.push_back(std::move(sent));
      }
    }
    Drop(thread);
  }

  // `thread` due at the next tick, as one with a thread already due there that
  // is the same partial match. At a counted node two count ranges join where
  // the counts missing between them are fewer than the window holds, so the
  // joined range reaches the window at exactly the ticks one of them would --
  // what keeps a window of any width one thread.
  void Schedule(Thread thread) {
    const auto window = CountWindow(Sequence(thread.node));
    Thread* due = next.Find(thread, [&](const Thread& held) {
      if (!SameLiveLocals(held, thread)) return false;
      if (!window.has_value()) return true;
      const auto [min, max] = *window;
      const std::uint32_t lower_end = std::min(held.hi, thread.hi);
      const std::uint32_t upper_start = std::max(held.lo, thread.lo);
      return max == support::kUnbounded || upper_start <= lower_end ||
             upper_start - lower_end <= max - min + 1;
    });
    if (due == nullptr) {
      next.Add(std::move(thread));
      return;
    }
    due->lo = std::min(due->lo, thread.lo);
    due->hi = std::max(due->hi, thread.hi);
    Drop(thread);
  }

  void Visit(Thread thread) {
    if (!Alive(thread.owner)) {
      Drop(thread);
      return;
    }
    const Thread* seen = visited.Find(thread, [&](const Thread& held) {
      return held.lo == thread.lo && held.hi == thread.hi &&
             SameLiveLocals(held, thread);
    });
    if (seen != nullptr) {
      Drop(thread);
      return;
    }
    // The record keeps the context as the thread arrived, so an action here
    // writes a copy of it.
    visited.Add(Copy(thread));
    std::visit(
        Overloaded{
            [&](const support::TestNode& test) {
              if (Holds(test.condition, thread.context)) {
                Pass(thread, test.then);
              } else {
                Drop(thread);
              }
            },
            [&](const support::DelayNode& delay) {
              VisitDelay(std::move(thread), delay);
            },
            [&](const support::CountNode& count) {
              VisitCount(std::move(thread), count);
            },
            [&](const support::ForkNode& fork) { Pass(thread, fork.then); },
            [&](const support::RepeatStartNode& start) {
              thread.counts[start.slot.value] = 0;
              Pass(thread, start.then);
            },
            [&](const support::RepeatEndNode& end) {
              VisitRepeatEnd(std::move(thread), end);
            },
            [&](const support::ActionNode& action) {
              thread.context = contexts.Own(thread.context);
              Act(action.action, thread.context, thread.context);
              Pass(thread, action.then);
            },
            [&](const support::MatchNode&) { Deliver(thread); },
            [&](const support::IntersectNode& intersect) {
              OpenFrame(
                  thread, &intersect,
                  std::array{intersect.left, intersect.right});
            },
            [&](const support::AndNode& both) {
              OpenFrame(thread, &both, std::array{both.left, both.right});
            },
            [&](const support::FirstMatchNode& first) {
              OpenFrame(thread, &first, std::array{first.operand});
            }},
        Sequence(thread.node));
  }

  // A delay at this tick (LRM 16.7): the thread passes on where a count it
  // holds is in the window, and stays for the next tick, every count one
  // higher, while one can still grow into it.
  void VisitDelay(Thread thread, const support::DelayNode& delay) {
    const bool unbounded = delay.max == support::kUnbounded;
    if (Overlaps(thread.lo, thread.hi, delay.min, delay.max)) {
      Pass(Copy(thread), delay.then);
    }
    if (unbounded || thread.lo < delay.max) {
      thread.lo = Grown(thread.lo, delay.min, delay.max);
      thread.hi = Grown(thread.hi, delay.min, delay.max);
      Schedule(std::move(thread));
    } else {
      Drop(thread);
    }
  }

  // A counted repetition of a Boolean at this tick (LRM 16.9.2). A letter
  // every Boolean holds at satisfies the Boolean's negation too (Annex F.5),
  // so there the thread goes both ways.
  void VisitCount(Thread thread, const support::CountNode& count) {
    const bool holds = Holds(count.condition, thread.context);
    if (!holds) {
      CountWhereFailing(std::move(thread), count);
      return;
    }
    if (every_boolean_holds) CountWhereFailing(Copy(thread), count);
    CountWhereHolding(std::move(thread), count);
  }

  // Where the Boolean holds every count the thread holds advances; the thread
  // passes on where one reaches the window, and stays for the next tick while
  // one can still grow into it, or, for a nonconsecutive repetition, match
  // there.
  void CountWhereHolding(Thread thread, const support::CountNode& count) {
    const bool unbounded = count.max == support::kUnbounded;
    if (!unbounded && thread.lo >= count.max) {
      Drop(thread);
      return;
    }
    thread.lo = Grown(thread.lo, count.min, count.max);
    thread.hi = Grown(thread.hi, count.min, count.max);
    if (Overlaps(thread.lo, thread.hi, count.min, count.max)) {
      Pass(Copy(thread), count.then);
    }
    if (unbounded || count.kind == support::CountKind::kNonconsecutive) {
      Schedule(std::move(thread));
    } else if (thread.lo < count.max) {
      thread.hi = std::min(thread.hi, count.max - 1);
      Schedule(std::move(thread));
    } else {
      Drop(thread);
    }
  }

  // Where the Boolean fails a consecutive repetition ends, a goto repetition
  // waits for the next tick it holds, and a nonconsecutive one may match there
  // as at any later tick, so it stays however many it has counted.
  void CountWhereFailing(Thread thread, const support::CountNode& count) {
    switch (count.kind) {
      case support::CountKind::kConsecutive:
        Drop(thread);
        return;
      case support::CountKind::kGoto:
        Schedule(std::move(thread));
        return;
      case support::CountKind::kNonconsecutive:
        if (Overlaps(thread.lo, thread.hi, count.min, count.max)) {
          Pass(Copy(thread), count.then);
        }
        Schedule(std::move(thread));
        return;
    }
  }

  // An iteration of a counted repetition has matched (LRM 16.9.2).
  void VisitRepeatEnd(Thread thread, const support::RepeatEndNode& end) {
    const bool unbounded = end.max == support::kUnbounded;
    std::uint32_t& count = thread.counts[end.slot.value];
    std::uint32_t done = count + 1;
    if (unbounded) done = std::min(done, end.min);
    count = done;
    if (unbounded || done < end.max) Pass(Copy(thread), end.again);
    if (done >= end.min) {
      // Nothing reads the count once the thread has left, so threads leaving
      // after different counts are one.
      thread.counts[end.slot.value] = 0;
      Pass(thread, end.leave);
    } else {
      Drop(thread);
    }
  }

  // `thread` enters the `intersect`, `and` or `first_match` it stands at,
  // starting a thread of each operand in `starts`, one per side.
  void OpenFrame(
      const Thread& thread, FrameOperator entered,
      std::span<const SequenceNodeId> starts) {
    Frame frame;
    frame.node = thread.node;
    frame.entered = entered;
    frame.owner = thread.owner;
    frame.counts = thread.counts;
    for (std::size_t side = 0; side < starts.size(); ++side) {
      if (MatchesOnEntry(entered, side)) {
        frame.held.at(side).push_back(contexts.Share(thread.context));
      }
    }
    const Ref ref = frames.Add(std::move(frame));
    open_frames.push_back(ref);
    for (std::size_t side = 0; side < starts.size(); ++side) {
      Thread started = Copy(thread);
      started.node = starts[side];
      started.owner =
          SideOwner{.frame = ref, .side = static_cast<std::uint8_t>(side)};
      std::ranges::fill(started.counts, 0);
      work.push_back(std::move(started));
    }
    Drop(thread);
  }

  // `thread` has matched the sequence it is a thread of.
  void Deliver(const Thread& thread) {
    std::visit(
        Overloaded{
            [&](const SideOwner& owner) { DeliverToFrame(thread, owner); },
            [&](const InstanceOwner& owner) {
              DeliverToInstance(thread, owner);
            }},
        thread.owner);
  }

  void DeliverToFrame(const Thread& thread, const SideOwner& owner) {
    Frame* frame = frames.Get(owner.frame);
    if (frame == nullptr) {
      Drop(thread);
      return;
    }
    frame->matched.at(owner.side)
        .push_back(
            SideMatch{
                .context = thread.context,
                .live = program->live_locals[thread.node.value]});
    if (!frame->waits_to_join) {
      frame->waits_to_join = true;
      matched_frames.push_back(owner.frame);
    }
  }

  // A sequence standing as a property has matched, or an implication's
  // antecedent has, once for each context a later read can tell apart.
  void DeliverToInstance(const Thread& thread, const InstanceOwner& owner) {
    Instance* instance = instances.Get(owner.instance);
    if (instance == nullptr) {
      Drop(thread);
      return;
    }
    const auto holds_no_sequence = [] {
      throw InternalError(
          "AttemptEvaluation: a sequence matched for a property that holds "
          "none");
    };
    std::visit(
        Overloaded{
            [&](SequenceState& sequence) {
              sequence.matched = true;
              Drop(thread);
            },
            [&](ImplicationState& implication) {
              const std::optional<support::LiveLocalsId> live =
                  program->live_locals[thread.node.value];
              const bool seen = std::ranges::any_of(
                  implication.matched, [&](ContextId context) {
                    return contexts.Same(live, context, thread.context);
                  });
              if (seen) {
                Drop(thread);
                return;
              }
              if (implication.matched.empty()) {
                matched_implications.push_back(owner.instance);
              }
              implication.matched.push_back(thread.context);
            },
            [&](NotState&) { holds_no_sequence(); },
            [&](ConnectiveState&) { holds_no_sequence(); },
            [&](NextTimeState&) { holds_no_sequence(); },
            [&](RangeState&) { holds_no_sequence(); },
            [&](UntilState&) { holds_no_sequence(); },
            [&](AbortState&) { holds_no_sequence(); }},
        instance->state);
  }

  // What an `intersect`, an `and` or a `first_match` matched at this tick goes
  // on from the node the frame was entered at, each match or pair of matches
  // once (LRM 16.9.5, 16.9.6, 16.9.8): an `intersect` pairs the matches of one
  // tick, an `and` pairs each new match with every one the other side has had,
  // and a `first_match` takes every match of its first tick and no later one.
  void JoinFrames() {
    const std::vector<Ref> matched = std::move(matched_frames);
    matched_frames.clear();
    for (const Ref ref : matched) {
      Frame* frame = frames.Get(ref);
      if (frame == nullptr) continue;
      frame->waits_to_join = false;
      const std::vector<SideMatch>& left = frame->matched[0];
      const std::vector<SideMatch>& right = frame->matched[1];
      std::vector<ContextId> going_on;
      // The pair of `lhs` and `rhs` goes on with the left one's context,
      // taking what `join` brings from the right one's.
      const auto pair = [&](ContextId lhs, ContextId rhs,
                            const std::optional<support::ActionId>& join) {
        ContextId joined = contexts.Share(lhs);
        if (join.has_value()) {
          joined = contexts.Own(joined);
          Act(*join, joined, rhs);
        }
        going_on.push_back(joined);
      };
      std::visit(
          Overloaded{
              [&](const support::FirstMatchNode*) {
                for (std::size_t l = frame->joined[0]; l < left.size(); ++l) {
                  going_on.push_back(contexts.Share(left[l].context));
                }
                frame->first_matched = true;
                frame->joined[0] = left.size();
              },
              [&](const support::IntersectNode* intersect) {
                for (std::size_t l = 0; l < left.size(); ++l) {
                  for (std::size_t r = 0; r < right.size(); ++r) {
                    if (l < frame->joined[0] && r < frame->joined[1]) continue;
                    pair(left[l].context, right[r].context, intersect->join);
                  }
                }
                frame->joined = {left.size(), right.size()};
              },
              [&](const support::AndNode* both) {
                for (const SideMatch& l : left) {
                  for (const ContextId r : frame->held[1]) {
                    pair(l.context, r, both->join);
                  }
                  for (const SideMatch& r : right) {
                    pair(l.context, r.context, both->join);
                  }
                }
                for (const ContextId l : frame->held[0]) {
                  for (const SideMatch& r : right) {
                    pair(l, r.context, both->join);
                  }
                }
                HoldMatches(*frame, 0);
                HoldMatches(*frame, 1);
              }},
          frame->entered);
      for (const ContextId context : going_on) {
        Pass(
            Thread{
                .node = frame->node,
                .owner = frame->owner,
                .context = context,
                .lo = 0,
                .hi = 0,
                .counts = frame->counts},
            ThenOf(frame->entered));
      }
    }
  }

  // The new matches of side `side` of the `and` frame `frame` join the ones it
  // had before, one of each alike, since two alike pair alike with every later
  // match of the other side.
  void HoldMatches(Frame& frame, std::size_t side) {
    std::vector<ContextId>& held = frame.held.at(side);
    for (const SideMatch& match : std::exchange(frame.matched.at(side), {})) {
      const bool alike = std::ranges::any_of(held, [&](ContextId earlier) {
        return contexts.Same(match.live, earlier, match.context);
      });
      if (alike) {
        contexts.Release(match.context);
      } else {
        held.push_back(match.context);
      }
    }
  }

  // Each match of an antecedent at this tick starts an instance of the
  // consequent on its context. Starting one may make instances, so the
  // implication is found again for each.
  void StartConsequents() {
    for (const Ref ref : std::exchange(matched_implications, {})) {
      Instance* instance = instances.Get(ref);
      if (instance == nullptr) continue;
      auto& implication = std::get<ImplicationState>(instance->state);
      const PropertyNodeId consequent = implication.consequent;
      for (const ContextId context : std::exchange(implication.matched, {})) {
        const MaybeDone started = Start(consequent, context);
        std::get<ImplicationState>(instances.Get(ref)->state)
            .consequents.push_back(started);
      }
    }
  }

  void Drain() {
    while (!work.empty() || !matched_frames.empty() ||
           !matched_implications.empty()) {
      while (!work.empty()) {
        Thread thread = std::move(work.back());
        work.pop_back();
        Visit(std::move(thread));
      }
      JoinFrames();
      StartConsequents();
    }
  }

  auto AddInstance(ContextId context, InstanceState state) -> Ref {
    return instances.Add(
        Instance{.context = context, .start = tick, .state = std::move(state)});
  }

  void StartThread(SequenceNodeId node, Ref owner, ContextId context) {
    Thread thread;
    thread.node = node;
    thread.owner = InstanceOwner{.instance = owner};
    thread.context = contexts.Share(context);
    thread.counts.assign(program->count_slots, 0);
    work.push_back(std::move(thread));
  }

  // An instance of property node `node` starting at this tick on `context`,
  // whose share it takes.
  auto Start(PropertyNodeId node, ContextId context) -> MaybeDone {
    return std::visit(
        Overloaded{
            [&](const support::SequenceProperty& sequence) -> MaybeDone {
              SequenceState state;
              state.strong = sequence.strong;
              const Ref ref = AddInstance(context, state);
              StartThread(sequence.start, ref, context);
              return Pending(ref);
            },
            [&](const support::NotProperty& negated) -> MaybeDone {
              NotState state;
              state.operand = Start(negated.operand, contexts.Share(context));
              return Pending(AddInstance(context, std::move(state)));
            },
            [&](const support::ConnectiveProperty& connective) -> MaybeDone {
              ConnectiveState state;
              state.connective = connective.connective;
              state.lhs = Start(connective.lhs, contexts.Share(context));
              state.rhs = Start(connective.rhs, contexts.Share(context));
              return Pending(AddInstance(context, std::move(state)));
            },
            [&](const support::ImplicationProperty& implication) -> MaybeDone {
              ImplicationState state;
              state.consequent = implication.consequent;
              const Ref ref = AddInstance(context, std::move(state));
              StartThread(implication.antecedent, ref, context);
              return Pending(ref);
            },
            [&](const support::NextTimeProperty& next_time) -> MaybeDone {
              if (next_time.count == 0) {
                return Start(next_time.operand, context);
              }
              NextTimeState state;
              state.operand = next_time.operand;
              state.count = next_time.count;
              state.strong = next_time.strong;
              const Ref ref = AddInstance(context, std::move(state));
              starting.push_back(ref);
              return Pending(ref);
            },
            [&](const support::RangeProperty& range) -> MaybeDone {
              RangeState state;
              state.quantifier = range.quantifier;
              state.operand = range.operand;
              state.min = range.min;
              state.max = range.max;
              state.strong = range.strong;
              state.next_offset = range.min;
              const Ref ref = AddInstance(context, std::move(state));
              starting.push_back(ref);
              StartAt(ref);
              return Pending(ref);
            },
            [&](const support::UntilProperty& until) -> MaybeDone {
              UntilState state;
              state.lhs = until.lhs;
              state.rhs = until.rhs;
              state.strong = until.strong;
              state.nonvacuous_by_lhs = until.nonvacuous_by_lhs;
              const Ref ref = AddInstance(context, std::move(state));
              starting.push_back(ref);
              StartAt(ref);
              return Pending(ref);
            },
            [&](const support::AbortProperty& abort) -> MaybeDone {
              if (Holds(abort.condition, context)) {
                contexts.Release(context);
                return Vacuous(
                    abort.accept ? PropertyAnswer::kHoldsStrongly
                                 : PropertyAnswer::kFails);
              }
              AbortState state;
              state.condition = abort.condition;
              state.accept = abort.accept;
              state.sync = abort.sync;
              const Ref ref = AddInstance(context, std::move(state));
              aborts.push_back(ref);
              const MaybeDone operand =
                  Start(abort.operand, contexts.Share(context));
              std::get<AbortState>(instances.Get(ref)->state).operand = operand;
              return Pending(ref);
            },
            [&](const support::IfProperty& selection) -> MaybeDone {
              if (Holds(selection.condition, context)) {
                return Start(selection.then, context);
              }
              if (selection.otherwise.has_value()) {
                return Start(*selection.otherwise, context);
              }
              contexts.Release(context);
              return Vacuous(PropertyAnswer::kHoldsStrongly);
            },
            [&](const support::ActionProperty& action) -> MaybeDone {
              const ContextId own = contexts.Own(context);
              Act(action.action, own, own);
              return Start(action.operand, own);
            }},
        program->properties[node.value]);
  }

  // Whatever the instance `ref` starts at this tick of its own: the operand of
  // `nexttime` once its count of ticks has passed, and an instance of the
  // operand at each tick of an `always` or `eventually` range or of `until`.
  void StartAt(Ref ref) {
    const Instance* instance = instances.Get(ref);
    if (instance == nullptr) return;
    const std::uint64_t offset = tick - instance->start;
    const ContextId context = instance->context;
    std::visit(
        Overloaded{
            [&](const NextTimeState& next_time) {
              if (next_time.started.has_value() || offset != next_time.count) {
                return;
              }
              const MaybeDone started =
                  Start(next_time.operand, contexts.Share(context));
              std::get<NextTimeState>(instances.Get(ref)->state).started =
                  started;
            },
            [&](const RangeState& range) {
              if (offset != range.next_offset) return;
              if (range.max != support::kUnbounded && offset > range.max) {
                return;
              }
              const MaybeDone started =
                  Start(range.operand, contexts.Share(context));
              auto& state = std::get<RangeState>(instances.Get(ref)->state);
              state.live.push_back(
                  StartedOperand{.offset = offset, .operand = started});
              state.next_offset = offset + 1;
            },
            [&](const UntilState& until) {
              if (until.stopped || offset != until.next_offset) return;
              // Starting an operand may add instances and move this one, so
              // both operands are read before either starts.
              const PropertyNodeId lhs_node = until.lhs;
              const PropertyNodeId rhs_node = until.rhs;
              const MaybeDone lhs = Start(lhs_node, contexts.Share(context));
              const MaybeDone rhs = Start(rhs_node, contexts.Share(context));
              auto& state = std::get<UntilState>(instances.Get(ref)->state);
              state.pairs.push_back(
                  UntilPair{.offset = offset, .lhs = lhs, .rhs = rhs});
              state.next_offset = offset + 1;
            },
            [](const SequenceState&) {}, [](const NotState&) {},
            [](const ConnectiveState&) {}, [](const ImplicationState&) {},
            [](const AbortState&) {}},
        instance->state);
  }

  // What an instance starts here begins its own first tick at once, so only
  // those made before this tick are visited.
  void StartDue() {
    const std::vector<Ref> due = std::exchange(starting, {});
    std::vector<Ref> kept;
    for (const Ref ref : due) {
      if (instances.Get(ref) == nullptr) continue;
      StartAt(ref);
      kept.push_back(ref);
    }
    kept.insert(kept.end(), starting.begin(), starting.end());
    starting = std::move(kept);
  }

  // Every abort whose condition holds now settles at once, the outer before
  // the inner, and what it held ends (LRM 16.12.14). A synchronous one reads
  // its condition only at a tick of the clock.
  void ReadAbortConditions(bool tick_of_clock) {
    std::vector<Ref> kept;
    for (const Ref ref : aborts) {
      Instance* instance = instances.Get(ref);
      if (instance == nullptr) continue;
      kept.push_back(ref);
      const auto& abort = std::get<AbortState>(instance->state);
      if (abort.fired.has_value() || (abort.sync && !tick_of_clock)) continue;
      if (!Holds(abort.condition, instance->context)) continue;
      auto& fired = std::get<AbortState>(instances.Get(ref)->state);
      fired.fired = Vacuous(
          fired.accept ? PropertyAnswer::kHoldsStrongly
                       : PropertyAnswer::kFails);
      const MaybeDone operand = fired.operand;
      fired.operand = *fired.fired;
      Kill(operand);
    }
    aborts = std::move(kept);
  }

  void Kill(const MaybeDone& operand) {
    std::visit(
        Overloaded{
            [&](const Running& running) { Kill(running.child); },
            [](const PropertyOutcome&) {}},
        operand);
  }

  void Kill(Ref ref) {
    std::optional<Instance> taken = instances.Take(ref);
    if (!taken.has_value()) return;
    contexts.Release(taken->context);
    std::visit(
        Overloaded{
            [](const SequenceState&) {},
            [&](const NotState& negated) { Kill(negated.operand); },
            [&](const ConnectiveState& connective) {
              Kill(connective.lhs);
              Kill(connective.rhs);
            },
            [&](const ImplicationState& implication) {
              for (const ContextId context : implication.matched) {
                contexts.Release(context);
              }
              for (const MaybeDone& consequent : implication.consequents) {
                Kill(consequent);
              }
            },
            [&](const NextTimeState& next_time) {
              if (next_time.started.has_value()) {
                Kill(*next_time.started);
              }
            },
            [&](const RangeState& range) {
              for (const StartedOperand& live : range.live) Kill(live.operand);
            },
            [&](const UntilState& until) {
              for (const UntilPair& pair : until.pairs) {
                Kill(pair.lhs);
                Kill(pair.rhs);
              }
            },
            [&](const AbortState& abort) { Kill(abort.operand); }},
        taken->state);
  }

  // A frame that can match no more -- a side it needs with no partial match
  // due, or a `first_match` past its first tick -- ends, and what it held with
  // it, until none does.
  void CloseEndedFrames() {
    bool closed = true;
    while (closed) {
      ++mark;
      for (const Thread& thread : next.Threads()) {
        if (Alive(thread.owner)) MarkSidesLive(thread.owner);
      }
      closed = false;
      std::vector<Ref> still_open;
      for (const Ref ref : open_frames) {
        const Frame* frame = frames.Get(ref);
        if (frame == nullptr) continue;
        const bool ends = frame->first_matched ||
                          !SidesMarked(*frame, frame->live_mark, mark);
        if (ends) {
          CloseFrame(ref);
          closed = true;
        } else {
          still_open.push_back(ref);
        }
      }
      open_frames = std::move(still_open);
    }
    for (Thread& thread : next.Take()) {
      if (Alive(thread.owner)) {
        next.Add(std::move(thread));
      } else {
        Drop(thread);
      }
    }
  }

  // Marks the side `owner` names live, and every side holding the frame it
  // is a side of.
  void MarkSidesLive(const Owner& owner) {
    std::visit(
        Overloaded{
            [](const InstanceOwner&) {},
            [&](const SideOwner& by) {
              Frame* frame = frames.Get(by.frame);
              frame->live_mark.at(by.side) = mark;
              MarkSidesLive(frame->owner);
            }},
        owner);
  }

  // Marks every sequence, and every implication's antecedent, that a partial
  // match due at the next tick reaches the end of on letters every Boolean
  // holds at (Annex F.5.3.1): one standing where its sequence's end can be
  // reached, or inside a frame whose sides one reaches the end of -- each side
  // at one tick, for an `intersect`, and for an `and` each side not yet
  // matched and some side -- with an end reachable past the frame.
  void MarkWhatCanEnd() {
    ++mark;
    for (const Thread& thread : next.Threads()) {
      if (property->can_end[thread.node.value]) MarkCanEnd(thread.owner);
    }
    std::vector<Ref> waiting = open_frames;
    bool passed = true;
    while (passed) {
      passed = false;
      std::vector<Ref> still_waiting;
      for (const Ref ref : waiting) {
        const Frame& frame = *frames.Get(ref);
        if (!SidesMarked(frame, frame.can_end_mark, mark)) {
          still_waiting.push_back(ref);
          continue;
        }
        const bool goes_on = std::ranges::any_of(
            ThenOf(frame.entered), [&](const support::SequenceEdge& edge) {
              return property->can_end[edge.to.value];
            });
        const auto sides_meet = [&] {
          return std::visit(
              Overloaded{
                  [&](const support::IntersectNode*) { return CanJoin(ref); },
                  [](const support::AndNode*) { return true; },
                  [](const support::FirstMatchNode*) { return true; }},
              frame.entered);
        };
        if (goes_on && sides_meet()) {
          MarkCanEnd(frame.owner);
          passed = true;
        }
      }
      waiting = std::move(still_waiting);
    }
  }

  void MarkCanEnd(const Owner& owner) {
    std::visit(
        Overloaded{
            [&](const SideOwner& by) {
              frames.Get(by.frame)->can_end_mark.at(by.side) = mark;
            },
            [&](const InstanceOwner& by) {
              std::visit(
                  Overloaded{
                      [&](SequenceState& sequence) {
                        sequence.can_end_mark = mark;
                      },
                      [&](ImplicationState& implication) {
                        implication.antecedent_can_end_mark = mark;
                      },
                      [](NotState&) {}, [](ConnectiveState&) {},
                      [](NextTimeState&) {}, [](RangeState&) {},
                      [](UntilState&) {}, [](AbortState&) {}},
                  instances.Get(by.instance)->state);
            }},
        owner);
  }

  // Whether `owner` stands inside the frame `outer`, at any depth.
  auto Within(const Owner& owner, Ref outer) -> bool {
    return std::visit(
        Overloaded{
            [](const InstanceOwner&) { return false; },
            [&](const SideOwner& by) {
              return by.frame == outer ||
                     Within(frames.Get(by.frame)->owner, outer);
            }},
        owner);
  }

  // Whether the two sides of the `intersect` frame `top` can still match at
  // one tick on some continuation of the trace (LRM 16.9.6): what the
  // property's evaluations found for a frame standing as this one does, or
  // else what a copy of every partial match inside it does when run on letters
  // every Boolean holds at.
  auto CanJoin(Ref top) -> bool {
    Description described = Describe(top);
    const auto known = property->frame_joins.find(described);
    if (known != property->frame_joins.end()) return known->second;
    State run = OnEveryBooleanHolding(*property);
    const Ref holder = run.AddInstance(run.contexts.Start(), SequenceState{});
    std::vector<std::pair<Ref, Ref>> copied;
    for (const Ref ref : open_frames) {
      const Frame& frame = *frames.Get(ref);
      if (ref != top && !Within(frame.owner, top)) continue;
      Frame copy;
      copy.node = frame.node;
      copy.entered = frame.entered;
      copy.owner = frame.owner;
      copy.counts = frame.counts;
      copy.first_matched = frame.first_matched;
      // Every earlier match of a side is alike on such letters.
      for (std::size_t side = 0; side < frame.held.size(); ++side) {
        if (!frame.held.at(side).empty()) {
          copy.held.at(side).push_back(run.contexts.Start());
        }
      }
      const Ref made = run.frames.Add(std::move(copy));
      run.open_frames.push_back(made);
      copied.emplace_back(ref, made);
    }
    const auto copy_of = [&](Ref ref) {
      return std::ranges::find(copied, ref, &std::pair<Ref, Ref>::first)
          ->second;
    };
    // A side of a frame copied is the same side of its copy.
    const auto copied_side = [&](const SideOwner& by) {
      return SideOwner{.frame = copy_of(by.frame), .side = by.side};
    };
    for (const auto& [original, made] : copied) {
      Frame& frame = *run.frames.Get(made);
      if (original == top) {
        frame.owner = InstanceOwner{.instance = holder};
      } else {
        frame.owner = copied_side(std::get<SideOwner>(frame.owner));
      }
    }
    for (const Thread& thread : next.Threads()) {
      if (!Within(thread.owner, top)) continue;
      Thread copy = thread;
      copy.context = run.contexts.Start();
      copy.owner = copied_side(std::get<SideOwner>(thread.owner));
      run.next.Add(std::move(copy));
    }
    std::set<Description> passed;
    passed.insert(std::move(described));
    return run.JoinsOnEveryBooleanHolding(copy_of(top), std::move(passed));
  }

  // On letters every Boolean holds at, whether the sides of the `intersect`
  // frame `joining` match at one tick, given the descriptions it already
  // passed through: they are run until they do, a side has nothing left, the
  // frame stands as one the property's evaluations already know of, or as it
  // stood at an earlier tick, from which nothing new can follow. Every
  // description passed through has the answer found, so it is kept for each,
  // as many as the budget holds.
  auto JoinsOnEveryBooleanHolding(Ref joining, std::set<Description> passed)
      -> bool {
    const auto found = [&](bool joins) {
      std::map<Description, bool>& kept = property->frame_joins;
      if (kept.size() + passed.size() > kFrameJoinsKept) kept.clear();
      while (!passed.empty() && kept.size() < kFrameJoinsKept) {
        kept.emplace(std::move(passed.extract(passed.begin()).value()), joins);
      }
      return joins;
    };
    while (true) {
      for (Thread& thread : next.Take()) work.push_back(std::move(thread));
      Drain();
      const Frame* frame = frames.Get(joining);
      if (frame != nullptr && frame->joined[0] > 0 && frame->joined[1] > 0) {
        return found(true);
      }
      CloseEndedFrames();
      ClearFrameMatches();
      for (const Thread& thread : visited.Take()) Drop(thread);
      if (frames.Get(joining) == nullptr) return found(false);
      Description described = Describe(joining);
      const auto known = property->frame_joins.find(described);
      if (known != property->frame_joins.end()) return found(known->second);
      if (!passed.insert(std::move(described)).second) return found(false);
    }
  }

  // Where every partial match inside the frame `ref` stands, as words that
  // name no ref, so two frames whose partial matches stand alike are
  // described alike: whether each side has matched before, which on letters
  // every Boolean holds at is all an earlier match tells, each side's threads
  // by place, and the frames the side entered, each distinct one once, since
  // two alike have one future. Places and counts are bounded by the program,
  // so the descriptions are finitely many.
  [[nodiscard]] auto Describe(Ref ref) -> Description {
    const Frame& frame = *frames.Get(ref);
    Description words{frame.node.value, frame.first_matched ? 1U : 0U};
    words.insert(words.end(), frame.counts.begin(), frame.counts.end());
    const std::size_t sides = SidesOf(frame.entered);
    for (std::size_t side = 0; side < sides; ++side) {
      words.push_back(frame.held.at(side).empty() ? 0U : 1U);
      const Owner owner =
          SideOwner{.frame = ref, .side = static_cast<std::uint8_t>(side)};
      std::vector<Description> parts;
      for (const Thread& thread : next.Threads()) {
        if (thread.owner != owner) continue;
        Description part{0, thread.node.value, thread.lo, thread.hi};
        part.insert(part.end(), thread.counts.begin(), thread.counts.end());
        parts.push_back(std::move(part));
      }
      for (const Ref inner : open_frames) {
        const Frame* entered = frames.Get(inner);
        if (entered == nullptr || entered->owner != owner) continue;
        Description part{1};
        const Description described = Describe(inner);
        part.insert(part.end(), described.begin(), described.end());
        parts.push_back(std::move(part));
      }
      std::ranges::sort(parts);
      const auto [repeated, end] = std::ranges::unique(parts);
      parts.erase(repeated, end);
      words.push_back(static_cast<std::uint32_t>(parts.size()));
      for (const Description& part : parts) {
        words.push_back(static_cast<std::uint32_t>(part.size()));
        words.insert(words.end(), part.begin(), part.end());
      }
    }
    return words;
  }

  void CloseFrame(Ref ref) {
    std::optional<Frame> frame = frames.Take(ref);
    if (!frame.has_value()) return;
    for (const auto& side : frame->matched) {
      for (const SideMatch& match : side) contexts.Release(match.context);
    }
    for (const auto& side : frame->held) {
      for (const ContextId context : side) contexts.Release(context);
    }
  }

  // What each open frame matched at this tick and holds for no later one is
  // spent.
  void ClearFrameMatches() {
    for (const Ref ref : open_frames) {
      Frame* frame = frames.Get(ref);
      for (auto& side : frame->matched) {
        for (const SideMatch& match : side) contexts.Release(match.context);
        side.clear();
      }
      frame->joined = {0, 0};
    }
  }

  // What the property `operand` has come to this tick, settling it, and
  // reading through every property whose answer is now one operand's for good
  // -- so a recursive property holds only what is still unsettled.
  //
  // Once this returns, `operand` holds its outcome exactly where the answer
  // returned is settled.
  auto Resolve(MaybeDone& operand) -> PropertyOutcome {
    while (const Running* running = std::get_if<Running>(&operand)) {
      const Running reading = *running;
      const Resolved resolved = ResolveInstance(reading.child);
      if (resolved.forward.has_value()) {
        const std::optional<Instance> taken = instances.Take(reading.child);
        contexts.Release(taken->context);
        operand = Through(*resolved.forward, reading.keep, reading.carry);
        continue;
      }
      PropertyOutcome outcome = resolved.outcome;
      outcome.nonvacuous =
          (outcome.nonvacuous && reading.keep) || reading.carry;
      if (!IsSettled(outcome.answer)) return outcome;
      Kill(reading.child);
      operand = outcome;
    }
    return std::get<PropertyOutcome>(operand);
  }

  auto ResolveInstance(Ref ref) -> Resolved {
    Instance* instance = instances.Get(ref);
    return std::visit(
        Overloaded{
            [&](SequenceState& sequence) -> Resolved {
              PropertyAnswer answer = PropertyAnswer::kFails;
              if (sequence.matched) {
                answer = PropertyAnswer::kHoldsStrongly;
              } else if (sequence.can_end_mark == mark) {
                answer = Unfinished(sequence.strong);
              }
              return Answered(
                  PropertyOutcome{.answer = answer, .nonvacuous = true});
            },
            [&](NotState& negated) -> Resolved {
              const PropertyOutcome operand = Resolve(negated.operand);
              return Answered(
                  PropertyOutcome{
                      .answer = Reversed(operand.answer),
                      .nonvacuous = operand.nonvacuous});
            },
            [&](ConnectiveState& connective) -> Resolved {
              return ResolveConnective(connective);
            },
            [&](ImplicationState& implication) -> Resolved {
              return ResolveImplication(implication);
            },
            [&](NextTimeState& next_time) -> Resolved {
              if (next_time.started.has_value()) {
                return Resolved{
                    .outcome = Vacuous(PropertyAnswer::kPending),
                    .forward = next_time.started};
              }
              return Answered(Vacuous(Unfinished(next_time.strong)));
            },
            [&](RangeState& range) -> Resolved {
              return Answered(ResolveRange(range));
            },
            [&](UntilState& until) -> Resolved { return ResolveUntil(until); },
            [&](AbortState& abort) -> Resolved {
              if (abort.fired.has_value()) return Answered(*abort.fired);
              return Answered(Resolve(abort.operand));
            }},
        instance->state);
  }

  // LRM 16.12.4, 16.12.5, 16.12.8, and their vacuity (LRM 16.14.8 e, f, z,
  // aa); once one operand has settled where it leaves the answer to the
  // other, the other is read in the connective's place.
  auto ResolveConnective(ConnectiveState& connective) -> Resolved {
    const PropertyOutcome lhs = Resolve(connective.lhs);
    const PropertyOutcome rhs = Resolve(connective.rhs);
    switch (connective.connective) {
      case support::Connective::kAnd:
        return Junction(
            connective, lhs, rhs, PropertyAnswer::kHoldsStrongly,
            std::min(lhs.answer, rhs.answer));
      case support::Connective::kOr:
        return Junction(
            connective, lhs, rhs, PropertyAnswer::kFails,
            std::max(lhs.answer, rhs.answer));
      case support::Connective::kImplies: {
        const PropertyOutcome outcome{
            .answer = std::max(Reversed(lhs.answer), rhs.answer),
            .nonvacuous = HoldsAsItStands(lhs.answer) && lhs.nonvacuous &&
                          rhs.nonvacuous};
        if (!IsSettled(rhs.answer) &&
            lhs.answer == PropertyAnswer::kHoldsStrongly) {
          return Resolved{
              .outcome = outcome,
              .forward = Through(connective.rhs, lhs.nonvacuous, false)};
        }
        return Answered(outcome);
      }
      case support::Connective::kIff:
        return Answered(
            PropertyOutcome{
                .answer = std::min(
                    std::max(Reversed(lhs.answer), rhs.answer),
                    std::max(Reversed(rhs.answer), lhs.answer)),
                .nonvacuous = lhs.nonvacuous || rhs.nonvacuous});
    }
    throw InternalError("AttemptEvaluation: a connective there is none of");
  }

  // `and` or `or`, answering `combined`: once one operand has settled at
  // `identity`, the answer that leaves the whole to the other, the other is
  // read in the connective's place.
  static auto Junction(
      ConnectiveState& connective, const PropertyOutcome& lhs,
      const PropertyOutcome& rhs, PropertyAnswer identity,
      PropertyAnswer combined) -> Resolved {
    const PropertyOutcome outcome{
        .answer = combined, .nonvacuous = lhs.nonvacuous || rhs.nonvacuous};
    if (lhs.answer == identity && !IsSettled(rhs.answer)) {
      return Resolved{
          .outcome = outcome,
          .forward = Through(connective.rhs, true, lhs.nonvacuous)};
    }
    if (rhs.answer == identity && !IsSettled(lhs.answer)) {
      return Resolved{
          .outcome = outcome,
          .forward = Through(connective.lhs, true, rhs.nonvacuous)};
    }
    return Answered(outcome);
  }

  // LRM 16.12.7: an implication holds where every consequent instance holds,
  // and strongly only once its antecedent can match no more; LRM 16.14.8 h:
  // it is nonvacuous where some consequent instance is.
  auto ResolveImplication(ImplicationState& implication) -> Resolved {
    PropertyOutcome outcome = implication.settled;
    std::vector<MaybeDone> live;
    for (MaybeDone& instance : implication.consequents) {
      const PropertyOutcome consequent = Resolve(instance);
      if (IsSettled(consequent.answer)) {
        implication.settled.answer =
            std::min(implication.settled.answer, consequent.answer);
        implication.settled.nonvacuous =
            implication.settled.nonvacuous || consequent.nonvacuous;
      } else {
        live.push_back(instance);
      }
      outcome.answer = std::min(outcome.answer, consequent.answer);
      outcome.nonvacuous = outcome.nonvacuous || consequent.nonvacuous;
    }
    implication.consequents = std::move(live);
    const bool antecedent_can_end = implication.antecedent_can_end_mark == mark;
    if (antecedent_can_end) {
      outcome.answer = std::min(outcome.answer, PropertyAnswer::kHolds);
    }
    if (!antecedent_can_end && implication.consequents.size() == 1 &&
        implication.settled.answer == PropertyAnswer::kHoldsStrongly) {
      return Resolved{
          .outcome = outcome,
          .forward = Through(
              implication.consequents.front(), true,
              implication.settled.nonvacuous)};
    }
    return Answered(outcome);
  }

  // LRM 16.12.11 and 16.12.13: `always` holds where every instance in its
  // range holds, `eventually` where one does; LRM 16.14.8 p-u: nonvacuous
  // where an instance is, with none before it having failed (`always`) or
  // held (`eventually`).
  auto ResolveRange(RangeState& range) -> PropertyOutcome {
    const Quantification quantified = QuantificationOf(range.quantifier);
    const PropertyAnswer decides = quantified.decides;
    const bool some = HoldsAsItStands(decides);
    const auto fold = quantified.combine;
    const auto earliest = [](std::optional<std::uint64_t>& first,
                             std::uint64_t offset) {
      first = std::min(first.value_or(offset), offset);
    };
    PropertyAnswer answer =
        range.first_decided.has_value() ? decides : Reversed(decides);
    std::optional<std::uint64_t> first_decided = range.first_decided;
    std::optional<std::uint64_t> first_nonvacuous = range.first_nonvacuous;
    std::vector<StartedOperand> live;
    for (StartedOperand& started : range.live) {
      const PropertyOutcome outcome = Resolve(started.operand);
      answer = fold(answer, outcome.answer);
      const bool decided = HoldsAsItStands(outcome.answer) == some;
      if (decided) earliest(first_decided, started.offset);
      if (outcome.nonvacuous) earliest(first_nonvacuous, started.offset);
      if (!IsSettled(outcome.answer)) {
        live.push_back(started);
        continue;
      }
      if (outcome.answer == decides) {
        earliest(range.first_decided, started.offset);
      }
      if (outcome.nonvacuous) earliest(range.first_nonvacuous, started.offset);
    }
    range.live = std::move(live);
    const bool more =
        range.max == support::kUnbounded || range.next_offset <= range.max;
    if (more) answer = fold(answer, Unfinished(range.strong));
    const bool nonvacuous =
        first_nonvacuous.has_value() &&
        (!first_decided.has_value() || *first_nonvacuous <= *first_decided);
    return PropertyOutcome{.answer = answer, .nonvacuous = nonvacuous};
  }

  // LRM 16.12.12: `p until q` holds at a tick where q holds there, or p holds
  // there and it holds at the next; past the last tick started, a weak one
  // holds and a strong one waits. No tick after the first where p failed or q
  // held is read. LRM 16.14.8 v-y: nonvacuous at the first tick an operand is
  // nonvacuous, with q holding at no tick before it and p at every one.
  auto ResolveUntil(UntilState& until) -> Resolved {
    std::vector<PropertyOutcome> lhs;
    std::vector<PropertyOutcome> rhs;
    for (UntilPair& pair : until.pairs) {
      lhs.push_back(Resolve(pair.lhs));
      rhs.push_back(Resolve(pair.rhs));
    }
    for (std::size_t k = 0; k < until.pairs.size(); ++k) {
      const bool ends = lhs[k].answer == PropertyAnswer::kFails ||
                        rhs[k].answer == PropertyAnswer::kHoldsStrongly;
      if (!ends) continue;
      for (std::size_t later = k + 1; later < until.pairs.size(); ++later) {
        Kill(until.pairs[later].lhs);
        Kill(until.pairs[later].rhs);
      }
      until.pairs.resize(k + 1);
      lhs.resize(k + 1);
      rhs.resize(k + 1);
      until.stopped = true;
      break;
    }
    PropertyAnswer answer = Unfinished(until.strong);
    for (std::size_t k = until.pairs.size(); k-- > 0;) {
      answer = (until.stopped && k + 1 == until.pairs.size())
                   ? rhs[k].answer
                   : std::max(rhs[k].answer, std::min(lhs[k].answer, answer));
    }
    const auto counts = [&](std::size_t k) {
      return lhs[k].nonvacuous ||
             (!until.nonvacuous_by_lhs && rhs[k].nonvacuous);
    };
    bool nonvacuous = until.nonvacuous;
    for (std::size_t k = 0; k < until.pairs.size() && !nonvacuous; ++k) {
      nonvacuous = counts(k);
      if (HoldsAsItStands(rhs[k].answer) || !HoldsAsItStands(lhs[k].answer))
        break;
    }
    // A tick where p held and q failed, both for good, is passed.
    std::size_t passed = 0;
    while (passed < until.pairs.size() &&
           (!until.stopped || passed + 1 != until.pairs.size()) &&
           lhs[passed].answer == PropertyAnswer::kHoldsStrongly &&
           rhs[passed].answer == PropertyAnswer::kFails) {
      until.nonvacuous = until.nonvacuous || counts(passed);
      ++passed;
    }
    until.pairs.erase(
        until.pairs.begin(),
        until.pairs.begin() + static_cast<std::ptrdiff_t>(passed));
    const PropertyOutcome outcome{.answer = answer, .nonvacuous = nonvacuous};
    // Where p has settled at the tick that stopped the range, q there is the
    // answer.
    if (until.stopped && until.pairs.size() == 1 &&
        IsSettled(lhs[passed].answer)) {
      const UntilPair last = until.pairs.front();
      until.pairs.clear();
      return Resolved{
          .outcome = outcome,
          .forward = Through(
              last.rhs, !until.nonvacuous_by_lhs,
              until.nonvacuous || lhs[passed].nonvacuous)};
    }
    return Answered(outcome);
  }

  void Tick(PropertyHost& host_in) {
    SteppedBy(host_in);
    tick = started ? tick + 1 : 0;
    work = next.Take();
    ReadAbortConditions(true);
    if (!started) {
      started = true;
      root = Start(program->root, contexts.Start());
    }
    StartDue();
    Drain();
    CloseEndedFrames();
    MarkWhatCanEnd();
    outcome = Resolve(root);
    ClearFrameMatches();
    for (const Thread& thread : visited.Take()) Drop(thread);
  }

  void TestAborts(PropertyHost& host_in) {
    if (!started) return;
    SteppedBy(host_in);
    ReadAbortConditions(false);
    outcome = Resolve(root);
  }

  // Whether a partial match entering the `intersect` at `node` reaches a pair
  // of matches ending at one tick on letters every Boolean holds at.
  static auto FreshIntersectJoins(
      const PreparedProperty& property, SequenceNodeId node) -> bool {
    State run = OnEveryBooleanHolding(property);
    Thread entering;
    entering.node = node;
    entering.context = run.contexts.Start();
    entering.owner = InstanceOwner{
        .instance = run.AddInstance(entering.context, SequenceState{})};
    entering.counts.assign(property.program.count_slots, 0);
    run.Visit(std::move(entering));
    return run.JoinsOnEveryBooleanHolding(run.open_frames.front(), {});
  }
};

auto Prepare(support::PropertyProgram program) -> PreparedProperty {
  PreparedProperty property{
      .program = std::move(program), .can_end = {}, .frame_joins = {}};
  const auto& sequences = property.program.sequences;
  std::vector<std::optional<bool>> joins(sequences.size());
  const auto fresh_joins = [&](SequenceNodeId node) {
    std::optional<bool>& known = joins[node.value];
    if (!known.has_value()) {
      known = AttemptEvaluation::State::FreshIntersectJoins(property, node);
    }
    return *known;
  };
  // The least set closed under a node reaching an end where one of its
  // successors does: on letters every Boolean holds at, a delay and a counted
  // repetition always reach their window, and a repetition's end its leaving
  // once its body can complete, which a thread standing in the body shows.
  std::vector<bool>& can_end = property.can_end;
  can_end.assign(sequences.size(), false);
  bool grew = true;
  while (grew) {
    grew = false;
    for (const SequenceNodeId node : property.program.SequenceIds()) {
      if (can_end[node.value]) continue;
      const support::SequenceNode& at = sequences[node.value];
      const bool next_ends = std::ranges::any_of(
          support::SuccessorsOf(at), [&](const support::SequenceEdge& edge) {
            return can_end[edge.to.value];
          });
      const bool ends = std::visit(
          Overloaded{
              [&](const support::TestNode&) { return next_ends; },
              [&](const support::DelayNode&) { return next_ends; },
              [&](const support::CountNode&) { return next_ends; },
              [&](const support::ForkNode&) { return next_ends; },
              [&](const support::RepeatStartNode&) { return next_ends; },
              [&](const support::RepeatEndNode&) { return next_ends; },
              [&](const support::ActionNode&) { return next_ends; },
              [](const support::MatchNode&) { return true; },
              [&](const support::IntersectNode&) {
                return next_ends && fresh_joins(node);
              },
              [&](const support::AndNode& both) {
                const bool left = can_end[both.left.value];
                const bool right = can_end[both.right.value];
                return next_ends && (left || right) &&
                       (left || both.left_matches_empty) &&
                       (right || both.right_matches_empty);
              },
              [&](const support::FirstMatchNode& first) {
                return next_ends && can_end[first.operand.value];
              }},
          at);
      if (ends) {
        can_end[node.value] = true;
        grew = true;
      }
    }
  }
  return property;
}

AttemptEvaluation::AttemptEvaluation(const PreparedProperty& property)
    : state_(std::make_unique<State>(property)) {
}

AttemptEvaluation::AttemptEvaluation(AttemptEvaluation&&) noexcept = default;
auto AttemptEvaluation::operator=(AttemptEvaluation&&) noexcept
    -> AttemptEvaluation& = default;
AttemptEvaluation::~AttemptEvaluation() = default;

void AttemptEvaluation::Tick(PropertyHost& host) {
  state_->Tick(host);
}

void AttemptEvaluation::TestAborts(PropertyHost& host) {
  state_->TestAborts(host);
}

auto AttemptEvaluation::Outcome() const -> PropertyOutcome {
  return state_->outcome;
}

}  // namespace lyra::runtime
