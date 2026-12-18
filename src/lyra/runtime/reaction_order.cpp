#include "lyra/runtime/reaction_order.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <limits>
#include <memory>
#include <optional>
#include <span>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/net.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/source_follower.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/runtime/waits_reached.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kNone = std::numeric_limits<std::uint32_t>::max();

// When, in a pass, a change can arrive somewhere, as the last ranked component
// on its way there and how many reactions no rank orders it went through
// since. A ranked reaction runs once every lower rank has, so what it writes
// arrives then, whatever came before it; but the pass takes ranked reactions
// one at a time, and runs what each wakes before it takes the next, so what
// two ranked components write arrives apart even at one rank. Two arrivals
// are told apart and never compared for which is sooner, so each ranked
// component is numbered as it is met, and the two are held as one number.
using Arrival = std::uint64_t;

constexpr Arrival kAtTheStart = 0;
// What a loop writes, which arrives again for as long as the loop runs.
constexpr Arrival kWithoutEnd = std::numeric_limits<Arrival>::max();

constexpr auto AfterRankedComponent(std::uint32_t numbered) -> Arrival {
  return Arrival{numbered} << 32U;
}

// A node of the graph the ranking walks: a reaction, whose edges are what it
// writes; a follower whose update is queued, whose edge is the storage that
// update writes; or waits some write reaches.
using Node = std::variant<Reaction*, SourceFollower*, WaitsReached>;

// Hands to `reach` what a write of the whole of `written` reaches.
void ReachWhole(
    const WrittenStorage& written,
    base::FunctionRef<void(WaitsReached)> reach) {
  std::visit(
      Overloaded{
          [](std::monostate) {},
          [&](Observable* place) { reach(WholePlace{.place = place}); },
          [&](ConnectableNet* net) { reach(WholeNet{.net = net}); }},
      written);
}

// The steps out of `waits`: to each reaction waiting in a list, handed to
// `reader`, and to each follower there whose update a change queues, handed
// to `queues`; to whatever waits on the storage a follower copying the place
// at the occurrence writes, which it writes before anything the occurrence
// woke runs; and from a whole to every list it stands for. The last two are
// handed to `reach`. Nothing else a wait tells writes anything the order sees.
template <class Reader, class Queues>
void ForEachStepOut(
    const WaitsReached& waits, const Reader& reader, const Queues& queues,
    base::FunctionRef<void(WaitsReached)> reach) {
  std::visit(
      Overloaded{
          [&](IntrusiveHList<WaitMembership>* list) {
            list->ForEach([&](WaitMembership& membership) {
              std::visit(
                  Overloaded{
                      [&](Reaction* waiting) { reader(*waiting); },
                      [&](SourceFollower* follower) {
                        if (follower->Queued() != nullptr) {
                          queues(*follower);
                          return;
                        }
                        ReachWhole(follower->Gives(), reach);
                      },
                      [](WatchingAwaiter*) {}, [](SampledValue*) {},
                      [](ProgramThreads*) {}, [](PropertyEvaluation*) {},
                      [](DumpWatch*) {}, [](CallbackWatch*) {}},
                  membership.observer.Get());
            });
          },
          [&](const WholePlace& whole) { whole.place->ForEachWaitList(reach); },
          [&](const WholeNameAlone& whole) {
            whole.net->ForEachWaitListUnderThisNameAlone(reach);
          },
          [&](const WholeNet& whole) {
            whole.net->ForEachWaitListOfWhole(reach);
          }},
      waits);
}

// The graph from writers through the waits their writes reach to the
// reactions waiting there, by number, each node's successors one run of
// `successors`.
struct Graph {
  std::vector<Node> nodes;
  // Where each node's successors begin, and past the last node, where they
  // end.
  std::vector<std::uint32_t> first_successor;
  std::vector<std::uint32_t> successors;
};

// The strongly connected components, numbered in the order Tarjan's algorithm
// finishes them, so an edge between two components always leaves the higher
// number for the lower: each node's component, each component's size, and
// every node in finishing order, those of one component together. Iterative,
// since a chain of reactions is as deep as a design's logic.
struct Components {
  std::vector<std::uint32_t> of;
  std::vector<std::uint32_t> size;
  std::vector<std::uint32_t> finished;
};

auto StronglyConnectedComponents(const Graph& graph) -> Components {
  const auto count = static_cast<std::uint32_t>(graph.nodes.size());
  std::vector<std::uint32_t> index(count, kNone);
  std::vector<std::uint32_t> low(count, 0);
  std::vector<bool> on_stack(count, false);
  std::vector<std::uint32_t> stack;
  struct Visit {
    std::uint32_t node;
    std::uint32_t next;
  };
  std::vector<Visit> visits;
  Components components{
      .of = std::vector<std::uint32_t>(count, kNone),
      .size = {},
      .finished = {}};
  components.finished.reserve(count);
  std::uint32_t visited = 0;
  const auto enter = [&](std::uint32_t node) {
    index[node] = visited;
    low[node] = visited;
    ++visited;
    stack.push_back(node);
    on_stack[node] = true;
    visits.push_back({.node = node, .next = graph.first_successor[node]});
  };
  for (std::uint32_t root = 0; root < count; ++root) {
    if (index[root] != kNone) {
      continue;
    }
    enter(root);
    while (!visits.empty()) {
      const std::uint32_t node = visits.back().node;
      if (const std::uint32_t at = visits.back().next;
          at != graph.first_successor[node + 1]) {
        ++visits.back().next;
        const std::uint32_t successor = graph.successors[at];
        if (index[successor] == kNone) {
          enter(successor);
        } else if (on_stack[successor]) {
          low[node] = std::min(low[node], index[successor]);
        }
        continue;
      }
      visits.pop_back();
      if (!visits.empty()) {
        const std::uint32_t caller = visits.back().node;
        low[caller] = std::min(low[caller], low[node]);
      }
      if (low[node] != index[node]) {
        continue;
      }
      const auto component = static_cast<std::uint32_t>(components.size.size());
      std::uint32_t size = 0;
      std::uint32_t member = kNone;
      while (member != node) {
        member = stack.back();
        stack.pop_back();
        on_stack[member] = false;
        components.of[member] = component;
        components.finished.push_back(member);
        ++size;
      }
      components.size.push_back(size);
    }
  }
  return components;
}

// Builds the graph, node by node in the order they are numbered: a node's
// edges are found as it is reached in that order, so each node's successors
// are laid out together, and an edge already found from the node being laid
// out is the one into a node it last gained an edge into. Waits reached as a
// whole are one node however many writes reach them, laid out once, which is
// what keeps the walk following the waits there are rather than the writes
// times the waits.
class GraphBuilder {
 public:
  explicit GraphBuilder(Graph& graph) : graph_(&graph) {
  }

  // Numbers `reaction`, a writer no write has reached, once every node
  // numbered before it has begun its edges, and begins its edges.
  void BeginWriter(Reaction& reaction) {
    Begin(NodeOf(&reaction));
  }

  // Begins the edges of the next node in number order, answering it; none
  // once every node has begun.
  auto BeginNext() -> std::optional<std::uint32_t> {
    const auto node =
        static_cast<std::uint32_t>(graph_->first_successor.size());
    if (node == graph_->nodes.size()) {
      return std::nullopt;
    }
    Begin(node);
    return node;
  }

  // Whether `reaction` is numbered, as a writer or as a write reached it.
  [[nodiscard]] auto Holds(const Reaction& reaction) const -> bool {
    const auto procedure =
        static_cast<std::size_t>(reaction.ProcedureNumber().value);
    return procedure < reactions_.size() && reactions_[procedure] != kNone;
  }

  // The node numbered for `reached`, none where no write reached it.
  [[nodiscard]] auto Find(const WaitsReached& reached) const
      -> std::optional<std::uint32_t> {
    return std::visit(
        Overloaded{
            [&](IntrusiveHList<WaitMembership>* list) {
              return Numbered(lists_, list);
            },
            [&](const WholePlace& whole) {
              return Numbered(places_, whole.place);
            },
            [&](const WholeNameAlone& whole) {
              return Numbered(names_, whole.net);
            },
            [&](const WholeNet& whole) { return Numbered(nets_, whole.net); }},
        reached);
  }

  // The node numbered for the follower `queues`, none where no write reached
  // it.
  [[nodiscard]] auto Find(const SourceFollower& queues) const
      -> std::optional<std::uint32_t> {
    return Numbered(followers_, &queues);
  }

  void Finish() {
    graph_->first_successor.push_back(
        static_cast<std::uint32_t>(graph_->successors.size()));
  }

  // What a walk of the waits a write reaches hands each list of waits or whole
  // to: an edge from the node being laid out into it.
  [[nodiscard]] auto Reach() -> base::FunctionRef<void(WaitsReached)> {
    return {this, [](void* builder, WaitsReached reached) {
              static_cast<GraphBuilder*>(builder)->EdgeToWaits(reached);
            }};
  }

  // The edges out of waits already numbered, one for each step out of them.
  void LayOut(const WaitsReached& waits) {
    ForEachStepOut(
        waits,
        [&](Reaction& reader) {
          ++visits_;
          const std::uint32_t to = NodeOf(&reader);
          ++memberships_reached_[to];
          EdgeTo(to);
        },
        [&](SourceFollower& queues) {
          ++visits_;
          EdgeTo(NodeOf(&queues));
        },
        Reach());
  }

  // How many memberships of the reaction numbered `node` the walk reached.
  [[nodiscard]] auto MembershipsReached(std::uint32_t node) const
      -> std::uint32_t {
    return memberships_reached_[node];
  }

  [[nodiscard]] auto Visits() const -> std::uint64_t {
    return visits_;
  }

 private:
  void Begin(std::uint32_t node) {
    graph_->first_successor.push_back(
        static_cast<std::uint32_t>(graph_->successors.size()));
    from_ = node;
  }

  void EdgeToWaits(WaitsReached reached) {
    ++visits_;
    EdgeTo(NodeOf(reached));
  }

  auto Number(Node node) -> std::uint32_t {
    const auto number = static_cast<std::uint32_t>(graph_->nodes.size());
    graph_->nodes.push_back(std::move(node));
    last_source_.push_back(kNone);
    memberships_reached_.push_back(0);
    return number;
  }

  // A reaction's number, found by its number among the run's procedures.
  auto NodeOf(Reaction* reaction) -> std::uint32_t {
    const auto procedure =
        static_cast<std::size_t>(reaction->ProcedureNumber().value);
    if (procedure >= reactions_.size()) {
      reactions_.resize(procedure + 1, kNone);
    }
    std::uint32_t& node = reactions_[procedure];
    if (node == kNone) {
      node = Number(reaction);
    }
    return node;
  }

  auto NodeOf(SourceFollower* queues) -> std::uint32_t {
    const auto [entry, made] = followers_.try_emplace(queues, kNone);
    if (made) {
      entry->second = Number(queues);
    }
    return entry->second;
  }

  // The number `by_key` holds for `key`, none where it holds none.
  template <class Map, class Key>
  [[nodiscard]] static auto Numbered(const Map& by_key, const Key* key)
      -> std::optional<std::uint32_t> {
    const auto entry = by_key.find(key);
    if (entry == by_key.end()) {
      return std::nullopt;
    }
    return entry->second;
  }

  auto NodeOf(const WaitsReached& reached) -> std::uint32_t {
    const auto numbered = [&](auto& by_key, const auto* key) {
      const auto [entry, made] = by_key.try_emplace(key, kNone);
      if (made) {
        entry->second = Number(reached);
      }
      return entry->second;
    };
    return std::visit(
        Overloaded{
            [&](IntrusiveHList<WaitMembership>* list) {
              return numbered(lists_, list);
            },
            [&](const WholePlace& whole) {
              return numbered(places_, whole.place);
            },
            [&](const WholeNameAlone& whole) {
              return numbered(names_, whole.net);
            },
            [&](const WholeNet& whole) { return numbered(nets_, whole.net); }},
        reached);
  }

  void EdgeTo(std::uint32_t to) {
    if (last_source_[to] == from_) {
      return;
    }
    last_source_[to] = from_;
    graph_->successors.push_back(to);
  }

  Graph* graph_;
  std::uint32_t from_ = kNone;
  // The node whose edges last gained one into each node.
  std::vector<std::uint32_t> last_source_;
  std::vector<std::uint32_t> memberships_reached_;
  // The node numbered for each reaction, by its number among the run's
  // procedures, which every static process takes as the run brings it up, so
  // the reactions' are among the first; none for one not numbered.
  std::vector<std::uint32_t> reactions_;
  // The node numbered for each list of waits and for each whole, one map per
  // kind, since one address can stand for two nodes: a place holds its first
  // list of waits at its own address, and a net stands both for itself written
  // whole and for the waits under its name alone.
  std::unordered_map<const IntrusiveHList<WaitMembership>*, std::uint32_t>
      lists_;
  std::unordered_map<const Observable*, std::uint32_t> places_;
  std::unordered_map<const ConnectableNet*, std::uint32_t> names_;
  std::unordered_map<const ConnectableNet*, std::uint32_t> nets_;
  // The node numbered for each follower whose update a write reached.
  std::unordered_map<const SourceFollower*, std::uint32_t> followers_;
  std::uint64_t visits_ = 0;
};

// Takes each node a write of a process run as a coroutine reaches to be reached
// at the start of a pass, which is when such a write is taken to arrive:
// taking it as arriving apart from every other change would rank every
// reaction one writes beside another source, a flop whose clock and reset two
// procedures write among them, which costs each run of those a step to save a
// run again only where the coroutine was woken in the middle of the pass.
// Waits the graph does not hold are reached by no reaction's write, so a
// reaction waiting there already takes what reaches it there to arrive at the
// start; the walk goes on past them only through a follower waiting there, to
// the waits it writes, and expands each whole once. A follower whose update is
// queued is a node of its own, marked where the graph holds it.
class StartMarker {
 public:
  StartMarker(const GraphBuilder& builder, std::span<Arrival> earliest)
      : builder_(&builder), earliest_(earliest) {
  }

  [[nodiscard]] auto Reach() -> base::FunctionRef<void(WaitsReached)> {
    return {this, [](void* marker, WaitsReached reached) {
              static_cast<StartMarker*>(marker)->Mark(reached);
            }};
  }

  [[nodiscard]] auto Visits() const -> std::uint64_t {
    return visits_;
  }

 private:
  void Mark(const WaitsReached& reached) {
    ++visits_;
    if (const std::optional<std::uint32_t> node = builder_->Find(reached)) {
      earliest_[*node] = kAtTheStart;
      return;
    }
    const bool first_time = std::visit(
        Overloaded{
            [](IntrusiveHList<WaitMembership>*) { return true; },
            [&](const WholePlace& whole) {
              return places_.insert(whole.place).second;
            },
            [&](const WholeNameAlone& whole) {
              return names_.insert(whole.net).second;
            },
            [&](const WholeNet& whole) {
              return nets_.insert(whole.net).second;
            }},
        reached);
    if (first_time) {
      ForEachStepOut(
          reached, [](const Reaction&) {},
          [&](const SourceFollower& queues) { MarkQueued(queues); }, Reach());
    }
  }

  // An update the graph holds is reached at the start; the walk goes on past
  // one it does not to the storage it writes.
  void MarkQueued(const SourceFollower& queues) {
    ++visits_;
    if (const std::optional<std::uint32_t> node = builder_->Find(queues)) {
      earliest_[*node] = kAtTheStart;
      return;
    }
    if (followers_.insert(&queues).second) {
      ReachWhole(queues.Gives(), Reach());
    }
  }

  const GraphBuilder* builder_;
  std::span<Arrival> earliest_;
  // The wholes expanded, one set per kind, since one address can stand for
  // two: a net stands both for itself written whole and for the waits under
  // its name alone.
  std::unordered_set<const Observable*> places_;
  std::unordered_set<const ConnectableNet*> names_;
  std::unordered_set<const ConnectableNet*> nets_;
  // The updates the graph does not hold, walked past once each.
  std::unordered_set<const SourceFollower*> followers_;
  std::uint64_t visits_ = 0;
};

}  // namespace

ReactionOrder::ReactionOrder(bool enabled) : orders_(enabled) {
}

void ReactionOrder::AddCoroutine(
    std::weak_ptr<RuntimeProcess> process, const abi::AccessSummary* summary,
    void* object) {
  if (!orders_) {
    return;
  }
  coroutines_.push_back(
      CoroutineWriter{
          .process = std::move(process), .summary = summary, .object = object});
  stale_ = true;
}

void ReactionOrder::RankAfresh(ReactionTable& reactions) {
  stale_ = false;
  if (!orders_) {
    return;
  }
  const RankingUnderWay<kKeepsStatistics> ranking;
  for (Schedulable* const execution : ranked_) {
    execution->SetRank(0);
  }
  ranked_.clear();

  // A coroutine that has ended writes nothing more, so it goes.
  std::erase_if(coroutines_, [](const CoroutineWriter& coroutine) {
    const std::shared_ptr<RuntimeProcess> held = coroutine.process.lock();
    return held == nullptr || held->IsTerminated();
  });

  // Hands the waits each write `writes_` holds reaches to `reach`.
  const auto walk_written = [&](base::FunctionRef<void(WaitsReached)> reach) {
    for (const AccessReport::PartOfStorage& write : writes_.Written()) {
      std::visit(
          Overloaded{
              [](std::monostate) {},
              [&](Observable* place) {
                place->ForEachWaitListReachedBy(write.part, reach);
              },
              [&](ConnectableNet* net) {
                net->ForEachWaitListWrittenReaches(write.part, reach);
              }},
          write.storage);
    }
  };
  // What `reaction` writes as it runs, read off its definition's summary on
  // its object into `writes_`; nothing once it has ended.
  const auto report_writes = [&](const Reaction& reaction) {
    writes_.Clear();
    if (!reaction.HasEnded() && reaction.Summary() != nullptr) {
      writes_.ReportAccesses(reaction.Summary(), reaction.Object());
    }
  };

  // The graph is what the reactions' writes reach, since only a reaction's
  // write can arrive after the start of a pass: a reaction takes a node as its
  // first write is found or as a write reaches it, and waits as an edge first
  // reaches them. A reaction whose writes and whose waits no such write
  // reaches can be ranked by nothing, and takes no node.
  Graph graph;
  GraphBuilder builder(graph);
  const auto lay_out_reached = [&] {
    while (const std::optional<std::uint32_t> node = builder.BeginNext()) {
      const Node reached = graph.nodes[*node];
      std::visit(
          Overloaded{
              [&](Reaction* reaction) {
                report_writes(*reaction);
                walk_written(builder.Reach());
              },
              [&](SourceFollower* queues) {
                ReachWhole(queues->Gives(), builder.Reach());
              },
              [&](const WaitsReached& waits) { builder.LayOut(waits); }},
          reached);
    }
  };
  reactions.ForEach([&](Reaction& reaction) {
    if (builder.Holds(reaction)) {
      return;
    }
    report_writes(reaction);
    if (writes_.Written().empty()) {
      return;
    }
    builder.BeginWriter(reaction);
    walk_written(builder.Reach());
    lay_out_reached();
  });
  builder.Finish();
  const auto count = static_cast<std::uint32_t>(graph.nodes.size());

  // A coroutine that has not ended writes what its summary states, each write
  // taken to arrive at the start of a pass.
  std::vector<Arrival> earliest(count, kWithoutEnd);
  StartMarker start(builder, earliest);
  for (const CoroutineWriter& coroutine : coroutines_) {
    writes_.Clear();
    writes_.ReportAccesses(coroutine.summary, coroutine.object);
    walk_written(start.Reach());
  }

  // A reaction runs again in a pass where what it waits on changes after it
  // ran, which is where one change reaches it along two ways that arrive at
  // different times, or along a way through a loop. So each node takes the
  // earliest and the latest arrival of what reaches it, a component at a time
  // in topological order: every edge leaves a component for one finished
  // before it, so the reverse of finishing order has every edge into a
  // component come from one taken before it. A reaction whose two differ is
  // ranked, and so is one in a loop, at its component's height, one more than
  // the highest of the components before it holding a reaction; what it writes
  // then arrives once, after it ran. What a reaction no rank orders writes
  // arrives one reaction later than what woke it. A reaction run at the
  // occurrence runs inside what woke it, each time, so what it writes arrives
  // when what woke it did, and it neither takes a height nor is ranked. A
  // drive's update is queued as a reaction woken into a queue is, and ordered
  // as one. A place no stated write reaches is written by a nonblocking
  // assignment, a delayed drive or a write through a handle, and taken, as a
  // coroutine's write is, to be written at the start of a pass: only the last
  // can land in the middle of one, and which storage it reaches is known only
  // as the pass runs (LRM 11.5.3).
  const Components components = StronglyConnectedComponents(graph);
  std::vector<Arrival> latest(count, kAtTheStart);
  std::vector<std::uint32_t> below(count, 0);
  std::vector<std::uint32_t> ranked_heights;
  std::uint32_t highest = 0;
  std::uint32_t ranked_components = 0;
  for (std::size_t end = components.finished.size(); end > 0;) {
    const std::uint32_t component = components.of[components.finished[end - 1]];
    const std::span<const std::uint32_t> block =
        std::span(components.finished)
            .subspan(
                end - components.size[component], components.size[component]);
    end -= block.size();

    Arrival first = kWithoutEnd;
    Arrival last = kAtTheStart;
    std::uint32_t under = 0;
    bool holds_a_reaction = false;
    for (const std::uint32_t node : block) {
      first = std::min(first, earliest[node]);
      last = std::max(last, latest[node]);
      under = std::max(under, below[node]);
      std::visit(
          Overloaded{
              [&](const Reaction* reaction) {
                holds_a_reaction =
                    holds_a_reaction || reaction->WokenIntoAQueue();
                if (reaction->PlacesWatched() >
                    builder.MembershipsReached(node)) {
                  first = kAtTheStart;
                }
              },
              [&](const SourceFollower*) { holds_a_reaction = true; },
              [](const WaitsReached&) {}},
          graph.nodes[node]);
    }
    if (first == kWithoutEnd) {
      first = kAtTheStart;
    }
    const std::uint32_t height = under + (holds_a_reaction ? 1U : 0U);
    const bool in_a_loop = holds_a_reaction && block.size() > 1;
    const bool ranked = in_a_loop || (holds_a_reaction && first != last);
    if (ranked) {
      for (const std::uint32_t node : block) {
        Schedulable* const execution = std::visit(
            Overloaded{
                [](Reaction* reaction) -> Schedulable* { return reaction; },
                [](const SourceFollower* queues) { return queues->Queued(); },
                [](const WaitsReached&) -> Schedulable* { return nullptr; }},
            graph.nodes[node]);
        if (execution != nullptr) {
          ranked_.push_back(execution);
          ranked_heights.push_back(height);
        }
      }
      highest = std::max(highest, height);
      first = AfterRankedComponent(++ranked_components);
      last = in_a_loop ? kWithoutEnd : first;
    } else if (holds_a_reaction) {
      first += 1;
      last = first;
    }
    for (const std::uint32_t node : block) {
      for (std::uint32_t edge = graph.first_successor[node];
           edge != graph.first_successor[node + 1]; ++edge) {
        const std::uint32_t to = graph.successors[edge];
        if (components.of[to] == component) {
          continue;
        }
        earliest[to] = std::min(earliest[to], first);
        latest[to] = std::max(latest[to], last);
        below[to] = std::max(below[to], height);
      }
    }
  }

  // A reaction's rank is how many heights some ranked reaction stands at, up
  // to and including its own.
  std::vector<std::uint32_t> rank_at(highest + 1, 0);
  for (const std::uint32_t height : ranked_heights) {
    rank_at[height] = 1;
  }
  for (std::size_t at = 1; at < rank_at.size(); ++at) {
    rank_at[at] += rank_at[at - 1];
  }
  for (std::size_t at = 0; at < ranked_.size(); ++at) {
    ranked_[at]->SetRank(rank_at[ranked_heights[at]]);
  }

  const std::uint32_t ranks = rank_at.back();
  by_rank_ = std::deque<IntrusiveList<Schedulable>>(ranks + 1);
  nonempty_ranks_.assign((ranks / kRanksPerWord) + 1, 0);
  lowest_word_ = kNothingSetAside;
  if constexpr (kKeepsStatistics) {
    RunWork& counts = TheKeptWork().counts;
    counts.reactions_ranked = ranked_.size();
    counts.ranking_visits += builder.Visits() + start.Visits();
  }
}

auto ReactionOrder::HoldsSetAside() const noexcept -> bool {
  for (std::size_t word = lowest_word_; word < nonempty_ranks_.size(); ++word) {
    for (std::uint64_t ranks = nonempty_ranks_[word]; ranks != 0;
         ranks &= ranks - 1) {
      if (!by_rank_[(word * kRanksPerWord) + std::countr_zero(ranks)].Empty()) {
        return true;
      }
    }
  }
  return false;
}

void ReactionOrder::PutBack(IntrusiveList<Schedulable>& queue) noexcept {
  for (IntrusiveList<Schedulable>& list : by_rank_) {
    queue.Append(list);
  }
  std::ranges::fill(nonempty_ranks_, 0);
  lowest_word_ = kNothingSetAside;
}

}  // namespace lyra::runtime
