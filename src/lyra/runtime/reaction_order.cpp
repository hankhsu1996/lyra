#include "lyra/runtime/reaction_order.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <limits>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/clocked_processes.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/fanout.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/net.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/trigger.hpp"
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

// Nothing found so far reaches it.
constexpr Arrival kNotReached = 0;
constexpr Arrival kAtTheStart = 1;
// Changes arrive more than once: at two different times, or from a loop, whose
// writes arrive again for as long as it runs.
constexpr Arrival kApart = std::numeric_limits<Arrival>::max();

constexpr auto AfterRankedComponent(std::uint32_t numbered) -> Arrival {
  return Arrival{numbered} << 32U;
}

// The arrival at what both `one` and `other` reach.
constexpr auto Join(Arrival one, Arrival other) -> Arrival {
  if (one == kNotReached || one == other) {
    return other;
  }
  return other == kNotReached ? one : kApart;
}

// A node of the graph the ranking walks: a reaction, whose edges are what it
// writes; the update of what an object is given to, whose edges are the storage
// that update writes; or waits some write reaches, a list of them or a whole.
using Node = std::variant<
    Reaction*, Fanout*, IntrusiveHList<WaitMembership>*, WholePlace,
    WholeNameAlone, WholeNet>;
// A ranking holds one for each, so what each takes is fixed here.
static_assert(sizeof(Node) == 16);

auto NodeOf(const WaitsReached& waits) -> Node {
  return std::visit([](const auto& reached) -> Node { return reached; }, waits);
}

// The reaction `node` is, or none.
auto ReactionAt(const Node& node) -> Reaction* {
  return std::visit(
      Overloaded{
          [](Reaction* reaction) -> Reaction* { return reaction; },
          [](Fanout*) -> Reaction* { return nullptr; },
          [](const WaitsReached&) -> Reaction* { return nullptr; }},
      node);
}

// The nodes a walk has met, each numbered in the order it was met. The nodes
// lie in a row, and a table of their numbers alone, probed onward from where
// a node hashes to, finds one -- the layout of Rust's `IndexSet` -- so a node
// costs no allocation of its own.
class NodeSet {
 public:
  [[nodiscard]] auto Size() const -> std::uint32_t {
    return static_cast<std::uint32_t>(nodes_.size());
  }

  [[nodiscard]] auto At(std::uint32_t number) const -> const Node& {
    return nodes_[number];
  }

  // The number of `node`, none where the walk has not met it.
  [[nodiscard]] auto Find(const Node& node) const
      -> std::optional<std::uint32_t> {
    if (numbers_.empty()) {
      return std::nullopt;
    }
    const std::uint32_t number = numbers_[SlotOf(node)];
    return number == kNone ? std::nullopt : std::optional(number);
  }

  // The number of `node`, and whether this is the first time it is met.
  auto Insert(const Node& node) -> std::pair<std::uint32_t, bool> {
    // A quarter of the table stays free, so a search ends after a few slots.
    if ((nodes_.size() + 1) * 4 > numbers_.size() * 3) {
      Grow();
    }
    std::uint32_t& number = numbers_[SlotOf(node)];
    if (number != kNone) {
      return {number, false};
    }
    number = Size();
    nodes_.push_back(node);
    return {number, true};
  }

  // Gives back the table, which only looking for a node needs, leaving each
  // node at its number.
  void ReleaseTable() {
    // Assigned an empty list instead, a vector would keep its storage.
    numbers_ = std::vector<std::uint32_t>();
  }

 private:
  static constexpr std::size_t kFewestSlots = 16;

  // One address can stand for two nodes -- a place holds its first list of
  // waits at its own address, and a net is a whole of two kinds -- so the kind
  // is hashed too, in the bits every address leaves clear.
  [[nodiscard]] static auto HashOf(const Node& node) -> std::size_t {
    const auto address = std::visit(
        Overloaded{
            [](const Reaction* reaction) {
              return std::bit_cast<std::uintptr_t>(reaction);
            },
            [](const Fanout* fanout) {
              return std::bit_cast<std::uintptr_t>(fanout);
            },
            [](const IntrusiveHList<WaitMembership>* list) {
              return std::bit_cast<std::uintptr_t>(list);
            },
            [](const WholePlace& whole) {
              return std::bit_cast<std::uintptr_t>(whole.place);
            },
            [](const WholeNameAlone& whole) {
              return std::bit_cast<std::uintptr_t>(whole.net);
            },
            [](const WholeNet& whole) {
              return std::bit_cast<std::uintptr_t>(whole.net);
            }},
        node);
    return address + node.index();
  }

  // The slot holding the number of `node`, or the free one it would take.
  [[nodiscard]] auto SlotOf(const Node& node) const -> std::size_t {
    std::size_t slot = base::FirstPlaceOf(HashOf(node), numbers_.size());
    while (numbers_[slot] != kNone && nodes_[numbers_[slot]] != node) {
      slot = (slot + 1) & (numbers_.size() - 1);
    }
    return slot;
  }

  void Grow() {
    const std::size_t slots = std::max(kFewestSlots, numbers_.size() * 2);
    // The smaller table goes first, since only the nodes are read to fill it.
    ReleaseTable();
    numbers_.assign(slots, kNone);
    for (std::uint32_t number = 0; number < Size(); ++number) {
      numbers_[SlotOf(nodes_[number])] = number;
    }
  }

  std::vector<Node> nodes_;
  // The number of a node in each slot, or none; a power of two of them.
  std::vector<std::uint32_t> numbers_;
};

// Hands to `reach` what the update `fanout` reaches, each target of it written
// whole.
void ForEachWaitListReachedBy(
    const Fanout& fanout, base::FunctionRef<void(WaitsReached)> reach) {
  auto reach_whole = [&](const WrittenStorage& written) {
    std::visit(
        Overloaded{
            [](std::monostate) {},
            [&](Observable* place) {
              place->ForEachWaitListReachedBy(VariablePart{}, reach);
            },
            [&](ConnectableNet* net) { reach(WholeNet{.net = net}); }},
        written);
  };
  fanout.ForEachWritten(
      base::FunctionRef<void(const WrittenStorage&)>(reach_whole));
}

// The waits `write` reaches, handed to `reach`.
void ForEachWaitListReachedBy(
    const AccessReport::PartOfStorage& write,
    base::FunctionRef<void(WaitsReached)> reach) {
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

// The steps out of `waits`: to each process waiting in a list, a reaction or
// the awaiter of a coroutine's wait, handed to `reader`; to each update a
// change there queues, handed to `update`; and from a whole to every list it
// stands for, handed to `reach`. Nothing else a wait tells writes anything the
// order sees, or is a process.
template <class Reader, class Update>
void ForEachStepOut(
    const WaitsReached& waits, const Reader& reader, const Update& update,
    base::FunctionRef<void(WaitsReached)> reach) {
  std::visit(
      Overloaded{
          [&](IntrusiveHList<WaitMembership>* list) {
            list->ForEach([&](WaitMembership& membership) {
              std::visit(
                  Overloaded{
                      [&](Reaction* waiting) { reader(*waiting); },
                      [&](WatchingAwaiter* waiting) { reader(*waiting); },
                      [&](Fanout* fanout) { update(*fanout); },
                      [&](ClockedEdge* edge) {
                        auto step = [&](const ClockedProcess& process) {
                          reader(*process.reaction);
                        };
                        edge->ForEachProcess(
                            base::FunctionRef<void(ClockedProcess&)>(step));
                      },
                      [](ProgramThreads*) {}, [](PropertyEvaluationAwaiter*) {},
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
  NodeSet nodes;
  // Where each node's successors begin, and past the last node, where they
  // end.
  std::vector<std::uint32_t> first_successor;
  std::vector<std::uint32_t> successors;
};

// The strongly connected components: each node's, and every node in the order
// the search finishes them, those of one component together, so an edge between
// two components always leaves the one finished later.
struct Components {
  std::vector<std::uint32_t> of;
  std::vector<std::uint32_t> finished;
};

// Pearce's form of Tarjan's algorithm, which holds one number and one mark for
// each node. A node on the way to being finished holds the lowest place in the
// order of visiting that it is known to reach, and a finished one its
// component. Places count up from one and are given back as nodes finish, and
// components count down from the number of nodes, so every component is above
// every place in use, and reaching a finished node lowers nothing. Iterative,
// since a chain of reactions is as deep as a design's logic.
auto StronglyConnectedComponents(const Graph& graph) -> Components {
  constexpr std::uint32_t kNotVisited = 0;
  const std::uint32_t count = graph.nodes.Size();
  Components components{
      .of = std::vector<std::uint32_t>(count, kNotVisited), .finished = {}};
  components.finished.reserve(count);
  std::vector<std::uint32_t>& reaches = components.of;
  // Whether a node reaches one visited before it, so it is in the component of
  // a node visited earlier.
  std::vector<bool> joins_earlier(count, false);
  // The nodes whose successors are being visited, each reached from the one
  // before it, and the edge each visits next.
  struct Visit {
    std::uint32_t node;
    std::uint32_t next;
  };
  std::vector<Visit> path;
  // The nodes left whose component is not finished.
  std::vector<std::uint32_t> unfinished;
  std::uint32_t next_place = 1;
  std::uint32_t next_component = count;
  const auto enter = [&](std::uint32_t node) {
    reaches[node] = next_place++;
    path.push_back({.node = node, .next = graph.first_successor[node]});
  };
  const auto finish = [&](std::uint32_t node) {
    reaches[node] = next_component;
    components.finished.push_back(node);
    --next_place;
  };
  for (std::uint32_t root = 0; root < count; ++root) {
    if (reaches[root] != kNotVisited) {
      continue;
    }
    enter(root);
    while (!path.empty()) {
      const std::uint32_t node = path.back().node;
      if (const std::uint32_t edge = path.back().next;
          edge != graph.first_successor[node + 1]) {
        const std::uint32_t successor = graph.successors[edge];
        if (reaches[successor] == kNotVisited) {
          // The edge is taken again once the successor is left, and what the
          // successor then holds is what `node` learns through it.
          enter(successor);
          continue;
        }
        ++path.back().next;
        if (reaches[successor] < reaches[node]) {
          reaches[node] = reaches[successor];
          joins_earlier[node] = true;
        }
        continue;
      }
      path.pop_back();
      if (joins_earlier[node]) {
        unfinished.push_back(node);
        continue;
      }
      while (!unfinished.empty() &&
             reaches[unfinished.back()] >= reaches[node]) {
        finish(unfinished.back());
        unfinished.pop_back();
      }
      finish(node);
      --next_component;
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
    Begin(Number(&reaction));
  }

  // Begins the edges of the next node in number order, answering it; none
  // once every node has begun.
  auto BeginNext() -> std::optional<std::uint32_t> {
    const auto node =
        static_cast<std::uint32_t>(graph_->first_successor.size());
    if (node == graph_->nodes.Size()) {
      return std::nullopt;
    }
    Begin(node);
    return node;
  }

  // Whether `reaction` is numbered, as a writer or as a write reached it.
  [[nodiscard]] auto Holds(Reaction& reaction) const -> bool {
    return graph_->nodes.Find(&reaction).has_value();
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

  // The edges out of waits already numbered, one for each step out of them. A
  // coroutine waiting there takes no edge: no rank orders it.
  void LayOut(const WaitsReached& waits) {
    ForEachStepOut(
        waits,
        Overloaded{
            [&](Reaction& reader) {
              ++visits_;
              const std::uint32_t to = Number(&reader);
              ++reached_[to].memberships;
              EdgeTo(to);
            },
            [](const WatchingAwaiter&) {}},
        [&](Fanout& fanout) {
          ++visits_;
          EdgeTo(Number(&fanout));
        },
        Reach());
  }

  // How many memberships of the reaction numbered `node` the walk reached.
  [[nodiscard]] auto MembershipsReached(std::uint32_t node) const
      -> std::uint32_t {
    return reached_[node].memberships;
  }

  [[nodiscard]] auto Visits() const -> std::uint64_t {
    return visits_;
  }

 private:
  // What the walk has found of a node: the node whose edges last gained one
  // into it, and, for a reaction, how many of its memberships were reached.
  struct Reached {
    std::uint32_t last_source = kNone;
    std::uint32_t memberships = 0;
  };

  void Begin(std::uint32_t node) {
    graph_->first_successor.push_back(
        static_cast<std::uint32_t>(graph_->successors.size()));
    from_ = node;
  }

  void EdgeToWaits(WaitsReached reached) {
    ++visits_;
    EdgeTo(Number(NodeOf(reached)));
  }

  auto Number(const Node& node) -> std::uint32_t {
    const auto [number, first_met] = graph_->nodes.Insert(node);
    if (first_met) {
      reached_.emplace_back();
    }
    return number;
  }

  void EdgeTo(std::uint32_t to) {
    if (reached_[to].last_source == from_) {
      return;
    }
    reached_[to].last_source = from_;
    graph_->successors.push_back(to);
  }

  Graph* graph_;
  std::uint32_t from_ = kNone;
  std::vector<Reached> reached_;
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
// start; the walk goes on past them only through an update a change there
// queues, to the waits it reaches, and goes on past each update and each whole
// once. An update the graph holds is a node of its own, marked there.
class StartMarker {
 public:
  StartMarker(const NodeSet& held, std::span<Arrival> arrivals)
      : held_(&held), arrivals_(arrivals) {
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
    const Node node = NodeOf(reached);
    if (!MarkIfHeld(node) && passed_.Insert(node).second) {
      GoOnPast(reached);
    }
  }

  // The same for what a whole stands for. The walk steps out of a whole once,
  // so it meets each list there once through it and keeps no record of one.
  void MarkWithinWhole(const WaitsReached& reached) {
    std::visit(
        Overloaded{
            [&](IntrusiveHList<WaitMembership>* list) {
              if (!MarkIfHeld(list)) {
                GoOnPast(reached);
              }
            },
            [&](const WholePlace&) { Mark(reached); },
            [&](const WholeNameAlone&) { Mark(reached); },
            [&](const WholeNet&) { Mark(reached); }},
        reached);
  }

  void GoOnPast(const WaitsReached& reached) {
    ForEachStepOut(
        reached, [](const auto&) {},
        [&](Fanout& fanout) {
          if (!MarkIfHeld(&fanout) && passed_.Insert(&fanout).second) {
            ForEachWaitListReachedBy(fanout, Reach());
          }
        },
        {this, [](void* marker, WaitsReached within) {
           static_cast<StartMarker*>(marker)->MarkWithinWhole(within);
         }});
  }

  // Marks `node` reached at the start where the graph holds it, and answers
  // whether it does.
  auto MarkIfHeld(const Node& node) -> bool {
    ++visits_;
    const std::optional<std::uint32_t> number = held_->Find(node);
    if (number.has_value()) {
      arrivals_[*number] = kAtTheStart;
    }
    return number.has_value();
  }

  const NodeSet* held_;
  std::span<Arrival> arrivals_;
  // What the walk has gone on past, so that however many writes reach it, it is
  // stepped out of once.
  NodeSet passed_;
  std::uint64_t visits_ = 0;
};

// Finds which of the procedures a report names each write wakes: the waits the
// write reaches, those the update of an object it reaches writes on, and each
// process waiting there. The writer itself is woken only where it is a
// continuous process, which a change it makes as it executes runs again (LRM
// 4.9.1); a procedure's timing control measures afresh from such a change
// instead (LRM 9.4.2).
class WakeFinder {
 public:
  explicit WakeFinder(std::span<const ProcedureId> procedures)
      : procedures_(procedures) {
  }

  void Find(ProcedureId writer, const AccessReport::PartOfStorage& write) {
    writer_ = writer;
    storage_ = write.storage;
    passed_ = {};
    ForEachWaitListReachedBy(write, Reach());
  }

  [[nodiscard]] auto Take() -> std::vector<ReactionOrder::Wake> {
    return std::move(wakes_);
  }

 private:
  [[nodiscard]] auto Reach() -> base::FunctionRef<void(WaitsReached)> {
    return {this, [](void* finder, WaitsReached reached) {
              static_cast<WakeFinder*>(finder)->Visit(reached);
            }};
  }

  void Visit(const WaitsReached& reached) {
    if (!passed_.Insert(NodeOf(reached)).second) {
      return;
    }
    ForEachStepOut(
        reached,
        Overloaded{
            [&](const Reaction& reaction) {
              Woke(
                  reaction.ProcedureNumber(),
                  reaction.RunsAgainOnAChangeItMakes());
            },
            [&](const WatchingAwaiter& awaiter) {
              if (const Activation* parked = awaiter.Parked()) {
                Woke(
                    ProcedureOf(parked->Context().procedure).id,
                    awaiter.RunsAgainOnAChangeItMakes());
              }
            }},
        [&](Fanout& fanout) {
          if (passed_.Insert(&fanout).second) {
            ForEachWaitListReachedBy(fanout, Reach());
          }
        },
        Reach());
  }

  void Woke(ProcedureId woken, bool runs_again_on_a_change_it_makes) {
    if (std::ranges::find(procedures_, woken) == procedures_.end()) {
      return;
    }
    if (woken == writer_ && !runs_again_on_a_change_it_makes) {
      return;
    }
    const ReactionOrder::Wake wake{
        .woken = woken, .writer = writer_, .storage = storage_};
    if (std::ranges::find(wakes_, wake) == wakes_.end()) {
      wakes_.push_back(wake);
    }
  }

  std::span<const ProcedureId> procedures_;
  ProcedureId writer_;
  WrittenStorage storage_;
  // What the walk of one write has stepped out of, each once, which is what
  // ends it where objects are given to one another round a loop.
  NodeSet passed_;
  std::vector<ReactionOrder::Wake> wakes_;
};

}  // namespace

ReactionOrder::ReactionOrder(bool enabled) : orders_(enabled) {
}

void ReactionOrder::AddCoroutine(
    ProcedureId procedure, std::weak_ptr<RuntimeProcess> process,
    const abi::AccessSummary* summary, void* object) {
  coroutines_.push_back(
      CoroutineWriter{
          .procedure = procedure,
          .process = std::move(process),
          .writes = {.summary = summary, .object = object}});
  stale_ = true;
}

void ReactionOrder::Rank(ReactionTable& reactions) {
  stale_ = false;
  if (!orders_) {
    return;
  }
  const RankingUnderWay<kKeepsStatistics> ranking;
  for (Reaction* const reaction : ranked_) {
    reaction->SetRank(0);
  }
  ranked_.clear();

  // Hands the waits each write `writes_` holds reaches to `reach`.
  const auto walk_written = [&](base::FunctionRef<void(WaitsReached)> reach) {
    for (const AccessReport::PartOfStorage& write : writes_.Written()) {
      ForEachWaitListReachedBy(write, reach);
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
  // How what reaches each node arrives there. A place no stated write reaches
  // is written by a nonblocking assignment, a delayed drive or a write through
  // a handle, and taken, as a coroutine's write is, to be written at the start
  // of a pass: only the last can land in the middle of one, and which storage
  // it reaches is known only as the pass runs (LRM 11.5.3).
  std::vector<Arrival> arrivals;
  {
    // Every reaction in the design is walked, so what only the walk needs ends
    // with it, before the search holds as much again.
    GraphBuilder builder(graph);
    const auto lay_out_reached = [&] {
      while (const std::optional<std::uint32_t> node = builder.BeginNext()) {
        // A copy, since the edges found from it number more nodes.
        const Node reached = graph.nodes.At(*node);
        std::visit(
            Overloaded{
                [&](Reaction* reaction) {
                  report_writes(*reaction);
                  walk_written(builder.Reach());
                },
                [&](Fanout* fanout) {
                  ForEachWaitListReachedBy(*fanout, builder.Reach());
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

    arrivals.assign(graph.nodes.Size(), kNotReached);
    for (std::uint32_t node = 0; node < graph.nodes.Size(); ++node) {
      if (const Reaction* const reaction = ReactionAt(graph.nodes.At(node));
          reaction != nullptr &&
          reaction->PlacesWatched() > builder.MembershipsReached(node)) {
        arrivals[node] = kAtTheStart;
      }
    }
    // A coroutine that has not ended writes what its summary states. One that
    // has ended orders nothing: a thread it started may still write what it
    // stated, which costs a reader of that a run more and never a value.
    StartMarker start(graph.nodes, arrivals);
    for (const CoroutineWriter& coroutine : coroutines_) {
      const std::shared_ptr<RuntimeProcess> held = coroutine.process.lock();
      if (held == nullptr || held->IsTerminated()) {
        continue;
      }
      writes_.Clear();
      writes_.ReportAccesses(coroutine.writes.summary, coroutine.writes.object);
      walk_written(start.Reach());
    }
    graph.nodes.ReleaseTable();
    if constexpr (kKeepsStatistics) {
      TheKeptWork().counts.ranking_visits += builder.Visits() + start.Visits();
    }
  }

  // A reaction runs again in a pass where what it waits on changes after it
  // ran, which is where one change reaches it along two ways that arrive at
  // different times, or along a way through a loop. So the arrivals of what
  // reaches each node are joined, a component at a time in topological order:
  // every edge leaves a component for one finished before it, so the reverse
  // of finishing order has every edge into a component come from one taken
  // before it. A reaction reached at two times is ranked, and so is one in a
  // loop, at its component's height, one more than the highest of the
  // components before it holding a reaction; what it writes then arrives once,
  // after it ran. What a reaction no rank orders writes arrives one reaction
  // later than what woke it. A reaction run at the occurrence runs inside what
  // woke it, each time, so what it writes arrives when what woke it did, and
  // it neither takes a height nor is ranked. So with the update of what an
  // object is given to, which runs before any reaction the change queuing it
  // woke.
  const Components components = StronglyConnectedComponents(graph);
  std::vector<std::uint32_t> below(graph.nodes.Size(), 0);
  std::vector<std::uint32_t> ranked_heights;
  std::uint32_t highest = 0;
  std::uint32_t ranked_components = 0;
  std::span<const std::uint32_t> remaining = components.finished;
  while (!remaining.empty()) {
    const std::uint32_t component = components.of[remaining.back()];
    std::size_t size = 0;
    Arrival arrival = kNotReached;
    std::uint32_t under = 0;
    bool holds_a_reaction = false;
    for (const std::uint32_t node : std::views::reverse(remaining)) {
      if (components.of[node] != component) {
        break;
      }
      ++size;
      arrival = Join(arrival, arrivals[node]);
      under = std::max(under, below[node]);
      const Reaction* const reaction = ReactionAt(graph.nodes.At(node));
      holds_a_reaction =
          holds_a_reaction ||
          (reaction != nullptr && reaction->RegionWokenIn().has_value());
    }
    const std::span<const std::uint32_t> members = remaining.last(size);
    remaining = remaining.first(remaining.size() - size);
    // Nothing the graph holds reaches it, so what does lands before the pass.
    if (arrival == kNotReached) {
      arrival = kAtTheStart;
    }

    const std::uint32_t height = under + (holds_a_reaction ? 1U : 0U);
    const bool in_a_loop = holds_a_reaction && size > 1;
    if (in_a_loop || (holds_a_reaction && arrival == kApart)) {
      for (const std::uint32_t node : members) {
        if (Reaction* const reaction = ReactionAt(graph.nodes.At(node))) {
          ranked_.push_back(reaction);
          ranked_heights.push_back(height);
        }
      }
      highest = std::max(highest, height);
      ++ranked_components;
      arrival = in_a_loop ? kApart : AfterRankedComponent(ranked_components);
    } else if (holds_a_reaction) {
      ++arrival;
    }
    for (const std::uint32_t node : members) {
      for (std::uint32_t edge = graph.first_successor[node];
           edge != graph.first_successor[node + 1]; ++edge) {
        const std::uint32_t to = graph.successors[edge];
        if (components.of[to] == component) {
          continue;
        }
        arrivals[to] = Join(arrivals[to], arrival);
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

  if constexpr (kKeepsStatistics) {
    TheKeptWork().counts.reactions_ranked = ranked_.size();
  }
}

auto ReactionOrder::WakesAmong(
    ReactionTable& reactions, std::span<const ProcedureId> procedures) const
    -> std::vector<Wake> {
  // What each of `procedures` that writes states, by its position among them,
  // whether or not its static process has ended: a procedure named ran in the
  // passes the report speaks of, and a thread it started writes what its
  // definition states after it has ended.
  std::vector<StatedWrites> writers(procedures.size());
  const auto take = [&](ProcedureId procedure, StatedWrites stated) {
    const auto at = std::ranges::find(procedures, procedure);
    if (at != procedures.end()) {
      writers[static_cast<std::size_t>(at - procedures.begin())] = stated;
    }
  };
  reactions.ForEach([&](const Reaction& reaction) {
    take(
        reaction.ProcedureNumber(),
        StatedWrites{
            .summary = reaction.Summary(), .object = reaction.Object()});
  });
  for (const CoroutineWriter& coroutine : coroutines_) {
    take(coroutine.procedure, coroutine.writes);
  }

  WakeFinder finder(procedures);
  AccessReport writes = AccessReport::ForWrites();
  for (std::size_t at = 0; at < procedures.size(); ++at) {
    if (writers[at].summary == nullptr) {
      continue;
    }
    writes.Clear();
    writes.ReportAccesses(writers[at].summary, writers[at].object);
    for (const AccessReport::PartOfStorage& write : writes.Written()) {
      finder.Find(procedures[at], write);
    }
  }
  return finder.Take();
}

auto ReactionOrder::WaitingWhereTheyWrite(std::span<Reaction* const> reactions)
    -> std::vector<Reaction*> {
  // The waits some write reaches, each once, and at its number the reactions
  // writing there.
  NodeSet nodes;
  std::vector<WaitsReached> reached;
  std::vector<std::vector<Reaction*>> writers;
  AccessReport writes = AccessReport::ForWrites();
  for (Reaction* const reaction : reactions) {
    auto writes_to = [&](WaitsReached waits) {
      const auto [number, is_new] = nodes.Insert(NodeOf(waits));
      if (is_new) {
        reached.push_back(waits);
        writers.emplace_back();
      }
      if (writers[number].empty() || writers[number].back() != reaction) {
        writers[number].push_back(reaction);
      }
    };
    writes.Clear();
    writes.ReportAccesses(reaction->Summary(), reaction->Object());
    for (const AccessReport::PartOfStorage& write : writes.Written()) {
      ForEachWaitListReachedBy(
          write, base::FunctionRef<void(WaitsReached)>(writes_to));
    }
  }

  std::unordered_set<Reaction*> found;
  for (std::size_t number = 0; number < reached.size(); ++number) {
    const std::unordered_set<Reaction*> writing(
        writers[number].begin(), writers[number].end());
    const auto step_out = [&](const auto& self, WaitsReached waits) -> void {
      auto inside = [&](WaitsReached further) { self(self, further); };
      ForEachStepOut(
          waits,
          Overloaded{
              [&](Reaction& waiting) {
                if (writing.contains(&waiting)) {
                  found.insert(&waiting);
                }
              },
              [](const WatchingAwaiter&) {}},
          [](const Fanout&) {}, base::FunctionRef<void(WaitsReached)>(inside));
    };
    step_out(step_out, reached[number]);
  }
  std::vector<Reaction*> waiting;
  std::ranges::copy_if(
      reactions, std::back_inserter(waiting),
      [&](Reaction* reaction) { return found.contains(reaction); });
  return waiting;
}

}  // namespace lyra::runtime
