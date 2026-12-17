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

// A writer that is a process run as a coroutine, whose writes are taken to
// arrive at the start of a pass: taking them as arriving apart from every
// other change would rank every reaction one writes beside another source, a
// flop whose clock and reset two procedures write among them, which costs each
// run of those a step to save a run again only where the coroutine was woken
// in the middle of the pass.
struct Coroutine {};

// A node of the graph the ranking walks: a writer, a reaction, or waits some
// write reaches. A reaction is a writer as well where it states writes.
using Node = std::variant<Coroutine, Reaction*, WaitsReached>;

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

  // A writer's node: the reaction, which keeps its number, or a coroutine.
  void NumberWriter(const ReactionOrder::Writer& writer) {
    std::visit(
        Overloaded{
            [&](Reaction* reaction) {
              reaction->SetOrderNode(Number(reaction));
            },
            [&](const std::weak_ptr<RuntimeProcess>&) { Number(Coroutine{}); }},
        writer);
  }

  // Begins the edges of the next node in number order, answering it; none
  // once every node has begun.
  auto BeginNext() -> std::optional<std::uint32_t> {
    const auto node =
        static_cast<std::uint32_t>(graph_->first_successor.size());
    if (node == graph_->nodes.size()) {
      return std::nullopt;
    }
    graph_->first_successor.push_back(
        static_cast<std::uint32_t>(graph_->successors.size()));
    from_ = node;
    return node;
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

  // The edges out of waits already numbered: from a list, to each reaction
  // waiting in it, and to whatever waits on the storage a follower copying the
  // place writes, which it writes within the same occurrence, before anything
  // the occurrence woke runs; from a whole, to every list it stands for.
  void LayOut(WaitsReached waits) {
    std::visit(
        Overloaded{
            [&](IntrusiveList<WaitMembership>* list) {
              list->ForEach([&](WaitMembership& membership) {
                ++visits_;
                LayOutMembership(membership);
              });
            },
            [&](const WholePlace& whole) {
              whole.place->ForEachWaitList(Reach());
            },
            [&](const WholeNameAlone& whole) {
              whole.name->ForEachWaitListUnderThisNameAlone(Reach());
            },
            [&](const WholeNet& whole) {
              whole.net->ForEachWaitListOfWhole(Reach());
            }},
        waits);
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
  // The edge out of a list to what one wait in it tells: a reaction, or the
  // storage a follower of the place writes. Nothing else a wait tells writes
  // anything the order sees.
  void LayOutMembership(const WaitMembership& membership) {
    std::visit(
        Overloaded{
            [&](Reaction* reader) {
              const std::uint32_t to = NodeOf(reader);
              ++memberships_reached_[to];
              EdgeTo(to);
            },
            [&](SourceFollower* follower) {
              std::visit(
                  Overloaded{
                      [](std::monostate) {},
                      [&](Observable* place) {
                        EdgeToWaits(WholePlace{.place = place});
                      },
                      [&](NetName* net) { EdgeToWaits(WholeNet{.net = net}); }},
                  follower->Gives());
            },
            [](WatchingAwaiter*) {}, [](SampledValue*) {},
            [](ProgramThreads*) {}, [](PropertyEvaluation*) {},
            [](DumpWatch*) {}, [](CallbackWatch*) {}},
        membership.observer);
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

  // A reaction's number: the one it keeps, believed only where the node of
  // that number is the reaction, since it was numbered by an earlier ranking
  // otherwise.
  auto NodeOf(Reaction* reaction) -> std::uint32_t {
    const std::uint32_t node = reaction->OrderNode();
    if (node < graph_->nodes.size()) {
      if (Reaction* const* numbered =
              std::get_if<Reaction*>(&graph_->nodes[node]);
          numbered != nullptr && *numbered == reaction) {
        return node;
      }
    }
    const std::uint32_t numbered = Number(reaction);
    reaction->SetOrderNode(numbered);
    return numbered;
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
            [&](IntrusiveList<WaitMembership>* list) {
              return numbered(lists_, list);
            },
            [&](const WholePlace& whole) {
              return numbered(places_, whole.place);
            },
            [&](const WholeNameAlone& whole) {
              return numbered(names_, whole.name);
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
  // The node numbered for each list of waits and for each whole, one map per
  // kind, since one address can stand for two nodes: a place holds its first
  // list of waits at its own address, and a name of a net stands both for the
  // net written whole and for the waits under it alone.
  std::unordered_map<const IntrusiveList<WaitMembership>*, std::uint32_t>
      lists_;
  std::unordered_map<const Observable*, std::uint32_t> places_;
  std::unordered_map<const NetName*, std::uint32_t> names_;
  std::unordered_map<const NetName*, std::uint32_t> nets_;
  std::uint64_t visits_ = 0;
};

}  // namespace

ReactionOrder::ReactionOrder(bool enabled) : keeps_writes_(enabled) {
}

void ReactionOrder::AddWrites(
    Writer writer, std::span<const AccessReport::PartOfStorage> written) {
  if (!keeps_writes_) {
    return;
  }
  writers_.push_back(
      WriterWrites{.writer = std::move(writer), .count = written.size()});
  writes_.insert(writes_.end(), written.begin(), written.end());
  stale_ = true;
}

void ReactionOrder::RankAfresh() {
  stale_ = false;
  for (Reaction* const reaction : ranked_reactions_) {
    reaction->rank = 0;
  }
  ranked_reactions_.clear();

  // A writer that has ended writes nothing more, so it goes with its writes,
  // and the writes of those kept move down to follow one another again.
  std::size_t kept_writers = 0;
  std::size_t kept_writes = 0;
  std::size_t next_write = 0;
  for (std::size_t at = 0; at < writers_.size(); ++at) {
    const std::size_t first = next_write;
    next_write += writers_[at].count;
    const bool ended = std::visit(
        Overloaded{
            [](Reaction* reaction) { return reaction->HasEnded(); },
            [](const std::weak_ptr<RuntimeProcess>& process) {
              const std::shared_ptr<RuntimeProcess> held = process.lock();
              return held == nullptr || held->IsTerminated();
            }},
        writers_[at].writer);
    if (ended) {
      continue;
    }
    if (kept_writes != first) {
      std::move(
          writes_.begin() + static_cast<std::ptrdiff_t>(first),
          writes_.begin() + static_cast<std::ptrdiff_t>(next_write),
          writes_.begin() + static_cast<std::ptrdiff_t>(kept_writes));
    }
    kept_writes += writers_[at].count;
    if (kept_writers != at) {
      writers_[kept_writers] = std::move(writers_[at]);
    }
    ++kept_writers;
  }
  writers_.erase(
      writers_.begin() + static_cast<std::ptrdiff_t>(kept_writers),
      writers_.end());
  writes_.erase(
      writes_.begin() + static_cast<std::ptrdiff_t>(kept_writes),
      writes_.end());

  // The writers take the first numbers, in order, and every other node the
  // next one as an edge first reaches it.
  Graph graph;
  GraphBuilder builder(graph);
  for (const WriterWrites& entry : writers_) {
    builder.NumberWriter(entry.writer);
  }
  next_write = 0;
  while (const std::optional<std::uint32_t> node = builder.BeginNext()) {
    if (*node < writers_.size()) {
      for (const AccessReport::PartOfStorage& write :
           std::span(writes_).subspan(next_write, writers_[*node].count)) {
        std::visit(
            Overloaded{
                [](std::monostate) {},
                [&](Observable* place) {
                  place->ForEachWaitListReachedBy(write.part, builder.Reach());
                },
                [&](NetName* net) {
                  net->ForEachWaitListReachedBy(write.part, builder.Reach());
                }},
            write.storage);
      }
      next_write += writers_[*node].count;
      continue;
    }
    if (const WaitsReached* const waits =
            std::get_if<WaitsReached>(&graph.nodes[*node])) {
      builder.LayOut(*waits);
    }
  }
  builder.Finish();
  const auto count = static_cast<std::uint32_t>(graph.nodes.size());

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
  // when what woke it did, and it neither takes a height nor is ranked. A place
  // no stated write reaches is written by a nonblocking assignment, a delayed
  // drive or a write through a handle, and taken, as a coroutine's write is,
  // to be written at the start of a pass: only the last can land in the middle
  // of one, and which storage it reaches is known only as the pass runs (LRM
  // 11.5.3).
  const Components components = StronglyConnectedComponents(graph);
  std::vector<Arrival> earliest(count, kWithoutEnd);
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
      if (Reaction* const* held = std::get_if<Reaction*>(&graph.nodes[node])) {
        holds_a_reaction = holds_a_reaction || (*held)->WokenIntoAQueue();
        if ((*held)->PlacesWatched() > builder.MembershipsReached(node)) {
          first = kAtTheStart;
        }
      }
    }
    if (first == kWithoutEnd) {
      first = kAtTheStart;
    }
    const std::uint32_t height = under + (holds_a_reaction ? 1U : 0U);
    const bool in_a_loop = holds_a_reaction && block.size() > 1;
    const bool ranked = in_a_loop || (holds_a_reaction && first != last);
    if (ranked) {
      for (const std::uint32_t node : block) {
        if (Reaction* const* held =
                std::get_if<Reaction*>(&graph.nodes[node])) {
          ranked_reactions_.push_back(*held);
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
  for (std::size_t at = 0; at < ranked_reactions_.size(); ++at) {
    ranked_reactions_[at]->rank = rank_at[ranked_heights[at]];
  }

  const std::uint32_t ranks = rank_at.back();
  by_rank_ = std::deque<IntrusiveList<Schedulable>>(ranks + 1);
  nonempty_ranks_.assign((ranks / kRanksPerWord) + 1, 0);
  lowest_word_ = kNothingSetAside;
  if constexpr (kKeepsStatistics) {
    RunWork& counts = TheKeptWork().counts;
    counts.reactions_ranked = ranked_reactions_.size();
    counts.ranking_visits += builder.Visits();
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
