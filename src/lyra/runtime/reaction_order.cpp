#include "lyra/runtime/reaction_order.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <limits>
#include <memory>
#include <ranges>
#include <span>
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

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kNone = std::numeric_limits<std::uint32_t>::max();

// The writer-to-reader graph over the writers and reactions on an edge, by
// number, each node's successors one run of `successors`. A node is a reaction,
// or a writer no rank orders, none in `nodes`, which only an edge leaves.
struct Graph {
  std::vector<Reaction*> nodes;
  // Where each node's successors begin, and past the last node, where they
  // end.
  std::vector<std::uint32_t> first_successor;
  std::vector<std::uint32_t> successors;
  // How many writers write what each node reads.
  std::vector<std::uint32_t> writers;
  // How many of each node's memberships some write reaches.
  std::vector<std::uint32_t> places_written;
  // Whether each node writes what it reads.
  std::vector<bool> wakes_itself;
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

// The reaction `writer` is, none where it is a process run as a coroutine.
auto ReactionOf(const ReactionOrder::Writer& writer) -> Reaction* {
  Reaction* const* reaction = std::get_if<Reaction*>(&writer);
  return reaction != nullptr ? *reaction : nullptr;
}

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
    reaction->SetRank(0);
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

  // Node `n` below the writers' count is writer `n`; a reaction that is no
  // writer takes the next number as an edge first reaches it. A reaction keeps
  // its own number, believed only where the node of that number is the
  // reaction.
  Graph graph;
  // The writer that last gained an edge into each node.
  std::vector<std::uint32_t> last_writer;
  const auto number = [&](Reaction* reaction) {
    const auto node = static_cast<std::uint32_t>(graph.nodes.size());
    if (reaction != nullptr) {
      reaction->SetOrderNode(node);
    }
    graph.nodes.push_back(reaction);
    graph.writers.push_back(0);
    graph.wakes_itself.push_back(false);
    last_writer.push_back(kNone);
    return node;
  };
  for (const WriterWrites& entry : writers_) {
    number(ReactionOf(entry.writer));
  }
  const auto node_of = [&](Reaction* reaction) {
    const std::uint32_t node = reaction->OrderNode();
    if (node < graph.nodes.size() && graph.nodes[node] == reaction) {
      return node;
    }
    return number(reaction);
  };

  // Each writer's edges are found together, writer after writer, so the
  // successors are laid out node by node as they are found, and an edge some
  // earlier write of the same writer found is the one into the node that
  // writer last gained an edge into.
  std::vector<std::pair<std::uint32_t, const WaitMembership*>> reached;
  std::uint32_t from = 0;
  Reaction* writing = nullptr;
  // A follower of a place the writer writes copies it into storage of its own
  // at once, as part of the same write, so the writer writes that storage too;
  // each is followed once per writer, since followers may follow one another
  // round a ring.
  std::vector<const SourceFollower*> followed;
  std::vector<const SourceFollower*> to_follow;
  auto reach = [&](WaitMembership& membership) {
    if (SourceFollower* const* follower =
            std::get_if<SourceFollower*>(&membership.observer)) {
      if (std::ranges::find(followed, *follower) == followed.end()) {
        followed.push_back(*follower);
        to_follow.push_back(*follower);
      }
      return;
    }
    Reaction* const* reader = std::get_if<Reaction*>(&membership.observer);
    if (reader == nullptr) {
      return;
    }
    const std::uint32_t to = node_of(*reader);
    reached.emplace_back(to, &membership);
    // A reaction writing what it reads wakes itself, which no order of the
    // others changes, so it gains no edge and is a loop of its own.
    if (*reader == writing) {
      graph.wakes_itself[to] = true;
      return;
    }
    if (last_writer[to] == from) {
      return;
    }
    last_writer[to] = from;
    graph.successors.push_back(to);
    ++graph.writers[to];
  };
  using Reach = decltype(reach);
  const base::FunctionRef<void(WaitMembership&)> visit(
      &reach, [](void* found, WaitMembership& membership) {
        (*static_cast<Reach*>(found))(membership);
      });
  const auto visit_written = [&](const AccessReport::PartOfStorage& write) {
    std::visit(
        Overloaded{
            [](std::monostate) {},
            [&](Observable* place) {
              place->ForEachWaitReachedBy(write.part, visit);
            },
            [&](NetName* net) {
              net->ForEachWaitReachedBy(write.part, visit);
            }},
        write.storage);
  };
  next_write = 0;
  for (; from < writers_.size(); ++from) {
    graph.first_successor.push_back(
        static_cast<std::uint32_t>(graph.successors.size()));
    writing = ReactionOf(writers_[from].writer);
    followed.clear();
    for (const AccessReport::PartOfStorage& write :
         std::span(writes_).subspan(next_write, writers_[from].count)) {
      visit_written(write);
    }
    // Following one may reach another, which is followed in turn.
    while (!to_follow.empty()) {
      const SourceFollower* const follower = to_follow.back();
      to_follow.pop_back();
      visit_written({.storage = follower->Gives(), .part = {}});
    }
    next_write += writers_[from].count;
  }
  const auto count = static_cast<std::uint32_t>(graph.nodes.size());
  graph.first_successor.resize(
      count + 1, static_cast<std::uint32_t>(graph.successors.size()));

  // The memberships reached, gathered node by node, so each node's are told
  // apart among themselves alone: one several writes reach counts once.
  std::vector<std::uint32_t> first_reached(count + 1, 0);
  for (const auto& entry : reached) {
    ++first_reached[entry.first + 1];
  }
  for (std::uint32_t node = 0; node < count; ++node) {
    first_reached[node + 1] += first_reached[node];
  }
  std::vector<const WaitMembership*> by_node(reached.size());
  std::vector<std::uint32_t> filled(
      first_reached.begin(), first_reached.end() - 1);
  for (const auto& [node, membership] : reached) {
    by_node[filled[node]++] = membership;
  }
  graph.places_written.assign(count, 0);
  for (std::uint32_t node = 0; node < count; ++node) {
    const std::span<const WaitMembership*> memberships =
        std::span(by_node).subspan(
            first_reached[node], first_reached[node + 1] - first_reached[node]);
    std::ranges::sort(memberships);
    graph.places_written[node] = static_cast<std::uint32_t>(
        std::ranges::unique(memberships).begin() - memberships.begin());
  }

  const Components components = StronglyConnectedComponents(graph);
  // The height of each component: one more than the highest of those with an
  // edge into it. Every edge leaves a component for one finished before it,
  // so the nodes in the reverse of that order are in topological order.
  std::vector<std::uint32_t> height(components.size.size(), 0);
  for (const std::uint32_t node : components.finished | std::views::reverse) {
    const std::uint32_t at = components.of[node];
    for (std::uint32_t edge = graph.first_successor[node];
         edge != graph.first_successor[node + 1]; ++edge) {
      const std::uint32_t to = components.of[graph.successors[edge]];
      if (to != at) {
        height[to] = std::max(height[to], height[at] + 1);
      }
    }
  }

  // A writer in a loop, one of its own included, may run again in the pass
  // that ran it, and wake the readers of what it writes each time.
  const auto in_a_loop = [&](std::uint32_t node) {
    return components.size[components.of[node]] > 1 || graph.wakes_itself[node];
  };
  std::vector<bool> written_by_a_loop(count, false);
  for (std::uint32_t node = 0; node < count; ++node) {
    if (!in_a_loop(node)) {
      continue;
    }
    for (std::uint32_t edge = graph.first_successor[node];
         edge != graph.first_successor[node + 1]; ++edge) {
      written_by_a_loop[graph.successors[edge]] = true;
    }
  }

  // A reaction takes a rank where one pass can wake it more than once: two
  // writers writing what it reads, one and whatever writes a place no reported
  // write reaches, or one in a loop; or where it is in a loop itself. Its rank
  // is one more than how many lower heights some ranked reaction stands at.
  std::vector<std::uint32_t> rank_at(components.size.size() + 1, 0);
  for (std::uint32_t node = 0; node < count; ++node) {
    Reaction* const reaction = graph.nodes[node];
    if (reaction == nullptr) {
      continue;
    }
    const bool unreported_source =
        reaction->PlacesWatched() > graph.places_written[node];
    if (in_a_loop(node) || written_by_a_loop[node] ||
        graph.writers[node] + (unreported_source ? 1U : 0U) >= 2) {
      ranked_reactions_.push_back(reaction);
      rank_at[height[components.of[node]] + 1] = 1;
    }
  }
  for (std::size_t at = 1; at < rank_at.size(); ++at) {
    rank_at[at] += rank_at[at - 1];
  }
  for (Reaction* const reaction : ranked_reactions_) {
    reaction->SetRank(
        rank_at[height[components.of[reaction->OrderNode()]] + 1]);
  }

  const std::uint32_t ranks = rank_at.back();
  by_rank_ = std::deque<IntrusiveList<Schedulable>>(ranks + 1);
  nonempty_ranks_.assign((ranks / kRanksPerWord) + 1, 0);
  lowest_word_ = nonempty_ranks_.size();
  if constexpr (kKeepsStatistics) {
    TheKeptWork().counts.reactions_ranked = ranked_reactions_.size();
  }
}

void ReactionOrder::PutBack(IntrusiveList<Schedulable>& queue) noexcept {
  for (IntrusiveList<Schedulable>& list : by_rank_) {
    queue.Append(list);
  }
  std::ranges::fill(nonempty_ranks_, 0);
  lowest_word_ = nonempty_ranks_.size();
}

}  // namespace lyra::runtime
