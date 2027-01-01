#include "lyra/mir_transform/process_groups.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <limits>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <unordered_map>
#include <utility>
#include <vector>

namespace lyra::mir_transform {

namespace {

constexpr PositionRange kEveryPosition{
    .first = 0, .end = std::numeric_limits<std::int64_t>::max()};

auto Intersect(const PositionRange& a, const PositionRange& b) -> bool {
  return a.first < b.end && b.first < a.end;
}

auto Contains(const PositionRange& range, std::int64_t position) -> bool {
  return range.first <= position && position < range.end;
}

// How many steps two parts of one variable take together.
auto StepsShared(const VariablePart& a, const VariablePart& b) -> std::size_t {
  return static_cast<std::size_t>(std::distance(
      a.steps.begin(), std::ranges::mismatch(a.steps, b.steps).in1));
}

// The positions `part` takes of the value its first `depth` steps reach.
auto PositionsAt(const VariablePart& part, std::size_t depth) -> PositionRange {
  if (depth < part.steps.size()) {
    return {.first = part.steps[depth], .end = part.steps[depth] + 1};
  }
  return part.run.value_or(kEveryPosition);
}

// Whether two parts of one variable may have a position in common.
auto MayOverlap(const VariablePart& a, const VariablePart& b) -> bool {
  if (!a.known || !b.known) return true;
  const std::size_t shared = StepsShared(a, b);
  return Intersect(PositionsAt(a, shared), PositionsAt(b, shared));
}

// Whether the parts `written`, each written whole, cover every position of
// `read` between them.
auto Cover(
    std::span<const VariablePart* const> written, const VariablePart& read)
    -> bool {
  std::vector<PositionRange> covered;
  for (const VariablePart* part : written) {
    if (part->id == read.id) return true;
    if (!part->known || !read.known) continue;
    const std::size_t shared = StepsShared(*part, read);
    const std::size_t depth = read.steps.size();
    if (part->steps.size() == shared) {
      if (!part->run.has_value()) return true;
      if (shared < depth) {
        if (Contains(*part->run, read.steps[shared])) return true;
        continue;
      }
      covered.push_back(*part->run);
    } else if (
        shared == depth && part->steps.size() == depth + 1 &&
        !part->run.has_value()) {
      covered.push_back(PositionsAt(*part, depth));
    }
  }
  const std::optional<PositionRange> wanted =
      read.run.has_value() ? read.run
                           : read.extent.transform([](std::int64_t extent) {
                               return PositionRange{.first = 0, .end = extent};
                             });
  if (!wanted.has_value()) return false;
  std::ranges::sort(covered, {}, &PositionRange::first);
  std::int64_t reached = wanted->first;
  for (const PositionRange& range : covered) {
    if (range.first > reached) break;
    reached = std::max(reached, range.end);
  }
  return reached >= wanted->end;
}

// A write one of the processes makes.
struct Write {
  std::size_t process;
  const PartWritten* written;
};

// The writes of each variable, found by the positions they take of it, so that
// one of many elements is found without looking at the others.
class WritesByVariable {
 public:
  explicit WritesByVariable(std::span<const ProcessAccesses> processes) {
    for (std::size_t at = 0; at < processes.size(); ++at) {
      for (const PartWritten& written : processes[at].writes) {
        const PositionRange taken = TakenOf(written.part);
        by_variable_[written.part.variable].push_back(
            Entry{
                .taken = taken,
                .furthest_end = taken.end,
                .write = {.process = at, .written = &written}});
      }
    }
    for (auto& [variable, entries] : by_variable_) {
      std::ranges::stable_sort(
          entries, {}, [](const Entry& entry) { return entry.taken.first; });
      std::int64_t furthest = 0;
      for (Entry& entry : entries) {
        furthest = std::max(furthest, entry.taken.end);
        entry.furthest_end = furthest;
      }
    }
  }

  [[nodiscard]] auto Overlapping(const VariablePart& part) const
      -> std::vector<Write> {
    const auto found = by_variable_.find(part.variable);
    if (found == by_variable_.end()) return {};
    const std::vector<Entry>& entries = found->second;
    const PositionRange taken = TakenOf(part);
    const auto begins_after = std::ranges::lower_bound(
        entries, taken.end, {},
        [](const Entry& entry) { return entry.taken.first; });
    std::vector<Write> overlapping;
    for (auto entry = begins_after; entry != entries.begin();) {
      --entry;
      if (entry->furthest_end <= taken.first) break;
      if (MayOverlap(entry->write.written->part, part)) {
        overlapping.push_back(entry->write);
      }
    }
    return overlapping;
  }

 private:
  // `furthest_end` is how far this write or any that begins before it takes.
  struct Entry {
    PositionRange taken;
    std::int64_t furthest_end;
    Write write;
  };

  static auto TakenOf(const VariablePart& part) -> PositionRange {
    return part.known ? PositionsAt(part, 0) : kEveryPosition;
  }

  std::unordered_map<VariableId, std::vector<Entry>> by_variable_;
};

// A read a process waits for, and the writes that may change it.
struct WaitedRead {
  const VariablePart* part;
  std::vector<Write> writes;
};

// The sets of values processes rest on, each distinct set held once, so that
// many processes resting on one long set share it and compare by its number.
class RestSets {
 public:
  using Id = std::size_t;

  auto Intern(const std::set<PartId>& values) -> Id {
    const auto [entry, added] = numbers_.try_emplace(
        std::vector<PartId>(values.begin(), values.end()), held_.size());
    if (added) held_.push_back(&entry->first);
    return entry->second;
  }

  [[nodiscard]] auto Of(Id id) const -> const std::vector<PartId>& {
    return *held_[id];
  }

 private:
  std::map<std::vector<PartId>, Id> numbers_;
  std::vector<const std::vector<PartId>*> held_;
};

class Grouping {
 public:
  explicit Grouping(std::span<const ProcessAccesses> processes)
      : processes_(processes),
        may_join_(processes.size(), true),
        reads_(processes.size()),
        readers_(processes.size()) {
    const WritesByVariable writes(processes);
    for (std::size_t at = 0; at < processes.size(); ++at) {
      for (const VariablePart& part : processes[at].reads) {
        AddRead(at, {.part = &part, .writes = writes.Overlapping(part)});
      }
      to_look_at_.push_back(at);
    }
  }

  // One left out is outside for the rest, which may change what they rest on,
  // so what joins is worked out until nothing more is left out.
  auto Groups() && -> std::vector<ProcessGroup> {
    while (true) {
      LeaveOutReadersOfPartlyWritten();
      left_out_ = false;
      const std::vector<std::size_t> order = InOrderOfDependence();
      if (left_out_) continue;
      std::vector<ProcessGroup> groups = JoinInOrder(order);
      if (!left_out_) return groups;
    }
  }

 private:
  void LeaveOut(std::size_t process) {
    may_join_[process] = false;
    left_out_ = true;
    std::ranges::copy(readers_[process], std::back_inserter(to_look_at_));
  }

  // A process waiting for a value it writes is a loop of its own, and one an
  // implicit list leaves only part of a value waited for is not told apart
  // from it.
  void AddRead(std::size_t process, WaitedRead read) {
    std::vector<const VariablePart*> own;
    for (const Write& write : read.writes) {
      if (write.process == process) {
        if (write.written->whole) own.push_back(&write.written->part);
        if (!processes_[process].ignores_its_writes) may_join_[process] = false;
      }
    }
    if (std::ranges::none_of(read.writes, [&](const Write& write) {
          return write.process == process;
        })) {
      for (const Write& write : read.writes) {
        readers_[write.process].push_back(process);
      }
      reads_[process].push_back(std::move(read));
      return;
    }
    if (!Cover(own, *read.part)) may_join_[process] = false;
  }

  // Which processes that may join write any of `read`.
  [[nodiscard]] auto Writing(const WaitedRead& read) const
      -> std::vector<Write> {
    std::vector<Write> writing;
    std::ranges::copy_if(
        read.writes, std::back_inserter(writing),
        [&](const Write& write) { return may_join_[write.process]; });
    return writing;
  }

  // A value only some of which the processes that may join write comes partly
  // from outside, so its reader stays by itself. Only the readers of one left
  // out are looked at again, since a chain may leave out one after another.
  void LeaveOutReadersOfPartlyWritten() {
    while (!to_look_at_.empty()) {
      const std::size_t at = to_look_at_.back();
      to_look_at_.pop_back();
      if (!may_join_[at]) continue;
      for (const WaitedRead& read : reads_[at]) {
        const std::vector<Write> writing = Writing(read);
        if (writing.empty()) continue;
        std::vector<const VariablePart*> whole;
        for (const Write& write : writing) {
          if (write.written->whole) whole.push_back(&write.written->part);
        }
        if (!Cover(whole, *read.part)) {
          LeaveOut(at);
          break;
        }
      }
    }
  }

  // The processes that may join, each after those writing what it reads and
  // otherwise as they stand, leaving out every one on a loop: the strongly
  // connected components in Tarjan's order (SIAM J. Computing, 1972), with the
  // path kept aside from the machine's stack, since a chain is as long as the
  // source makes it.
  auto InOrderOfDependence() -> std::vector<std::size_t> {
    struct Visit {
      std::size_t process;
      std::vector<std::size_t> reads_from;
      std::size_t next = 0;
    };
    constexpr std::size_t kUnseen = std::numeric_limits<std::size_t>::max();
    std::vector<std::size_t> number(processes_.size(), kUnseen);
    std::vector<std::size_t> lowest(processes_.size(), kUnseen);
    std::vector<bool> open(processes_.size(), false);
    std::vector<std::size_t> component;
    std::vector<std::size_t> order;
    std::vector<Visit> path;
    std::size_t numbered = 0;
    const auto enter = [&](std::size_t process) {
      number[process] = lowest[process] = numbered++;
      open[process] = true;
      component.push_back(process);
      path.push_back(
          Visit{.process = process, .reads_from = WritersReadBy(process)});
    };
    for (std::size_t root = 0; root < processes_.size(); ++root) {
      if (!may_join_[root] || number[root] != kUnseen) continue;
      enter(root);
      while (!path.empty()) {
        Visit& visit = path.back();
        const std::size_t at = visit.process;
        if (visit.next < visit.reads_from.size()) {
          const std::size_t writer = visit.reads_from[visit.next++];
          if (number[writer] == kUnseen) {
            enter(writer);
          } else if (open[writer]) {
            lowest[at] = std::min(lowest[at], number[writer]);
          }
          continue;
        }
        path.pop_back();
        if (!path.empty()) {
          std::size_t& reader = lowest[path.back().process];
          reader = std::min(reader, lowest[at]);
        }
        if (lowest[at] != number[at]) continue;
        const auto first = std::ranges::lower_bound(
            component, number[at], {},
            [&](std::size_t process) { return number[process]; });
        const bool on_a_loop = std::distance(first, component.end()) > 1;
        for (auto member = first; member != component.end(); ++member) {
          open[*member] = false;
          if (on_a_loop) {
            LeaveOut(*member);
          } else {
            order.push_back(*member);
          }
        }
        component.erase(first, component.end());
      }
    }
    return order;
  }

  [[nodiscard]] auto WritersReadBy(std::size_t process) const
      -> std::vector<std::size_t> {
    std::vector<std::size_t> writers;
    for (const WaitedRead& read : reads_[process]) {
      for (const Write& write : Writing(read)) writers.push_back(write.process);
    }
    std::ranges::sort(writers);
    const auto repeated = std::ranges::unique(writers);
    writers.erase(repeated.begin(), repeated.end());
    return writers;
  }

  // What each process rests on: the values it reads that none of the others
  // writes, and what the writers of the rest rest on. None where that is more
  // than is followed: along a chain of processes each adding a value of its
  // own, the sets would hold as many entries as the square of its length. LLVM
  // stops following a loop's dependences past a number of them for the same
  // reason (`MaxDependences` in LoopAccessAnalysis.cpp).
  auto RestsOf(
      std::size_t process, const std::vector<RestSets::Id>& rests,
      RestSets& sets) const -> std::optional<RestSets::Id> {
    constexpr std::size_t kMostFollowed = 256;
    std::set<PartId> values;
    std::set<RestSets::Id> through;
    for (const WaitedRead& read : reads_[process]) {
      const std::vector<Write> writing = Writing(read);
      if (writing.empty()) values.insert(read.part->id);
      for (const Write& write : writing) through.insert(rests[write.process]);
    }
    for (const RestSets::Id id : through) {
      const std::vector<PartId>& held = sets.Of(id);
      values.insert(held.begin(), held.end());
      if (values.size() > kMostFollowed) return std::nullopt;
    }
    return values.size() > kMostFollowed ? std::nullopt
                                         : std::optional(sets.Intern(values));
  }

  // The processes of `order` sorted by what they rest on. One resting on
  // nothing never runs again, so it joins none, and one resting on more than is
  // followed is left out, what it writes being one value for those after it.
  auto JoinInOrder(std::span<const std::size_t> order)
      -> std::vector<ProcessGroup> {
    RestSets sets;
    std::vector<RestSets::Id> rests(processes_.size(), 0);
    std::map<RestSets::Id, ProcessGroup> joined;
    for (const std::size_t process : order) {
      const std::optional<RestSets::Id> id = RestsOf(process, rests, sets);
      if (!id.has_value()) {
        // The groups are then worked out again, so what those after it are
        // found to rest on here only has to be no more than they do.
        LeaveOut(process);
        rests[process] = sets.Intern({});
        continue;
      }
      rests[process] = *id;
      if (!sets.Of(*id).empty()) joined[*id].members.push_back(process);
    }
    std::vector<ProcessGroup> groups;
    for (auto& [id, group] : joined) {
      if (group.members.size() < 2) continue;
      WaitForWhatIsOutside(group);
      groups.push_back(std::move(group));
    }
    std::ranges::sort(groups, {}, [](const ProcessGroup& group) {
      return *std::ranges::min_element(group.members);
    });
    return groups;
  }

  // Works out what `group` waits for, leaving out a member that cannot run
  // with it: one reading a value whose writers are only partly in the group,
  // and one somebody could tell ran without an input of its own changing.
  void WaitForWhatIsOutside(ProcessGroup& group) {
    const std::set<std::size_t> members(
        group.members.begin(), group.members.end());
    std::set<PartId> waited;
    std::vector<std::set<PartId>> read_by_member;
    for (const std::size_t member : group.members) {
      std::set<PartId>& read_here = read_by_member.emplace_back();
      for (const WaitedRead& read : reads_[member]) {
        const std::vector<Write> writing = Writing(read);
        const auto inside =
            std::ranges::count_if(writing, [&](const Write& write) {
              return members.contains(write.process);
            });
        if (inside == 0) {
          read_here.insert(read.part->id);
          if (waited.insert(read.part->id).second) {
            group.waits_for.push_back(read.part->id);
          }
        } else if (std::cmp_not_equal(inside, writing.size())) {
          LeaveOut(member);
        }
      }
    }
    for (std::size_t i = 0; i < group.members.size(); ++i) {
      if (!processes_[group.members[i]].is_idempotent &&
          read_by_member[i].size() != waited.size()) {
        LeaveOut(group.members[i]);
      }
    }
  }

  std::span<const ProcessAccesses> processes_;
  std::vector<bool> may_join_;
  std::vector<std::vector<WaitedRead>> reads_;
  // The processes reading what each one writes.
  std::vector<std::vector<std::size_t>> readers_;
  // The processes whose reads are still to be held against who may join.
  std::vector<std::size_t> to_look_at_;
  bool left_out_ = false;
};

}  // namespace

auto GroupsRestingOnTheSame(std::span<const ProcessAccesses> processes)
    -> std::vector<ProcessGroup> {
  return Grouping(processes).Groups();
}

}  // namespace lyra::mir_transform
