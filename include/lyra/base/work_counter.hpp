#pragma once

#include <array>
#include <atomic>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <map>
#include <string>
#include <string_view>

namespace lyra::base {

// Whether this run counts its work. Read where every count is made, so it is
// inline there rather than a call; constant-initialized, so reading it takes
// no guard.
inline auto CountingWork() -> std::atomic<bool>& {
  static std::atomic<bool> counting = false;
  return counting;
}

// The most stages a run counts work under, beside the work it counts under
// none.
inline constexpr std::size_t kMostWorkStages = 8;

// The stage the calling thread's work is counted under: zero for none, and
// otherwise one past where the stage stands among those the run has entered.
inline auto CurrentWorkStage() -> std::size_t& {
  thread_local std::size_t stage = 0;
  return stage;
}

// A stage of a compile, named by the form it makes -- `hir`, `lir` -- that the
// calling thread works in for as long as this lives. Work counted meanwhile is
// counted under the stage and written `form.kind`, as what a unit holds in a
// form is. Work every stage does alike, a walk of a container, then shows a
// square in the stage that does it, where one count over every stage would
// bury it under the others' work. A stage entered inside another is counted
// on its own until it ends. `form` names the stage for the run's life.
class WorkStage {
 public:
  explicit WorkStage(std::string_view form);
  ~WorkStage();

  WorkStage(const WorkStage&) = delete;
  auto operator=(const WorkStage&) -> WorkStage& = delete;
  WorkStage(WorkStage&&) = delete;
  auto operator=(WorkStage&&) -> WorkStage& = delete;

 private:
  std::size_t outer_;
};

// How often one kind of work ran in this run, counted where the work is done.
// A count is the same on every run of one tree, where the work's time is not,
// which is what lets a test hold how work grows with a design's size.
//
// A counter counts only in a run that asked for it, and costs a run that did
// not one check where it would have counted, as LLVM's `Statistic`
// (`llvm/ADT/Statistic.h`) costs a compiler not run with `-stats`. It lives in
// this lowest layer for the reason LLVM's lives in its ADT: the containers
// every layer walks count here, so every layer is counted by one mechanism.
//
// A counter is a constant of static storage duration, so a program starts with
// it made; it is listed among the run's counters the first time it counts. Two
// counters of one kind are counted together, so a kind of work done in several
// places is one count.
class WorkCounter {
 public:
  constexpr explicit WorkCounter(std::string_view kind) : kind_(kind) {
  }

  WorkCounter(const WorkCounter&) = delete;
  auto operator=(const WorkCounter&) -> WorkCounter& = delete;
  WorkCounter(WorkCounter&&) = delete;
  auto operator=(WorkCounter&&) -> WorkCounter& = delete;
  ~WorkCounter() = default;

  void Add(std::uint64_t count) const {
    if (!CountingWork().load(std::memory_order_relaxed)) return;
    if (!listed_.load(std::memory_order_acquire)) List();
    values_.at(CurrentWorkStage()).fetch_add(count, std::memory_order_relaxed);
  }

  [[nodiscard]] auto Kind() const -> std::string_view {
    return kind_;
  }

  // How often the work ran under the stage at `stage`, as `CurrentWorkStage`
  // numbers it.
  [[nodiscard]] auto ValueUnder(std::size_t stage) const -> std::uint64_t {
    return values_.at(stage).load(std::memory_order_relaxed);
  }

 private:
  // Lists this among the run's counters, once however many threads ask.
  void List() const;

  std::string_view kind_;
  mutable std::atomic<bool> listed_ = false;
  mutable std::array<std::atomic<std::uint64_t>, kMostWorkStages + 1> values_{};
};

// Every step of a walk over one of this layer's containers, whatever it holds
// and whichever layer walks it. A walk made once for each thing a container
// holds is work growing with the square of what it holds, and this is where
// that shows, wherever the walk is written.
inline constexpr WorkCounter kEntriesWalked{"entries walked"};

// Starts counting the run's work, before any of it is done.
void StartCountingWork();

// How often each kind of work ran, by kind, leaving out every kind that never
// ran.
auto CountedWork() -> std::map<std::string, std::uint64_t, std::less<>>;

}  // namespace lyra::base
