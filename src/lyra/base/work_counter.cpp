#include "lyra/base/work_counter.hpp"

#include <algorithm>
#include <atomic>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <iterator>
#include <map>
#include <mutex>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/base/internal_error.hpp"

namespace lyra::base {

namespace {

// Every counter the program holds, each registered as it is constructed, and
// every stage the run has entered, in the order it first entered each.
// Counters are constructed while the program starts, possibly on several
// threads' first use of a header's inline variable, and stages are entered on
// every thread lowering a unit, so both are locked.
struct Counters {
  std::mutex lock;
  std::vector<const WorkCounter*> all;
  std::vector<std::string_view> stages;
};

auto TheCounters() -> Counters& {
  static Counters& counters = *new Counters();
  return counters;
}

// Where `form` stands among the stages, as `CurrentWorkStage` numbers it,
// entering it among them the first time.
auto StageNumbered(std::string_view form) -> std::size_t {
  Counters& counters = TheCounters();
  const std::scoped_lock lock(counters.lock);
  const auto found = std::ranges::find(counters.stages, form);
  if (found != counters.stages.end()) {
    return static_cast<std::size_t>(
               std::distance(counters.stages.begin(), found)) +
           1;
  }
  if (counters.stages.size() == kMostWorkStages) {
    throw InternalError(
        std::format(
            "WorkStage: '{}' is a stage past the {} a run counts work under",
            form, kMostWorkStages));
  }
  counters.stages.push_back(form);
  return counters.stages.size();
}

}  // namespace

WorkStage::WorkStage(std::string_view form) : outer_(CurrentWorkStage()) {
  if (!CountingWork().load(std::memory_order_relaxed)) return;
  CurrentWorkStage() = StageNumbered(form);
}

WorkStage::~WorkStage() {
  CurrentWorkStage() = outer_;
}

WorkCounter::WorkCounter(std::string_view kind) : kind_(kind) {
  Counters& counters = TheCounters();
  const std::scoped_lock lock(counters.lock);
  counters.all.push_back(this);
}

void StartCountingWork() {
  CountingWork().store(true, std::memory_order_relaxed);
}

auto CountedWork() -> std::map<std::string, std::uint64_t, std::less<>> {
  Counters& counters = TheCounters();
  const std::scoped_lock lock(counters.lock);
  std::map<std::string, std::uint64_t, std::less<>> work;
  for (const WorkCounter* counter : counters.all) {
    for (std::size_t stage = 0; stage <= counters.stages.size(); ++stage) {
      const std::uint64_t value = counter->ValueUnder(stage);
      if (value == 0) continue;
      const std::string kind =
          stage == 0
              ? std::string(counter->Kind())
              : std::format(
                    "{}.{}", counters.stages[stage - 1], counter->Kind());
      work[kind] += value;
    }
  }
  return work;
}

}  // namespace lyra::base
