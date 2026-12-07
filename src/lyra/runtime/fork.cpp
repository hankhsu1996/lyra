#include "lyra/runtime/fork.hpp"

#include <algorithm>
#include <cstddef>
#include <memory>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

JoinAwaiter::JoinAwaiter(
    std::vector<std::shared_ptr<RuntimeProcess>> branches,
    std::size_t terminations_needed)
    : StateAwaiter(OnResuming::kKeepsPendingReports, branches.size()),
      branches_(std::move(branches)),
      terminations_needed_(terminations_needed) {
  for (const std::shared_ptr<RuntimeProcess>& branch : branches_) {
    EnrolOn(branch->Termination());
  }
}

JoinAwaiter::~JoinAwaiter() = default;

auto JoinAwaiter::Holds() const -> bool {
  const auto terminated = std::ranges::count_if(
      branches_, [](const std::shared_ptr<RuntimeProcess>& branch) {
        return branch->IsTerminated();
      });
  return static_cast<std::size_t>(terminated) >= terminations_needed_;
}

WaitForkAwaiter::WaitForkAwaiter(RuntimeProcess& process)
    : StateAwaiter(OnResuming::kFlushesPendingReports, 1), process_(&process) {
  EnrolOn(process.Children().AllEndedCondition());
}

WaitForkAwaiter::~WaitForkAwaiter() = default;

auto WaitForkAwaiter::Holds() const -> bool {
  return process_->Children().AllEnded();
}

namespace {

// Hands every branch to the engine, answering the processes they now are.
auto SpawnBranches(RuntimeEffects& runtime, std::span<Coroutine<void>> branches)
    -> std::vector<std::shared_ptr<RuntimeProcess>> {
  std::vector<std::shared_ptr<RuntimeProcess>> spawned;
  spawned.reserve(branches.size());
  for (Coroutine<void>& branch : branches) {
    spawned.push_back(runtime.Spawn(std::move(branch)));
  }
  return spawned;
}

}  // namespace

auto ForkWaitAll(RuntimeEffects& runtime, std::span<Coroutine<void>> branches)
    -> JoinAwaiter {
  return JoinAwaiter{SpawnBranches(runtime, branches), branches.size()};
}

auto ForkWaitFirst(RuntimeEffects& runtime, std::span<Coroutine<void>> branches)
    -> JoinAwaiter {
  return JoinAwaiter{
      SpawnBranches(runtime, branches),
      std::min<std::size_t>(branches.size(), 1)};
}

void SpawnAll(RuntimeEffects& runtime, std::span<Coroutine<void>> branches) {
  for (Coroutine<void>& branch : branches) {
    runtime.Spawn(std::move(branch));
  }
}

auto WaitFork(RuntimeEffects& runtime) -> WaitForkAwaiter {
  return WaitForkAwaiter{*runtime.RunningThread().Process()};
}

void DisableFork(RuntimeEffects& runtime) {
  // LRM 9.6.3: the descendants of the calling process. Code that runs on no
  // thread has none.
  if (RuntimeProcess* process = runtime.RunningProcessIfMade();
      process != nullptr) {
    process->DisableDescendants(runtime);
  }
}

}  // namespace lyra::runtime
