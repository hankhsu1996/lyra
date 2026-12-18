#include "lyra/runtime/thread_progress.hpp"

#include <chrono>
#include <ctime>

namespace lyra::runtime {

namespace {

// What `clock` reads; nothing where it cannot be read, as a thread's clock
// cannot once the thread is gone.
auto ReadClock(clockid_t clock) noexcept -> std::chrono::nanoseconds {
  timespec read{};
  if (::clock_gettime(clock, &read) != 0) {
    return {};
  }
  return std::chrono::seconds{read.tv_sec} +
         std::chrono::nanoseconds{read.tv_nsec};
}

}  // namespace

ThreadProgress::ThreadProgress(clockid_t thread_clock) noexcept
    : thread_clock_(thread_clock),
      began_(ReadClock(CLOCK_MONOTONIC)),
      ran_(ReadClock(thread_clock)),
      idle_since_(began_) {
}

auto ThreadProgress::WorthWaiting() noexcept -> bool {
  const std::chrono::nanoseconds now = ReadClock(CLOCK_MONOTONIC);
  const std::chrono::nanoseconds running = ReadClock(thread_clock_);
  if (running != ran_) {
    ran_ = running;
    idle_since_ = now;
  }
  return now - idle_since_ < kIdleLimit && now - began_ < kTimeLimit;
}

}  // namespace lyra::runtime
