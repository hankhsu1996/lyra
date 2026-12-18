#pragma once

#include <chrono>
#include <ctime>

namespace lyra::runtime {

// Whether a thread an ending waits on is still worth waiting for, told from
// outside by the thread's own CPU clock. A thread that is working is given the
// processor within a fraction of a second, so one that has gone `kIdleLimit`
// without running waits on something that will not come -- a lock a crashed
// thread holds, a reader that stopped reading -- and one still running
// `kTimeLimit` after the wait began may never finish, as one spinning on such a
// lock rather than sleeping does. Every call it makes is one a signal handler
// may make (POSIX.1-2024, 2.4.3).
class ThreadProgress {
 public:
  // How long a waiter waits before it asks again.
  static constexpr std::chrono::milliseconds kLookInterval{100};

  // The wait on the thread whose CPU clock is `thread_clock` begins now.
  explicit ThreadProgress(clockid_t thread_clock) noexcept;

  // False once the thread has gone `kIdleLimit` without running, or the wait
  // has lasted `kTimeLimit`.
  [[nodiscard]] auto WorthWaiting() noexcept -> bool;

 private:
  static constexpr std::chrono::seconds kIdleLimit{2};
  static constexpr std::chrono::seconds kTimeLimit{120};

  clockid_t thread_clock_;
  std::chrono::nanoseconds began_;
  std::chrono::nanoseconds ran_;
  std::chrono::nanoseconds idle_since_;
};

}  // namespace lyra::runtime
