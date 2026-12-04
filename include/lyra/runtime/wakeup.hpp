#pragma once

#include <chrono>
#include <expected>
#include <system_error>

namespace lyra::runtime {

// A pipe one side writes a byte into to have the other look again. `write`,
// `read` and `poll` are async-signal-safe (POSIX.1-2024, 2.4.3), so it is
// the one way to wake a thread that a signal handler and a thread may both
// take, and to wait in a handler for one; a pipe whose writing end is closed
// wakes every reader at once, for good.
class Wakeup {
 public:
  // A wake-up on a pipe of its own, or why the system made none.
  static auto Open() -> std::expected<Wakeup, std::error_code>;
  Wakeup(const Wakeup&) = delete;
  auto operator=(const Wakeup&) -> Wakeup& = delete;
  Wakeup(Wakeup&& other) noexcept;
  auto operator=(Wakeup&&) -> Wakeup& = delete;
  ~Wakeup();

  // Wakes one reader. A byte is written only where a side is known to wait,
  // or once by an ending, so the pipe never holds more than a few and the
  // write never blocks.
  void Wake() const noexcept;

  // Wakes every reader now and from now on.
  void CloseForGood() noexcept;

  // Returns once woken, or once the pipe is closed for good.
  void Await() const noexcept;

  // Whether the pipe is closed for good, waiting up to `wait` for it. A wake
  // or a signal before then answers no, early.
  [[nodiscard]] auto ClosedForGoodWithin(
      std::chrono::milliseconds wait) const noexcept -> bool;

 private:
  Wakeup(int read_end, int write_end);

  int read_end_ = -1;
  int write_end_ = -1;
};

}  // namespace lyra::runtime
