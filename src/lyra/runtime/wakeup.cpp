#include "lyra/runtime/wakeup.hpp"

#include <array>
#include <cerrno>
#include <chrono>
#include <expected>
#include <fcntl.h>
#include <poll.h>
#include <span>
#include <system_error>
#include <unistd.h>
#include <utility>

#include "lyra/base/errno_as_error_code.hpp"
#include "lyra/base/write_all.hpp"

namespace lyra::runtime {

auto Wakeup::Open() -> std::expected<Wakeup, std::error_code> {
  std::array<int, 2> ends{};
  if (::pipe2(ends.data(), O_CLOEXEC) != 0) {
    return std::unexpected(base::ErrnoAsErrorCode());
  }
  return Wakeup(ends[0], ends[1]);
}

Wakeup::Wakeup(int read_end, int write_end)
    : read_end_(read_end), write_end_(write_end) {
}

Wakeup::Wakeup(Wakeup&& other) noexcept
    : read_end_(std::exchange(other.read_end_, -1)),
      write_end_(std::exchange(other.write_end_, -1)) {
}

Wakeup::~Wakeup() {
  if (read_end_ >= 0) {
    ::close(read_end_);
  }
  CloseForGood();
}

// A signal handler wakes, and the code it interrupted may be about to read
// `errno`, so a write the pipe refuses leaves it as it was.
void Wakeup::Wake() const noexcept {
  const int found = errno;
  const char byte = 0;
  base::WriteAsMuchAsTaken(write_end_, std::span(&byte, 1));
  errno = found;
}

void Wakeup::CloseForGood() noexcept {
  if (write_end_ >= 0) {
    ::close(std::exchange(write_end_, -1));
  }
}

void Wakeup::Await() const noexcept {
  char byte = 0;
  while (::read(read_end_, &byte, 1) < 0 && errno == EINTR) {
  }
}

auto Wakeup::ClosedForGoodWithin(std::chrono::milliseconds wait) const noexcept
    -> bool {
  pollfd watched{.fd = read_end_, .events = POLLIN, .revents = 0};
  if (::poll(&watched, 1, static_cast<int>(wait.count())) <= 0) {
    return false;
  }
  char byte = 0;
  return ::read(read_end_, &byte, 1) == 0;
}

}  // namespace lyra::runtime
