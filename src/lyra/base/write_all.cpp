#include "lyra/base/write_all.hpp"

#include <cerrno>
#include <cstddef>
#include <span>
#include <sys/types.h>
#include <system_error>
#include <unistd.h>

#include "lyra/base/errno_as_error_code.hpp"

namespace lyra::base {

auto WriteAllUnless(
    int fd, std::span<const char> bytes, bool (*leave)() noexcept) noexcept
    -> WriteOutcome {
  WriteOutcome outcome;
  while (outcome.taken < bytes.size() && !leave()) {
    const std::span<const char> rest = bytes.subspan(outcome.taken);
    const ssize_t written = ::write(fd, rest.data(), rest.size());
    if (written < 0 && errno != EINTR) {
      outcome.refused = ErrnoAsErrorCode();
      return outcome;
    }
    if (written == 0) {
      outcome.refused = {EIO, std::system_category()};
      return outcome;
    }
    if (written > 0) {
      outcome.taken += static_cast<std::size_t>(written);
    }
  }
  return outcome;
}

void WriteAsMuchAsTaken(int fd, std::span<const char> bytes) noexcept {
  while (!bytes.empty()) {
    const ssize_t written = ::write(fd, bytes.data(), bytes.size());
    if (written < 0 && errno == EINTR) continue;
    if (written <= 0) return;
    bytes = bytes.subspan(static_cast<std::size_t>(written));
  }
}

}  // namespace lyra::base
