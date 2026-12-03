#include "lyra/runtime/file.hpp"

#include <algorithm>
#include <atomic>
#include <cerrno>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <optional>
#include <span>
#include <string_view>
#include <sys/types.h>
#include <system_error>
#include <unistd.h>
#include <utility>

#include "lyra/base/errno_as_error_code.hpp"
#include "lyra/base/write_all.hpp"
#include "lyra/runtime/signal_watcher.hpp"

namespace lyra::runtime {

File::File(
    int fd, bool permits_read, bool permits_write, std::size_t capacity,
    std::FILE* c_stream)
    : fd_(fd),
      permits_read_(permits_read),
      permits_write_(permits_write),
      c_stream_(c_stream),
      buffer_(capacity) {
}

File::~File() {
  HandOver();
}

auto File::PermitsRead() const -> bool {
  return permits_read_;
}

auto File::PermitsWrite() const -> bool {
  return permits_write_;
}

// A call a stop interrupts is no finished call, so what it had not written
// when it left is not kept: past the buffer's room, or where the hand-over
// before it left with the buffer still too full to take it.
void File::Write(std::string_view text) {
  const OutputOperation operation;
  if (operation.OutputCut()) return;
  DrainCStream();
  StopReading();
  const std::size_t finished = finished_.load(std::memory_order_relaxed);
  if (finished + text.size() > buffer_.size()) HandOver();
  if (text.size() > buffer_.size()) {
    KeepLoss(
        base::WriteAllUnless(fd_, text, OutputOperation::StopWaiting).refused);
    return;
  }
  const std::size_t at = finished_.load(std::memory_order_relaxed);
  if (at + text.size() > buffer_.size()) return;
  std::ranges::copy(text, std::span<char>(buffer_).subspan(at).begin());
  finished_.store(at + text.size(), std::memory_order_release);
}

auto File::Take() -> int {
  if (putback_.has_value()) {
    const auto byte = static_cast<unsigned char>(*putback_);
    putback_.reset();
    return byte;
  }
  if (!ReadAhead()) return kEndOfFile;
  return static_cast<unsigned char>(buffer_[read_begin_++]);
}

auto File::Peek() -> int {
  if (putback_.has_value()) {
    return static_cast<unsigned char>(*putback_);
  }
  if (!ReadAhead()) return kEndOfFile;
  return static_cast<unsigned char>(buffer_[read_begin_]);
}

auto File::Unget(char byte) -> bool {
  if (putback_.has_value()) return false;
  putback_ = byte;
  at_end_ = false;
  return true;
}

auto File::Seek(std::int64_t offset, int whence) -> bool {
  const OutputOperation operation;
  if (operation.OutputCut() || !HandOver()) return false;
  // The descriptor stands past what was read ahead; the design's position is
  // where it has read to.
  if (whence == SEEK_CUR) offset -= Unread();
  read_begin_ = read_end_ = 0;
  putback_.reset();
  if (::lseek(fd_, offset, whence) < 0) {
    KeepRefusal({.code = base::ErrnoAsErrorCode(), .lost_output = false});
    return false;
  }
  at_end_ = false;
  return true;
}

auto File::Tell() -> std::optional<std::int64_t> {
  const OutputOperation operation;
  if (operation.OutputCut() || !HandOver()) return std::nullopt;
  const off_t at = ::lseek(fd_, 0, SEEK_CUR);
  if (at < 0) {
    KeepRefusal({.code = base::ErrnoAsErrorCode(), .lost_output = false});
    return std::nullopt;
  }
  return static_cast<std::int64_t>(at) - Unread();
}

auto File::AtEnd() const -> bool {
  return at_end_;
}

// Bytes a stop left before the descriptor took them are moved to the buffer's
// start, for the stop's ending to hand over. They are moved while the buffer
// is published as holding none, so a crash meanwhile, on whichever thread,
// hands over nothing of them rather than bytes half moved.
auto File::HandOver() -> bool {
  const OutputOperation operation;
  if (operation.OutputCut()) return false;
  DrainCStream();
  const std::size_t finished = finished_.load(std::memory_order_relaxed);
  const base::WriteOutcome outcome = base::WriteAllUnless(
      fd_, std::span<const char>(buffer_).first(finished),
      OutputOperation::StopWaiting);
  KeepLoss(outcome.refused);
  const std::size_t taken = outcome.refused ? finished : outcome.taken;
  finished_.store(0, std::memory_order_relaxed);
  std::atomic_thread_fence(std::memory_order_seq_cst);
  std::shift_left(
      buffer_.begin(), buffer_.begin() + static_cast<std::ptrdiff_t>(finished),
      static_cast<std::ptrdiff_t>(taken));
  finished_.store(finished - taken, std::memory_order_release);
  return taken == finished;
}

// One operation, so whether the stream may hold bytes is never changed once
// the output is cut, when a stop's ending reads it.
void File::BeforeForeignCodeRuns() {
  const OutputOperation operation;
  if (operation.OutputCut()) return;
  HandOver();
  c_stream_may_hold_ = c_stream_ != nullptr;
}

void File::DeliverFinished() noexcept {
  const std::size_t finished = finished_.load(std::memory_order_acquire);
  base::WriteAsMuchAsTaken(fd_, std::span<const char>(buffer_).first(finished));
  finished_.store(0, std::memory_order_release);
}

// Read here only once the design's output is cut, after which nothing of the
// design's changes whether the stream may hold bytes.
void File::DeliverCStream() noexcept {
  if (c_stream_may_hold_) std::fflush(c_stream_);
}

auto File::TakeRefusal() -> Refusal {
  return std::exchange(refused_, {});
}

void File::ClearUntoldLoss() {
  untold_loss_ = {};
}

auto File::TakeUntoldLoss() -> std::error_code {
  return std::exchange(untold_loss_, {});
}

void File::KeepRefusal(Refusal refused) {
  if (!refused_.code) refused_ = refused;
}

void File::KeepLoss(std::error_code refused) {
  if (!refused) return;
  KeepRefusal({.code = refused, .lost_output = true});
  if (!untold_loss_) untold_loss_ = refused;
}

void File::DrainCStream() {
  if (!c_stream_may_hold_) return;
  if (std::fflush(c_stream_) != 0) KeepLoss(base::ErrnoAsErrorCode());
  c_stream_may_hold_ = false;
}

void File::StopReading() {
  const std::int64_t unread = Unread();
  // An unseekable descriptor cannot be moved back over what was read ahead,
  // which C's stdio leaves as it is too, so a write follows it.
  if (unread > 0 && ::lseek(fd_, -unread, SEEK_CUR) < 0 && errno != ESPIPE) {
    KeepRefusal({.code = base::ErrnoAsErrorCode(), .lost_output = false});
  }
  read_begin_ = read_end_ = 0;
  putback_.reset();
}

// A read a stop interrupts -- of a terminal nobody types at -- leaves having
// read nothing, and none begins while a stop waits, so the stop is taken.
auto File::ReadAhead() -> bool {
  if (read_begin_ < read_end_) return true;
  const OutputOperation operation;
  if (operation.OutputCut() || !HandOver()) return false;
  ssize_t got = 0;
  while (true) {
    if (OutputOperation::StopWaiting()) return false;
    got = ::read(fd_, buffer_.data(), buffer_.size());
    if (got >= 0 || errno != EINTR) break;
  }
  if (got < 0) {
    KeepRefusal({.code = base::ErrnoAsErrorCode(), .lost_output = false});
    return false;
  }
  if (got == 0) {
    at_end_ = true;
    return false;
  }
  read_begin_ = 0;
  read_end_ = static_cast<std::size_t>(got);
  return true;
}

auto File::Unread() const -> std::int64_t {
  return static_cast<std::int64_t>(read_end_ - read_begin_) +
         (putback_.has_value() ? 1 : 0);
}

}  // namespace lyra::runtime
