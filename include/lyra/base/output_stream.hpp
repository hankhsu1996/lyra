#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <string>
#include <string_view>

namespace lyra::base {

// What a text is written into piece by piece, as LLVM's `raw_ostream` is, so
// one statement of how a text reads serves both a caller that keeps the text
// and one that may ask for no memory at all.
class OutputStream {
 public:
  OutputStream(const OutputStream&) = delete;
  auto operator=(const OutputStream&) -> OutputStream& = delete;
  OutputStream(OutputStream&&) = delete;
  auto operator=(OutputStream&&) -> OutputStream& = delete;

  virtual void Write(std::string_view piece) = 0;

  // `value` in decimal, its digits made where they are written.
  void WriteDecimal(std::uint64_t value);
  void WriteDecimal(std::int64_t value);

 protected:
  OutputStream() = default;
  ~OutputStream() = default;
};

// Keeps what is written, as LLVM's `raw_string_ostream` does.
class StringOutputStream final : public OutputStream {
 public:
  StringOutputStream() = default;
  ~StringOutputStream() = default;
  StringOutputStream(const StringOutputStream&) = delete;
  auto operator=(const StringOutputStream&) -> StringOutputStream& = delete;
  StringOutputStream(StringOutputStream&&) = delete;
  auto operator=(StringOutputStream&&) -> StringOutputStream& = delete;

  void Write(std::string_view piece) override;

  [[nodiscard]] auto Text() && -> std::string;

 private:
  std::string text_;
};

// Gathers what is written in a buffer of its own and hands it to a descriptor
// when the buffer fills, when asked, and as it is destroyed, as LLVM's
// `raw_fd_ostream` does, taking what the descriptor takes and telling nobody
// what it refused. A text that fits the buffer is one `write`, so a line
// another thread writes meanwhile lands before or after it, never inside it.
// It asks for no memory and calls nothing but `write`, so an ending that may
// do no more writes through it.
class DescriptorOutputStream final : public OutputStream {
 public:
  explicit DescriptorOutputStream(int fd) : fd_(fd) {
  }
  ~DescriptorOutputStream();
  DescriptorOutputStream(const DescriptorOutputStream&) = delete;
  auto operator=(const DescriptorOutputStream&)
      -> DescriptorOutputStream& = delete;
  DescriptorOutputStream(DescriptorOutputStream&&) = delete;
  auto operator=(DescriptorOutputStream&&) -> DescriptorOutputStream& = delete;

  void Write(std::string_view piece) override;
  // Hands what the buffer holds to the descriptor now, for a caller that ends
  // the process before this would be destroyed.
  void Flush() noexcept;

 private:
  static constexpr std::size_t kBufferSize = 1024;

  int fd_;
  std::array<char, kBufferSize> buffer_{};
  std::size_t used_ = 0;
};

}  // namespace lyra::base
