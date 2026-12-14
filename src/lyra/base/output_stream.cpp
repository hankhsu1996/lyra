#include "lyra/base/output_stream.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <span>
#include <string>
#include <string_view>
#include <utility>

#include "lyra/base/write_all.hpp"

namespace lyra::base {

namespace {

// Room for the digits of any 64-bit value and its sign.
constexpr std::size_t kDecimalRoom =
    std::numeric_limits<std::uint64_t>::digits10 + 2;

// Made by arithmetic alone, last digit first, so an ending that may call
// nothing it has not been told is safe can write a number.
void WriteDigits(OutputStream& out, std::uint64_t magnitude, bool negative) {
  std::array<char, kDecimalRoom> digits{};
  std::size_t first = digits.size();
  while (true) {
    digits.at(--first) = static_cast<char>('0' + (magnitude % 10));
    magnitude /= 10;
    if (magnitude == 0) {
      break;
    }
  }
  if (negative) {
    digits.at(--first) = '-';
  }
  out.Write(std::string_view{digits.data(), digits.size()}.substr(first));
}

}  // namespace

void OutputStream::WriteDecimal(std::uint64_t value) {
  WriteDigits(*this, value, false);
}

// The magnitude is taken in the unsigned type, where the most negative value
// has one.
void OutputStream::WriteDecimal(std::int64_t value) {
  const auto bits = static_cast<std::uint64_t>(value);
  WriteDigits(*this, value < 0 ? 0 - bits : bits, value < 0);
}

void StringOutputStream::Write(std::string_view piece) {
  text_.append(piece);
}

auto StringOutputStream::Text() && -> std::string {
  return std::move(text_);
}

DescriptorOutputStream::~DescriptorOutputStream() {
  Flush();
}

// A piece larger than the whole buffer goes to the descriptor at once, after
// what the buffer held.
void DescriptorOutputStream::Write(std::string_view piece) {
  if (piece.size() > buffer_.size() - used_) {
    Flush();
  }
  if (piece.size() > buffer_.size()) {
    WriteAsMuchAsTaken(fd_, piece);
    return;
  }
  std::ranges::copy(piece, std::span{buffer_}.subspan(used_).begin());
  used_ += piece.size();
}

void DescriptorOutputStream::Flush() noexcept {
  WriteAsMuchAsTaken(fd_, std::span<const char>{buffer_}.first(used_));
  used_ = 0;
}

}  // namespace lyra::base
