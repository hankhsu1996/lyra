#pragma once

#include <cstddef>
#include <cstdint>
#include <span>
#include <string>
#include <string_view>
#include <utility>

#include "lyra/value/bit_vec.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::value {

// Text of any byte, a zero one included, as Rust's `ByteString` is: what a
// format writes (LRM 21.2.1), a line read from a file (LRM 21.3.4.2), the
// description of a file error (LRM 21.3.7), and what a scan reads -- a field of
// a file, or the characters of a string, of an integral value or of an array of
// bytes (LRM 21.3.4.3). It is no value of the design. It reaches one only by
// the rules for assigning a string literal to a variable (LRM 5.9), which say
// for each kind of destination what of the text is kept, and reaches a file
// whole.
class ByteString {
 public:
  ByteString() = default;
  explicit ByteString(std::string bytes) : bytes_(std::move(bytes)) {
  }
  // The `length` characters a literal writes from `text`, a zero one included
  // (LRM 5.9.1).
  ByteString(const char* text, std::uint64_t length)
      : bytes_(text, static_cast<std::size_t>(length)) {
  }

  // The characters `run` holds, eight of its bits each, the first most
  // significant: an integral value read as the text of its bytes, or an
  // unpacked array of bytes as that of its elements in order, which is the
  // array's stream (LRM 21.3.4.3).
  [[nodiscard]] static auto OfCharacters(const BitVec& run) -> ByteString {
    return ByteString{BytesOf(run.View())};
  }

  // The characters as a run of bits, eight each, the first most significant:
  // the text as an unpacked array of bytes takes it (LRM 5.9, 7.6).
  [[nodiscard]] auto ToBitVec() const -> BitVec {
    BitVec run = BitVec::Zeros(8 * std::uint64_t{bytes_.size()});
    FromBytes(run.MutableView(), std::span<const char>(bytes_));
    return run;
  }

  // How many characters the text is, a zero one included, as the `int` a
  // function reading them answers (LRM 21.3.4.2).
  [[nodiscard]] auto Len() const -> Int {
    return Int::FromInt(static_cast<std::int64_t>(bytes_.size()));
  }

  [[nodiscard]] auto View() const -> std::string_view {
    return bytes_;
  }

  // The characters, handed over whole, as Rust's `into_bytes` hands them.
  [[nodiscard]] auto IntoBytes() && -> std::string {
    return std::move(bytes_);
  }

 private:
  std::string bytes_;
};

// LRM 5.9: text assigned to an integral variable is right-justified -- a
// destination wider than the text pads its leftmost bits with zeros, and a
// narrower one truncates the leftmost characters -- every byte kept.
template <IntegralValue R>
[[nodiscard]] auto FromText(const ByteString& text) -> R {
  return FromBytes<R>(text.View());
}

}  // namespace lyra::value
