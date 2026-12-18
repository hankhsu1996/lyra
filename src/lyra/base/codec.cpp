#include "lyra/base/codec.hpp"

#include <cstddef>
#include <cstdint>
#include <optional>
#include <string_view>

namespace lyra::base {

namespace {

constexpr std::size_t kNumberBytes = 8;
constexpr unsigned kBitsPerByte = 8;
constexpr std::uint64_t kByteMask = 0xFF;

}  // namespace

void Encoder::AddNumber(std::uint64_t value) {
  for (std::size_t at = 0; at < kNumberBytes; ++at) {
    bytes_.push_back(
        static_cast<char>((value >> (at * kBitsPerByte)) & kByteMask));
  }
}

void Encoder::AddText(std::string_view text) {
  AddNumber(text.size());
  bytes_ += text;
}

auto Decoder::Number() -> std::optional<std::uint64_t> {
  if (rest_.size() < kNumberBytes) {
    return std::nullopt;
  }
  std::uint64_t value = 0;
  for (std::size_t at = 0; at < kNumberBytes; ++at) {
    value |= (static_cast<std::uint64_t>(static_cast<unsigned char>(rest_[at])))
             << (at * kBitsPerByte);
  }
  rest_.remove_prefix(kNumberBytes);
  return value;
}

auto Decoder::Text() -> std::optional<std::string_view> {
  const std::optional<std::uint64_t> size = Number();
  if (!size.has_value() || *size > rest_.size()) {
    return std::nullopt;
  }
  const std::string_view text = rest_.substr(0, *size);
  rest_.remove_prefix(*size);
  return text;
}

}  // namespace lyra::base
