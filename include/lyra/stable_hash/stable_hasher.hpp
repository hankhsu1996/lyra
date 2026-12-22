#pragma once

#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <span>
#include <string_view>

#include <llvm/Support/BLAKE3.h>

#include "lyra/base/id.hpp"
#include "lyra/stable_hash/fingerprint.hpp"

namespace lyra::stable_hash {

// Takes what something was built from and answers its fingerprint. What is
// hashed is the same on every host and every run: a number is written at one
// width and in one byte order, and a text is preceded by its length, so two
// pieces written one after the other cannot be read as two others.
//
// A structure is taken apart into a great many small numbers, so they are
// gathered into a buffer and the hash function reads it only once it is full,
// as rustc's stable hasher does.
class StableHasher {
 public:
  void AddNumber(std::uint64_t value) {
    if constexpr (std::endian::native == std::endian::big) {
      value = std::byteswap(value);
    }
    MakeRoomFor(sizeof(value));
    Buffer(&value, sizeof(value));
  }

  void AddText(std::string_view text);
  void AddFingerprint(const Fingerprint& fingerprint);

  // Taking a structure apart, the hasher reads an id at its number, which is
  // what two equal structures agree on.
  template <typename Tag>
  void Interpret(base::Id<Tag> id) {
    AddNumber(id.value);
  }

  [[nodiscard]] auto Finish() const -> Fingerprint;

 private:
  void MakeRoomFor(std::size_t count) {
    if (buffered_ + count > buffer_.size()) {
      Drain();
    }
  }

  void Buffer(const void* bytes, std::size_t count) {
    std::memcpy(std::span(buffer_).subspan(buffered_).data(), bytes, count);
    buffered_ += count;
  }

  void Drain();

  llvm::BLAKE3 hasher_;
  // One chunk of the hash function. A larger buffer lets the function hash
  // chunks side by side, but clearing it costs every hasher, and most hash a
  // few numbers.
  std::array<std::uint8_t, 1024> buffer_{};
  std::size_t buffered_ = 0;
};

}  // namespace lyra::stable_hash
