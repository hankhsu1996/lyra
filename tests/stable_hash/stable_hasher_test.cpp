#include "lyra/stable_hash/stable_hasher.hpp"

#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <string>
#include <string_view>
#include <vector>

#include <llvm/ADT/ArrayRef.h>
#include <llvm/Support/BLAKE3.h>

#include "lyra/stable_hash/fingerprint.hpp"

namespace {

using lyra::stable_hash::Fingerprint;
using lyra::stable_hash::StableHasher;

// The bytes a fingerprint is the hash of, written out by hand as the hasher
// states them: a number as eight bytes, least significant first, and a text
// as its length and then its bytes.
class Stream {
 public:
  void Number(std::uint64_t value) {
    for (std::size_t i = 0; i < sizeof(value); ++i) {
      bytes_.push_back(static_cast<std::uint8_t>(value >> (8 * i)));
    }
  }

  void Text(std::string_view text) {
    Number(text.size());
    bytes_.insert(bytes_.end(), text.begin(), text.end());
  }

  void Bytes(const Fingerprint& fingerprint) {
    bytes_.insert(
        bytes_.end(), fingerprint.bytes.begin(), fingerprint.bytes.end());
  }

  [[nodiscard]] auto Hash() const -> Fingerprint {
    llvm::BLAKE3 hasher;
    hasher.update(llvm::ArrayRef<std::uint8_t>(bytes_));
    return Fingerprint{.bytes = hasher.final<sizeof(Fingerprint::bytes)>()};
  }

 private:
  std::vector<std::uint8_t> bytes_;
};

// Whatever the pieces and wherever they fall against what the hasher holds
// back, the fingerprint is the hash of the whole stream: numbers past many
// times what is held, a text longer than that between them, an empty text and
// a fingerprint at an edge, and pieces added after a fingerprint was read.
TEST(StableHasher, AFingerprintIsTheHashOfEveryPieceInTheOrderAdded) {
  StableHasher hasher;
  Stream stream;
  const auto number = [&](std::uint64_t value) {
    hasher.AddNumber(value);
    stream.Number(value);
  };
  const auto text = [&](std::string_view value) {
    hasher.AddText(value);
    stream.Text(value);
  };

  for (std::uint64_t i = 0; i < 300; ++i) {
    number(i * 0x0101010101010101U);
  }
  text(std::string(3000, 'x'));
  text("");
  for (std::uint64_t i = 0; i < 127; ++i) {
    number(i);
  }
  text("");
  text("short");
  const Fingerprint midway = hasher.Finish();
  EXPECT_EQ(midway.bytes, stream.Hash().bytes);

  hasher.AddFingerprint(midway);
  stream.Bytes(midway);
  text(std::string(1024 - 8, 'y'));
  number(~std::uint64_t{0});
  EXPECT_EQ(hasher.Finish().bytes, stream.Hash().bytes);
}

}  // namespace
