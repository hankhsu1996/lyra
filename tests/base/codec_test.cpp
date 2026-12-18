#include "lyra/base/codec.hpp"

#include <array>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/base/id.hpp"

namespace {

using lyra::base::Decode;
using lyra::base::Decoder;
using lyra::base::Encode;
using lyra::base::Encoder;

using PieceId = lyra::base::Id<struct PieceIdTag>;

struct Piece {
  PieceId owner;
  std::int32_t offset = 0;

  auto operator==(const Piece&) const -> bool = default;
};

// One of each kind a record holds, among them a text holding every byte value
// a number is written with, so no text can be read as the framing around it.
struct Record {
  std::string text;
  std::uint64_t count = 0;
  bool flag = false;
  std::optional<std::string> absent;
  std::optional<std::string> present;
  std::vector<Piece> pieces;
  std::array<std::uint8_t, 3> digest{};

  auto operator==(const Record&) const -> bool = default;
};

auto ARecord() -> Record {
  std::string every_byte;
  for (std::size_t byte = 0; byte < 256; ++byte) {
    every_byte.push_back(static_cast<char>(byte));
  }
  return Record{
      .text = every_byte,
      .count = 0x0102030405060708,
      .flag = true,
      .absent = std::nullopt,
      .present = "foreign",
      .pieces =
          {Piece{.owner = PieceId{3}, .offset = -1},
           Piece{.owner = PieceId{0}, .offset = 7}},
      .digest = {1, 2, 255}};
}

auto Encoded(const Record& record) -> std::string {
  Encoder encoder;
  Encode(encoder, record);
  return encoder.Bytes();
}

TEST(Codec, AValueReadsBackAsWrittenAndEndsWhereItsBytesDo) {
  const std::string bytes = Encoded(ARecord());
  Decoder decoder(bytes);
  EXPECT_EQ(Decode<Record>(decoder), ARecord());
  EXPECT_TRUE(decoder.AtEnd());
}

// Bytes cut short anywhere do not read back as a whole value: some piece fails
// to read, or the bytes end before the value does.
TEST(Codec, BytesCutShortAreNoValue) {
  const std::string bytes = Encoded(ARecord());
  for (std::size_t length = 0; length < bytes.size(); ++length) {
    Decoder decoder(std::string_view(bytes).substr(0, length));
    const std::optional<Record> read = Decode<Record>(decoder);
    EXPECT_FALSE(read.has_value() && decoder.AtEnd())
        << "the first " << length << " bytes read as whole";
  }
}

// A number is read back only as a value its type holds, so bytes written for
// one type are not taken for another.
TEST(Codec, ANumberIsReadOnlyAsAValueItsTypeHolds) {
  Encoder encoder;
  encoder.AddNumber(2);
  encoder.AddNumber(0x1'0000'0000);
  Decoder decoder(encoder.Bytes());
  EXPECT_EQ(Decode<bool>(decoder), std::nullopt);
  EXPECT_EQ(Decode<PieceId>(decoder), std::nullopt);
}

}  // namespace
