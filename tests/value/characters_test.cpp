#include <cstdint>
#include <gtest/gtest.h>
#include <string>
#include <string_view>

#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/value/bit_vec.hpp"
#include "lyra/value/byte_string.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/string.hpp"
#include "tests/base/written_at.hpp"

namespace lyra::value {
namespace {

using lyra::test::kWrittenAt;

// The run of bits the characters `text` spell, the first most significant, as
// an unpacked array of bytes holding them streams.
auto RunOf(std::string_view text) -> BitVec {
  BitVec run;
  for (const char c : text) {
    run.Extend(BitVector<8>::FromInt(static_cast<unsigned char>(c)));
  }
  return run;
}

auto CharactersIn(const BitVec& run) -> std::string {
  return std::string{ByteString::OfCharacters(run).View()};
}

auto TimeFormatOfNone() -> const TimeFormat& {
  static const TimeFormat none{
      .units_power = 0, .precision = 0, .suffix = "", .min_width = 0};
  return none;
}

auto SpecOf(FormatKind kind, std::int32_t width) -> FormatSpec {
  FormatSpec spec;
  spec.kind = kind;
  spec.width = width;
  return spec;
}

auto Formatted(const FormatSpec& spec, FormatArg arg) -> std::string {
  FormatContext context(TimeFormatOfNone());
  Format(spec, arg, context);
  return context.out;
}

// LRM 5.9: text left-justified in an array of bytes keeps its first characters
// and is followed by zero bytes where it is shorter.
TEST(Characters, AResizedRunKeepsItsFirstBitsAndZerosAfter) {
  EXPECT_EQ(CharactersIn(RunOf("abcd").Resized(16)), "ab");
  EXPECT_EQ(CharactersIn(RunOf("ab").Resized(32)), std::string("ab\0\0", 4));
  EXPECT_EQ(CharactersIn(RunOf("ab").Resized(16)), "ab");
  EXPECT_EQ(CharactersIn(RunOf("").Resized(8)), std::string("\0", 1));
}

// LRM 21.3.4.3: the characters $sscanf reads keep a zero byte, whose meaning
// the scan decides.
TEST(Characters, TheScanReadsEveryByte) {
  const std::string with_nul{'4', '\0', '2'};
  EXPECT_EQ(CharactersIn(RunOf(with_nul)), with_nul);
}

// LRM 21.2.1.7: under %s the bytes print as a packed value holding them does,
// a leading zero byte as nothing and a later one as a space.
TEST(Characters, TheStringConversionPrintsAZeroByteAfterTheFirstAsASpace) {
  EXPECT_EQ(
      std::string{
          StringConversionText(RunOf(std::string("\0a\0b\0", 5))).View()},
      "a b ");
  EXPECT_EQ(
      std::string{StringConversionText(RunOf(std::string("\0\0", 2))).View()},
      "");
}

// An unpacked array of bytes reads under %s and %p alone (LRM 21.2.1.6,
// 21.2.1.7), so a format the program computes asking another is refused.
TEST(Characters, AnOperandOfCharactersReadsOnlyAsTextOrItsPattern) {
  const String text{"ok"};
  const String pattern{"'{111, 107}"};
  EXPECT_EQ(
      Formatted(
          SpecOf(FormatKind::kString, 4), FormatArg::Characters(text, pattern)),
      "  ok");
  EXPECT_EQ(
      Formatted(
          SpecOf(FormatKind::kAssignmentPattern, -1),
          FormatArg::Characters(text, pattern)),
      "'{111, 107}");
  EXPECT_THROW(
      {
        const base::SourceLocationScope bound(kWrittenAt);
        Formatted(
            SpecOf(FormatKind::kDecimal, -1),
            FormatArg::Characters(text, pattern));
      },
      SimulationError);
}

}  // namespace
}  // namespace lyra::value
