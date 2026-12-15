#include "lyra/value/scan.hpp"

#include <gtest/gtest.h>
#include <string>
#include <string_view>

#include "lyra/base/simulation_error.hpp"
#include "lyra/value/byte_string.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/string.hpp"
#include "tests/base/written_at.hpp"

namespace lyra::value {
namespace {

template <typename... Targets>
auto ScanOf(std::string_view input, std::string_view format) {
  const TimeFormat time_format{
      .units_power = -9, .precision = 0, .suffix = "", .min_width = 20};
  return ScanString<Targets...>(
      ByteString(std::string(input)), String::FromLiteralText(format),
      String("Top"), time_format, -9, test::kWrittenAt);
}

// A scan stores what a conversion read as the language converts that kind of
// value to the output's type (LRM 21.3.4.3): a number read from text has no
// width to cast to a string at, where the 8-bit code `%c` reads has one, a real
// converts to no string, and text to no real (LRM 6.16). Which conversion meets
// which output is the format's, which a program may compute, so each pair is
// refused as the call runs.
TEST(ScanRefusal, AValueIsStoredOnlyWhereTheLanguageConvertsIt) {
  EXPECT_THROW(ScanOf<String>("12", "%d"), SimulationError);
  EXPECT_THROW(ScanOf<String>("2.5", "%f"), SimulationError);
  EXPECT_THROW(ScanOf<Real>("word", "%s"), SimulationError);
  EXPECT_NO_THROW(ScanOf<String>("A", "%c"));
  EXPECT_NO_THROW(ScanOf<Real>("12", "%d"));
  EXPECT_NO_THROW(ScanOf<LogicVector<16>>("ab", "%s"));
}

// Binary data is read in as many 32-bit units as the variable's width needs
// (LRM 21.3.4.3, 21.2.1.1), so the variable says how much is read. A real
// has no such width, a field width says nothing of it, and a suppressed
// conversion names no variable at all, so each is refused as the call runs.
TEST(ScanRefusal, BinaryDataIsReadOnlyIntoAnIntegralVariable) {
  EXPECT_THROW(ScanOf<Real>("ABCDEFGH", "%u"), SimulationError);
  EXPECT_THROW(ScanOf<LogicVector<32>>("ABCD", "%3u"), SimulationError);
  EXPECT_THROW(ScanOf<LogicVector<32>>("ABCDEFGH", "%*z%z"), SimulationError);
  EXPECT_NO_THROW(ScanOf<LogicVector<32>>("ABCD", "%u"));
}

// A conversion letter the clause does not list, in neither case, has no
// meaning, and a computed format meets it only as the call runs.
TEST(ScanRefusal, AConversionTheClauseDoesNotListIsRefused) {
  EXPECT_THROW(ScanOf<LogicVector<32>>("1", "%q"), SimulationError);
  EXPECT_THROW(ScanOf<LogicVector<32>>("1", "%Q"), SimulationError);
}

}  // namespace
}  // namespace lyra::value
