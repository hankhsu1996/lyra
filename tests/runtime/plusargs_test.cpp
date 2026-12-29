#include "lyra/runtime/plusargs.hpp"

#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/scan.hpp"
#include "lyra/value/string.hpp"
#include "tests/base/written_at.hpp"

namespace lyra::runtime {
namespace {

auto Match(std::string_view user_string) -> std::optional<MatchedPlusarg> {
  const std::vector<std::string> plusargs{
      "NUM=12", "RATE=2.5", "TEXT=hi", "SPACED= 12"};
  return MatchValuePlusarg(plusargs, user_string);
}

auto FieldOf(std::string_view user_string) -> value::ScanField {
  return Match(user_string).value().converted.value();
}

// A refusal is the design's failure, reported where the call is written.
class PlusargRefusal : public testing::Test {
 private:
  base::SourceLocationScope bound_{test::kWrittenAt};
};

// A number or a real number read from a plusarg converts to no text: the
// language casts an integral value to a string only at a width, which a number
// read from text does not have, and a real to none (LRM 21.6, 6.16).
TEST_F(PlusargRefusal, ANumberOrARealConvertsToNoText) {
  value::String text;
  EXPECT_THROW(value::StoreField(FieldOf("NUM=%d"), text), SimulationError);
  EXPECT_THROW(value::StoreField(FieldOf("RATE=%f"), text), SimulationError);
  value::StoreField(FieldOf("TEXT=%s"), text);
  EXPECT_EQ(text.View(), "hi");
}

// Text converts to no real number, and a number converts to the real nearest
// it (LRM 6.12.1), at either precision.
TEST_F(PlusargRefusal, TextConvertsToNoReal) {
  value::Real real{0.0};
  EXPECT_THROW(value::StoreField(FieldOf("TEXT=%s"), real), SimulationError);
  value::StoreField(FieldOf("NUM=%d"), real);
  EXPECT_EQ(real.Value(), 12.0);
  value::StoreField(FieldOf("RATE=%e"), real);
  EXPECT_EQ(real.Value(), 2.5);
  value::ShortReal narrow{0.0F};
  value::StoreField(FieldOf("RATE=%e"), narrow);
  EXPECT_EQ(narrow.Value(), 2.5F);
}

// The format the user string names is read only where a plusarg matches it,
// so a miss answers no field whatever the format, as LRM 21.6 has a miss
// report nothing.
TEST_F(PlusargRefusal, AFormatTheClauseDoesNotListIsRefusedWhereOneMatches) {
  EXPECT_THROW(FieldOf("NUM=%q"), SimulationError);
  EXPECT_THROW(FieldOf("NUM="), SimulationError);
  EXPECT_FALSE(Match("ABSENT=%q").has_value());
}

// A white space is a character no conversion takes, so a remainder holding
// one is the value 'bx wherever it stands (LRM 21.6).
TEST_F(PlusargRefusal, ALeadingWhiteSpaceIsAnIllegalCharacter) {
  value::LogicVector<32> stored = value::LogicVector<32>::Zero();
  value::StoreField(FieldOf("SPACED=%d"), stored);
  EXPECT_TRUE(value::HasUnknown(stored.View()));
}

}  // namespace
}  // namespace lyra::runtime
