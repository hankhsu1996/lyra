#include "lyra/runtime/plusargs.hpp"

#include <gtest/gtest.h>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/scan.hpp"
#include "tests/base/written_at.hpp"

namespace lyra::runtime {
namespace {

const std::vector<std::string> kPlusargs{
    "NUM=12", "RATE=2.5", "TEXT=hi", "SPACED= 12"};

auto FieldOf(std::string_view user_string) -> value::ScanField {
  return MatchValuePlusarg(kPlusargs, user_string).value().converted.value();
}

// A refusal is the design's failure, reported where the call is written.
class PlusargRefusal : public testing::Test {
 protected:
  base::SourceLocationScope bound_{test::kWrittenAt};
};

// A number or a real number read from a plusarg converts to no text: the
// language casts an integral value to a string only at a width, which a number
// read from text does not have, and a real to none (LRM 21.6, 6.16).
TEST_F(PlusargRefusal, ANumberOrARealConvertsToNoText) {
  EXPECT_THROW(
      std::ignore = PlusargFieldAsText(FieldOf("NUM=%d")), SimulationError);
  EXPECT_THROW(
      std::ignore = PlusargFieldAsText(FieldOf("RATE=%f")), SimulationError);
  EXPECT_EQ(PlusargFieldAsText(FieldOf("TEXT=%s")).View(), "hi");
}

// Text converts to no real number, and a number converts to the real nearest
// it (LRM 6.12.1).
TEST_F(PlusargRefusal, TextConvertsToNoReal) {
  EXPECT_THROW(
      std::ignore = PlusargFieldAsReal(FieldOf("TEXT=%s")), SimulationError);
  EXPECT_EQ(PlusargFieldAsReal(FieldOf("NUM=%d")).Value(), 12.0);
  EXPECT_EQ(PlusargFieldAsReal(FieldOf("RATE=%e")).Value(), 2.5);
}

// The format the user string names is read only where a plusarg matches it,
// so a miss answers no field whatever the format, as LRM 21.6 has a miss
// report nothing.
TEST_F(PlusargRefusal, AFormatTheClauseDoesNotListIsRefusedWhereOneMatches) {
  EXPECT_THROW(FieldOf("NUM=%q"), SimulationError);
  EXPECT_THROW(FieldOf("NUM="), SimulationError);
  EXPECT_FALSE(MatchValuePlusarg(kPlusargs, "ABSENT=%q").has_value());
}

// A white space is a character no conversion takes, so a remainder holding
// one is the value 'bx wherever it stands (LRM 21.6).
TEST_F(PlusargRefusal, ALeadingWhiteSpaceIsAnIllegalCharacter) {
  value::LogicVector<32> stored = value::LogicVector<32>::Zero();
  value::StoreField(
      FieldOf("SPACED=%d"), stored.AsMutableWords().MutableView());
  EXPECT_TRUE(value::HasUnknown(stored.View()));
}

}  // namespace
}  // namespace lyra::runtime
