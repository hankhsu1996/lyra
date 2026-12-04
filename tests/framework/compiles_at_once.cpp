#include "tests/framework/compiles_at_once.hpp"

#include <charconv>
#include <cstddef>
#include <cstdlib>
#include <gtest/gtest.h>
#include <string_view>
#include <system_error>

namespace lyra::test {

auto CompilesAtOnce() -> std::size_t {
  const char* stated = std::getenv("LYRA_COMPILES_AT_ONCE");
  EXPECT_NE(stated, nullptr)
      << "the target states no LYRA_COMPILES_AT_ONCE, so it reserves no cores "
         "for what this test runs at once";
  if (stated == nullptr) return 1;
  const std::string_view text = stated;
  std::size_t count = 0;
  const auto [end, error] =
      std::from_chars(text.data(), text.data() + text.size(), count);
  const bool counted =
      error == std::errc{} && end == text.data() + text.size() && count > 0;
  EXPECT_TRUE(counted) << "LYRA_COMPILES_AT_ONCE is a count of one or more, "
                          "not '"
                       << text << "'";
  return counted ? count : 1;
}

}  // namespace lyra::test
