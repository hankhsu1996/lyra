#include "lyra/value/strength_range.hpp"

#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <string>
#include <string_view>
#include <utility>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/support/strength_level.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::value {

namespace {

auto MnemonicOf(int level) -> std::string_view {
  return kStrengthMnemonics.at(static_cast<std::size_t>(std::abs(level)));
}

auto DigitOf(int level) -> char {
  return static_cast<char>('0' + std::abs(level));
}

// Appends the three characters a scalar of `range` is written as.
void AppendScalar(StrengthRange range, std::string& out) {
  const auto [low, high] = range;
  if (low > high) {
    throw InternalError(
        "StrengthText: a signal's low end lies above its high end -- "
        "please report this as a bug");
  }
  if (low == 0 && high == 0) {
    out.append(MnemonicOf(0)).push_back('Z');
    return;
  }
  // A value or high impedance is an L or an H, always under a mnemonic.
  if (high == 0) {
    out.append(MnemonicOf(low)).push_back('L');
    return;
  }
  if (low == 0) {
    out.append(MnemonicOf(high)).push_back('H');
    return;
  }
  // Both components of an x are written, that of the 0 first, unless they are
  // of one level.
  if (low < 0 && high > 0) {
    if (-low == high) {
      out.append(MnemonicOf(high)).push_back('X');
      return;
    }
    out.append({DigitOf(low), DigitOf(high), 'X'});
    return;
  }
  // A 0 or a 1, its greatest level written before its least.
  const char value = high < 0 ? '0' : '1';
  if (low == high) {
    out.append(MnemonicOf(low)).push_back(value);
    return;
  }
  const auto [greatest, least] =
      high < 0 ? std::pair{low, high} : std::pair{high, low};
  out.append({DigitOf(greatest), DigitOf(least), value});
}

}  // namespace

auto StrengthRangeOf(FourStateBit bit, support::DriveStrength strength)
    -> StrengthRange {
  const int zero = -static_cast<int>(strength.strength0);
  const int one = static_cast<int>(strength.strength1);
  switch (bit) {
    case FourStateBit::kZero:
      return {.low = zero, .high = zero};
    case FourStateBit::kOne:
      return {.low = one, .high = one};
    case FourStateBit::kHighImpedance:
      return {.low = 0, .high = 0};
    case FourStateBit::kUnknown:
      return {.low = zero, .high = one};
  }
  std::unreachable();
}

auto StrengthText(
    std::uint64_t count,
    base::FunctionRef<StrengthRange(std::uint64_t)> range_of) -> std::string {
  std::string out;
  for (std::uint64_t position = count; position-- > 0;) {
    if (!out.empty()) out.push_back(' ');
    AppendScalar(range_of(position), out);
  }
  return out;
}

}  // namespace lyra::value
