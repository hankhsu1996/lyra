#pragma once

#include <cstdint>

namespace lyra::lowering::hir_to_mir {

// Some of the four values a bit can hold. LRM 20.9 names a value by writing it
// as a control bit, and naming it twice names it once.
class BitValues {
 public:
  // The value whose bit in the value plane is `value` and in the state plane
  // `state`, which is set for x and z.
  static constexpr auto Of(bool value, bool state) -> BitValues {
    return BitValues{static_cast<std::uint8_t>(1U << IndexOf(value, state))};
  }

  constexpr BitValues() = default;

  constexpr void Add(BitValues other) {
    named_ = static_cast<std::uint8_t>(named_ | other.named_);
  }

  [[nodiscard]] constexpr auto Has(bool value, bool state) const -> bool {
    return ((named_ >> IndexOf(value, state)) & 1U) != 0;
  }

 private:
  explicit constexpr BitValues(std::uint8_t named) : named_(named) {
  }

  static constexpr auto IndexOf(bool value, bool state) -> unsigned {
    return (static_cast<unsigned>(state) << 1U) | static_cast<unsigned>(value);
  }

  std::uint8_t named_ = 0;
};

}  // namespace lyra::lowering::hir_to_mir
