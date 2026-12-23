// The work of main.sv, as a C++ programmer would write it over an object that
// keeps the language's guarantees.
#include <array>
#include <cstddef>
#include <cstdint>
#include <format>
#include <span>

#include "../../hand_written_containers.hpp"
#include "../../hand_written_random.hpp"

namespace {

constexpr std::size_t kCount = 16;

struct Payload {
  std::array<std::uint8_t, kCount> data{};
  // An element is switched off by itself (LRM 18.8).
  hand_written::Switches elements;
  hand_written::Switches constraints;
  hand_written::Generator generator{1};

  // Each element is asked something of its own, so each is drawn from the
  // values it may take, and one switched off is held to them instead. Nothing
  // is written until every element has its value.
  auto Randomize() -> bool {
    const bool legal = constraints.On(0);
    std::array<std::uint8_t, kCount> drawn = data;
    for (std::size_t i = 0; i < kCount; ++i) {
      if (elements.On(static_cast<std::uint32_t>(i))) {
        drawn.at(i) = static_cast<std::uint8_t>(
            legal ? 1 + generator.Below(200) : generator.Below(256));
      } else if (legal && (data.at(i) < 1 || data.at(i) > 200)) {
        return false;
      }
    }
    data = drawn;
    return true;
  }
};

}  // namespace

auto main(int argc, char** argv) -> int {
  const std::int32_t num_calls =
      hand_written::WorkFrom(std::span(argv, static_cast<std::size_t>(argc)));

  std::int32_t drawn = 0;
  std::int32_t all_one = 0;
  Payload p;
  for (std::int32_t n = 0; n < num_calls; ++n) {
    if (p.Randomize()) drawn = hand_written::Add(drawn, 1);
    if (p.data[0] == 1 && p.data[5] == 1 && p.data[10] == 1 &&
        p.data[kCount - 1] == 1) {
      all_one = hand_written::Add(all_one, 1);
    }
  }

  hand_written::Print(
      std::format("byte-array-16 done: drawn={} all_one={}", drawn, all_one));
  return 0;
}
