// The work of main.sv, as a C++ programmer would write it over an object that
// keeps the language's guarantees.
#include <cstddef>
#include <cstdint>
#include <format>
#include <span>

#include "../../hand_written_containers.hpp"
#include "../../hand_written_random.hpp"

namespace {

struct Transaction {
  std::uint32_t address = 0;
  std::uint8_t length = 0;
  std::uint8_t kind = 0;
  bool write = false;
  hand_written::Switches variables;
  hand_written::Switches constraints;
  hand_written::Generator generator{1};

  // Each field is asked something of its own, so each is drawn from the values
  // it may take, and one switched off is held to them instead. Nothing is
  // written until every field has its value.
  auto Randomize() -> bool {
    const bool legal = constraints.On(0);
    std::uint32_t new_address = address;
    std::uint8_t new_length = length;
    std::uint8_t new_kind = kind;
    bool new_write = write;
    if (variables.On(0)) {
      new_address = static_cast<std::uint32_t>(generator.Next()) &
                    (legal ? 0x0FFFFFFFU : 0xFFFFFFFFU);
    } else if (legal && address >= 0x10000000U) {
      return false;
    }
    if (variables.On(1)) {
      new_length = static_cast<std::uint8_t>(
          legal ? 1 + generator.Below(64) : generator.Below(256));
    } else if (legal && (length < 1 || length > 64)) {
      return false;
    }
    if (variables.On(2)) {
      new_kind = static_cast<std::uint8_t>(generator.Below(legal ? 7 : 8));
    } else if (legal && kind == 7) {
      return false;
    }
    if (variables.On(3)) {
      new_write = (generator.Next() & 1U) != 0;
    }
    address = new_address;
    length = new_length;
    kind = new_kind;
    write = new_write;
    return true;
  }
};

}  // namespace

auto main(int argc, char** argv) -> int {
  const std::int32_t num_calls =
      hand_written::WorkFrom(std::span(argv, static_cast<std::size_t>(argc)));

  std::int32_t drawn = 0;
  std::int32_t all_one = 0;
  Transaction t;
  for (std::int32_t n = 0; n < num_calls; ++n) {
    if (t.Randomize()) drawn = hand_written::Add(drawn, 1);
    if (t.address == 1 && t.length == 1 && t.kind == 1 && t.write) {
      all_one = hand_written::Add(all_one, 1);
    }
  }

  hand_written::Print(
      std::format("ranged-fields done: drawn={} all_one={}", drawn, all_one));
  return 0;
}
