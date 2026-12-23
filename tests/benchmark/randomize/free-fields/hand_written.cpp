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
  hand_written::Generator generator{1};

  // Nothing is asked of the fields, so one step of the generator holds them
  // all, and one switched off keeps what it holds.
  auto Randomize() -> bool {
    const std::uint64_t bits = generator.Next();
    if (variables.On(0)) address = static_cast<std::uint32_t>(bits);
    if (variables.On(1)) length = static_cast<std::uint8_t>(bits >> 32U);
    if (variables.On(2)) kind = static_cast<std::uint8_t>((bits >> 40U) & 7U);
    if (variables.On(3)) write = ((bits >> 43U) & 1U) != 0;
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
      std::format("free-fields done: drawn={} all_one={}", drawn, all_one));
  return 0;
}
