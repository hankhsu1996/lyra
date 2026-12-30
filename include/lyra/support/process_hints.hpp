#pragma once

#include <array>
#include <bitset>
#include <cstddef>
#include <cstdint>
#include <string_view>

#include "lyra/base/internal_error.hpp"

namespace lyra::support {

// What the compiler may tell the run of a static process before it runs. Each
// is a subset of what holds, which the run may leave unused: one left unsaid
// costs the run what it would have saved, never an answer. The command line
// selects which are stated, HIR-to-MIR states them in the process's
// definition, and the runtime takes them as the process is registered.
enum class ProcessHint : std::uint8_t {
  // The storage the process writes, each write with where it lands, which
  // orders the processes reading what it writes as it runs after it, and names
  // what its writes wake once a time slot is given up.
  kWrites,
  // The storage a clocked process reads and schedules updates of, where running
  // it does nothing else, which lets the run leave it alone at an edge that
  // finds none of that changed.
  kReads,
  // Which of what the process waits for its result rests on as things stand,
  // asked of the process once it has run, which lets the run leave it alone at
  // a change of any other. Stated only beside what it writes, since a write by
  // another there is what ends the answer.
  kDemanded,
};

inline constexpr std::array kEveryProcessHint{
    ProcessHint::kWrites, ProcessHint::kReads, ProcessHint::kDemanded};

// What the command line names each hint.
[[nodiscard]] inline auto NameOf(ProcessHint hint) -> std::string_view {
  switch (hint) {
    case ProcessHint::kWrites:
      return "Writes";
    case ProcessHint::kReads:
      return "Reads";
    case ProcessHint::kDemanded:
      return "Demanded";
  }
  throw InternalError("NameOf: unknown ProcessHint");
}

// Which hints are stated: every one unless the command line says otherwise.
class ProcessHints {
 public:
  [[nodiscard]] static auto Every() -> ProcessHints {
    ProcessHints hints;
    hints.stated_.set();
    return hints;
  }
  [[nodiscard]] static auto None() -> ProcessHints {
    return ProcessHints{};
  }

  void Set(ProcessHint hint, bool stated) {
    stated_.set(static_cast<std::size_t>(hint), stated);
  }

  [[nodiscard]] auto States(ProcessHint hint) const -> bool {
    return stated_.test(static_cast<std::size_t>(hint));
  }

  auto operator==(const ProcessHints&) const -> bool = default;

 private:
  ProcessHints() = default;

  std::bitset<kEveryProcessHint.size()> stated_;
};

}  // namespace lyra::support
