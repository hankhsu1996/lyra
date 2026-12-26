#pragma once

#include <array>
#include <bitset>
#include <cstddef>
#include <cstdint>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace lyra::runtime {

// What the run may do to cost less that no answer depends on. Each is on
// unless the run's command line turns it off, as a rewrite of the compiler's
// is by `--mir-enable-passes`: `+lyra+optimize=` takes `none`, which turns off
// every one, or a list of names, each after `+` or `-`, separated by commas.
// A run with every one off is the run every answer has to be the same as,
// where the standard leaves one answer (LRM 4.7).
enum class RunOptimization : std::uint8_t {
  // Takes a woken reaction after every woken one writing what it reads, so it
  // runs once its inputs have settled (`ReactionOrder`).
  kOrderWakeups,
  // Leaves a clocked process alone at an edge where nothing it uses was acted
  // on since it last ran (`ClockedProcesses`).
  kSkipIdleProcesses,
};

inline constexpr std::array kEveryRunOptimization{
    RunOptimization::kOrderWakeups, RunOptimization::kSkipIdleProcesses};

class RunOptimizations {
 public:
  explicit RunOptimizations(std::span<const std::string> plusargs);

  [[nodiscard]] auto Enabled(RunOptimization optimization) const -> bool {
    return enabled_.test(static_cast<std::size_t>(optimization));
  }

  // Each word `+lyra+optimize=` was given that turns no optimization of the
  // run on or off, which the run warns of and otherwise leaves alone.
  [[nodiscard]] auto Unrecognized() const -> std::span<const std::string> {
    return unrecognized_;
  }

  // What the option names each optimization.
  [[nodiscard]] static auto NameOf(RunOptimization optimization)
      -> std::string_view;

 private:
  std::bitset<kEveryRunOptimization.size()> enabled_;
  std::vector<std::string> unrecognized_;
};

}  // namespace lyra::runtime
