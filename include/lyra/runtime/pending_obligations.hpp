#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <vector>

#include "lyra/support/property_program.hpp"

namespace lyra::runtime {

// What pending obligations ask of the code they are the attempts of: a
// Boolean at this tick, read as every attempt reads it, and what to do with an
// attempt that concluded.
class ObligationHost {
 public:
  virtual auto Holds(support::ConditionId condition) -> bool = 0;
  // An attempt concluded, holding or not, a success nonvacuously or not;
  // `allowed` is what its control allowed as it began (LRM 20.11).
  virtual void Concluded(
      bool holds, bool nonvacuous, std::uint64_t allowed) = 0;

 protected:
  ObligationHost() = default;
  ObligationHost(const ObligationHost&) = default;
  auto operator=(const ObligationHost&) -> ObligationHost& = default;
  ObligationHost(ObligationHost&&) = default;
  auto operator=(ObligationHost&&) -> ObligationHost& = default;
  ~ObligationHost() = default;
};

// The attempts in flight of a property whose every attempt is one obligation
// (`support::Obligation`), each held as the tick it began at and what its
// control allowed then, which is all that tells two of them apart. They began
// in tick order and every one has the same window, so the oldest is the next
// to reach its window's end, and those already in their window are the oldest
// ones: a tick reads the target only where the oldest is in its window, and
// concludes a run of the oldest, as a queue of timers of one timeout is a
// queue in deadline order. Once as many attempts have been in flight together
// as ever will be, a tick allocates nothing.
class PendingObligations {
 public:
  explicit PendingObligations(support::Obligation obligation);

  // A tick: every attempt in flight is evaluated at it, oldest first, and
  // then one begins where `begins` holds what its control allowed (LRM 20.11);
  // none begins where checking is off.
  void Tick(ObligationHost& host, std::optional<std::uint64_t> begins);

  // Every attempt in flight is withdrawn, concluding nothing: its disable
  // condition held (LRM 16.12), or a Kill (LRM 20.11).
  void Withdraw();

  // The run ended: every attempt in flight concludes by its answer as it
  // stands (Annex F.5.3.1), holding where its window is weak or where its
  // antecedent's match has not ended, oldest first, each told as
  // `concluded(holds, nonvacuous, allowed)`.
  void Finish(const auto& concluded) {
    for (; count_ > 0; PopOldest()) {
      const Pending& oldest = Oldest();
      const bool matched = ticks_ - oldest.began > obligation_.antecedent_ends;
      concluded(!matched || !obligation_.strong, matched, oldest.allowed);
    }
  }

 private:
  struct Pending {
    std::uint64_t began;
    std::uint64_t allowed;
  };

  [[nodiscard]] auto Oldest() -> Pending&;
  void PopOldest();
  void Push(Pending pending);

  support::Obligation obligation_;
  // The ticks so far.
  std::uint64_t ticks_ = 0;
  // A ring of the attempts in flight, oldest at `oldest_`.
  std::vector<Pending> ring_;
  std::size_t oldest_ = 0;
  std::size_t count_ = 0;
};

}  // namespace lyra::runtime
