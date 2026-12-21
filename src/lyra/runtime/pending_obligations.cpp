#include "lyra/runtime/pending_obligations.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/support/property_program.hpp"

namespace lyra::runtime {

PendingObligations::PendingObligations(support::Obligation obligation)
    : obligation_(obligation) {
}

void PendingObligations::Tick(
    ObligationHost& host, std::optional<std::uint64_t> begins) {
  const std::uint64_t now = ticks_++;
  std::optional<bool> target;
  const auto target_holds = [&] {
    if (!target.has_value()) target = host.Holds(obligation_.target);
    return *target;
  };
  // A bound attempt holds at the first tick of its window the target does,
  // and fails at the window's end where it never did (LRM 16.7).
  while (count_ > 0) {
    const Pending oldest = Oldest();
    const std::uint64_t age = now - oldest.began;
    if (age < obligation_.min) break;
    if (target_holds()) {
      PopOldest();
      host.Concluded(true, true, oldest.allowed);
      continue;
    }
    if (obligation_.max != support::kUnbounded && age == obligation_.max) {
      PopOldest();
      host.Concluded(false, true, oldest.allowed);
    }
    break;
  }
  if (!begins.has_value()) return;
  // Unbound, an implication's attempt holds vacuously, and a sequence's fails.
  if (obligation_.trigger.has_value() && !host.Holds(*obligation_.trigger)) {
    host.Concluded(obligation_.implied, !obligation_.implied, *begins);
    return;
  }
  if (obligation_.min == 0 && target_holds()) {
    host.Concluded(true, true, *begins);
    return;
  }
  Push(Pending{.began = now, .allowed = *begins});
}

void PendingObligations::Withdraw() {
  oldest_ = 0;
  count_ = 0;
}

auto PendingObligations::Oldest() -> Pending& {
  return ring_[oldest_];
}

void PendingObligations::PopOldest() {
  oldest_ = (oldest_ + 1) % ring_.size();
  --count_;
}

void PendingObligations::Push(Pending pending) {
  if (count_ == ring_.size()) {
    std::vector<Pending> grown;
    grown.reserve(std::max<std::size_t>(4, ring_.size() * 2));
    for (std::size_t i = 0; i < count_; ++i) {
      grown.push_back(ring_[(oldest_ + i) % ring_.size()]);
    }
    grown.resize(grown.capacity());
    ring_ = std::move(grown);
    oldest_ = 0;
  }
  ring_[(oldest_ + count_) % ring_.size()] = pending;
  ++count_;
}

}  // namespace lyra::runtime
