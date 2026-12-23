#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/value/concepts.hpp"

namespace lyra::runtime {

// A history was read or recorded before the design activated it. Defined in
// the library's own source, as the next one is, so a read or a record at every
// tick inlines wherever it is made.
[[noreturn]] void SampledHistoryReachedBeforeActivation();

// A read reached a tick deeper than the history was installed to keep.
[[noreturn]] void SampledHistoryReadBeyondItsDepth();

// What the ticks of one clocking event have settled for one expression (LRM
// 16.9.3). A value change function compares the sampled value of this time step
// against the most recent entry; `$past(e, k)` reads the kth.
//
// Only strictly prior ticks are ever read (LRM 16.9.3), and a tick is recorded
// where it is evaluated, before some readers of its time step and after others.
// So the time step the newest entry was settled in is kept with it, and a read
// in that step passes over it: every reader in a step finds the same tick,
// whichever region it runs in.
//
// It is installed already full of the expression's default sampled value, which
// is exactly what the standard requires before the kth prior tick exists -- so
// a read has no empty case and nothing here counts ticks. How many entries that
// is, is settled at the install and never after, so nothing grows; whether the
// number came from a constant the source wrote or from an expression evaluated
// where the design was built is not something this can tell or needs to.
template <value::LyraValue T>
class SampledHistory {
 public:
  SampledHistory();

  // Non-movable for the reason every member storage is: a place resolves to
  // this address, so it has to stay put once anything has named it.
  SampledHistory(const SampledHistory&) = delete;
  auto operator=(const SampledHistory&) -> SampledHistory& = delete;
  SampledHistory(SampledHistory&&) = delete;
  auto operator=(SampledHistory&&) -> SampledHistory& = delete;
  ~SampledHistory();

  // Fills every entry with the expression's default sampled value. Run where
  // the design is activated, which is after every declaration initializer has
  // run (LRM 10.5) and before any procedure can write -- so what the expression
  // evaluates to there is the default sampled value the standard defines (LRM
  // 16.5.1).
  void Install(const T& default_sampled_value, std::int64_t entries) {
    if (entries < 1) {
      throw InternalError(
          "SampledHistory::Install: a history reaching no prior tick answers "
          "nothing, and a tick count is one or greater (LRM 16.9.3)");
    }
    // One more than a read reaches back, since the newest may be passed over.
    entries_.assign(
        static_cast<std::size_t>(entries) + 1, default_sampled_value);
    newest_ = 0;
    settled_in_.reset();
  }

  // Records what the tick of the current time step settled. The entry that
  // falls off the end is one no read can name, which is what bounds this to the
  // declared depth.
  void Push(const T& value) {
    EntryOfThisStep() = value;
  }

  // The same of a value handed as its bytes, laid out as the default the
  // history was installed with is, taken into the storage the oldest entry has.
  void PushBytes(const void* bytes)
    requires value::TakesBytesInPlace<T>
  {
    EntryOfThisStep().AssignBytes(bytes);
  }

  // What the tick `back` ticks before the current time step settled, counting
  // from 1 for the most recent. Reaching past what has happened answers with
  // the default sampled value, because that is what the entry still holds.
  [[nodiscard]] auto At(std::int64_t back) const -> const T& {
    RequireInstalled();
    if (back < 1 || std::cmp_greater_equal(back, entries_.size())) {
      SampledHistoryReadBeyondItsDepth();
    }
    const auto reached = static_cast<std::size_t>(back);
    const std::size_t offset =
        settled_in_ == current_runtime().Now() ? reached : reached - 1;
    return entries_[(newest_ + entries_.size() - offset) % entries_.size()];
  }

 private:
  // The entry of the current time step's tick: the oldest, made the newest, or
  // the one that tick already has, a tick being a time step its event occurs in
  // (LRM 16.5).
  [[nodiscard]] auto EntryOfThisStep() -> T& {
    RequireInstalled();
    const SimTime now = current_runtime().Now();
    if (settled_in_ != now) {
      newest_ = (newest_ + 1) % entries_.size();
      settled_in_ = now;
    }
    return entries_[newest_];
  }

  void RequireInstalled() const {
    if (entries_.empty()) SampledHistoryReachedBeforeActivation();
  }

  // A ring rather than a shifted sequence: the depth is fixed, so recording a
  // tick moves where the newest entry is instead of moving every entry.
  std::vector<T> entries_;
  std::size_t newest_ = 0;
  // The time step of the tick the newest entry holds, none before any.
  std::optional<SimTime> settled_in_;
};

// Defaulted here rather than where they are declared, for the reason a variable
// cell's are: one defaulted on its first declaration is defined by every unit
// that holds a history.
template <value::LyraValue T>
SampledHistory<T>::SampledHistory() = default;

template <value::LyraValue T>
SampledHistory<T>::~SampledHistory() = default;

}  // namespace lyra::runtime
