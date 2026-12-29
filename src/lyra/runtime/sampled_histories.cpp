#include "lyra/runtime/sampled_histories.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/value/any_value.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

namespace {

// How far into the whole value of `type` that `whole` names the part `part`
// names lies, which is where it lies in any copy of that value, or nothing
// where it lies outside. A part a read can name lies in its variable's own
// layout: a member reached through a handle is the whole of one.
auto OffsetInside(
    const ErasedReference& whole, const value::ValueType& type,
    const ErasedReference& part) -> std::optional<std::size_t> {
  return value::OffsetWithin(whole.storage, type.Size(), part.storage);
}

}  // namespace

auto SampledHistories::Kept::NamedNow() const -> const ErasedReference& {
  return whole.member != nullptr ? *whole.member : whole;
}

void SampledHistories::Install(std::int64_t depth) {
  if (depth < 1) {
    throw InternalError(
        "SampledHistories::Install: a history reaching no prior tick answers "
        "nothing, and a tick count is one or greater (LRM 16.9.3)");
  }
  depth_ = depth;
}

void SampledHistories::InstallThrough(
    std::int64_t depth, const SampledHistories& inner,
    std::int64_t inner_back) {
  inner_ = &inner;
  inner_back_ = inner_back;
  Install(depth);
}

void SampledHistories::Keep(
    const ErasedReference& whole, const value::ValueType& type) {
  if (depth_ < 1) {
    throw InternalError(
        "SampledHistories::Keep: a variable was kept before the history "
        "keeping it was installed -- please report this as a bug");
  }
  whole.ArmSampling();
  Kept kept{.whole = whole, .type = &type, .entries = {}};
  const void* default_sampled_value = Settled(kept);
  // One more than a read reaches back, since the newest may be passed over.
  const std::size_t entries = static_cast<std::size_t>(depth_) + 1;
  kept.entries.reserve(entries);
  for (std::size_t i = 0; i < entries; ++i) {
    kept.entries.push_back(
        value::AnyValue::CopyOf(type, default_sampled_value));
  }
  kept_.push_back(std::move(kept));
}

// A tick is a time step its event occurs in (LRM 16.5), so an event occurring
// twice in one records it over.
void SampledHistories::Push() {
  const SimTime now = CurrentRuntime().Now();
  if (settled_in_ != now) {
    newest_ = (newest_ + 1) % (static_cast<std::size_t>(depth_) + 1);
    settled_in_ = now;
  }
  for (Kept& kept : kept_) {
    kept.type->Assign(kept.entries[newest_].Bytes(), Settled(kept));
  }
}

auto SampledHistories::Settled(const Kept& kept) const -> const void* {
  if (inner_ != nullptr) {
    return inner_->EntryOf(inner_->KeptHolding(kept.NamedNow()), inner_back_)
        .Bytes();
  }
  return kept.NamedNow().Preponed();
}

auto SampledHistories::KeptHolding(const ErasedReference& reference) const
    -> const Kept& {
  const auto found = std::ranges::find_if(kept_, [&](const Kept& kept) {
    return OffsetInside(kept.NamedNow(), *kept.type, reference).has_value();
  });
  if (found == kept_.end()) {
    throw InternalError(
        "SampledHistories::At: a read names a variable no history was told "
        "of before time zero -- please report this as a bug");
  }
  return *found;
}

auto SampledHistories::At(
    const ErasedReference& reference, std::int64_t back) const -> const void* {
  // Before the design activates, a part's sampled value is its default one (LRM
  // 16.5.1).
  if (!CurrentRuntime().SimulationStarted()) return reference.Preponed();
  const Kept& kept = KeptHolding(reference);
  return value::Offset(
      EntryOf(kept, back).Bytes(),
      *OffsetInside(kept.NamedNow(), *kept.type, reference));
}

auto SampledHistories::EntryOf(const Kept& kept, std::int64_t back) const
    -> const value::AnyValue& {
  if (back < 1 || back > depth_) {
    throw InternalError(
        "SampledHistories::At: a read reaches a tick this history was not "
        "declared deep enough to keep");
  }
  const auto reached = static_cast<std::size_t>(back);
  const std::size_t offset =
      settled_in_ == CurrentRuntime().Now() ? reached : reached - 1;
  const std::size_t size = kept.entries.size();
  return kept.entries[(newest_ + size - offset) % size];
}

}  // namespace lyra::runtime
