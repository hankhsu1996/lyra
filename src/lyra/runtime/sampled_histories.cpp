#include "lyra/runtime/sampled_histories.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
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

void SampledHistories::Install(std::int64_t entries) {
  if (entries < 1) {
    throw InternalError(
        "SampledHistories::Install: a history reaching no prior tick answers "
        "nothing, and a tick count is one or greater (LRM 16.9.3)");
  }
  entries_ = entries;
}

void SampledHistories::InstallThrough(
    std::int64_t entries, const SampledHistories& inner,
    std::int64_t inner_back) {
  inner_ = &inner;
  inner_back_ = inner_back;
  Install(entries);
}

void SampledHistories::Keep(
    const ErasedReference& whole, const value::ValueType& type) {
  if (entries_ < 1) {
    throw InternalError(
        "SampledHistories::Keep: a variable was kept before the history "
        "keeping it was installed -- please report this as a bug");
  }
  ArmSamplingThrough(whole);
  Kept kept{
      .whole = whole, .type = &type, .entries = {}, .newest = 0, .taken = {}};
  const void* default_sampled_value = Settled(kept);
  kept.taken = value::AnyValue::CopyOf(type, default_sampled_value);
  kept.entries.reserve(static_cast<std::size_t>(entries_));
  for (std::int64_t i = 0; i < entries_; ++i) {
    kept.entries.push_back(
        value::AnyValue::CopyOf(type, default_sampled_value));
  }
  kept_.push_back(std::move(kept));
}

void SampledHistories::Take() {
  for (Kept& kept : kept_) {
    kept.type->Assign(kept.taken.Bytes(), Settled(kept));
  }
}

auto SampledHistories::Settled(const Kept& kept) const -> const void* {
  if (inner_ != nullptr) {
    return EntryOf(inner_->KeptHolding(kept.NamedNow()), inner_back_).Bytes();
  }
  return kept.NamedNow().Preponed([&](EffectStorage& into, void* live) {
    return NewOriginal<LaidOutOriginal>(into, *kept.type, live);
  });
}

void SampledHistories::Commit() {
  for (Kept& kept : kept_) {
    kept.newest = (kept.newest + 1) % kept.entries.size();
    kept.type->Assign(kept.entries[kept.newest].Bytes(), kept.taken.Bytes());
  }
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
  const Kept& kept = KeptHolding(reference);
  return value::Offset(
      EntryOf(kept, back).Bytes(),
      *OffsetInside(kept.NamedNow(), *kept.type, reference));
}

auto SampledHistories::EntryOf(const Kept& kept, std::int64_t back)
    -> const value::AnyValue& {
  const std::size_t size = kept.entries.size();
  if (back < 1 || std::cmp_greater(back, size)) {
    throw InternalError(
        "SampledHistories::At: a read reaches a tick this history was not "
        "declared deep enough to keep");
  }
  return kept.entries
      [(kept.newest + size - static_cast<std::size_t>(back - 1)) % size];
}

}  // namespace lyra::runtime
