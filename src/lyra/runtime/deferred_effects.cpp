#include "lyra/runtime/deferred_effects.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <memory>
#include <new>
#include <ranges>

#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/runtime_effects.hpp"

namespace lyra::runtime {

namespace {

// The place in front of the effect made at `made`.
auto PlaceOf(void* made) -> detail::EffectPlace* {
  return std::prev(static_cast<detail::EffectPlace*>(made));
}

}  // namespace

DeferredEffects::~DeferredEffects() {
  Clear();
}

auto DeferredEffects::Allocate(std::size_t size, std::size_t alignment)
    -> void* {
  // The effect starts at a multiple of the place's alignment as well as its
  // own, since the place lies right in front of it.
  const std::size_t aligned = std::max(alignment, alignof(detail::EffectPlace));
  const std::size_t offset = detail::EffectOffset(aligned);
  const EffectStorage::Allocation allocation =
      storage_->Allocate(offset + size, aligned);
  void* const made = std::next(
      static_cast<std::byte*>(allocation.start),
      static_cast<std::ptrdiff_t>(offset));
  std::construct_at(
      PlaceOf(made), detail::EffectPlace{
                         .next = nullptr,
                         .made_by = ProcedureMakingEffects(),
                         .size_class = allocation.size_class,
                         .alignment = static_cast<std::uint32_t>(aligned)});
  return made;
}

void DeferredEffects::Commit(void* made) {
  Keep(made, storage_->Turn());
}

void DeferredEffects::Keep(void* made, std::uint64_t turn) {
  detail::EffectPlace* const place = PlaceOf(made);
  AppendRun({.turn = turn, .first = place, .last = place});
}

void DeferredEffects::KeepLatestRun() {
  earlier_.push_back(latest_);
}

void DeferredEffects::AppendEarlier(DeferredEffects& other) {
  for (const detail::EffectRun& run : other.earlier_) {
    AppendRun(run);
  }
  other.earlier_.clear();
}

// What is still to run here is one run by now, joined as the running began.
void DeferredEffects::RunNext(DeferredEffects& other) {
  if (other.Empty()) {
    return;
  }
  if (!other.earlier_.empty()) {
    other.JoinRunsInTurn();
  }
  detail::EffectRun next = other.latest_;
  other.latest_.first = nullptr;
  if (!Empty()) {
    next.Append(latest_);
    next.turn = latest_.turn;
  }
  latest_ = next;
}

void DeferredEffects::JoinRunsInTurn() {
  KeepLatestRun();
  std::ranges::stable_sort(earlier_, {}, &detail::EffectRun::turn);
  latest_ = earlier_.front();
  for (const detail::EffectRun& run : earlier_ | std::views::drop(1)) {
    latest_.Append(run);
  }
  latest_.turn = earlier_.back().turn;
  earlier_.clear();
}

auto DeferredEffects::Take(void* made) -> OwnedEffect {
  return {PlaceOf(made), *storage_};
}

void DeferredEffects::Clear() noexcept {
  while (detail::EffectPlace* place = PopFront()) {
    const OwnedEffect held(place, *storage_);
  }
}

}  // namespace lyra::runtime

auto operator new(std::size_t size, lyra::runtime::DeferredEffects* effects)
    -> void* {
  return effects->Allocate(size, __STDCPP_DEFAULT_NEW_ALIGNMENT__);
}

auto operator new(
    std::size_t size, std::align_val_t alignment,
    lyra::runtime::DeferredEffects* effects) -> void* {
  return effects->Allocate(size, static_cast<std::size_t>(alignment));
}
