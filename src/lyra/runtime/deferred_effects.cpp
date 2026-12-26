#include "lyra/runtime/deferred_effects.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <memory>
#include <new>
#include <ranges>

#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/runtime_effects.hpp"

namespace lyra::runtime {

namespace {

// The place in front of the effect made at `made`.
auto PlaceOf(void* made) -> detail::EffectPlace* {
  return std::prev(static_cast<detail::EffectPlace*>(made));
}

// The storage right behind `place`, which is what the place's allocation handed
// out for an effect to be made in.
auto MadeBehind(detail::EffectPlace* place) -> void* {
  return std::next(place);
}

// The effect made behind `place`. Every effect is a closure, which opens with
// the part this library keeps.
auto EffectAt(detail::EffectPlace* place) -> ClosureValue* {
  return static_cast<ClosureValue*>(MadeBehind(place));
}

// How many bytes lie in front of an effect's place, so that the effect right
// behind it starts at a multiple of `alignment`: the place's size negated,
// modulo the alignment. An alignment is a power of two ([basic.align]) and a
// negated size is the complement of one less, so that is one mask, which
// giving back the bytes of each effect run asks for.
auto PaddingBeforePlace(std::size_t alignment) -> std::size_t {
  return (alignment - 1) & ~(sizeof(detail::EffectPlace) - 1);
}

// How far past the start of its bytes an effect handed out at `alignment`
// begins: the first multiple of that alignment past a whole place, which lies
// right in front of it.
auto EffectOffset(std::size_t alignment) -> std::size_t {
  return PaddingBeforePlace(alignment) + sizeof(detail::EffectPlace);
}

// Where the bytes holding `place` and its effect begin.
auto StartOf(detail::EffectPlace* place) -> void* {
  return std::prev(
      static_cast<std::byte*>(MadeBehind(place)),
      static_cast<std::ptrdiff_t>(EffectOffset(place->alignment)));
}

}  // namespace

OwnedEffect::~OwnedEffect() {
  if (place_ == nullptr) {
    return;
  }
  void* const start = StartOf(place_);
  const std::size_t bytes = place_->bytes;
  const std::size_t alignment = place_->alignment;
  EffectAt(place_)->End();
  storage_->Release(start, bytes, alignment);
}

void OwnedEffect::Call() const {
  ClosureValue* const effect = EffectAt(place_);
  detail::VTableAt<support::EffectSignature>(*effect).call(effect);
}

DeferredEffects::~DeferredEffects() {
  Clear();
}

auto DeferredEffects::Allocate(std::size_t size, std::size_t alignment)
    -> void* {
  // The effect starts at a multiple of the place's alignment as well as its
  // own, since the place lies right in front of it.
  const std::size_t aligned = std::max(alignment, alignof(detail::EffectPlace));
  const std::size_t offset = EffectOffset(aligned);
  const std::size_t bytes = offset + size;
  void* const made = std::next(
      static_cast<std::byte*>(storage_->Allocate(bytes, aligned)),
      static_cast<std::ptrdiff_t>(offset));
  std::construct_at(
      PlaceOf(made), detail::EffectPlace{
                         .next = nullptr,
                         .made_by = ProcedureMakingEffects(),
                         .bytes = static_cast<std::uint32_t>(bytes),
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

auto DeferredEffects::PopFront() noexcept -> detail::EffectPlace* {
  detail::EffectPlace* place = latest_.first;
  if (place == nullptr) {
    return nullptr;
  }
  latest_.first = place->next;
  if (latest_.first == nullptr && !earlier_.empty()) {
    latest_ = earlier_.back();
    earlier_.pop_back();
  }
  return place;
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
