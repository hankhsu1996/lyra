#include "lyra/runtime/deferred_effects.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <limits>
#include <memory>
#include <new>
#include <utility>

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
                         .turn = storage_->Turn(),
                         .made_by = ProcedureMakingEffects(),
                         .bytes = static_cast<std::uint32_t>(bytes),
                         .alignment = static_cast<std::uint32_t>(aligned)});
  return made;
}

void DeferredEffects::Commit(void* made) {
  detail::EffectPlace* place = PlaceOf(made);
  if (last_ == nullptr) {
    first_ = place;
  } else {
    last_->next = place;
  }
  last_ = place;
}

void DeferredEffects::CommitInTurn(void* made, std::uint64_t turn) {
  PlaceOf(made)->turn = turn;
  in_turn_ = in_turn_ && (last_ == nullptr || last_->turn <= turn);
  Commit(made);
}

namespace {

// The effects from `earlier` and from `later`, each in the order of their
// turns, as one such order; of two of one turn, `earlier`'s comes first.
auto MergedByTurn(
    detail::EffectPlace* earlier, detail::EffectPlace* later) noexcept
    -> detail::EffectPlace* {
  detail::EffectPlace* first = nullptr;
  detail::EffectPlace** end = &first;
  while (earlier != nullptr && later != nullptr) {
    detail::EffectPlace*& next = earlier->turn <= later->turn ? earlier : later;
    *end = next;
    end = &next->next;
    next = next->next;
  }
  *end = earlier != nullptr ? earlier : later;
  return first;
}

// The effects from `first` on that already stand in the order of their turns,
// cut off from the rest, which `first` is left at.
auto TakeAscending(detail::EffectPlace*& first) noexcept
    -> detail::EffectPlace* {
  detail::EffectPlace* const run = first;
  detail::EffectPlace* last = run;
  while (last->next != nullptr && last->turn <= last->next->turn) {
    last = last->next;
  }
  first = std::exchange(last->next, nullptr);
  return run;
}

}  // namespace

// A natural merge sort from the bottom up. `merged` holds, at each position,
// none or what two to that power of the ascending runs merged into, earlier
// ones at higher positions, so each run joins as a carry does in a binary
// count and every effect is merged once for each position it climbs. An
// effect takes more than one byte, so the positions a run's address space
// could fill are fewer than an address has bits.
void DeferredEffects::PutInTurn() noexcept {
  std::array<detail::EffectPlace*, std::numeric_limits<std::uintptr_t>::digits>
      merged{};
  while (first_ != nullptr) {
    detail::EffectPlace* run = TakeAscending(first_);
    for (detail::EffectPlace*& held : merged) {
      if (held == nullptr) {
        held = run;
        break;
      }
      run = MergedByTurn(std::exchange(held, nullptr), run);
    }
  }
  for (detail::EffectPlace* const held : merged) {
    first_ = MergedByTurn(held, first_);
  }
  while (last_->next != nullptr) {
    last_ = last_->next;
  }
  in_turn_ = true;
}

auto DeferredEffects::Take(void* made) -> OwnedEffect {
  return {PlaceOf(made), *storage_};
}

auto DeferredEffects::PopFront() noexcept -> detail::EffectPlace* {
  detail::EffectPlace* place = first_;
  if (place == nullptr) {
    return nullptr;
  }
  first_ = place->next;
  if (first_ == nullptr) {
    last_ = nullptr;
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
