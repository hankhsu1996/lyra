#include "lyra/runtime/deferred_effects.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <memory>
#include <new>
#include <span>
#include <type_traits>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"

namespace lyra::runtime {

// A copy of what made an effect is given back with the effect's bytes and
// never ended, which only a type with nothing to end allows.
static_assert(std::is_trivially_destructible_v<ProcedureContext>);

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

// The first multiple of `alignment` at or past `offset`.
auto AlignedUp(std::size_t offset, std::size_t alignment) -> std::size_t {
  return (offset + alignment - 1) / alignment * alignment;
}

// How far past the start of its bytes an effect handed out at `alignment`
// begins: the first multiple of that alignment past a whole place, which lies
// right in front of it.
auto EffectOffset(std::size_t alignment) -> std::size_t {
  return AlignedUp(sizeof(detail::EffectPlace), alignment);
}

// Where the bytes holding `place` and its effect begin.
auto StartOf(detail::EffectPlace* place) -> void* {
  return std::prev(
      static_cast<std::byte*>(MadeBehind(place)),
      static_cast<std::ptrdiff_t>(EffectOffset(place->alignment)));
}

}  // namespace

auto detail::ProcedureOf(const EffectMaker& maker) noexcept
    -> ProcedureContext {
  return std::visit(
      Overloaded{
          [](const Reaction* reaction) { return reaction->AsProcedure(); },
          [](const ProcedureContext* copy) { return *copy; }},
      maker.Get());
}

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
  detail::DefinitionAt<support::EffectSignature>(*effect).call(effect);
}

DeferredEffects::~DeferredEffects() {
  Clear();
}

auto DeferredEffects::Allocate(std::size_t size, std::size_t alignment)
    -> void* {
  // The place lies right in front of the effect, so the effect starts at the
  // first multiple of its alignment, and of the place's, past a whole place;
  // a copy of what made it, where it holds one, follows the effect.
  const std::size_t aligned = std::max(alignment, alignof(detail::EffectPlace));
  const std::size_t offset = EffectOffset(aligned);
  const auto hold = [&](std::size_t bytes) -> std::span<std::byte> {
    return {static_cast<std::byte*>(storage_->Allocate(bytes, aligned)), bytes};
  };
  const auto place = [&](std::span<std::byte> held,
                         detail::EffectMaker made_by) -> void* {
    void* const made = held.subspan(offset).data();
    std::construct_at(
        PlaceOf(made), detail::EffectPlace{
                           .next = nullptr,
                           .made_by = made_by,
                           .bytes = static_cast<std::uint32_t>(held.size()),
                           .alignment = static_cast<std::uint32_t>(aligned)});
    return made;
  };
  return std::visit(
      Overloaded{
          [&](const Reaction* reaction) {
            return place(hold(offset + size), detail::EffectMaker(*reaction));
          },
          [&](const ProcedureContext& procedure) {
            const std::size_t copy_at =
                AlignedUp(offset + size, alignof(ProcedureContext));
            const std::span<std::byte> held =
                hold(copy_at + sizeof(ProcedureContext));
            void* const copy_in = held.subspan(copy_at).data();
            const ProcedureContext& copy = *std::construct_at(
                static_cast<ProcedureContext*>(copy_in), procedure);
            return place(held, detail::EffectMaker(copy));
          }},
      WhatMakesEffects());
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
