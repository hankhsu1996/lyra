#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <new>
#include <type_traits>
#include <utility>

#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/running_state.hpp"

namespace lyra::runtime {

namespace detail {

// An effect the library itself defers, made a closure of the one signature a
// region runs its effects at, so a region holds it as it holds the program's.
template <typename Effect>
class LibraryEffect final : public ClosureBase<LibraryEffect<Effect>> {
 public:
  explicit LibraryEffect(Effect effect) : effect_(std::move(effect)) {
  }

  void operator()() {
    effect_();
  }

 private:
  Effect effect_;
};

// One effect's place in the order of the effects holding it, the turn it runs
// in among them, the procedure that made it, which a report the effect makes
// names, since no process is running then (LRM 20.10), and how many bytes the
// run's effect storage handed out for it at which alignment, so they go back as
// they came: an allocation by placement new is told the alignment every object
// of its size may need, not the one its type has, so the bytes, not the
// effect's type, say how they were handed out. The place lies right in front of
// the effect, in the same bytes, so keeping an effect once it exists asks for
// nothing that could fail and leave it unended, and the effect's address alone
// finds its place, as the place's alone finds the effect.
struct EffectPlace {
  EffectPlace* next;
  std::uint64_t turn;
  ProcedureRef made_by;
  std::uint32_t bytes;
  std::uint32_t alignment;
};
// Every pending effect holds one, so its size is fixed here, and growing it is
// a decision of its own.
static_assert(sizeof(EffectPlace) == 32);

}  // namespace detail

// An effect held by something the region runs rather than by the region
// itself: it ends the effect when it is itself ended, and gives the effect's
// bytes back to the run's effect storage, as a box ends its value and frees
// it.
class OwnedEffect {
 public:
  OwnedEffect(const OwnedEffect&) = delete;
  auto operator=(const OwnedEffect&) -> OwnedEffect& = delete;
  OwnedEffect(OwnedEffect&& other) noexcept
      : place_(std::exchange(other.place_, nullptr)), storage_(other.storage_) {
  }
  auto operator=(OwnedEffect&&) -> OwnedEffect& = delete;
  ~OwnedEffect();

  void Call() const;

 private:
  friend class DeferredEffects;
  OwnedEffect(detail::EffectPlace* place, EffectStorage& storage)
      : place_(place), storage_(&storage) {
  }

  detail::EffectPlace* place_;
  EffectStorage* storage_;
};

// The deferred effects one region of one time slot holds pending -- the
// nonblocking updates, the postponed reports, the actions an assertion
// matured. Each is made in bytes the run's effect storage hands out, which the
// effects only borrow, so a later slot's effects become the current slot's, and
// a region's become those of a pass of it, by joining two orders, with nothing
// moved.
//
// The effects run in the order the statements making them ran (LRM 4.6), which
// is the order of their turns, whenever each came to be kept here. An effect
// whose slot is known where its statement runs is kept there, in order as it
// comes; one whose slot an event names is kept once the event has happened, so
// it may come out of turn. The effects are then put in order as they are run,
// by a merge of the ascending runs they came in, so what that costs follows
// how many there are and how far from order they came, and nothing where each
// came in turn.
//
// Every effect made here is ended exactly once -- after it runs, or, never run,
// when the effects are cleared or these end -- and its bytes go back once it
// has ended.
class DeferredEffects {
 public:
  explicit DeferredEffects(EffectStorage& storage) : storage_(&storage) {
  }
  DeferredEffects(const DeferredEffects&) = delete;
  auto operator=(const DeferredEffects&) -> DeferredEffects& = delete;
  DeferredEffects(DeferredEffects&&) = delete;
  auto operator=(DeferredEffects&&) -> DeferredEffects& = delete;
  ~DeferredEffects();

  // Where to make one effect of `size` bytes at a multiple of `alignment`,
  // which the program builds there and then commits. An effect made there and
  // never committed or taken is never ended, and its bytes are never handed
  // out again; only a failed allocation can raise while one is built.
  [[nodiscard]] auto Allocate(std::size_t size, std::size_t alignment) -> void*;

  // Keeps the effect made at `made` -- an address `Allocate` handed out, now
  // holding a closure called at the effect signature -- behind every effect
  // kept before it. It allocates nothing, so an effect that exists is always
  // kept.
  void Commit(void* made);

  // The effect made at `made`, never to be committed: whoever holds what this
  // answers ends it and gives its bytes back.
  [[nodiscard]] auto Take(void* made) -> OwnedEffect;

  // Makes `effect`, an effect the library defers, here and keeps it.
  template <typename Effect>
  void Emplace(Effect&& effect) {
    Commit(Make(std::forward<Effect>(effect)));
  }
  // The same of an effect whose turn, `turn`, was taken before it was made
  // here: it runs in that turn, wherever that puts it among the effects kept.
  template <typename Effect>
  void EmplaceInTurn(std::uint64_t turn, Effect&& effect) {
    CommitInTurn(Make(std::forward<Effect>(effect)), turn);
  }

  [[nodiscard]] auto Empty() const noexcept -> bool {
    return first_ == nullptr;
  }

  // Takes on every effect `other` holds, leaving `other` holding none. Nothing
  // moves: each effect stays where it was made.
  void Append(DeferredEffects& other) noexcept {
    if (other.first_ == nullptr) {
      return;
    }
    if (last_ == nullptr) {
      first_ = other.first_;
    } else {
      in_turn_ = in_turn_ && last_->turn <= other.first_->turn;
      last_->next = other.first_;
    }
    in_turn_ = in_turn_ && other.in_turn_;
    last_ = other.last_;
    other.first_ = nullptr;
    other.last_ = nullptr;
    other.in_turn_ = true;
  }

  // Runs every effect in its turn, each through `run`, which is handed the
  // procedure that made it and the effect to call, and ends each and gives its
  // bytes back as it leaves it, whether or not `run` raised.
  template <typename Run>
  void Drain(const Run& run) {
    if (!in_turn_) [[unlikely]] {
      PutInTurn();
    }
    while (detail::EffectPlace* place = PopFront()) {
      const OwnedEffect held(place, *storage_);
      run(place->made_by, [&held] { held.Call(); });
    }
  }

 private:
  // `effect` made here, to be kept.
  template <typename Effect>
  [[nodiscard]] auto Make(Effect&& effect) -> void* {
    using Made = detail::LibraryEffect<std::decay_t<Effect>>;
    void* const made = Allocate(sizeof(Made), alignof(Made));
    std::construct_at(static_cast<Made*>(made), std::forward<Effect>(effect));
    return made;
  }

  // Keeps the effect made at `made`, which runs in the turn `turn`.
  void CommitInTurn(void* made, std::uint64_t turn);

  // Ends every effect held, none of them run, and gives their bytes back.
  void Clear() noexcept;

  auto PopFront() noexcept -> detail::EffectPlace*;

  // Puts the effects in the order of their turns, those of one turn staying in
  // the order they were kept.
  void PutInTurn() noexcept;

  EffectStorage* storage_;
  detail::EffectPlace* first_ = nullptr;
  detail::EffectPlace* last_ = nullptr;
  // Whether the effects stand in the order of their turns.
  bool in_turn_ = true;
};

}  // namespace lyra::runtime

// The allocation function a placement new-expression naming a region's
// deferred effects calls, so a closure the program keeps there is made in the
// run's effect storage ([expr.new]); the over-aligned form is the one a type
// whose alignment exceeds the default asks for, and the other meets the default
// alignment, which no other type's exceeds. No deallocation function
// matches them, so a construction that raises gives nothing back ([expr.new]),
// as the execution backend's lowering of the same expression does; only a
// failed allocation can raise there.
[[nodiscard]] auto operator new(
    std::size_t size, lyra::runtime::DeferredEffects* effects) -> void*;
[[nodiscard]] auto operator new(
    std::size_t size, std::align_val_t alignment,
    lyra::runtime::DeferredEffects* effects) -> void*;
