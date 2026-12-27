#pragma once

#include <cstddef>
#include <cstdint>
#include <iterator>
#include <memory>
#include <new>
#include <type_traits>
#include <utility>
#include <vector>

#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/support/callable_bounds.hpp"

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

// One effect's place in the order of the effects holding it, the procedure
// that made it, which a report the effect makes names, since no process is
// running then (LRM 20.10), and the size class and the alignment of the bytes
// the run's effect storage handed out for it, so they go back as they came: an
// allocation by placement new is told the alignment every object of its size
// may need, not the one its type has, so the place, not the effect's type, says
// how they were handed out. The place lies right in front of the effect, in the
// same bytes, so the effect's address alone finds its place, as the place's
// alone finds the effect.
struct EffectPlace {
  EffectPlace* next;
  ProcedureRef made_by;
  EffectStorage::SizeClass size_class;
  std::uint32_t alignment;
};
// Every pending effect holds one, so its size is fixed here, and growing it is
// a decision of its own.
static_assert(sizeof(EffectPlace) == 24);

// The storage right behind `place`, which is what the place's allocation handed
// out for an effect to be made in.
inline auto MadeBehind(EffectPlace* place) -> void* {
  return std::next(place);
}

// The effect made behind `place`. Every effect is a closure, which opens with
// the part this library keeps.
inline auto EffectAt(EffectPlace* place) -> ClosureValue* {
  return static_cast<ClosureValue*>(MadeBehind(place));
}

// How many bytes lie in front of an effect's place, so that the effect right
// behind it starts at a multiple of `alignment`: the place's size negated,
// modulo the alignment. An alignment is a power of two ([basic.align]) and a
// negated size is the complement of one less, so that is one mask, which
// giving back the bytes of each effect run asks for.
constexpr auto PaddingBeforePlace(std::size_t alignment) -> std::size_t {
  return (alignment - 1) & ~(sizeof(EffectPlace) - 1);
}

// How far past the start of its bytes an effect handed out at `alignment`
// begins: the first multiple of that alignment past a whole place, which lies
// right in front of it.
constexpr auto EffectOffset(std::size_t alignment) -> std::size_t {
  return PaddingBeforePlace(alignment) + sizeof(EffectPlace);
}

// Where the bytes holding `place` and its effect begin.
inline auto StartOf(EffectPlace* place) -> void* {
  return std::prev(
      static_cast<std::byte*>(MadeBehind(place)),
      static_cast<std::ptrdiff_t>(EffectOffset(place->alignment)));
}

// Effects of one turn, in the order they were kept: from `first` through
// `last`, or none where `first` is null.
struct EffectRun {
  std::uint64_t turn = 0;
  EffectPlace* first = nullptr;
  EffectPlace* last = nullptr;

  // Puts the effects of `after` behind these, where both hold some.
  void Append(const EffectRun& after) noexcept {
    last->next = after.first;
    last = after.last;
  }
};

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
  ~OwnedEffect() {
    if (place_ == nullptr) {
      return;
    }
    void* const start = detail::StartOf(place_);
    const EffectStorage::SizeClass size_class = place_->size_class;
    const std::size_t alignment = place_->alignment;
    detail::EffectAt(place_)->End();
    storage_->Release(start, size_class, alignment);
  }

  void Call() const {
    ClosureValue* const effect = detail::EffectAt(place_);
    detail::VTableAt<support::EffectSignature>(*effect).call(effect);
  }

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
// it may come out of turn. So the turn is kept once for each run of effects
// that came one after another in it, and the runs are put in order as the
// effects are run: an effect holds nothing for its turn, and what the order
// costs follows how many effects came due on events.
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
  // holding a closure called at the effect signature -- in the turn of an
  // effect that joins its region as it is made. Only a failed allocation can
  // raise.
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
    Keep(Make(std::forward<Effect>(effect)), turn);
  }

  [[nodiscard]] auto Empty() const noexcept -> bool {
    return latest_.first == nullptr;
  }

  // Takes on every effect `other` holds, leaving `other` holding none. Nothing
  // moves: each effect stays where it was made.
  void Append(DeferredEffects& other) noexcept {
    if (other.Empty()) {
      return;
    }
    if (!other.earlier_.empty()) [[unlikely]] {
      AppendEarlier(other);
    }
    AppendRun(other.latest_);
    other.latest_.first = nullptr;
  }

  // The same by an effect these are running: those taken on run right behind
  // it, in their turns among themselves and ahead of every effect still to run
  // here, since they stand in the place of the one that takes them on.
  void RunNext(DeferredEffects& other);

  // Runs every effect in its turn, each through `run`, which is handed the
  // procedure that made it and the effect to call, and ends each and gives its
  // bytes back as it leaves it, whether or not `run` raised.
  template <typename Run>
  void Drain(const Run& run) {
    if (!earlier_.empty()) [[unlikely]] {
      JoinRunsInTurn();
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
  void Keep(void* made, std::uint64_t turn);

  // Keeps the effects of `run`, which holds some, behind those of its turn kept
  // last, or as a run of their own where the ones kept last have another turn.
  void AppendRun(const detail::EffectRun& run) {
    if (!Empty()) {
      if (latest_.turn == run.turn) [[likely]] {
        latest_.Append(run);
        return;
      }
      KeepLatestRun();
    }
    latest_ = run;
  }
  // Puts the latest run among the earlier ones, for another to take its place.
  // Handed nothing, so what an effect joining the latest run is kept by stays
  // in registers.
  void KeepLatestRun();
  // Keeps every run of `other` but its latest, leaving it only that one.
  void AppendEarlier(DeferredEffects& other);

  // Ends every effect held, none of them run, and gives their bytes back.
  void Clear() noexcept;

  // The first effect of the latest run, taken off it, or none where none is
  // held at all.
  auto PopFront() noexcept -> detail::EffectPlace* {
    detail::EffectPlace* const place = latest_.first;
    if (place == nullptr) {
      return nullptr;
    }
    latest_.first = place->next;
    if (latest_.first == nullptr && !earlier_.empty()) [[unlikely]] {
      latest_ = earlier_.back();
      earlier_.pop_back();
    }
    return place;
  }

  // Makes one run of them all, in the order of their turns, the effects of one
  // turn staying in the order they were kept.
  void JoinRunsInTurn();

  EffectStorage* storage_;
  // The run effects were last kept in, which holds some wherever any does.
  detail::EffectRun latest_;
  // The runs kept before it, in the order they were ended.
  std::vector<detail::EffectRun> earlier_;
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
