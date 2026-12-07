#pragma once

#include <cstdint>
#include <string_view>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/support/machine_signature.hpp"

namespace lyra::support {

// What a closure's body does to the closure it is entered on, as rustc's
// closure kinds say (`rustc_type_ir::ClosureKind`): it only reads its
// captures (`Fn`), it also writes them, keeping state from one call to the
// next (`FnMut`), or it takes the closure over and ends it when it ends
// (`FnOnce`). The same three name what whoever holds a closure asks of it: a
// holder calling it many times through a shared view asks `Fn`, one calling it
// many times as its only holder asks `FnMut`, and one calling it once asks
// `FnOnce`.
enum class ClosureKind : std::uint8_t { kFn, kFnMut, kFnOnce };

// Whether a closure of kind `kind` also serves where `other` is asked for, as
// rustc's `ClosureKind::extends` says: every `Fn` closure is also `FnMut`, and
// every `FnMut` closure also `FnOnce`.
[[nodiscard]] constexpr auto Extends(ClosureKind kind, ClosureKind other)
    -> bool {
  const auto rank = [](ClosureKind of) -> int {
    switch (of) {
      case ClosureKind::kFn:
        return 0;
      case ClosureKind::kFnMut:
        return 1;
      case ClosureKind::kFnOnce:
        return 2;
    }
    throw InternalError("support::Extends: unknown ClosureKind");
  };
  return rank(kind) <= rank(other);
}

// The name rustc gives the trait `kind` is.
[[nodiscard]] constexpr auto ClosureKindName(ClosureKind kind)
    -> std::string_view {
  switch (kind) {
    case ClosureKind::kFn:
      return "Fn";
    case ClosureKind::kFnMut:
      return "FnMut";
    case ClosureKind::kFnOnce:
      return "FnOnce";
  }
  throw InternalError("support::ClosureKindName: unknown ClosureKind");
}

// The C++ function types the runtime library calls a closure at, one for each
// use its entries make of one: an effect is handed nothing and answers
// nothing, a condition answers whether it holds (LRM 12.4), a watch is told
// whether it is arming and answers whether what it watches moved (LRM 9.4.2),
// and the closure of an attempt of a concurrent assertion is told what it is
// called for and the attempt it acts on, and answers with what the event asks
// (`support::AttemptEvent`). An entry's bounds and the library's parameter
// holding the closure both name the signature here, so the two cannot disagree;
// the closure's holder alone types the address it is handed as the attempt that
// address is.
using EffectSignature = void();
using ConditionSignature = bool();
using WatchSignature = bool(bool);
using AttemptClosureSignature = std::uint64_t(std::uint64_t, void*);

// What a closure, or a started body, an entry of the runtime library is handed
// must outlive, as a Rust bound `F: 'a` names the lifetime `'a` everything `F`
// refers to outlives (rustc's `GenericBound::Outlives`). It is how long the
// entry keeps it, so it decides what the closure may refer to.
enum class Outlives : std::uint8_t {
  // The call: the entry runs it, if at all, before returning, as a Rust
  // callee writing no lifetime bound only borrows its argument for the call.
  kTheCall,
  // What the entry answers -- a wait the caller stops at, a reference the
  // caller hands on -- which keeps it and is ended before it, as a Rust callee
  // ties `F: 'a` to an answer of lifetime `'a`, and a C++ parameter marked
  // `[[clang::lifetimebound]]` is what the call's answer refers to. So the
  // answer depends on what the closure depends on.
  kTheAnswer,
  // The object the entry is entered on, which keeps it until that object
  // ends, as a C++ parameter marked `[[clang::lifetime_capture_by(this)]]` is
  // stored in the object the call is made on. So nothing the closure depends
  // on may end before that object.
  kTheReceiver,
  // The whole run: the entry may run it after the frame that handed it over
  // has ended, as Rust's `thread::spawn` asks `F: 'static`.
  kStatic,
};

// A body an entry starts rather than calls -- a fork's branch, a process --
// which runs from where it is started and so has no signature to be called
// at, and which the entry takes over, so it asks nothing of how the body
// treats its closure.
struct StartedBody {};

// A closure an entry calls at `signature`, asking of its body what `asks`
// says, as a Rust callee's `F: FnMut(bool) -> bool` names both at once.
struct CalledClosure {
  ClosureKind asks;
  MachineSignature signature;
};

// The trait half of an entry's bound on what it is handed: a body it starts,
// or a closure it calls at a signature.
using CallableTrait = std::variant<StartedBody, CalledClosure>;

// What an entry of the runtime library asks of one closure, or started body,
// it is handed: the bounds a Rust callee states on a callable parameter, a
// trait and a lifetime, as `F: FnMut(bool) -> bool + 'static` asks a closure
// it may call many times at that signature and keep for the whole run.
struct CallableBounds {
  CallableTrait trait;
  Outlives outlives;
};

}  // namespace lyra::support
