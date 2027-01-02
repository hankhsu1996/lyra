#pragma once

#include <algorithm>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::lowering::hir_to_mir {

// A change of the part `part` of `cell`, or `edge` of its least significant bit
// (LRM 9.4.2), which the write making it tells by itself: nothing is evaluated
// to learn that it happened.
struct ToldChange {
  hir::PrefixCell cell;
  hir::PartPositions part;
  support::EventEdge edge;

  auto operator==(const ToldChange&) const -> bool = default;
};

// A wait for changes writes tell: which runtime entry builds it, and the
// changes any of which wakes what is stopped there.
struct ToldWait {
  support::BuiltinFn entry;
  std::vector<ToldChange> changes;

  // The order the changes are named in means nothing (LRM 9.4.2.1).
  auto operator==(const ToldWait& other) const -> bool {
    return entry == other.entry &&
           std::ranges::is_permutation(changes, other.changes);
  }
};

// The block holding a loop, where what each pass would otherwise build again is
// built once, ahead of the loop, and the waits built there. A process stops at
// one place at a time, and a stop measures from when it is reached (LRM 9.4.2),
// so the stops of one loop waiting for the same changes are stops at one wait,
// which a change visits once however many of them there are.
//
// The lowering of the loop owns it on its stack, and the stops lowered inside
// the loop run in the activation the block runs in.
class LoopPreheader {
 public:
  explicit LoopPreheader(mir::Block& block) : block_(&block) {
  }

  [[nodiscard]] auto Block() const -> mir::Block& {
    return *block_;
  }

  // The wait built here for `wanted`, none where there is none yet.
  [[nodiscard]] auto WaitBuiltFor(const ToldWait& wanted) const
      -> std::optional<HeldWait> {
    const auto at = std::ranges::find(waits_, wanted, &Built::waits_for);
    return at != waits_.end() ? std::optional(at->wait) : std::nullopt;
  }

  void AddWait(ToldWait waits_for, HeldWait wait) {
    waits_.push_back({.waits_for = std::move(waits_for), .wait = wait});
  }

 private:
  struct Built {
    ToldWait waits_for;
    HeldWait wait;
  };

  mir::Block* block_;
  std::vector<Built> waits_;
};

}  // namespace lyra::lowering::hir_to_mir
