#pragma once

#include <cstdint>
#include <map>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/id.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::lowering::mir_to_lir {

// What leaving a scope owes, run on every way out of it -- falling off its end,
// a break or continue, a return, being ended at a suspension, and unwinding --
// as clang's cleanup stack and rustc's scheduled drops are run.
//
// The code a body paired with a cleanup states, with the block whose child
// scopes hold it.
struct RunFinally {
  const mir::Block* owner = nullptr;
  mir::BlockId cleanup{};
};
// The end of an owned value the scope made, owed where ending it does
// something. The bytes it lies in are ended apart from it.
struct EndValue {
  lir::LocalId value;
};
// The end of the owned value lying in `place`: what a frame slot holds, or a
// part of a value still being built from parts, owed until the whole is
// complete and then the whole's, as clang pushes a destroy for each member an
// aggregate initializer has built and deactivates them once it is done.
struct EndValueAt {
  lir::Place place;
};
// The bytes the frame keeps for `of`, a slot or a value made where nothing said
// it lies, going out of use. Owed from where they come into use and so standing
// below the end of any value they come to hold, as rustc schedules a local's
// storage and its value as two drops: a value handed on leaves them owed still,
// and a call unwound out of made no value and owes them alone, as clang ends a
// call temporary's lifetime.
struct StorageDead {
  lir::LocalId of;
};
// The end of the storage begun at `place`: a local declared of a type that is
// storage rather than a value, which ends with the scope declaring it.
struct EndStorage {
  lir::Place place;
};
// Storage of dynamic duration holding nothing whole, which is given back and
// ends nothing: what a new-expression allocated, while what it is to hold is
// still being initialized there, as clang's new-expression calls
// `operator delete` when a constructor throws; or that of a box whose value was
// moved out, as rustc's drop of a `Box` whose contents moved only deallocates.
struct ReleaseStorage {
  lir::Operand storage;
};
using Cleanup = std::variant<
    RunFinally, EndValue, EndValueAt, StorageDead, EndStorage, ReleaseStorage>;

using CleanupId = base::Id<struct CleanupIdTag>;

using CleanupNodeId = base::Id<struct CleanupNodeIdTag>;

// The cleanups a body owes, and what every way out of it runs: a node is one
// cleanup and the node it continues to, ending at a root, where the way out
// goes once nothing is left to run. A node is made once for its cleanup and its
// continuation, however many ways out reach it, as rustc's drop tree is, and it
// never changes, so a way out recorded before a value's end was handed on keeps
// running it and one recorded after does not.
//
// A way out is ordinary, or is unwinding; an unwinding one ends where a region
// of the body takes what is unwinding, or resumes unwinding out of the body.
// The root of the last is the one node with no block of its own: the body has
// one block that resumes unwinding, made only once a way out reaches it, as
// clang makes a function's one `eh.resume` and rustc ends its unwind drop tree
// at one resume block.
class CleanupTree {
 public:
  CleanupTree();

  auto Add(Cleanup cleanup) -> CleanupId;
  [[nodiscard]] auto Get(CleanupId id) const -> const Cleanup&;

  // The root an ordinary way out going to `destination` ends at.
  auto Root(lir::BlockId destination) -> CleanupNodeId;
  // The root unwinding ends at where a region takes it at `taking_point`.
  auto TakingRoot(lir::BlockId taking_point) -> CleanupNodeId;
  // The root unwinding ends at by resuming out of the body.
  [[nodiscard]] static auto UnwindResumeRoot() -> CleanupNodeId;
  // The node running `cleanup` and then `next`, where one was made.
  [[nodiscard]] auto Find(CleanupId cleanup, CleanupNodeId next) const
      -> std::optional<CleanupNodeId>;
  // Records the node running `cleanup` and then `next`, entered at `entry`.
  auto Insert(CleanupId cleanup, CleanupNodeId next, lir::BlockId entry)
      -> CleanupNodeId;

  // The block a way out reaching `node` enters, absent for the unwind resume
  // root.
  [[nodiscard]] auto EntryOf(CleanupNodeId node) const
      -> std::optional<lir::BlockId>;
  // Whether the way out through `node` is unwinding.
  [[nodiscard]] auto Unwinding(CleanupNodeId node) const -> bool;
  // Whether the way out through `node` resumes unwinding out of the body.
  [[nodiscard]] auto ResumesUnwinding(CleanupNodeId node) const -> bool;

 private:
  enum class WayOut : std::uint8_t { kOrdinary, kTaken, kResumed };
  struct Node {
    std::optional<lir::BlockId> entry;
    WayOut way_out = WayOut::kOrdinary;
  };

  std::vector<Cleanup> cleanups_;
  std::vector<Node> nodes_;
  std::map<lir::BlockId, CleanupNodeId> roots_;
  std::map<std::pair<CleanupId, CleanupNodeId>, CleanupNodeId> made_;

  auto RootAt(lir::BlockId destination, WayOut way_out) -> CleanupNodeId;
};

}  // namespace lyra::lowering::mir_to_lir
