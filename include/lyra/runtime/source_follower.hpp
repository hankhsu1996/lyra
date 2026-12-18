#pragma once

#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/time_slot.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// What keeps something of its own following a place it does not show: storage
// standing for the place while a procedural continuous assignment covers part
// of it (LRM 10.6.2), or the driver of a variable or a net that does not show
// the object its one continuous assignment carries (LRM 10.3.2, 23.3.3). It is
// told of every change the place sees for as long as it lives, and ending it
// ends what it watches.
//
// What it does with a change is one of two things. Storage standing for a
// covered place follows it at the occurrence: `changed` runs once the change
// has been told to every wait it reaches and before anything the change woke
// runs, so that a wait reads the change as it happened and everything run
// after it reads what follows from it. A driver is an update of its own: the
// change queues it in the active region set, once however many changes come
// before it runs, so its target takes what the place holds once its writers
// have stopped, as an assignment evaluated then would give (LRM 4.9.1, 10.3.2).
// Being reached is then all a change decides for it, as for a reaction a
// change wakes into a queue, and the place wakes it as it wakes those.
// Either way it wakes nothing itself; what it writes wakes whoever reads that.
class SourceFollower {
 public:
  // What a change of the place does: a call run at the occurrence, or an
  // execution queued to run later.
  using Response = std::variant<OwnedCall, Schedulable*>;

  // Watches the place `source` names through `source` itself, so that a force
  // on what is bound above a member it names, which renames that member,
  // moves the watch too. What `response` does writes `gives`, the whole of it.
  SourceFollower(
      const ErasedReference& source, Response response, WrittenStorage gives);
  SourceFollower(const SourceFollower&) = delete;
  auto operator=(const SourceFollower&) -> SourceFollower& = delete;
  // Non-movable: the place it is enrolled on points at its membership.
  SourceFollower(SourceFollower&&) = delete;
  auto operator=(SourceFollower&&) -> SourceFollower& = delete;
  ~SourceFollower();

  // A change of the place has been told to it.
  void Reached(RuntimeEffects& effects);

  // Writes what follows from the change of the place it was told of, where it
  // follows at the occurrence.
  void Follow();

  // The execution a change queues, none where it follows at the occurrence.
  [[nodiscard]] auto Queued() const noexcept -> Schedulable* {
    return std::visit(
        Overloaded{
            [](const OwnedCall&) -> Schedulable* { return nullptr; },
            [](Schedulable* queued) { return queued; }},
        response_);
  }

  // Whether a change queues an execution, rather than running a call at the
  // occurrence.
  [[nodiscard]] auto WokenIntoAQueue() const noexcept -> bool {
    return Queued() != nullptr;
  }

  // Reached alone, where a change queues an execution: placed through `woken`
  // where nothing placed it since it last ran. Answers whether it was.
  auto ReachedAlone(IntrusiveList<Schedulable>::BackInserter& woken) const
      -> bool {
    Schedulable& update = *Queued();
    if (update.Linked()) {
      return false;
    }
    woken.Push(update);
    return true;
  }

  // The same, placed into `woken_into`.
  auto WakeIfBlocked(RegionQueue& woken_into) const -> bool {
    Schedulable& update = *Queued();
    if (update.Linked()) {
      return false;
    }
    woken_into.Place(update);
    return true;
  }

  // The storage each change it is told of writes, as the design names it.
  [[nodiscard]] auto Gives() const -> WrittenStorage {
    return gives_;
  }

 private:
  Response response_;
  WrittenStorage gives_;
  WaitMembership membership_;
};

inline auto QueuedByReaching::Regions() const -> RegionSet {
  return std::visit(
      Overloaded{
          [](const Reaction* reaction) { return reaction->Regions(); },
          [](const SourceFollower* follower) {
            return follower->Queued()->Context().regions;
          }},
      queued_);
}

inline auto QueuedByReaching::Context() const -> ExecutionContext {
  return std::visit(
      Overloaded{
          [](const Reaction* reaction) { return reaction->Context(); },
          [](const SourceFollower* follower) {
            return follower->Queued()->Context();
          }},
      queued_);
}

inline auto QueuedByReaching::ReachedAlone(
    IntrusiveList<Schedulable>::BackInserter& woken) -> bool {
  return std::visit(
      Overloaded{
          [&](Reaction* reaction) { return reaction->ReachedAlone(woken); },
          [&](SourceFollower* follower) {
            return follower->ReachedAlone(woken);
          }},
      queued_);
}

inline auto QueuedByReaching::WakeIfBlocked(RegionQueue& woken_into) -> bool {
  return std::visit(
      Overloaded{
          [&](Reaction* reaction) {
            return reaction->WakeIfBlocked(woken_into);
          },
          [&](SourceFollower* follower) {
            return follower->WakeIfBlocked(woken_into);
          }},
      queued_);
}

}  // namespace lyra::runtime
