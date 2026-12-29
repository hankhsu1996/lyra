#include "lyra/runtime/bound_members.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/carried_drives.hpp"
#include "lyra/runtime/clocked_processes.hpp"
#include "lyra/runtime/fanout.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/takeover.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/takeover_level.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/string.hpp"
#include "lyra/value/unmanaged_ref.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

// A member as the drives the run carries reach it. A second driver of a
// variable is refused (LRM 10.3.2), so the one that gives it alone writes it.
class BoundMembers::ConnectedPart final : public ConnectedObject {
 public:
  ConnectedPart(const ErasedReference& own, const OwnValueAccess& access)
      : own_(&own), access_(&access) {
  }

  auto WrittenByOneDesignDriver() -> bool override {
    return true;
  }
  auto OverridesWrites() -> bool override {
    return own_->OverridesWrites();
  }
  auto Own() -> const ErasedReference& override {
    return *own_;
  }
  auto Type() -> const value::ValueType& override {
    return access_->type(*own_);
  }
  auto MakeSharedValue() -> SharedValue override {
    return access_->make_shared_value(*own_);
  }

 private:
  const ErasedReference* own_;
  const OwnValueAccess* access_;
};

BoundMembers::BoundMembers() = default;
BoundMembers::~BoundMembers() = default;

void BoundMembers::Bind(ErasedReference& member, const ErasedReference& bound) {
  member.member = &member;
  std::vector<ErasedReference*> followers = Following({&member});
  NameAliases(followers, member);
  const ErasedReference* from = RecordedUnder(bound);
  // What already follows the member names what the member names, so binding
  // the member to it changes nothing the member names; recording it would
  // have each follow the other, and finding what follows either would never
  // finish.
  if (std::ranges::contains(followers, from)) {
    return;
  }
  const bool bound_later = bound.storage == nullptr;
  if (from != nullptr) {
    members_[from].bound_from_it.push_back(&member);
    members_[&member].bound_under = from;
  }
  if (bound_later) {
    return;
  }
  // A member that already names storage -- a net's, which names its own value
  // from its construction on -- has waits through it, which follow.
  Move(std::move(followers), member.ReportsTo(), bound);
}

auto BoundMembers::RecordedUnder(const ErasedReference& bound)
    -> const ErasedReference* {
  // A reference that names nothing yet is itself a member whose own binding
  // has not run: the order scopes bind in is the hierarchy's, and a connection
  // may name a member of a scope bound later. What is bound from it follows
  // when it is.
  return bound.storage == nullptr ? &bound : bound.member;
}

void BoundMembers::Alias(ErasedReference& alias, const ErasedReference& bound) {
  // Where `bound` names a member, the alias is a name of that member: it is
  // kept naming what the member names, and a takeover through it is the
  // member's. Where `bound` is not bound yet, the alias waits on it and learns
  // what it is a name of once `bound` is bound.
  if (const ErasedReference* from = RecordedUnder(bound); from != nullptr) {
    members_[from].bound_from_it.push_back(&alias);
    members_[&alias].bound_under = from;
  }
  if (bound.storage == nullptr) {
    return;
  }
  alias.member = bound.member;
  std::vector<ErasedReference*> followers = Following({&alias});
  if (alias.member != nullptr) {
    NameAliases(followers, *alias.member);
  }
  Move(std::move(followers), alias.ReportsTo(), bound);
}

void BoundMembers::NameAliases(
    std::span<ErasedReference* const> followers, ErasedReference& member) {
  // A member names itself from its own binding, so a follower not yet named is
  // an alias made before what it follows was bound.
  for (ErasedReference* follower : followers) {
    if (follower->member == nullptr) {
      follower->member = &member;
    }
  }
}

auto BoundMembers::NameOf(const ErasedReference& member) const
    -> const ErasedReference& {
  const ErasedReference* named = &member;
  for (auto at = members_.find(named);
       at != members_.end() && at->second.bound_under != nullptr;
       at = members_.find(named)) {
    named = at->second.bound_under;
  }
  return *named;
}

auto BoundMembers::Following(std::vector<ErasedReference*> members) const
    -> std::vector<ErasedReference*> {
  for (std::size_t next = 0; next < members.size(); ++next) {
    if (const auto at = members_.find(members[next]); at != members_.end()) {
      members.insert(
          members.end(), at->second.bound_from_it.begin(),
          at->second.bound_from_it.end());
    }
  }
  return members;
}

void BoundMembers::MoveTo(
    std::vector<ErasedReference*> members, const ErasedReference& left,
    const ErasedReference& names) const {
  Move(Following(std::move(members)), left.ReportsTo(), names);
}

void BoundMembers::Move(
    std::vector<ErasedReference*> followers, Observable* from,
    const ErasedReference& names) {
  // A wait reached through one of the members follows it. One reached at the
  // same storage by any other way stays, which is what keeps acting on one name
  // from being an occurrence for whoever watches another.
  if (from != nullptr) {
    // Which places a process uses, and what its clock is, are read off the
    // members, so each waits by itself while they change.
    Runtime& runtime = AsRuntime(current_runtime());
    runtime.Clocked().ReleaseUsersOf(runtime, *from);
    std::ranges::sort(followers);
    struct Wait {
      VariablePart part;
      const ErasedReference* through;
      WaitMembership* membership;
    };
    std::vector<Wait> waits;
    auto take = [&](const VariablePart& part, WaitMembership& membership) {
      const ErasedReference* const through =
          membership.deciding_and_through.Through();
      if (std::ranges::binary_search(followers, through)) {
        waits.push_back(
            {.part = part, .through = through, .membership = &membership});
      }
    };
    from->ForEachEnrolled(
        base::FunctionRef<void(const VariablePart&, WaitMembership&)>(take));
    // Each goes on watching, of what the member names now, the part it
    // watched of what the member named.
    Observable* to = names.ReportsTo();
    for (const auto& [part, through, membership] : waits) {
      // A per-interval observer stops listening here and starts listening
      // there, so it is told the net change so far first, while it still
      // watches what each update wrote.
      if (ToldPerInterval(*membership)) {
        current_runtime().EndInterval();
      }
      const PartPath watched = part.path.StripPrefix(through->path);
      from->Withdraw(part, *membership);
      if (to != nullptr) {
        to->Enrol(
            VariablePart{.path = names.path.Join(watched), .run = part.run},
            *membership);
      }
    }
  }
  for (ErasedReference* each : followers) {
    each->holder = names.holder;
    each->storage = names.storage;
    each->whole = names.whole;
    each->path = names.path;
  }
}

void BoundMembers::Own(ErasedReference& member, const ErasedReference& own) {
  Member& state = members_[&member];
  if (state.own.has_value()) {
    throw InternalError(
        "BoundMembers::Own: a member is given a value of its own twice");
  }
  state.own = own;
  Bind(member, own);
}

auto BoundMembers::OwnOf(const ErasedReference& member) const
    -> const ErasedReference& {
  const auto at = members_.find(&member);
  if (at == members_.end() || !at->second.own.has_value()) {
    throw InternalError(
        "BoundMembers::OwnOf: a member holds no value of its own; every "
        "variable a continuous assignment drives is given one where it is "
        "built");
  }
  return *at->second.own;
}

void BoundMembers::DriveFrom(
    ErasedReference& member, CarriedObject source,
    const OwnValueAccess& access) {
  Member& state = members_[&member];
  if (!state.own.has_value() || state.connected_part != nullptr) {
    throw InternalError(
        "BoundMembers::DriveFrom: a connection naming storage drives a member "
        "with no value of its own, or one a second continuous driver drives, "
        "which the front end refuses (LRM 10.3.2)");
  }
  const ErasedReference& own = *state.own;
  // What the connection gives lands beneath whatever covers the own value, as
  // a continuous driver's value does (LRM 10.6.2).
  own.DriveContinuously();
  state.connected_part = std::make_unique<ConnectedPart>(own, access);
  current_runtime().Carried().Add(
      *state.connected_part, member,
      [take = access.take, &own](RuntimeEffects&, const void* bytes) {
        take(own, bytes);
      },
      std::move(source));
}

auto ForcedMember(const ErasedReference& reference, std::int64_t level)
    -> ErasedReference& {
  if (TakeoverLevelOf(level) != support::TakeoverLevel::kForce) {
    throw InternalError(
        "ForcedMember: an `assign` names a variable a continuous assignment "
        "drives, which the front end refuses");
  }
  return *reference.member;
}

// The reference families `value_families.hpp` says the library has compiled,
// defined here because a reference's takeover members are.
template class VariableRef<value::String>;
template class VariableRef<value::Real>;
template class VariableRef<value::ShortReal>;
template class VariableRef<value::UnmanagedRef>;
template class VariableRef<value::ObjectRef>;

}  // namespace lyra::runtime
