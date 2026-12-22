#include "lyra/runtime/bound_members.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <memory>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/carried_drives.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/source_follower.hpp"
#include "lyra/runtime/takeover.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/takeover_level.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/string.hpp"
#include "lyra/value/unmanaged_ref.hpp"

namespace lyra::runtime {

// A member a connection naming storage drives, as the run asks it of the drive
// it carries: at the continuous drivers' turn, and when the drive is to follow
// its source instead.
class BoundMembers::CarriedDrivePart final : public CarriedDriveTarget {
 public:
  CarriedDrivePart(BoundMembers& bound, ErasedReference& member)
      : bound_(&bound), member_(&member) {
  }

  auto ShowSource(const ErasedReference& shown) -> bool override {
    return bound_->StartShowing(*member_, shown);
  }

  auto FollowSource() -> bool override {
    bound_->FollowSource(*member_);
    return true;
  }

  auto WrittenByOneDesignDriver() -> bool override {
    return bound_->WrittenByOneDesignDriver(*member_);
  }

 private:
  BoundMembers* bound_;
  ErasedReference* member_;
};

BoundMembers::BoundMembers() = default;
BoundMembers::~BoundMembers() = default;

void BoundMembers::Bind(ErasedReference& member, const ErasedReference& bound) {
  member.member = &member;
  const Followers followers = Following(member);
  NameAliases(followers, member);
  const ErasedReference* from = RecordedUnder(bound);
  // What already follows the member names what the member names, so binding
  // the member to it changes nothing the member names; recording it would
  // have each follow the other, and a force on either then never finishes
  // finding what follows it.
  if (std::ranges::contains(followers.naming, from)) {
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
  // until its driver's turn -- has waits through it, which follow.
  Move(followers, member.ReportsTo(), bound);
}

auto BoundMembers::Follows(
    const ErasedReference& bound, ErasedReference& member) const -> bool {
  return std::ranges::contains(Following(member).naming, RecordedUnder(bound));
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
  const Followers followers = Following(alias);
  if (alias.member != nullptr) {
    NameAliases(followers, *alias.member);
  }
  Move(followers, alias.ReportsTo(), bound);
}

void BoundMembers::NameAliases(
    const Followers& followers, ErasedReference& member) {
  // A member names itself from its own binding, so a follower not yet named is
  // an alias made before what it follows was bound.
  for (ErasedReference* follower : followers.naming) {
    if (follower->member == nullptr) {
      follower->member = &member;
    }
  }
}

auto BoundMembers::Forced(const ErasedReference& member) const -> bool {
  const auto at = members_.find(&member);
  return at != members_.end() && at->second.driver != nullptr;
}

auto BoundMembers::Following(ErasedReference& member) const -> Followers {
  Followers followers{.naming = {&member}, .forced_below = {}};
  for (std::size_t next = 0; next < followers.naming.size(); ++next) {
    const auto at = members_.find(followers.naming[next]);
    if (at == members_.end()) continue;
    for (ErasedReference* bound : at->second.bound_from_it) {
      const auto below = members_.find(bound);
      if (below != members_.end() && below->second.driver != nullptr) {
        followers.forced_below.push_back(below->second.driver.get());
      } else {
        followers.naming.push_back(bound);
      }
    }
  }
  return followers;
}

void BoundMembers::Move(
    const Followers& followers, Observable* from,
    const ErasedReference& names) {
  // A wait reached through one of the members follows it, and so does what
  // follows the driver of a member below that a force of its own covers. One
  // reached at the same storage by any other way stays, which is what keeps a
  // force on a sink from being an occurrence for whoever watches its source.
  if (from != nullptr) {
    // Each goes on watching, of what the member names now, the part it
    // watched of what the member named.
    Observable* to = names.ReportsTo();
    const auto follows = [&](const ErasedReference* through) {
      return std::ranges::contains(followers.naming, through) ||
             std::ranges::contains(followers.forced_below, through);
    };
    for (const Observable::Enrolled& enrolled : from->EveryEnrolled()) {
      WaitMembership& membership = *enrolled.membership;
      const ErasedReference* const through =
          membership.deciding_and_through.Through();
      if (!follows(through)) {
        continue;
      }
      // A per-interval observer stops listening here and starts listening
      // there, so it is told the net change so far first, while it still
      // watches what each update wrote.
      if (ToldPerInterval(membership)) {
        current_runtime().EndInterval();
      }
      const PartPath watched = enrolled.part.path.StripPrefix(through->path);
      membership.Unlink();
      if (to != nullptr) {
        to->Enrol(
            VariablePart{
                .path = names.path.Join(watched), .run = enrolled.part.run},
            membership);
      }
    }
  }
  // A member a sampled read reads keeps, at its first move of a time slot,
  // what it named when the slot began (LRM 16.5.1).
  const SimTime now = current_runtime().Now();
  bool sampled = false;
  for (ErasedReference* each : followers.naming) {
    const auto at = members_.find(each);
    if (at == members_.end() || !at->second.sampled) {
      continue;
    }
    sampled = true;
    std::optional<NamedWhenSlotBegan>& kept = at->second.named_in_preponed;
    if (!kept.has_value() || kept->slot != now) {
      kept = NamedWhenSlotBegan{.slot = now, .named = *each};
      moved_in_ = now;
    }
  }
  const auto name = [&](ErasedReference& reference) {
    reference.holder = names.holder;
    reference.storage = names.storage;
    reference.whole = names.whole;
    reference.path = names.path;
  };
  for (ErasedReference* each : followers.naming) {
    name(*each);
  }
  for (ErasedReference* driver : followers.forced_below) {
    name(*driver);
  }
  if (sampled) {
    names.ArmSampling();
  }
}

auto BoundMembers::NamedInPreponed(const ErasedReference* reference) const
    -> const ErasedReference* {
  if (reference->member == nullptr || moved_in_ != current_runtime().Now()) {
    return reference;
  }
  const auto at = members_.find(reference->member);
  if (at == members_.end()) {
    return reference;
  }
  const std::optional<NamedWhenSlotBegan>& kept = at->second.named_in_preponed;
  return kept.has_value() && kept->slot == moved_in_ ? &kept->named : reference;
}

void BoundMembers::ArmSampling(const ErasedReference& name) {
  if (name.member != nullptr) {
    members_[name.member].sampled = true;
  }
  name.ArmSampling();
}

void ArmSamplingThrough(const ErasedReference& name) {
  current_runtime().Bound().ArmSampling(name);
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

auto BoundMembers::NamesOwn(const ErasedReference& member) const -> bool {
  return member.storage == OwnOf(member).storage;
}

void BoundMembers::ShowFrom(
    ErasedReference& member, CarriedObject source, TakeWhole take) {
  Member& state = members_[&member];
  if (!state.own.has_value() || state.carried_drive_part != nullptr) {
    throw InternalError(
        "BoundMembers::ShowFrom: a connection naming storage drives a member "
        "with no value of its own, or one a second continuous driver drives, "
        "which the front end refuses (LRM 10.3.2)");
  }
  const ErasedReference& own = *state.own;
  // What the connection gives lands beneath whatever covers the own value, as
  // a continuous driver's value does (LRM 10.6.2).
  own.DriveContinuously();
  state.take = take;
  state.carried_drive_part = std::make_unique<CarriedDrivePart>(*this, member);
  current_runtime().Carried().Add(
      *state.carried_drive_part, member,
      [take, &own](RuntimeEffects&, const void* bytes) { take(own, bytes); },
      std::move(source), own.WrittenTo());
}

auto BoundMembers::StartShowing(
    ErasedReference& member, const ErasedReference& shown) -> bool {
  Member& state = members_.at(&member);
  // In a ring each member is given the next, and the last to take its turn
  // would name itself. A member something covers already -- forced from a
  // callback at the start of simulation -- keeps its own value, which the
  // force holds. Either goes on naming its own value, which takes the
  // source's value at each change of it.
  if (Follows(shown, member) || state.own->OverridesWrites()) {
    return false;
  }
  state.take(*state.own, shown.storage);
  Bind(member, shown);
  return true;
}

void BoundMembers::FollowSource(ErasedReference& member) {
  Member& state = members_.at(&member);
  const ErasedReference& own = *state.own;
  if (state.driver == nullptr && !NamesOwn(member)) {
    state.take(own, member.storage);
  }
  StopShowing(member, own);
}

void BoundMembers::StopShowing(
    ErasedReference& member, const ErasedReference& own) {
  // A force already had the member name `own`; what it covers is `own`'s from
  // here on, which takes the source's changes beneath it as it takes any
  // continuous driver's (LRM 10.6.2), so the member no longer stands for it.
  if (const auto at = members_.find(&member); at != members_.end()) {
    Member& state = at->second;
    if (const auto under = members_.find(state.bound_under);
        under != members_.end()) {
      std::erase(under->second.bound_from_it, &member);
    }
    state.bound_under = nullptr;
    state.follower.reset();
    state.driver.reset();
  }
  if (member.storage != own.storage) {
    Move(Following(member), member.ReportsTo(), own);
  }
}

// Only a connection of the design is carried, which runs in the active region
// set (LRM 24.3.1).
auto BoundMembers::WrittenByOneDesignDriver(const ErasedReference& member) const
    -> bool {
  return current_runtime().Carried().DriveOf(member) != nullptr &&
         !Forced(member);
}

auto BoundMembers::ShowingThrough(const ErasedReference& member) const
    -> std::vector<const ErasedReference*> {
  return CollectShowing(member, {});
}

// What `member` names is shown by the member it is bound from, and so on up
// to the member that names it of its own; everything bound from those shows
// it, and only that chain and `member` are walked through whatever they are.
auto BoundMembers::ShowingBesides(const ErasedReference& member) const
    -> std::vector<const ErasedReference*> {
  std::vector<const ErasedReference*> chain{&member};
  for (auto at = members_.find(&member);
       at != members_.end() && at->second.bound_under != nullptr;
       at = members_.find(chain.back())) {
    chain.push_back(at->second.bound_under);
  }
  return CollectShowing(*chain.back(), chain);
}

auto BoundMembers::CollectShowing(
    const ErasedReference& from,
    std::span<const ErasedReference* const> walked_through) const
    -> std::vector<const ErasedReference*> {
  const CarriedDrives& carried = current_runtime().Carried();
  std::vector<const ErasedReference*> showing;
  std::vector<const ErasedReference*> pending{&from};
  while (!pending.empty()) {
    const ErasedReference* const node = pending.back();
    pending.pop_back();
    const auto at = members_.find(node);
    if (at == members_.end()) {
      continue;
    }
    for (const ErasedReference* follower : at->second.bound_from_it) {
      if (std::ranges::contains(walked_through, follower)) {
        pending.push_back(follower);
      } else if (Forced(*follower)) {
        continue;
      } else if (carried.DriveOf(*follower) != nullptr) {
        showing.push_back(follower);
      } else {
        pending.push_back(follower);
      }
    }
  }
  return showing;
}

void BoundMembers::Cover(ErasedReference& member) {
  current_runtime().Carried().StopShowingBelow(member);
  if (NamesOwn(member)) {
    return;
  }
  Member& state = members_.at(&member);
  const ErasedReference& own = *state.own;
  state.take(own, member.storage);
  const TakeWhole take = state.take;
  Force(member, own, [take, &own](const ErasedReference& driver) {
    return OwnedCall([take, &own, &driver] { take(own, driver.storage); });
  });
}

void BoundMembers::Uncover(ErasedReference& member) {
  Member& state = members_.at(&member);
  state.take(*state.own, DriverOf(member).storage);
  Release(member);
}

void BoundMembers::Force(
    ErasedReference& member, const ErasedReference& forced,
    const std::function<OwnedCall(const ErasedReference& driver)>& follow) {
  current_runtime().Carried().StopShowingBelow(member);
  Member& state = members_[&member];
  state.driver = std::make_unique<ErasedReference>(member);
  Move(Following(member), member.ReportsTo(), forced);
  const ErasedReference& driver = *state.driver;
  state.follower = std::make_unique<SourceFollower>(
      driver, follow(driver), forced.WrittenTo());
}

auto BoundMembers::DriverOf(const ErasedReference& member) const
    -> ErasedReference {
  const auto at = members_.find(&member);
  if (at == members_.end() || at->second.driver == nullptr) {
    return member;
  }
  return *at->second.driver;
}

void BoundMembers::Release(ErasedReference& member) {
  const auto at = members_.find(&member);
  // Releasing what nothing ever forced has no effect (LRM 10.6.2).
  if (at == members_.end() || at->second.driver == nullptr) {
    return;
  }
  Member& state = at->second;
  state.follower.reset();
  Move(Following(member), member.ReportsTo(), *state.driver);
  state.driver.reset();
}

auto ForcedMember(const ErasedReference& reference, std::int64_t level)
    -> ErasedReference& {
  if (TakeoverLevelOf(level) != support::TakeoverLevel::kForce) {
    throw InternalError(
        "ForcedMember: an `assign` names a variable a continuous assignment "
        "drives, which the front end refuses");
  }
  if (reference.member == nullptr) {
    throw InternalError(
        "ForcedMember: a force names a reference that was bound into no "
        "member");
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
