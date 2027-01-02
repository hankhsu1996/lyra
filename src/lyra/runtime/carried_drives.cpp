#include "lyra/runtime/carried_drives.hpp"

#include <cstddef>
#include <memory>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/bound_members.hpp"
#include "lyra/runtime/fanout.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/var.hpp"

namespace lyra::runtime {

ConnectedObject::ConnectedObject() = default;
ConnectedObject::~ConnectedObject() = default;

NetObject::NetObject() = default;
NetObject::~NetObject() = default;

CarriedDrives::CarriedDrives() : Schedulable(SchedulableKind::kCarriedDrives) {
}
CarriedDrives::~CarriedDrives() = default;

void CarriedDrives::Add(
    ConnectedObject& target, const ErasedReference& member, WholeDriver driver,
    CarriedObject given) {
  ConnectedName& name = names_.emplace_back();
  name.reference = &member;
  name.object = &target;
  name.driver = std::move(driver);
  name.given = std::move(given);
}

auto CarriedDrives::RunQueued(RuntimeEffects& effects) -> bool {
  const std::vector<ConnectedName*> names = SourcesFirst();
  for (ConnectedName* name : names) {
    if (name->source != nullptr) {
      name->source->fanout->GiveFirst(effects, *name);
    } else {
      name->unshared = Fanout::ActedOn(*name);
    }
  }
  for (ConnectedName* name : names) {
    if (name->fanout != nullptr) {
      name->fanout->EndTurn();
    }
  }
  return false;
}

namespace {

// The net whose own value `member` names; none where it names a variable's.
auto ObjectHolding(const ErasedReference& member) -> ConnectedObject* {
  return std::visit(
      Overloaded{
          [](std::monostate) -> ConnectedObject* { return nullptr; },
          [](const HeldByVariable&) -> ConnectedObject* { return nullptr; },
          [](const GcObject*) -> ConnectedObject* { return nullptr; },
          [](const HeldByNet& held) -> ConnectedObject* { return held.net; }},
      member.holder);
}

}  // namespace

void CarriedDrives::DesignResolved() {
  const BoundMembers& bound = CurrentRuntime().Bound();
  const std::size_t driven = names_.size();
  for (ConnectedName& name : names_) {
    if (!name.object->WrittenByOneDesignDriver()) {
      name.pinned = true;
    }
    name.reference = &bound.NameOf(*name.reference);
    by_member_.try_emplace(name.reference, &name);
  }
  // Two variables no member stands for can lie at one address, a whole and its
  // first part, so each is found by its part too.
  std::unordered_multimap<const void*, ConnectedName*> variables;
  const auto of_variable = [&](const ErasedReference& variable) {
    const auto [begin, end] = variables.equal_range(variable.storage);
    for (auto at = begin; at != end; ++at) {
      if (at->second->reference->path == variable.path) {
        return at->second;
      }
    }
    ConnectedName& made = names_.emplace_back();
    made.reference = &made.variable.emplace(variable);
    made.pinned = true;
    variables.emplace(variable.storage, &made);
    return &made;
  };
  const auto of_member = [&](const ErasedReference& member) {
    const ErasedReference& named = bound.NameOf(member);
    if (const auto at = by_member_.find(&named); at != by_member_.end()) {
      return at->second;
    }
    ConnectedName& made = names_.emplace_back();
    made.reference = &named;
    made.object = ObjectHolding(member);
    made.pinned =
        made.object == nullptr || !made.object->WrittenByOneDesignDriver();
    by_member_.emplace(&named, &made);
    return &made;
  };
  for (std::size_t i = 0; i < driven; ++i) {
    ConnectedName& name = names_[i];
    const ErasedReference* const given = std::visit(
        Overloaded{
            [](const ErasedReference& variable) { return &variable; },
            [](const ErasedReference* named) { return named; }},
        *name.given);
    name.source = given->member != nullptr ? of_member(*given->member)
                                           : of_variable(*given);
    if (name.source->fanout == nullptr) {
      name.source->fanout = std::make_unique<Fanout>(*name.source);
    }
    name.source->fanout->Add(name);
  }
}

auto CarriedDrives::SourcesFirst() -> std::vector<ConnectedName*> {
  // A name has one source at most, so going from each to its source, over and
  // over, ends where a name has none, at one an earlier walk placed, or at one
  // of this walk's own, which closes a ring.
  std::unordered_map<const ConnectedName*, const ConnectedName*> walked_from;
  std::vector<ConnectedName*> placed;
  placed.reserve(names_.size());
  std::vector<ConnectedName*> path;
  for (ConnectedName& first : names_) {
    ConnectedName* at = &first;
    while (at != nullptr && walked_from.try_emplace(at, &first).second) {
      path.push_back(at);
      at = at->source;
    }
    if (at != nullptr && walked_from.at(at) == &first) {
      path.back()->pinned = true;
    }
    placed.insert(placed.end(), path.rbegin(), path.rend());
    path.clear();
  }
  return placed;
}

auto CarriedDrives::NameOf(const ErasedReference& reference) const
    -> ConnectedName* {
  if (reference.member == nullptr) {
    return nullptr;
  }
  const auto at =
      by_member_.find(&CurrentRuntime().Bound().NameOf(*reference.member));
  return at != by_member_.end() ? at->second : nullptr;
}

void CarriedDrives::Unshare(const ErasedReference& reference) {
  if (ConnectedName* const name = NameOf(reference); name != nullptr) {
    Fanout::Unshare(*name);
  }
}

auto CarriedDrives::Pin(const ErasedReference& reference) -> ErasedReference {
  ConnectedName* const name = NameOf(reference);
  if (name == nullptr) {
    return reference;
  }
  Fanout::Unshare(*name);
  name->pinned = true;
  return *name->reference;
}

}  // namespace lyra::runtime
