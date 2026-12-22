#pragma once

#include <algorithm>
#include <span>
#include <utility>
#include <vector>

#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/value_ref.hpp"

namespace lyra::lowering::hir_to_mir {

// The member every scope of a class publishes as `member`, which an access
// through a virtual interface of that class reaches in whichever of them the
// handle names (LRM 25.9).
struct MemberOfEveryScope {
  hir::ScopeClassId scope_class;
  hir::PublishedMemberId member;

  auto operator==(const MemberOfEveryScope&) const -> bool = default;
};

// The storage whose sampled value the code of one scope reads (LRM 16.5.1),
// gathered where each read is lowered to answer with the Preponed value, and
// armed by the scope once every initializer of the design has run, so the
// value an initializer wrote is the one a read at time zero answers with. What
// is armed is the whole cell, whatever part of it a read selects, named the way
// an event control names the cell it watches -- so one reached across an
// instance boundary is carried by its route -- or, for a member reached through
// a virtual interface, by the class whose every scope holds one. Each is held
// once however many reads name it.
class SampledPlaces {
 public:
  void Require(hir::ValueTarget cell) {
    if (std::ranges::find(cells_, cell) == cells_.end()) {
      cells_.push_back(std::move(cell));
    }
  }
  void Require(MemberOfEveryScope member) {
    if (std::ranges::find(members_, member) == members_.end()) {
      members_.push_back(member);
    }
  }

  [[nodiscard]] auto Cells() const -> std::span<const hir::ValueTarget> {
    return cells_;
  }
  [[nodiscard]] auto Members() const -> std::span<const MemberOfEveryScope> {
    return members_;
  }

 private:
  std::vector<hir::ValueTarget> cells_;
  std::vector<MemberOfEveryScope> members_;
};

// The properties whose sampled value (LRM 16.5.1) the bodies of one class
// read, of the object a body runs on, gathered where each read is lowered to
// answer with the Preponed value: ones the class declares and ones it
// inherits. An object of the class or of any class extending it keeps what
// each held before a time slot first writes it, each held here once however
// many reads name it.
class SampledProperties {
 public:
  void Require(const hir::ClassPropertyTarget& property) {
    if (std::ranges::find(properties_, property) == properties_.end()) {
      properties_.push_back(property);
    }
  }

  [[nodiscard]] auto Properties() const
      -> std::span<const hir::ClassPropertyTarget> {
    return properties_;
  }

 private:
  std::vector<hir::ClassPropertyTarget> properties_;
};

}  // namespace lyra::lowering::hir_to_mir
