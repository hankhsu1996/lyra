#pragma once

#include <compare>
#include <cstdint>
#include <optional>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/pool_id.hpp"
#include "lyra/hir/type_id.hpp"

namespace lyra::hir {

// A part a scope's code names whose numbers differ between the objects built
// from the scope: its place among those the scope derives.
struct DerivedPartId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const DerivedPartId&) const
      -> std::strong_ordering = default;
};

// An index a select reads that differs between the objects built from a
// scope, computed from what each was constructed with: its place among the
// indices the scope lists.
struct PerObjectIndexId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const PerObjectIndexId&) const
      -> std::strong_ordering = default;
};

// The index a select of a static prefix names its part by (LRM 11.5.3): a
// number every object reads alike -- none where it holds an unknown bit or
// lies past what 64 bits hold, so the select names no part (LRM 11.5.1) -- or
// the one each object reads.
using SelectIndex = std::variant<std::optional<std::int64_t>, PerObjectIndexId>;

// A select of one element by `index`; and of a range by the index naming its
// lowest position, `shift` positions on from where the numbering of the value
// selected from puts the index.
struct ElementPartSelect {
  SelectIndex index;

  auto operator<=>(const ElementPartSelect&) const
      -> std::strong_ordering = default;
};
struct RangePartSelect {
  SelectIndex index;
  std::int64_t shift = 0;

  auto operator<=>(const RangePartSelect&) const
      -> std::strong_ordering = default;
};
struct MemberPartSelect {
  base::ComponentIndex index;

  auto operator<=>(const MemberPartSelect&) const
      -> std::strong_ordering = default;
};
// A select of a name a view joins of several places (LRM 25.5.4), numbered as
// an element or range select of the join's own type `join_type` numbers its
// bits. Those are the join's bits, which run across its places least
// significant last (LRM 11.4.12), so this place's are them less the
// `bits_below` the places after it hold.
struct JoinedPartSelect {
  SelectIndex index;
  std::int64_t shift = 0;
  TypeId join_type;
  std::int64_t bits_below = 0;

  auto operator<=>(const JoinedPartSelect&) const
      -> std::strong_ordering = default;
};
// A select whose part no number names: an entry of an associative array,
// found by its key (LRM 7.8), or a slice of a queue, itself a queue whose
// elements the bounds and the queue's size at the time give (LRM 7.10.1).
struct UnnumberedPartSelect {
  auto operator<=>(const UnnumberedPartSelect&) const
      -> std::strong_ordering = default;
};

// One select of a static prefix, reaching a part of type `part_type`.
struct PartSelect {
  std::variant<
      ElementPartSelect, RangePartSelect, MemberPartSelect, JoinedPartSelect,
      UnnumberedPartSelect>
      select;
  TypeId part_type;

  auto operator<=>(const PartSelect&) const -> std::strong_ordering = default;
};

// The selects a static prefix takes from a value of type `root`, at least one
// of them by an index each object reads. Each object computes the part's
// numbers from them once, as it is constructed, by the rule every select of
// the type numbers its parts by.
struct DerivedPart {
  TypeId root;
  std::vector<PartSelect> selects;

  auto operator<=>(const DerivedPart&) const -> std::strong_ordering = default;
};

// Which number of a part: one step's, among those a wait's path names; where
// its run of positions starts; how many positions the run holds; and how many
// of them a wait on an edge of the part is told of, which is none where the
// part's least significant bit lies where no write moves it (LRM 9.4.2,
// 11.5.1).
struct StepNumber {
  std::uint32_t step;

  auto operator<=>(const StepNumber&) const -> std::strong_ordering = default;
};
struct FirstNumber {
  auto operator<=>(const FirstNumber&) const -> std::strong_ordering = default;
};
struct CountNumber {
  auto operator<=>(const CountNumber&) const -> std::strong_ordering = default;
};
struct EdgeCountNumber {
  auto operator<=>(const EdgeCountNumber&) const
      -> std::strong_ordering = default;
};
using PartNumber =
    std::variant<StepNumber, FirstNumber, CountNumber, EdgeCountNumber>;

// A number of a derived part that differs between the objects.
struct DerivedPosition {
  DerivedPartId part;
  PartNumber number;

  auto operator<=>(const DerivedPosition&) const
      -> std::strong_ordering = default;
};

}  // namespace lyra::hir
