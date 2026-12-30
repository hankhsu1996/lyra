#include "lyra/hir/timing.hpp"

#include <cstdint>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/support/access_summary.hpp"
#include "lyra/support/part_step.hpp"

namespace lyra::hir {

auto PositionsOf(const PrefixPart& part) -> PartPositions {
  return std::visit(
      Overloaded{
          [](const WholeCell&) {
            return PartPositions{
                .steps = {},
                .first = std::int64_t{0},
                .count = support::kWholePartCount,
                .inexact = false,
                .change_told = true};
          },
          [](const PrefixSelect& select) { return select.positions; }},
      part);
}

auto MayBeWhole(const PrefixPart& part) -> bool {
  const PartPositions positions = PositionsOf(part);
  if (!positions.steps.empty() || positions.inexact) return false;
  return std::visit(
      Overloaded{
          [](std::int64_t count) { return count == support::kWholePartCount; },
          [](const DerivedPositionId&) { return true; }},
      positions.count);
}

auto WriteOf(
    StaticPrefix prefix, support::WriteLands lands, support::WriteReach reach)
    -> WrittenPart {
  const bool inexact = PositionsOf(prefix.part).inexact;
  return WrittenPart{
      .prefix = std::move(prefix),
      .lands = lands,
      .reach = inexact ? support::WriteReach::kSomewhereInside : reach};
}

}  // namespace lyra::hir
