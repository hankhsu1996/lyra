#include "lyra/runtime/part_path.hpp"

#include <algorithm>
#include <cstdint>
#include <limits>
#include <optional>
#include <span>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/saturating_add.hpp"
#include "lyra/support/part_step.hpp"

namespace lyra::runtime {

auto PartPath::FromSteps(std::span<const std::int64_t> steps) -> PartPath {
  PartPath path{};
  for (const std::int64_t step : steps) {
    path.Append(static_cast<std::uint64_t>(step));
  }
  return path;
}

void PartPath::Append(std::uint64_t step) {
  if (inexact_ || depth_ == support::kMaxPathSteps ||
      step > std::numeric_limits<std::uint32_t>::max()) {
    inexact_ = true;
    return;
  }
  steps_.at(depth_++) = static_cast<std::uint32_t>(step);
}

auto PartPath::Child(std::uint64_t step) -> PartPath {
  PartPath path{};
  path.Append(step);
  return path;
}

auto PartPath::Element(std::optional<std::int64_t> ordinal) -> PartPath {
  return ordinal.has_value() ? Child(static_cast<std::uint64_t>(*ordinal))
                             : Inexact();
}

auto PartPath::Written(
    support::PartStep step, std::optional<std::int64_t> number) -> PartPath {
  if (!support::FollowingOf(step).written) {
    return Inexact();
  }
  return Element(number);
}

auto PartPath::Inexact() -> PartPath {
  PartPath path{};
  path.inexact_ = true;
  return path;
}

auto PartPath::Parent() const -> PartPath {
  if (depth_ == 0 || inexact_) {
    throw InternalError(
        "PartPath::Parent: the path has no last step to take off -- please "
        "report this as a bug");
  }
  PartPath parent = *this;
  --parent.depth_;
  return parent;
}

auto PartPath::Join(const PartPath& further) const -> PartPath {
  PartPath joined = *this;
  joined.Extend(further);
  return joined;
}

void PartPath::Extend(const PartPath& further) {
  for (const std::uint32_t step : further.Steps()) {
    Append(std::uint64_t{step});
  }
  inexact_ = inexact_ || further.inexact_;
}

auto PartPath::Steps() const -> std::span<const std::uint32_t> {
  return std::span{steps_}.first(depth_);
}

auto PartPath::IsInexact() const -> bool {
  return inexact_;
}

auto PartPath::IsWhole() const -> bool {
  return depth_ == 0 && !inexact_;
}

auto PartPath::IsPrefixOf(const PartPath& other) const -> bool {
  return depth_ <= other.depth_ &&
         std::ranges::equal(Steps(), other.Steps().first(depth_));
}

auto PartPath::StripPrefix(const PartPath& prefix) const -> PartPath {
  if (!prefix.IsPrefixOf(*this)) {
    throw InternalError(
        "PartPath::StripPrefix: the path taken off is no prefix of this one");
  }
  PartPath rest{};
  for (const std::uint32_t step : Steps().subspan(prefix.depth_)) {
    rest.Append(std::uint64_t{step});
  }
  rest.inexact_ = inexact_;
  return rest;
}

auto PartPath::operator==(const PartPath& other) const -> bool {
  return inexact_ == other.inexact_ &&
         std::ranges::equal(Steps(), other.Steps());
}

auto EndOf(PositionRun run) -> std::int64_t {
  return base::SaturatingAdd(run.first, run.count);
}

auto Within(PositionRun run, PositionRun within) -> PositionRun {
  const std::int64_t end = EndOf(within);
  const std::int64_t low =
      std::clamp(std::max(run.first, within.first), within.first, end);
  const std::int64_t high = std::clamp(std::min(EndOf(run), end), low, end);
  return {.first = low, .count = high - low};
}

}  // namespace lyra::runtime
