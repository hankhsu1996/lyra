#include "lyra/runtime/preponed_snapshot.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <new>
#include <optional>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/support/allocate.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

PreponedSnapshot::PreponedSnapshot(
    const value::ValueType& type, const void* live,
    std::optional<SimTime> held_for)
    : type_(&type), live_(live), held_for_(held_for) {
  type.Copy(live, Image());
}

PreponedSnapshot::~PreponedSnapshot() {
  type_->Destroy(Image());
}

auto PreponedSnapshot::LayoutFor(const value::ValueType& type)
    -> support::Layout {
  return {
      .size = ImageOffset(type) + type.Size(),
      .align = std::max(alignof(PreponedSnapshot), type.Align())};
}

auto PreponedSnapshot::Make(
    const value::ValueType& type, const void* live,
    std::optional<SimTime> held_for) -> std::unique_ptr<PreponedSnapshot> {
  auto storage = support::Allocate(LayoutFor(type));
  ::new (storage.get()) PreponedSnapshot(type, live, held_for);
  return std::unique_ptr<PreponedSnapshot>(
      static_cast<PreponedSnapshot*>(storage.release()));
}

void PreponedSnapshot::operator delete(
    PreponedSnapshot* ended,
    [[maybe_unused]] std::destroying_delete_t destroying) noexcept {
  const support::Deallocate deallocate{
      std::align_val_t{LayoutFor(*ended->type_).align}};
  ended->~PreponedSnapshot();
  deallocate(ended);
}

void PreponedSnapshot::BeforeModify(const PartPath& at, SimTime now) {
  Refresh(now);
  if (whole_) {
    return;
  }
  if (at.IsWhole()) {
    whole_ = true;
    modified_.clear();
    return;
  }
  // An inexact path stands for all of the part its steps reach.
  if (at.IsInexact()) {
    Record(VariablePart{.path = at, .run = std::nullopt});
    return;
  }
  Record(
      VariablePart{
          .path = at.Parent(),
          .run = PositionRun{.first = at.Steps().back(), .count = 1}});
}

void PreponedSnapshot::BeforeModifyBits(
    const PartPath& at, value::BitPositions bits, SimTime now) {
  Refresh(now);
  if (whole_) {
    return;
  }
  // An inexact path does not reach the integral value, only something holding
  // it, which is copied whole.
  if (at.IsInexact()) {
    Record(VariablePart{.path = at, .run = std::nullopt});
    return;
  }
  Record(
      VariablePart{
          .path = at,
          .run = PositionRun{
              .first = static_cast<std::int64_t>(bits.lsb),
              .count = static_cast<std::int64_t>(bits.width)}});
}

void PreponedSnapshot::Answer(const void* preponed, SimTime now) {
  type_->Assign(Image(), preponed);
  held_for_ = now;
  whole_ = true;
  modified_.clear();
}

namespace {

// Extends `recorded` over `part` as well, where the two are of one value and
// one is all of it or their runs meet, and answers whether it did.
auto Extend(VariablePart& recorded, const VariablePart& part) -> bool {
  if (recorded.path != part.path) {
    return false;
  }
  if (!recorded.run.has_value() || !part.run.has_value()) {
    recorded.run.reset();
    return true;
  }
  const std::int64_t end = EndOf(*recorded.run);
  const std::int64_t part_end = EndOf(*part.run);
  if (part.run->first > end || recorded.run->first > part_end) {
    return false;
  }
  const std::int64_t first = std::min(recorded.run->first, part.run->first);
  recorded.run =
      PositionRun{.first = first, .count = std::max(end, part_end) - first};
  return true;
}

}  // namespace

// A write going on from the last one, or back over it, as a loop over an array
// or over the bits of a word makes, is recorded in place; others are joined
// when the record fills, and where joining leaves it more than half full it
// grows, so joining costs a logarithm of the record for each one.
void PreponedSnapshot::Record(const VariablePart& part) {
  if (!modified_.empty() && Extend(modified_.back(), part)) {
    return;
  }
  if (modified_.size() == modified_.capacity()) {
    JoinRunsThatMeet();
    if (modified_.size() * 2 > modified_.capacity()) {
      modified_.reserve(modified_.capacity() * 2);
    }
  }
  modified_.push_back(part);
}

// What is recorded of one value lies together in order of position once
// sorted, all of the value ahead of any run of it, so each entry that meets
// another meets the last one kept.
void PreponedSnapshot::JoinRunsThatMeet() {
  std::ranges::sort(
      modified_, [](const VariablePart& lhs, const VariablePart& rhs) {
        if (lhs.path.IsInexact() != rhs.path.IsInexact()) {
          return rhs.path.IsInexact();
        }
        const auto by_steps = std::lexicographical_compare_three_way(
            lhs.path.Steps().begin(), lhs.path.Steps().end(),
            rhs.path.Steps().begin(), rhs.path.Steps().end());
        return by_steps != 0 ? by_steps < 0 : lhs.run < rhs.run;
      });
  std::size_t kept = 0;
  for (const VariablePart& part : modified_) {
    if (kept == 0 || !Extend(modified_[kept - 1], part)) {
      modified_[kept] = part;
      ++kept;
    }
  }
  modified_.resize(kept);
}

void PreponedSnapshot::Refresh(SimTime now) {
  if (held_for_ == now) {
    return;
  }
  held_for_ = now;
  if (whole_) {
    type_->Assign(Image(), live_);
  } else {
    for (const VariablePart& part : modified_) {
      CopyIntoImage(part);
    }
  }
  whole_ = false;
  modified_.clear();
}

namespace {

// The part a path reaches in the place and in the image: each one's, and its
// type, and whether the path reached it exactly, every step taken.
struct Reached {
  const value::ValueType* type;
  const void* live;
  void* image;
  bool exact;
};

// The part `at` reaches from the value of `type` lying at `live` and from its
// image at `image`, taking each step in both as the type answers it, none
// where either holds no part a step names. A part a type lays out within the
// value lies as far into either; an array's element kept in storage of its
// own lies in each one's own. Where a step names something in a value whose
// type answers no step, the part reached so far stands for it, inexactly.
auto Reach(
    const value::ValueType& type, const void* live, void* image,
    const PartPath& at) -> std::optional<Reached> {
  Reached reached{
      .type = &type, .live = live, .image = image, .exact = !at.IsInexact()};
  for (const std::uint32_t step : at.Steps()) {
    const value::ValueType& holding = *reached.type;
    if (!holding.HasSteps()) {
      reached.exact = false;
      return reached;
    }
    const value::ValuePart live_part = holding.PartAtStep(reached.live, step);
    const value::ValuePartMut image_part =
        holding.PartAtStepMut(reached.image, step);
    if (live_part.at == nullptr || image_part.at == nullptr) {
      return std::nullopt;
    }
    reached.type = live_part.type;
    reached.live = live_part.at;
    reached.image = image_part.at;
  }
  return reached;
}

// Copies the elements or members at the positions `run` of what was reached,
// a value whose type answers steps, but for those either value lacks.
void CopyPositions(const Reached& holding, PositionRun run) {
  for (std::int64_t at = run.first; at < EndOf(run); ++at) {
    const auto step = static_cast<std::uint32_t>(at);
    const value::ValuePart live = holding.type->PartAtStep(holding.live, step);
    const value::ValuePartMut image =
        holding.type->PartAtStepMut(holding.image, step);
    if (live.at != nullptr && image.at != nullptr) {
      live.type->Assign(image.at, live.at);
    }
  }
}

// Copies the words the bits `bits` lie in of what was reached, an integral
// value of `shape` held as words.
void CopyWordsHolding(
    const Reached& whole, const value::IntegralShape& shape, PositionRun bits) {
  const value::ConstIntegralView from =
      value::ViewOfWords(static_cast<const std::uint64_t*>(whole.live), shape);
  const value::IntegralView into =
      value::ViewOfWords(static_cast<std::uint64_t*>(whole.image), shape);
  const value::WordRun words = value::WordsHolding(
      {.lsb = static_cast<std::uint64_t>(bits.first),
       .width = static_cast<std::uint64_t>(bits.count)});
  const std::size_t count = words.end - words.first;
  std::ranges::copy(
      from.value.subspan(words.first, count),
      into.value.subspan(words.first).begin());
  if (shape.IsFourState()) {
    std::ranges::copy(
        from.unknown.subspan(words.first, count),
        into.unknown.subspan(words.first).begin());
  }
}

}  // namespace

// A part either value lacks lies in a container a reshape changed, which the
// reshape recorded, and copying that container brings the image to the place's
// shape whichever of the two is copied first. A value whose positions can be
// neither stepped to nor found in its words is copied whole.
void PreponedSnapshot::CopyIntoImage(const VariablePart& part) {
  const std::optional<Reached> reached =
      Reach(*type_, live_, Image(), part.path);
  if (!reached.has_value()) {
    return;
  }
  if (reached->exact && part.run.has_value()) {
    if (reached->type->HasSteps()) {
      CopyPositions(*reached, *part.run);
      return;
    }
    const value::IntegralValueType* const integral =
        reached->type->AsIntegral();
    if (integral != nullptr && value::IsLaidOutAsWords(integral->Shape())) {
      CopyWordsHolding(*reached, integral->Shape(), *part.run);
      return;
    }
  }
  reached->type->Assign(reached->image, reached->live);
}

void PreponedSnapshot::ReadOutsideThePlace() {
  throw InternalError(
      "a sampled value is read of storage the sampled place does not lay out "
      "-- please report this as a bug");
}

}  // namespace lyra::runtime
