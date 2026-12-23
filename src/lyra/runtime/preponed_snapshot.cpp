#include "lyra/runtime/preponed_snapshot.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/value/any_value.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

PreponedSnapshot::PreponedSnapshot(
    const value::ValueType& type, const void* live,
    std::optional<SimTime> held_for)
    : type_(&type),
      size_(type.Size()),
      live_(live),
      image_(value::AnyValue::CopyOf(type, live)),
      held_for_(held_for) {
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
  Record(ModifiedPart{.at = at, .words = std::nullopt});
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
    Record(ModifiedPart{.at = at, .words = std::nullopt});
    return;
  }
  Record(ModifiedPart{.at = at, .words = value::WordsHolding(bits)});
}

void PreponedSnapshot::Answer(const void* preponed, SimTime now) {
  type_->Assign(image_.Bytes(), preponed);
  held_for_ = now;
  whole_ = true;
  modified_.clear();
}

// A write repeated on one part, as a loop over the bits of a word makes, is
// recorded once at once; writes of several parts in turn are merged part by
// part when the record fills, and where merging leaves it more than half full
// it grows, so merging costs a constant for each part recorded.
void PreponedSnapshot::Record(const ModifiedPart& part) {
  if (!modified_.empty() && modified_.back() == part) {
    return;
  }
  if (modified_.size() == modified_.capacity()) {
    MergeRecordsOfEachPart();
    if (modified_.size() * 2 > modified_.capacity()) {
      modified_.reserve(modified_.capacity() * 2);
    }
  }
  modified_.push_back(part);
}

// One record for each part, copying all that any record of it copies: the
// whole part where one of them does, and otherwise the words from the first
// any of them names to the last.
void PreponedSnapshot::MergeRecordsOfEachPart() {
  std::ranges::sort(
      modified_, [](const ModifiedPart& lhs, const ModifiedPart& rhs) {
        if (lhs.at.IsInexact() != rhs.at.IsInexact()) {
          return rhs.at.IsInexact();
        }
        return std::ranges::lexicographical_compare(
            lhs.at.Steps(), rhs.at.Steps());
      });
  std::size_t kept = 0;
  for (const ModifiedPart& part : modified_) {
    if (kept != 0 && modified_[kept - 1].at == part.at) {
      ModifiedPart& merged = modified_[kept - 1];
      if (merged.words.has_value() && part.words.has_value()) {
        merged.words = value::WordRun{
            .first = std::min(merged.words->first, part.words->first),
            .end = std::max(merged.words->end, part.words->end)};
      } else {
        merged.words.reset();
      }
      continue;
    }
    modified_[kept] = part;
    ++kept;
  }
  modified_.resize(kept);
}

void PreponedSnapshot::Refresh(SimTime now) {
  if (held_for_ == now) {
    return;
  }
  held_for_ = now;
  if (whole_) {
    type_->Assign(image_.Bytes(), live_);
  } else {
    for (const ModifiedPart& part : modified_) {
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

}  // namespace

// A part either value lacks lies in a container a reshape changed, which the
// reshape recorded, and copying that container brings the image to the place's
// shape whichever of the two is copied first.
void PreponedSnapshot::CopyIntoImage(const ModifiedPart& part) {
  const std::optional<Reached> reached =
      Reach(*type_, live_, image_.Bytes(), part.at);
  if (!reached.has_value()) {
    return;
  }
  const value::IntegralValueType* const integral = reached->type->AsIntegral();
  if (!reached->exact || !part.words.has_value() || integral == nullptr ||
      !value::IsLaidOutAsWords(integral->Shape())) {
    reached->type->Assign(reached->image, reached->live);
    return;
  }
  const value::IntegralShape shape = integral->Shape();
  const value::ConstIntegralView from = value::ViewOfWords(
      static_cast<const std::uint64_t*>(reached->live), shape);
  const value::IntegralView into =
      value::ViewOfWords(static_cast<std::uint64_t*>(reached->image), shape);
  const value::WordRun words = *part.words;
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

void PreponedSnapshot::ReadOutsideThePlace() {
  throw InternalError(
      "a sampled value is read of storage the sampled place does not lay out "
      "-- please report this as a bug");
}

}  // namespace lyra::runtime
