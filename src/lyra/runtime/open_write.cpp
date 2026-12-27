#include "lyra/runtime/open_write.hpp"

#include <cstdint>
#include <memory>
#include <optional>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/value/formation.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

auto ElementMade::By(const PartPath& step) -> ElementMade {
  if (step.IsInexact()) {
    return {};
  }
  return {.element = PositionRun{.first = step.Steps().front(), .count = 1}};
}

auto StepFormedAt(value::Formation formed, const PartPath& step) -> StepFormed {
  switch (formed) {
    case value::Formation::kExisting:
      return ElementThere{};
    case value::Formation::kNowhere:
      return ElementNowhere{};
    case value::Formation::kMade:
      return ElementMade::By(step);
  }
  throw InternalError("StepFormedAt: unknown formation");
}

OverriddenWrite::OverriddenWrite() = default;
OverriddenWrite::~OverriddenWrite() = default;

WriteDestination::WriteDestination(void* storage, const DestinationPlace& place)
    : storage(storage), place(place) {
}
WriteDestination::WriteDestination(std::unique_ptr<OverriddenWrite> overridden)
    : storage(overridden->LandsIn()), overridden(std::move(overridden)) {
}
WriteDestination::WriteDestination(WriteDestination&&) noexcept = default;
WriteDestination::~WriteDestination() = default;

OpenWrite::Consulting::Consulting(WriteDestination destination)
    : destination(std::move(destination)) {
}
OpenWrite::Consulting::~Consulting() = default;

OpenWrite::OpenWrite(WriteDestination destination)
    : storage_(destination.storage) {
  consulting_ = &room_.emplace(std::move(destination));
}

auto OpenWrite::WatchedInside() const -> bool {
  const DestinationPlace& place = consulting_->destination.place;
  return place.operations->watched_inside(place.object, place.path);
}

void OpenWrite::Stepped(const PartPath& step) {
  consulting_->destination.place.path.Extend(step);
}

void OpenWrite::SteppedToFormed(value::Formation formed, const PartPath& step) {
  switch (formed) {
    case value::Formation::kExisting:
      Stepped(step);
      return;
    case value::Formation::kNowhere:
      Settle();
      return;
    case value::Formation::kMade:
      if (Tells()) {
        consulting_->made = ElementMade::By(step);
      }
      Settle();
      return;
  }
  throw InternalError("OpenWrite: unknown formation of an element");
}

void OpenWrite::Announce(const PartPath& further, CopyOriginal copy) {
  const DestinationPlace& place = consulting_->destination.place;
  NoteAccumulated(place.operations->before_modify(
      place.object, place.path.Join(further), copy));
}

void OpenWrite::AnnounceBits(
    value::IntegralView live, value::BitPositions bits) {
  const DestinationPlace& place = consulting_->destination.place;
  NoteAccumulated(place.operations->before_modify_bits(
      place.object, place.path, live, bits));
}

void OpenWrite::KeepWhereItLands(CopyOriginal copy) {
  if (Announces()) {
    Announce(PartPath{}, copy);
  }
  if (Tells() && consulting_->original == nullptr) {
    consulting_->original = copy(current_runtime().StorageForEffects());
  }
}

void OpenWrite::KeepWhereWatchedInside(CopyOriginal copy) {
  if (WatchedInside()) {
    consulting_->original = copy(current_runtime().StorageForEffects());
  }
}

void OpenWrite::Moved(std::int64_t begin, std::int64_t end) {
  if (!Tells() || consulting_->original != nullptr) {
    return;
  }
  if (begin == end) {
    Settle();
    return;
  }
  Landed(Change::Elements(PositionRun{.first = begin, .count = end - begin}));
}

void OpenWrite::Landed(const Change& change) {
  if (Tells()) {
    Settle();
    Tell(change);
  }
}

// An overridden write hands the variable what it left. Any other tells what a
// step made, or what the part it landed on now holds against what was kept of
// it, where nothing told what the write did already.
void OpenWrite::End() {
  Consulting& consulting = *consulting_;
  if (consulting.destination.overridden != nullptr) {
    consulting.destination.overridden->Apply();
    return;
  }
  if (consulting.made.has_value()) {
    Tell(consulting.made->ChangeMade());
    return;
  }
  if (consulting.original == nullptr) {
    return;
  }
  if (const std::optional<Change> change = consulting.original->Changed()) {
    Landed(*change);
  }
}

// Every modification a write announces is the part it tells of or a part
// holding it, announced in the interval open at that moment, so the answers
// cannot differ within one write: either the interval holds an original
// holding the part told of, or no original was kept at all.
void OpenWrite::NoteAccumulated(bool accumulated) {
  if (consulting_->accumulated.value_or(accumulated) != accumulated) {
    throw InternalError(
        "OpenWrite: modifications of one write answer differently whether an "
        "interval accumulated them -- please report this as a bug");
  }
  consulting_->accumulated = accumulated;
}

void OpenWrite::Tell(const Change& change) {
  const DestinationPlace& place = consulting_->destination.place;
  place.operations->tell(
      place.object, place.path, change,
      consulting_->accumulated.value_or(false));
}

void OpenWrite::Settle() {
  DestinationPlace& place = consulting_->destination.place;
  place.watched = false;
  place.keeps_originals = false;
}

}  // namespace lyra::runtime
