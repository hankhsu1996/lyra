#pragma once

#include <cstddef>
#include <memory>
#include <new>
#include <optional>
#include <vector>

#include "lyra/base/time.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/layout.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

// What a place something samples held in the Preponed region of the time slot
// that last modified it (LRM 16.5.1, 4.4.2.1): a second value of the place's
// type, laid out as the place's own is, and the slot it answers for. A read in
// that slot answers from it, as far into it as the part read lies into the
// place; a read in any other slot answers from the place itself, which nothing
// has modified since that slot began.
//
// Keeping it costs a copy of each part a slot modifies, made by the next slot
// that modifies the place: each modification records its part, and the first
// modification of a later slot copies every part recorded since the last copy
// into the image before recording its own. A part no slot modified since then
// holds the same in both, so copying more than was written changes nothing: a
// path standing for more storage than it names, a part holding another, and a
// part recorded twice each cost a copy and nothing else.
//
// What is recorded is runs of positions, the bits of a packed value or the
// elements or members of any other: a modification of positions that meet the
// run recorded last extends it, and the runs of one value that meet are joined
// whenever the record fills. So a pass writing each element of an array records
// one run, a pass writing part of each element records a run for each, and the
// record holds a bounded multiple of the runs a slot modifies however many
// writes reach them.
//
// The image lies right behind this object, in the one allocation both are made
// in, since the first modification of a slot reads the one and writes the
// other.
class PreponedSnapshot {
 public:
  // The image of the value of `type` lying at `live`, copied from it now,
  // answering for the slot `held_for`: none, where the first modification
  // copies the place whole before anything is read from the image, or the
  // current one, where what the place holds now is what it held in that slot's
  // Preponed region.
  [[nodiscard]] static auto Make(
      const value::ValueType& type, const void* live,
      std::optional<SimTime> held_for) -> std::unique_ptr<PreponedSnapshot>;

  PreponedSnapshot(const PreponedSnapshot&) = delete;
  auto operator=(const PreponedSnapshot&) -> PreponedSnapshot& = delete;
  PreponedSnapshot(PreponedSnapshot&&) = delete;
  auto operator=(PreponedSnapshot&&) -> PreponedSnapshot& = delete;

  // Ends `ended` and gives back the allocation, whose alignment only the
  // image's type tells, so it is read before the object ends.
  static void operator delete(
      PreponedSnapshot* ended, std::destroying_delete_t destroying) noexcept;

  // Asked by every modification of the part at `at`, immediately before it
  // changes the part, in the slot `now`.
  void BeforeModify(const PartPath& at, SimTime now);
  // The same of the bits `bits` of the integral value at `at`: of one held as
  // 64-bit words only the words they lie in are copied, so a write of a few
  // bits of a wide value costs those few.
  void BeforeModifyBits(
      const PartPath& at, value::BitPositions bits, SimTime now);

  // Has the slot `now` find that the place held in its Preponed region the
  // value lying at `preponed`, whatever the place has held in the slot since.
  void Answer(const void* preponed, SimTime now);

  // Whether the storage at `live` lies within the place.
  [[nodiscard]] auto Contains(const void* live) const -> bool {
    return value::OffsetWithin(live_, type_->Size(), live).has_value();
  }

  // Whether the image is what the place held in the Preponed region of the slot
  // `now`; where it is not, the place holds that itself.
  [[nodiscard]] auto AnswersFor(SimTime now) const -> bool {
    return held_for_ == now;
  }

  // Where what the part lying at `live`, within the place, held in the
  // Preponed region of the slot `now` lies.
  [[nodiscard]] auto Preponed(const void* live, SimTime now) const -> const
      void* {
    if (!AnswersFor(now)) {
      return live;
    }
    const std::optional<std::size_t> offset =
        value::OffsetWithin(live_, type_->Size(), live);
    if (!offset.has_value()) [[unlikely]] {
      ReadOutsideThePlace();
    }
    return value::Offset(Image(), *offset);
  }

 private:
  PreponedSnapshot(
      const value::ValueType& type, const void* live,
      std::optional<SimTime> held_for);
  ~PreponedSnapshot();

  // How far behind the start of this object an image of `type` lies.
  [[nodiscard]] static auto ImageOffset(const value::ValueType& type)
      -> std::size_t {
    return value::AlignTo(sizeof(PreponedSnapshot), type.Align());
  }
  // The allocation holding this object and an image of `type`.
  [[nodiscard]] static auto LayoutFor(const value::ValueType& type)
      -> support::Layout;
  [[nodiscard]] auto Image() const -> const void* {
    return value::Offset(this, ImageOffset(*type_));
  }
  [[nodiscard]] auto Image() -> void* {
    return value::Offset(this, ImageOffset(*type_));
  }

  // Brings the image up to the slot `now`, where it answers for an earlier
  // one: copies into it what the modifications since its last copy changed.
  void Refresh(SimTime now);
  void Record(const VariablePart& part);
  void JoinRunsThatMeet();
  void CopyIntoImage(const VariablePart& part);
  // A sampled read reaches only storage the place lays out itself, since an
  // element an array keeps elsewhere is named only where a sampled read
  // answers its current value (LRM 16.5.1).
  [[noreturn]] static void ReadOutsideThePlace();

  const value::ValueType* type_;
  const void* live_;
  std::optional<SimTime> held_for_;
  // Whether every part counts as modified since the image was last copied,
  // which then copies the whole.
  bool whole_ = true;
  std::vector<VariablePart> modified_;
};

}  // namespace lyra::runtime
