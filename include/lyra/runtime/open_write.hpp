#pragma once

#include <cstdint>
#include <memory>
#include <optional>
#include <variant>

#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/value/formation.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

// What a step did to an array whose size changes where forming the element it
// names made it (LRM 7.8.7, 7.10.1): the new element is the only one that
// changed -- the one at `element`, or none in particular where it has no
// position.
struct ElementMade {
  std::optional<PositionRun> element;

  // The element `step` names, or none in particular where the step names no
  // position (LRM 7.8.7).
  [[nodiscard]] static auto By(const PartPath& step) -> ElementMade;

  [[nodiscard]] auto ChangeMade() const -> Change {
    return Change::Elements(element);
  }
};

// What a step into an element did, which a write of what it reached tells: the
// element was there already; the step names none, so what it reaches belongs to
// nothing (LRM 7.4.5); or forming the element made it.
struct ElementThere {};
struct ElementNowhere {};
using StepFormed = std::variant<ElementThere, ElementNowhere, ElementMade>;

// What the step `step` into an element did, which `formed` is the array's own
// account of.
[[nodiscard]] auto StepFormedAt(value::Formation formed, const PartPath& step)
    -> StepFormed;

// A write a procedural continuous assignment overrides (LRM 10.6), in the hands
// of whoever knows what the variable holds: where the write lands, and handing
// the variable what it left once it is over.
class OverriddenWrite {
 public:
  OverriddenWrite();
  OverriddenWrite(const OverriddenWrite&) = delete;
  auto operator=(const OverriddenWrite&) -> OverriddenWrite& = delete;
  OverriddenWrite(OverriddenWrite&&) = delete;
  auto operator=(OverriddenWrite&&) -> OverriddenWrite& = delete;
  virtual ~OverriddenWrite();

  [[nodiscard]] virtual auto LandsIn() -> void* = 0;
  virtual void Apply() = 0;
};

// What a write asks of the kind of place it is a write of -- a variable, an
// object holding a property, the net a driver decides -- each handed the place
// and the path within it of the part meant.
struct WriteDestinationOperations {
  // Tells whoever waits on the place that the write changed the part, `change`
  // saying what it did to it and `accumulated` whether the open interval
  // accumulated the write (LRM 4.3).
  void (*tell)(
      void* place, const PartPath& part, const Change& change,
      bool accumulated);
  // Whether a wait watches something inside the part.
  bool (*watched_inside)(void* place, const PartPath& part);
  // The part is about to be modified, so the place keeps what it held, which
  // `copy` copies, where a per-interval observer watches it (LRM 9.2.2.2) or
  // something samples it (LRM 16.5.1); answers whether the open interval
  // accumulated the modification. The second is asked of bits of an integral
  // value, whose words `live` names.
  bool (*before_modify)(void* place, const PartPath& part, CopyOriginal copy);
  bool (*before_modify_bits)(
      void* place, const PartPath& part, value::IntegralView live,
      value::BitPositions bits);
};

// The place a write is a write of, and the path within it of the part written.
// A place nothing waits on tells nobody, and one that keeps no originals is
// told nothing before it is modified; storage nothing is told about is of no
// place, which has no operations.
struct DestinationPlace {
  void* object = nullptr;
  const WriteDestinationOperations* operations = nullptr;
  PartPath path{};
  bool watched = false;
  bool keeps_originals = false;
};

// Where a write with something to consult goes: the storage it lands in, and
// the place that is a part of. An overridden write lands where `overridden`
// says and has nothing to do with the place before it is over.
//
// Its special members are the library's: a unit opening a write makes one, and
// a definition written here would be compiled again by each such unit.
struct WriteDestination {
  WriteDestination(void* storage, const DestinationPlace& place);
  explicit WriteDestination(std::unique_ptr<OverriddenWrite> overridden);
  WriteDestination(const WriteDestination&) = delete;
  auto operator=(const WriteDestination&) -> WriteDestination& = delete;
  WriteDestination(WriteDestination&&) noexcept;
  auto operator=(WriteDestination&&) -> WriteDestination& = delete;
  ~WriteDestination();

  void* storage;
  DestinationPlace place;
  std::unique_ptr<OverriddenWrite> overridden;
};

// A write of the whole value of a part that whoever waits on it may have to be
// told of (LRM 4.3), each question asked once the one before it leaves it open.
// A value the part holds already changes nothing: `identical` compares the two,
// first where `kComparedInPlace` says the value lies where it is held, and
// otherwise only where `watched` answers that someone waits, which it is asked
// once and before anything changes. `announce` then announces the modification,
// and the value is written by `assign`, or by `replace`, which tells whoever
// waits what became of the part.
template <
    bool kComparedInPlace, class Identical, class Watched, class Announce,
    class Assign, class Replace>
[[gnu::always_inline]] inline void SetIfChanged(
    Identical identical, Watched watched, Announce announce, Assign assign,
    Replace replace) {
  if constexpr (kComparedInPlace) {
    if (identical()) {
      return;
    }
  }
  const bool told = watched();
  if constexpr (!kComparedInPlace) {
    if (told && identical()) {
      return;
    }
  }
  announce();
  if (told) {
    replace();
  } else {
    assign();
  }
}

class OpenWrite;

// A place designated within a write in progress, in a form a caller that names
// no C++ type can hold: the write, and where the place lies. It borrows the
// write, so it ends with nothing to do. The steps a write takes, giving the
// part they reach a value, and landing there to change it otherwise are handed
// one; each step answers with the next.
struct ErasedDesignation {
  OpenWrite* write;
  void* at;
};

// One write in progress into part of what a place holds (LRM 11.5.1), and what
// it has learned so far about whether the write changed it (LRM 4.3). The
// write reaches the place's own storage and lands where its steps lead, so it
// disturbs nothing else, it is visible to everything reading the place from
// the moment it lands (LRM 13.5.2), and a second write open over the same
// place cannot be overwritten by this one ending. What it did there is learned
// in three ways, whichever comes first settling the answer:
//
//   - a step that forms the part it reaches can change the place by forming it
//     -- an element made by being written (LRM 7.8.7, 7.10.1) -- or reach no
//     part of it at all, where an invalid index makes the write ignored
//     (LRM 7.4.5), and either answers the question whatever is written;
//   - a write that is handed what the part, bits of it or a run of its elements
//     is to hold compares the two as it writes, except that where a wait
//     watches inside a fixed-size array a run is written into, the array is
//     kept and compared whole;
//   - otherwise what changes the part says nothing of what it did, as a method
//     of its value does not, so the part is compared with what it held before,
//     kept only while something reads the answer.
//
// The answer reaches the place once.
//
// A write with nothing to consult -- nothing waits on the place, it keeps
// nothing of what it held, and nothing overrides the write -- is where the
// storage lies and nothing else: each step reaches its part as a read does,
// and the store is all it does. Only the test for that stands where a write is
// opened, stepped, landed or ended; what any other write does there is the
// library's, and none of it depends on the type of the value written.
class OpenWrite {
 public:
  [[gnu::always_inline]] explicit OpenWrite(void* storage) : storage_(storage) {
  }
  explicit OpenWrite(WriteDestination destination);

  // Opens a write in `out`: into `storage` alone where `quiet` says it has
  // nothing to consult, and otherwise to the destination `destination_of`
  // answers, which only such a write asks.
  template <class DestinationOf>
  [[gnu::always_inline]] static auto OpenIn(
      void* out, bool quiet, void* storage, DestinationOf destination_of)
      -> OpenWrite* {
    if (quiet) [[likely]] {
      return std::construct_at(static_cast<OpenWrite*>(out), storage);
    }
    return std::construct_at(static_cast<OpenWrite*>(out), destination_of());
  }

  OpenWrite(const OpenWrite&) = delete;
  auto operator=(const OpenWrite&) -> OpenWrite& = delete;
  OpenWrite(OpenWrite&&) = delete;
  auto operator=(OpenWrite&&) -> OpenWrite& = delete;

  [[gnu::always_inline]] ~OpenWrite() {
    if (consulting_ != nullptr) [[unlikely]] {
      End();
    }
  }

  // Where the storage the write was opened on lies, or, for an overridden
  // write, where the write lands instead.
  [[nodiscard, gnu::always_inline]] auto Storage() const -> void* {
    return storage_;
  }
  // The whole of it, designated within this write.
  [[nodiscard, gnu::always_inline]] auto Whole() -> ErasedDesignation {
    return ErasedDesignation{.write = this, .at = storage_};
  }

  // Whether what the write does to the part it lands on is still to be told:
  // something reads the answer, and nothing has given it already.
  [[nodiscard, gnu::always_inline]] auto Tells() const -> bool {
    return consulting_ != nullptr && consulting_->destination.place.watched;
  }
  // Whether a modification the write is still to make has to be announced: the
  // place keeps originals of what is modified, and nothing settled the write.
  [[nodiscard, gnu::always_inline]] auto Announces() const -> bool {
    return consulting_ != nullptr &&
           consulting_->destination.place.keeps_originals;
  }
  // Whether the steps the write takes are followed: where it lands is what it
  // tells of, and what it announces.
  [[nodiscard, gnu::always_inline]] auto FollowsSteps() const -> bool {
    return Tells() || Announces();
  }
  // Whether a wait watches something inside the part the steps reached, asked
  // of a write that tells.
  [[nodiscard]] auto WatchedInside() const -> bool;

  // The write went on to a part of the one it had reached, by `step`, which
  // only a write whose steps are followed is told.
  void Stepped(const PartPath& step);
  // The write went on to an element of the part it had reached, which forming
  // did `formed` to, by the step `step_of` makes.
  template <class StepOf>
  [[gnu::always_inline]] void SteppedToElement(
      value::Formation formed, StepOf step_of) {
    if (consulting_ != nullptr) [[unlikely]] {
      SteppedToElementConsulting(formed, step_of);
    }
  }

  // Announces that the part the steps so far reached, or the one `further`
  // leads to from it, which `copy` copies, is about to be modified. A write a
  // step settled has modified only what that step announced, or lands where no
  // read reaches (LRM 7.4.5), and an overridden write modifies the place only
  // once it is over, so neither announces anything.
  template <class Copy>
  [[gnu::always_inline]] void BeforeModify(Copy copy) {
    if (Announces()) [[unlikely]] {
      Announce(PartPath{}, CopyOriginal(copy));
    }
  }
  template <class Copy>
  [[gnu::always_inline]] void BeforeModify(const PartPath& further, Copy copy) {
    if (Announces()) [[unlikely]] {
      Announce(further, CopyOriginal(copy));
    }
  }
  // The same of the bits `bits` of the integral value the steps so far
  // reached, whose words `live` names.
  [[gnu::always_inline]] void BeforeModifyBits(
      value::IntegralView live, value::BitPositions bits) {
    if (Announces()) [[unlikely]] {
      AnnounceBits(live, bits);
    }
  }

  // Gives the part the steps reached, which `copy` copies, a value: `identical`
  // compares the two, `assign` writes it, and `replace` writes it and hands
  // what became of the part to the function it is given. A part a step made is
  // told as made, whatever it is given, and what an index names nothing of
  // takes the value untold (LRM 7.4.5).
  template <
      bool kComparedInPlace, class Identical, class Copy, class Assign,
      class Replace>
  [[gnu::always_inline]] void Set(
      Identical identical, Copy copy, Assign assign, Replace replace) {
    SetIfChanged<kComparedInPlace>(
        identical, [&] { return Tells(); }, [&] { BeforeModify(copy); }, assign,
        [&] { replace([&](const Change& change) { Landed(change); }); });
  }

  // The part the steps reached, which `copy` copies, is about to be changed by
  // what says nothing of what it did: what the part held is announced, and kept
  // where the answer is still wanted.
  template <class Copy>
  [[gnu::always_inline]] void Land(Copy copy) {
    if (consulting_ != nullptr) [[unlikely]] {
      LandConsulting(copy);
    }
  }
  // A run of the elements of a fixed-size array, the part the steps reached,
  // which `copy` copies, is about to be written over. The positions the run
  // changes say nothing of what an element held, so where a wait watches inside
  // the array it is kept whole and each element is told what became of it.
  template <class Copy>
  [[gnu::always_inline]] void KeepForARun(Copy copy) {
    if (Tells()) {
      KeepWhereWatchedInside(CopyOriginal(copy));
    }
  }

  // A write of a run of elements of the part reached (LRM 7.6) changed those
  // from `begin` to one before `end`, none where the two are the same, which
  // is all it does to the part. A write that kept the part tells what it finds
  // comparing instead.
  void Moved(std::int64_t begin, std::int64_t end);
  // The part landed on is not what it was, and `change` says what became of
  // it.
  void Landed(const Change& change);

 private:
  // What a write with something to consult learns and keeps. Once the write is
  // settled its place is neither watched nor keeping originals, so it tells and
  // announces nothing more.
  struct Consulting {
    explicit Consulting(WriteDestination destination);
    Consulting(const Consulting&) = delete;
    auto operator=(const Consulting&) -> Consulting& = delete;
    Consulting(Consulting&&) = delete;
    auto operator=(Consulting&&) -> Consulting& = delete;
    ~Consulting();

    // Its path is that of the part the steps taken so far reached.
    WriteDestination destination;
    // Whether the open interval accumulated what the write announced, none
    // where it announced nothing.
    std::optional<bool> accumulated;
    // The element a step made, told once the write is over, when the element
    // holds what is written there.
    std::optional<ElementMade> made;
    // What the part landed on held before the write.
    OwnedOriginal original;
  };

  // What a write with something to consult does at a step and where it lands.
  // Each is a call, since a step is made part of the code around it only while
  // it is small, and most writes have nothing to consult.
  template <class StepOf>
  [[gnu::noinline]] void SteppedToElementConsulting(
      value::Formation formed, StepOf step_of) {
    if (FollowsSteps()) {
      SteppedToFormed(formed, step_of());
    }
  }
  template <class Copy>
  [[gnu::noinline]] void LandConsulting(Copy copy) {
    if (FollowsSteps()) {
      KeepWhereItLands(CopyOriginal(copy));
    }
  }

  void SteppedToFormed(value::Formation formed, const PartPath& step);
  void Announce(const PartPath& further, CopyOriginal copy);
  void AnnounceBits(value::IntegralView live, value::BitPositions bits);
  void KeepWhereItLands(CopyOriginal copy);
  void KeepWhereWatchedInside(CopyOriginal copy);
  void End();

  void NoteAccumulated(bool accumulated);
  void Tell(const Change& change);
  void Settle();

  void* storage_ = nullptr;
  // What the write consults, null where that is nothing, which is what each
  // step of it asks first.
  Consulting* consulting_ = nullptr;
  // Room for that.
  std::optional<Consulting> room_;
};

}  // namespace lyra::runtime
