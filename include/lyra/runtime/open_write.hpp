#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <utility>

#include "lyra/runtime/value_handle.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/value/kept_copy.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/wide.hpp"

namespace lyra::runtime {

class OpenWrite;

// A place designated within a write in progress, in a form a caller that names
// no C++ type can hold: the write, and where the place lies. It borrows the
// write, so it ends with nothing to do. The steps a write takes, and landing
// it, are handed one; each step answers with the next.
struct ErasedDesignation {
  OpenWrite* write;
  void* at;
};

// A write in progress into the storage a capability wrapper stands for (LRM
// 11.5.1), held by whoever writes for as long as the write lasts. It is the
// write bracket a wrapper opens, in a form a caller that names no C++ type can
// hold: the caller gives it storage, designates the whole of the wrapper's
// contents within it, takes steps into parts from there, lands it, writes
// whatever it writes there, and ends it once the write is over -- which is
// when the wrapper is told, once, whether the write changed it.
//
// A write with nothing to consult -- nothing waits on the wrapper, it keeps
// nothing of what it held, and nothing holds its writes aside -- is where the
// contents lie and nothing else: each step reaches its part as a read does,
// landing is that part, and ending it does nothing. Every other write holds the
// bracket its wrapper opened, and which wrapper it is, and the value the write
// lands on as it was before, are the bracket's own business and held inside it.
// So one object serves every wrapper and every value, and what it costs is what
// the bracket costs: what is kept of the part landed on, only where something
// reads the answer and no step has given it already.
class OpenWrite {
 public:
  // Opens a write in `out`: on `storage` alone where `quiet` says it has
  // nothing to consult, and otherwise through the bracket opened on the sink
  // `sink_of` makes, which only such a write makes. Only the test stands where
  // the write is opened.
  template <class SinkOf>
  [[gnu::always_inline]] static auto OpenIn(
      void* out, bool quiet, void* storage, SinkOf sink_of) -> OpenWrite* {
    if (quiet) [[likely]] {
      return std::construct_at(static_cast<OpenWrite*>(out), storage);
    }
    return OpenConsultingIn(out, sink_of);
  }

  explicit OpenWrite(void* storage) : storage_(storage) {
  }

  template <MutationSink Sink>
  explicit OpenWrite(Sink sink) {
    consulting_ = &room_.emplace(
        Consulting{
            .bracket = {},
            .landing = {},
            .bracket_of = &kBracketOf<Sink>,
            .landing_of = nullptr});
    std::construct_at(
        Bracket<Sink>(BracketRoom()),
        typename WriteBracket<Sink>::SinkToConsult{.sink = std::move(sink)});
    storage_ = consulting_->bracket_of->storage(BracketRoom());
  }

  OpenWrite(const OpenWrite&) = delete;
  auto operator=(const OpenWrite&) -> OpenWrite& = delete;
  OpenWrite(OpenWrite&&) = delete;
  auto operator=(OpenWrite&&) -> OpenWrite& = delete;

  [[gnu::always_inline]] ~OpenWrite() {
    if (consulting_ != nullptr) [[unlikely]] {
      EndConsulting();
    }
  }

  // How far into a write lie the address its contents are reached at and the
  // address of what it consults, for a compiler making a step of the write
  // where it stands.
  static constexpr auto StorageOffset() -> std::size_t {
    return offsetof(OpenWrite, storage_);
  }
  static constexpr auto ConsultingOffset() -> std::size_t {
    return offsetof(OpenWrite, consulting_);
  }

  // The whole of the wrapper's contents, designated within this write.
  [[nodiscard, gnu::always_inline]] auto Whole() -> ErasedDesignation {
    return ErasedDesignation{.write = this, .at = storage_};
  }

  // The write went on to an element of the part it had reached, which forming
  // did `formed` to, by the step `step_of` makes. A write with nothing to
  // consult asks neither, and only that test stands where the step is taken.
  template <class StepOf>
  [[gnu::always_inline]] void SteppedToElement(
      value::Formation formed, StepOf step_of) {
    if (consulting_ == nullptr) [[likely]] {
      return;
    }
    TellSteppedToElement(formed, step_of);
  }

  // The write went on to a part of the one it had reached, by `step`.
  void Stepped(const PartPath& step) {
    consulting_->bracket_of->stepped(BracketRoom(), step);
  }

  // A write of a run of elements changed those from `begin` to one before
  // `end`, none where the two are the same. A write that kept the array the
  // run is written over tells what it finds comparing that instead.
  void Moved(std::int64_t begin, std::int64_t end) {
    if (consulting_ == nullptr || consulting_->landing_of != nullptr) {
      return;
    }
    consulting_->bracket_of->moved(BracketRoom(), begin, end);
  }

  // A run of the elements of `part`, a fixed-size array laid out by `type`,
  // is about to be written over. Where a wait watches inside it, the write
  // keeps it whole from before, since the positions the run changed say
  // nothing of what an element held, and tells each element what became of
  // it. It announces nothing itself; what the run modifies is announced
  // element by element.
  void KeepForARun(const value::ValueType& type, void* part) {
    if (consulting_ == nullptr ||
        !consulting_->bracket_of->watched_inside(BracketRoom())) {
      return;
    }
    std::construct_at(Landing<LaidOutLanding>(LandingRoom()), type, part);
    consulting_->landing_of = &kLaidOutLandingOf;
  }

  // Whether the write tells what it did, so what it lands on is worth keeping
  // from before it; and the bits a write moved, told by a write into some bits
  // of a packed value, which keeps and compares those bits itself. The second
  // is told only to a write the first said tells.
  [[nodiscard, gnu::always_inline]] auto Tells() -> bool {
    return consulting_ != nullptr &&
           consulting_->bracket_of->undecided(BracketRoom());
  }
  void Landed(const Change& change) {
    consulting_->bracket_of->landed(BracketRoom(), change);
  }

  // Whether a modification the write is still to make has to be announced: the
  // place keeps what it held, for a per-interval observer or a sampled read.
  [[nodiscard, gnu::always_inline]] auto Announces() -> bool {
    return consulting_ != nullptr &&
           consulting_->bracket_of->announces(BracketRoom());
  }

  // Whether the steps the write takes are followed, which one that tells or
  // announces where it lands asks. A step is told only to such a write.
  [[nodiscard, gnu::always_inline]] auto FollowsSteps() -> bool {
    return consulting_ != nullptr &&
           consulting_->bracket_of->follows_steps(BracketRoom());
  }

  // Announces that the part `further` leads to from the part the steps so far
  // reached, which `copy` copies, is about to be modified, so the place keeps
  // what it held there where a per-interval observer watches it (LRM 9.2.2.2)
  // or something samples it (LRM 16.5.1). A write of any other asks only
  // that.
  template <class Copy>
  [[gnu::always_inline]] void BeforeModify(const PartPath& further, Copy copy) {
    if (Announces()) [[unlikely]] {
      Announce(further, copy);
    }
  }
  // The same of the part the steps so far reached, of a type known here, of
  // one laid out by `type`, and of an integral value wider than a word; the
  // path to it is made only where the write announces.
  template <value::LyraValue Part>
  [[gnu::always_inline]] void BeforeModifyPart(Part& part) {
    if (Announces()) [[unlikely]] {
      Announce(PartPath{}, [&](EffectStorage& into) {
        return NewOriginal<ValueOriginal<Part>>(into, part);
      });
    }
  }
  [[gnu::always_inline]] void BeforeModifyLaidOut(
      const value::ValueType& type, void* part) {
    if (Announces()) [[unlikely]] {
      Announce(PartPath{}, [&](EffectStorage& into) {
        return NewOriginal<LaidOutOriginal>(into, type, part);
      });
    }
  }
  // The same of the part `further` leads to from there, laid out by `type`.
  [[gnu::always_inline]] void BeforeModifyLaidOut(
      const value::ValueType& type, void* part, const PartPath& further) {
    BeforeModify(further, [&](EffectStorage& into) {
      return NewOriginal<LaidOutOriginal>(into, type, part);
    });
  }
  template <value::HeldAsWords Wide>
  [[gnu::always_inline]] void BeforeModifyWide(Wide part) {
    if (Announces()) [[unlikely]] {
      Announce(PartPath{}, [&](EffectStorage& into) {
        return NewOriginal<WordsOriginal<Wide>>(into, part);
      });
    }
  }
  // The same of the bits `bits` of the integral value the steps so far
  // reached, whose words `live` names: only the words they lie in.
  [[gnu::always_inline]] void BeforeModifyBits(
      value::IntegralView live, value::BitPositions bits) {
    if (Announces()) [[unlikely]] {
      consulting_->bracket_of->before_modify_bits(BracketRoom(), live, bits);
    }
  }

  // The write lands on `part`, whose value from before the write is kept where
  // the answer is still wanted. A write with nothing to consult is asked that
  // once and nothing more, here and in each landing below.
  template <typename Part>
  void Land(Part& part) {
    if (consulting_ == nullptr) [[likely]] {
      return;
    }
    BeforeModifyPart(part);
    if (!Tells()) {
      return;
    }
    std::construct_at(Landing<PartLanding<Part>>(LandingRoom()), part);
    consulting_->landing_of = &kLandingOf<Part>;
  }

  // The same, for a value laid out by its type where it lies, which is its
  // bytes and nothing that says what they are: `type` states it. Its value
  // from before the write is a value of its own.
  void LandLaidOut(const value::ValueType& type, void* part) {
    if (consulting_ == nullptr) [[likely]] {
      return;
    }
    BeforeModifyLaidOut(type, part);
    if (!Tells()) {
      return;
    }
    std::construct_at(Landing<LaidOutLanding>(LandingRoom()), type, part);
    consulting_->landing_of = &kLaidOutLandingOf;
  }

  // The same, for an integral value wider than a word where it lies, which is
  // its bytes too: `part` names them with how wide the value is. What is kept
  // of it is the bits it held, so the write tells which moved.
  template <value::HeldAsWords Wide>
  void LandWide(Wide part) {
    if (consulting_ == nullptr) [[likely]] {
      return;
    }
    BeforeModifyWide(part);
    if (!Tells()) {
      return;
    }
    std::construct_at(Landing<WideLanding<Wide>>(LandingRoom()), part);
    consulting_->landing_of = &kWideLandingOf<Wide>;
  }

 private:
  // Room for the largest bracket any wrapper opens: the wrapper, a reference
  // to its storage, what the write has learned, and a copy of the storage for
  // an overridden write to land in.
  static constexpr std::size_t kBracketCapacity = 272;
  // Room for what a write keeps of the largest part it lands on, beside where
  // the part lies.
  static constexpr std::size_t kLandingCapacity = 176;

  // What the room holds, asked of the bracket one wrapper opened there.
  struct BracketOf {
    void* (*storage)(void* room);
    bool (*undecided)(void* room);
    bool (*watched_inside)(void* room);
    bool (*announces)(void* room);
    bool (*follows_steps)(void* room);
    void (*formed)(void* room, const StepFormed& formed);
    void (*stepped)(void* room, const PartPath& step);
    void (*moved)(void* room, std::int64_t begin, std::int64_t end);
    void (*landed)(void* room, const Change& change);
    void (*before_modify)(
        void* room, const PartPath& further, CopyOriginal copy);
    void (*before_modify_bits)(
        void* room, value::IntegralView live, value::BitPositions bits);
    void (*end)(void* room);
  };

  // What the landing room holds, asked of the part one write landed on. Ending
  // it tells the bracket what the landing found.
  struct LandingOf {
    void (*end)(void* room, const BracketOf& bracket_of, void* bracket);
  };

  // What a write with something to consult holds: the bracket its wrapper
  // opened, what it keeps of the part it lands on, and what each room holds.
  struct Consulting {
    alignas(void*) std::array<std::byte, kBracketCapacity> bracket;
    alignas(void*) std::array<std::byte, kLandingCapacity> landing;
    const BracketOf* bracket_of;
    const LandingOf* landing_of;
  };

  template <class SinkOf>
  [[gnu::noinline]] static auto OpenConsultingIn(void* out, SinkOf sink_of)
      -> OpenWrite* {
    return std::construct_at(static_cast<OpenWrite*>(out), sink_of());
  }

  // The announcement a modification owes, made once the write found it
  // announces at all.
  template <class Copy>
  [[gnu::noinline]] void Announce(const PartPath& further, Copy copy) {
    consulting_->bracket_of->before_modify(
        BracketRoom(), further, CopyOriginal(copy));
  }

  // Tells the bracket what forming did and, where it still follows them, the
  // step.
  template <class StepOf>
  [[gnu::noinline]] void TellSteppedToElement(
      value::Formation formed, StepOf step_of) {
    const PartPath step = step_of();
    consulting_->bracket_of->formed(BracketRoom(), StepFormedAt(formed, step));
    if (FollowsSteps()) {
      Stepped(step);
    }
  }

  // Ends a write with something to consult: what the landing found is told to
  // the bracket, and the bracket ends.
  [[gnu::noinline]] void EndConsulting() {
    if (consulting_->landing_of != nullptr) {
      consulting_->landing_of->end(
          consulting_->landing.data(), *consulting_->bracket_of, BracketRoom());
    }
    consulting_->bracket_of->end(BracketRoom());
  }

  [[nodiscard]] auto BracketRoom() -> void* {
    return consulting_->bracket.data();
  }

  template <MutationSink Sink>
  static auto Bracket(void* room) -> WriteBracket<Sink>* {
    static_assert(sizeof(WriteBracket<Sink>) <= kBracketCapacity);
    static_assert(alignof(WriteBracket<Sink>) <= alignof(void*));
    return static_cast<WriteBracket<Sink>*>(room);
  }

  template <MutationSink Sink>
  static constexpr BracketOf kBracketOf{
      .storage = [](void* room) -> void* {
        return HandleTo(Bracket<Sink>(room)->Storage());
      },
      .undecided = [](void* room) -> bool {
        return Bracket<Sink>(room)->Tells();
      },
      .watched_inside = [](void* room) -> bool {
        return Bracket<Sink>(room)->WatchedInside();
      },
      .announces = [](void* room) -> bool {
        return Bracket<Sink>(room)->Announces();
      },
      .follows_steps = [](void* room) -> bool {
        return Bracket<Sink>(room)->FollowsSteps();
      },
      .formed =
          [](void* room, const StepFormed& formed) {
            Bracket<Sink>(room)->Formed(formed);
          },
      .stepped =
          [](void* room, const PartPath& step) {
            Bracket<Sink>(room)->Stepped(step);
          },
      .moved = [](void* room, std::int64_t begin,
                  std::int64_t end) { Bracket<Sink>(room)->Moved(begin, end); },
      .landed =
          [](void* room, const Change& change) {
            Bracket<Sink>(room)->Landed(change);
          },
      .before_modify =
          [](void* room, const PartPath& further, CopyOriginal copy) {
            Bracket<Sink>(room)->BeforeModify(further, copy);
          },
      .before_modify_bits =
          [](void* room, value::IntegralView live, value::BitPositions bits) {
            Bracket<Sink>(room)->BeforeModifyBits(live, bits);
          },
      .end =
          [](void* room) {
            WriteBracket<Sink>* bracket = Bracket<Sink>(room);
            bracket->End();
            std::destroy_at(bracket);
          }};

  // The part a write landed on, and what it keeps of it from before the write.
  template <typename Part>
  struct PartLanding {
    explicit PartLanding(Part& landed) : part(&landed), kept(landed) {
    }
    Part* part;
    WriteOriginal<Part> kept;
  };

  // A part whose type the library is handed keeps its value from before the
  // write aside, as the C++ backend's write keeps a part of a type it knows.
  struct LaidOutLanding {
    LaidOutLanding(const value::ValueType& type, void* landed)
        : part(landed), kept(type, landed) {
    }

    void* part;
    value::KeptCopy kept;
  };

  template <value::HeldAsWords Wide>
  struct WideLanding {
    explicit WideLanding(Wide landed) : part(landed), kept(landed) {
    }
    Wide part;
    WriteOriginal<Wide> kept;
  };

  template <typename Kept>
  static auto Landing(void* room) -> Kept* {
    static_assert(sizeof(Kept) <= kLandingCapacity);
    static_assert(alignof(Kept) <= alignof(void*));
    return static_cast<Kept*>(room);
  }
  [[nodiscard]] auto LandingRoom() -> void* {
    return consulting_->landing.data();
  }

  template <typename Part>
  static constexpr LandingOf kLandingOf{
      .end = [](void* room, const BracketOf& bracket_of, void* bracket) {
        auto* landing = Landing<PartLanding<Part>>(room);
        if (const std::optional<Change> change =
                landing->kept.ChangeTo(*landing->part)) {
          bracket_of.landed(bracket, *change);
        }
        std::destroy_at(landing);
      }};

  static constexpr LandingOf kLaidOutLandingOf{
      .end = [](void* room, const BracketOf& bracket_of, void* bracket) {
        auto* landing = Landing<LaidOutLanding>(room);
        if (const std::optional<Change> change = Change::Between(
                landing->kept.Type(), landing->kept.Bytes(), landing->part)) {
          bracket_of.landed(bracket, *change);
        }
        std::destroy_at(landing);
      }};

  template <value::HeldAsWords Wide>
  static constexpr LandingOf kWideLandingOf{
      .end = [](void* room, const BracketOf& bracket_of, void* bracket) {
        auto* landing = Landing<WideLanding<Wide>>(room);
        if (const std::optional<Change> change =
                landing->kept.ChangeTo(landing->part)) {
          bracket_of.landed(bracket, *change);
        }
        std::destroy_at(landing);
      }};

  // Where the contents of the wrapper lie, or, for an overridden write, where
  // the write lands instead.
  void* storage_ = nullptr;
  // What the write consults, null where that is nothing, which is what each
  // step of it asks first.
  Consulting* consulting_ = nullptr;
  // Room for that, left as it lies by a write with nothing to consult.
  std::optional<Consulting> room_;
};

}  // namespace lyra::runtime
