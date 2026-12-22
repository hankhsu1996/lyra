#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

class Observable;

// What a part of a place held before a modification first reached it since
// some moment: the start of the open interval, or of the time slot where the
// place is sampled. An interval is a span of one execution of an `always_comb`
// or `always_latch` built to coalesce its updates, cut wherever a per-interval
// observer begins or stops listening, and a procedure of the same kind is told
// the net change the interval leaves on what it reads rather than each write
// (LRM 9.2.2.2, 9.2.2.3); the original is what that change is measured from
// when the interval ends. A sampled place answers its sampled value from the
// originals of the slot (LRM 16.5.1). The part is the one a modification landed
// on, so what is kept costs what the write touched; an array whose size changes
// is kept whole. Only the typed storage that wrote it knows how to copy and
// compare what it holds, so each kind of storage keeps its own.
class PartOriginal {
 public:
  // Defined in the library: each kind of storage a unit holds builds one, and
  // a definition written here would be compiled again by each such unit.
  PartOriginal();
  PartOriginal(const PartOriginal&) = delete;
  auto operator=(const PartOriginal&) -> PartOriginal& = delete;
  PartOriginal(PartOriginal&&) = delete;
  auto operator=(PartOriginal&&) -> PartOriginal& = delete;
  virtual ~PartOriginal();

  // The net change of the part since the original was kept, measured from it
  // against what the part holds now: the bits that moved where it is a packed
  // value, the whole of it otherwise, and none where it is as it was.
  [[nodiscard]] virtual auto Changed() -> std::optional<Change> = 0;

  // Puts the original back into the part, and keeps what the part held
  // instead. Done twice it changes nothing; between the two, the part holds
  // its original, so a part enclosing it can be kept as it was.
  virtual void Exchange() = 0;

  // Where the original lies, laid out as the part is where it lies, which is
  // `Live()`, and how many bytes that layout takes there. A part lying within
  // those bytes of the part kept lies at the same offset within the original.
  [[nodiscard]] virtual auto Kept() const -> const void* = 0;
  [[nodiscard]] virtual auto Live() const -> const void* = 0;
  [[nodiscard]] virtual auto Size() const -> std::size_t = 0;
};

// Ends an original and gives its bytes back to the effect storage they came
// from. Originals are kept only for the parts modified and are all ended
// together, when the interval ends or the next slot drops them, so the bytes
// are taken again next time instead of asked of the system allocator.
struct ReleaseToEffectStorage {
  EffectStorage* storage = nullptr;
  std::size_t bytes = 0;
  std::size_t alignment = 0;

  void operator()(PartOriginal* original) const noexcept;
};

using OwnedOriginal = std::unique_ptr<PartOriginal, ReleaseToEffectStorage>;

// An original of the kind `Kind`, built from `args` in bytes `storage` hands
// out. A copy that raises gives nothing back, as an effect made in the same
// storage does not; the execution it raised in ends.
template <class Kind, class... Args>
[[nodiscard]] auto NewOriginal(EffectStorage& storage, Args&&... args)
    -> OwnedOriginal {
  void* const start = storage.Allocate(sizeof(Kind), alignof(Kind));
  return {
      std::construct_at(static_cast<Kind*>(start), std::forward<Args>(args)...),
      ReleaseToEffectStorage{
          .storage = &storage,
          .bytes = sizeof(Kind),
          .alignment = alignof(Kind)}};
}

// What bits of an integral value held before a modification first reached
// them, where a write reaches bits rather than the whole value (LRM 11.5.1):
// the words of each plane they lie in, as one run of words that grows as a
// later modification reaches words outside it. Every modification keeps the
// words it reaches first, so a word outside the run was not modified since and
// holds its original: growing takes it as it stands.
//
// What is kept costs the words from the first modified to the last, however
// wide the value, and nearly every write reaches one word, which is kept with
// no storage of its own.
class BitsOriginal {
 public:
  explicit BitsOriginal(value::IntegralView live);

  // Keeps what the words `bits`, which lie inside the value, held before the
  // modification that reaches them changes them.
  void Keep(value::BitPositions bits);

  // The net change of the bits since they were kept: none where they are as
  // they were.
  [[nodiscard]] auto Changed() -> std::optional<Change>;

  // Puts the original words back into the value, and keeps what it held
  // instead, as `PartOriginal::Exchange` does of a part.
  void Exchange();

  // Where the words of the value lie, which tells apart two values whose
  // paths say the same.
  [[nodiscard]] auto Live() const -> const void* {
    return live_.value.data();
  }

 private:
  // The words of one plane from `first_`, in a room of their own up to its
  // size and in storage of their own past that.
  class Words {
   public:
    [[nodiscard]] auto Size() const -> std::size_t {
      return size_;
    }
    [[nodiscard]] auto Span() -> std::span<std::uint64_t> {
      return size_ <= kRoom ? std::span(inline_).first(size_)
                            : std::span(spilled_);
    }
    // Puts `words` in front of those kept, or after them.
    void Insert(std::span<const std::uint64_t> words, bool before);

   private:
    // One word for a write of bits, two where they straddle a word boundary.
    static constexpr std::size_t kRoom = 2;
    std::array<std::uint64_t, kRoom> inline_{};
    std::vector<std::uint64_t> spilled_;
    std::size_t size_ = 0;
  };

  void Take(std::size_t from, std::size_t to, bool before);

  value::IntegralView live_;
  // The first word kept, and the words kept from it on, of each plane.
  std::size_t first_ = 0;
  Words value_;
  Words unknown_;
};

// Copies what a part holds into the effect storage it is handed, as only the
// write modifying the part knows how: a way across the boundary of the
// library's own source for a copy a unit's write makes of a part of its type.
using CopyOriginal = base::FunctionRef<OwnedOriginal(EffectStorage&)>;

// Orders paths by their steps, so that a path comes before every path it is a
// prefix of, and those come right after it.
struct ByStep {
  [[nodiscard]] auto operator()(const PartPath& a, const PartPath& b) const
      -> bool;
};

// A part whose original is kept, by its path.
struct PartOriginalAt {
  PartPath at{};
  OwnedOriginal original;
};

// The bits of an integral value whose original is kept, by the value's path.
struct BitsOriginalAt {
  PartPath at{};
  BitsOriginal bits;
};

// The originals a place keeps of the parts modified since some moment, each
// kept by the first modification to reach it. Each list is ordered by its
// paths, a path before every path inside it, holds no part lying in another,
// and keeps its room once emptied, so keeping originals again asks for no
// storage once it has.
struct KeptOriginals {
  std::vector<PartOriginalAt> parts;
  // The originals of bits of integral values, none lying in a part
  // `parts` holds.
  std::vector<BitsOriginalAt> bits;

  [[nodiscard]] auto Empty() const -> bool {
    return parts.empty() && bits.empty();
  }
};

// What a place keeps for the open interval: the original of each part the
// interval modified, made the first time a per-interval observer enrols on the
// place and kept for the place's life. It is linked into the interval's list
// exactly while it keeps something.
struct IntervalAccumulator : KeptOriginals,
                             IntrusiveListNode<IntervalAccumulator> {
  Observable* place = nullptr;
};

// What a place something samples held in the Preponed region of the time slot
// `slot` (LRM 16.5.1), of each part a modification in that slot reached: the
// original the first such modification kept. A part no modification of the
// slot reached still holds it. Originals of an earlier slot are stale, and the
// first modification or read of a later slot drops them before anything else,
// so what is kept follows the parts a slot modified and read and nothing else,
// and no slot's end visits it. Made when the place is armed and kept for its
// life.
struct PreponedOriginals : KeptOriginals {
  SimTime slot = 0;
  // The originals of parts an inexact path reaches, which no path names: each
  // somewhere inside the part its steps reach, told apart by where it lies,
  // and none inside a part `parts` holds. In the order they were kept, since
  // one may lie inside an earlier one: put back newest first, taken out again
  // oldest first.
  std::vector<PartOriginalAt> loose;
  // What a read of a part with originals inside it found the part held, by
  // the part's path, so every read of it in the slot finds the same.
  std::vector<PartOriginalAt> read;
  // Originals a part holding them replaced in the slot, kept until it ends,
  // since a read may still hold where one lies.
  std::vector<OwnedOriginal> replaced;
};

}  // namespace lyra::runtime
