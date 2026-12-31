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
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

class Observable;

// What a part of a place held before it was modified. A write keeps one of the
// part it lands on, to tell what it did there, and an open interval keeps one
// of each part, from before a modification first reached it. An interval is a
// span of one execution of an `always_comb` or `always_latch` built to coalesce
// its updates, cut wherever a per-interval observer begins or stops listening,
// and a procedure of the same kind is told the net change the interval leaves
// on what it reads rather than each write (LRM 9.2.2.2, 9.2.2.3); the original
// is what that change is measured from when the interval ends. The part is the
// one a modification landed on, so what is kept costs what the write touched;
// an array whose size changes is kept whole before a write that can change its
// shape. Only the typed storage that wrote it knows how to copy and compare
// what it holds, so each kind of storage keeps its own.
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
};

// The bytes of an original, handed out by `storage`. Defined in the library, as
// every unit whose writes keep originals asks for them.
[[nodiscard]] auto AllocateFromEffectStorage(
    EffectStorage& storage, std::size_t size, std::size_t alignment)
    -> EffectStorage::Allocation;

// Ends an original and gives its bytes back to the effect storage they came
// from, where the next original takes them instead of asking the system
// allocator.
struct ReleaseToEffectStorage {
  EffectStorage* storage = nullptr;
  EffectStorage::SizeClass size_class{};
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
  const EffectStorage::Allocation made =
      AllocateFromEffectStorage(storage, sizeof(Kind), alignof(Kind));
  return {
      std::construct_at(
          static_cast<Kind*>(made.start), std::forward<Args>(args)...),
      ReleaseToEffectStorage{
          .storage = &storage,
          .size_class = made.size_class,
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

// What a place keeps for the open interval: the original of each part the
// interval modified, kept by the first modification to reach it, made the
// first time a per-interval observer enrols on the place and kept for the
// place's life. It is linked into the interval's list exactly while it keeps
// something. Each list is ordered by its paths, a path before every path
// inside it, holds no part lying in another, and keeps its room once emptied,
// so keeping originals again asks for no storage once it has.
struct IntervalAccumulator : IntrusiveListNode {
  std::vector<PartOriginalAt> parts;
  // The originals of bits of integral values, none lying in a part
  // `parts` holds.
  std::vector<BitsOriginalAt> bits;
  Observable* place = nullptr;
  // How many changes the design had told as a per-interval observer of the
  // place was last to be told of one, as far as the place keeps that.
  std::uint64_t changed_at = 0;

  [[nodiscard]] auto Empty() const -> bool {
    return parts.empty() && bits.empty();
  }
};

}  // namespace lyra::runtime
