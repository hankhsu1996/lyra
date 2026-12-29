#pragma once

#include <bit>
#include <cstdint>
#include <memory>
#include <utility>

#include "lyra/support/allocate.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/value/frame_bound.hpp"

namespace lyra::runtime {

// What a `Holder` whose tail keeps a value of layout `held` takes: the
// holder, then the value where it lies inline.
template <class Holder>
[[nodiscard]] constexpr auto HolderLayoutFor(support::Layout held)
    -> support::Layout {
  return {
      .size = sizeof(Holder) + (value::LiesInline(held) ? held.size : 0),
      .align = alignof(Holder)};
}

// A `Holder` built with a tail for a value of layout `held`, held by a count
// of its owners.
template <class Holder, class... Args>
auto MakeWithTail(support::Layout held, Args&&... args)
    -> std::shared_ptr<Holder> {
  auto storage = support::Allocate(HolderLayoutFor<Holder>(held));
  std::construct_at(
      static_cast<Holder*>(storage.get()), std::forward<Args>(args)...);
  // Built, the holder is its owners' to end and give back.
  const support::Deallocate deallocate = storage.get_deleter();
  return std::shared_ptr<Holder>(
      static_cast<Holder*>(storage.release()), [deallocate](Holder* ended) {
        std::destroy_at(ended);
        deallocate(ended);
      });
}

// What every storage that keeps its value inline at its holder's tail or spills
// it is, written once: the address of the value, which is that tail or storage
// of its own, kept either way so a reader goes through one pointer whichever it
// is -- as LLVM's `SmallVector` keeps where its elements begin while they are
// inline. `Storage` is that storage itself, which is its holder's last part,
// and states how its value is held: its `Owned` form, and whether the value at
// some bytes is the one it holds.
template <class Storage>
class TailValue {
 public:
  TailValue(const TailValue&) = delete;
  auto operator=(const TailValue&) -> TailValue& = delete;
  TailValue(TailValue&&) = delete;
  auto operator=(TailValue&&) -> TailValue& = delete;

  // Where the value lies, and where the address of it is kept, which is what
  // generated code reads it through.
  [[nodiscard]] auto Bytes() const -> void* {
    return bytes_;
  }
  [[nodiscard]] auto BytesThrough() const -> void* const* {
    return &bytes_;
  }

  // What a holder's protocol asks of its storage over a value of its own
  // form, and over another storage of its kind, each by their bytes.
  template <class Owned>
  [[nodiscard]] auto IsBitIdentical(const Owned& value) const -> bool {
    return Self().IsBitIdenticalTo(value.Bytes());
  }
  template <class Owned>
  void Assign(const Owned& value) {
    Self().AssignBytes(value.Bytes());
  }

 protected:
  ~TailValue() = default;

  // Whether the value is spilled, which only the storage that made the place
  // it lies gives back. It is asked of the value's layout, as where the value
  // lies was decided: an address one past the holder is no answer, since
  // storage allocated apart may begin there.
  [[nodiscard]] auto IsSpilled() const -> bool {
    return !value::LiesInline(Self().ValueLayout());
  }

 private:
  // Only `Storage` builds this, so nothing is taken for a storage it is not.
  friend Storage;

  // The value lies at the tail, or in `spilled` where it does not lie inline.
  explicit TailValue(void* spilled)
      : bytes_(spilled != nullptr ? spilled : Tail()) {
  }

  [[nodiscard]] auto Self() const -> const Storage& {
    return static_cast<const Storage&>(*this);
  }
  [[nodiscard]] auto Self() -> Storage& {
    return static_cast<Storage&>(*this);
  }
  // Where the holder ends: the storage is its last part.
  [[nodiscard]] auto Tail() const -> void* {
    return std::bit_cast<void*>(
        std::bit_cast<std::uintptr_t>(this) + sizeof(Storage));
  }

  void* bytes_;
};

}  // namespace lyra::runtime
