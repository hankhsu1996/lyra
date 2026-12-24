#pragma once

// Where the entry of a name stands in a sequence that no longer changes. The
// sequence keeps its entries and their names, in an order of its own; this
// holds only their positions, in one table open-addressed by the names' hashes,
// so making it asks for memory once however many names there are.

#include <bit>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <vector>

namespace lyra::runtime {

// `name_at`, wherever one is handed over, answers the name of the entry at a
// position of the sequence.
template <typename Name, typename Hash = std::hash<Name>>
class PositionsByName {
 public:
  // Of entries with one name, the first is the one the name finds.
  PositionsByName(std::size_t count, const auto& name_at)
      : slots_(std::bit_ceil(count + (count / 3) + 1)) {
    for (std::uint32_t position = 0; position < count; ++position) {
      const Name name = name_at(position);
      const std::size_t hash = Hash{}(name);
      Slot& slot = slots_[SlotOf(name, hash, name_at)];
      if (slot.position == kEmpty) {
        slot = {.position = position, .tag = TagOf(hash)};
      }
    }
  }

  [[nodiscard]] auto Find(const Name& name, const auto& name_at) const
      -> std::optional<std::uint32_t> {
    const std::uint32_t position =
        slots_[SlotOf(name, Hash{}(name), name_at)].position;
    if (position == kEmpty) return std::nullopt;
    return position;
  }

 private:
  static constexpr std::uint32_t kEmpty = 0xFFFF'FFFF;

  // The tag is the part of the name's hash that does not choose the slot, so
  // passing over another name's slot seldom reads that name.
  struct Slot {
    std::uint32_t position = kEmpty;
    std::uint32_t tag = 0;
  };

  static auto TagOf(std::size_t hash) -> std::uint32_t {
    return static_cast<std::uint32_t>(hash >> 32U);
  }

  // The slot holding the position of `name`, or the empty one where it would
  // go. There are always more slots than names, so the walk meets one of them,
  // and a quarter of them stay empty, so it is short.
  [[nodiscard]] auto SlotOf(
      const Name& name, std::size_t hash, const auto& name_at) const
      -> std::size_t {
    const std::size_t mask = slots_.size() - 1;
    for (std::size_t at = hash & mask;; at = (at + 1) & mask) {
      const Slot& slot = slots_[at];
      if (slot.position == kEmpty) return at;
      if (slot.tag == TagOf(hash) && name_at(slot.position) == name) return at;
    }
  }

  // As many as a power of two.
  std::vector<Slot> slots_;
};

}  // namespace lyra::runtime
