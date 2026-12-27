#include "lyra/runtime/effect_storage.hpp"

#include <algorithm>
#include <cstddef>
#include <memory>
#include <new>
#include <span>
#include <utility>

namespace lyra::runtime {

EffectStorage::~EffectStorage() {
  for (void* block : blocks_) {
    ::operator delete(block, std::align_val_t{kGranule});
  }
}

auto EffectStorage::AllocateSlow(std::size_t size, std::size_t alignment)
    -> Allocation {
  const SizeClass size_class = ClassOf(size, alignment);
  if (size_class == kNoClass) {
    return {
        .start = ::operator new(size, std::align_val_t{alignment}),
        .size_class = size_class};
  }
  Refill(std::to_underlying(size_class));
  return Allocate(size, alignment);
}

void EffectStorage::ReleaseToSystem(
    void* start, std::size_t alignment) noexcept {
  ::operator delete(start, std::align_val_t{alignment});
}

void EffectStorage::Refill(std::size_t size_class) {
  const std::size_t class_bytes = (size_class + 1) * kGranule;
  const std::size_t count = std::max(kBlockBytes / class_bytes, std::size_t{1});
  void* const block =
      ::operator new(count * class_bytes, std::align_val_t{kGranule});
  blocks_.push_back(block);
  const std::span<std::byte> bytes{
      static_cast<std::byte*>(block), count * class_bytes};
  for (std::size_t at = count; at > 0; --at) {
    void* const start = bytes.subspan((at - 1) * class_bytes).data();
    free_.at(size_class) = std::construct_at(
        static_cast<FreeNode*>(start), FreeNode{.next = free_.at(size_class)});
  }
}

}  // namespace lyra::runtime
