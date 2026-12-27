#pragma once

#include <memory>
#include <new>

#include "lyra/support/layout.hpp"

namespace lyra::support {

// Gives back storage `Allocate` handed out, ending nothing in it.
struct Deallocate {
  std::align_val_t align;

  void operator()(void* storage) const noexcept {
    ::operator delete(storage, align);
  }
};

// Storage for something of layout `layout`, holding nothing yet, as Rust's
// `alloc::alloc` answers a `Layout`. It is given back unless whoever builds in
// it releases it, so a build that fails leaves nothing allocated.
[[nodiscard]] inline auto Allocate(Layout layout)
    -> std::unique_ptr<void, Deallocate> {
  const std::align_val_t align{layout.align};
  return {::operator new(layout.size, align), Deallocate{align}};
}

}  // namespace lyra::support
