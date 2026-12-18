// The allocation and deallocation functions of a program built to count its
// run ([new.delete]), which charge each allocation the design and the library
// make to the owner of the run's work in force as it is made, as a JVM counts
// the bytes each thread allocates, and keep how many bytes the blocks taken
// and not yet given back hold, as Rust's `dhat` keeps a heap's live bytes from
// its global allocator. Only the library built for counting holds this file,
// so a program built without asking allocates as the C++ library does.
//
// Every other form -- the array, the nothrow and the sized forms -- is the C++
// library's, defined in terms of these four. A sized deallocation is handed
// the size the program asked for, and an unsized one none, so a block is
// counted at what the C library measures it at, on both sides.

#include <cstddef>
#include <new>

#include "lyra/runtime/run_work.hpp"

namespace {

// [new.delete.single]: an allocation that cannot be made calls the new
// handler and tries again, and fails by `std::bad_alloc` where none is set.
auto AllocateOrFail(std::size_t size, std::size_t alignment) -> void* {
  while (true) {
    void* const allocated = LyraHostAllocate(size, alignment);
    if (allocated != nullptr) {
      lyra::runtime::Charging::Allocated(size, LyraHostBlockSize(allocated));
      return allocated;
    }
    const std::new_handler handler = std::get_new_handler();
    if (handler == nullptr) {
      throw std::bad_alloc();
    }
    handler();
  }
}

void Release(void* block) noexcept {
  if (block == nullptr) {
    return;
  }
  lyra::runtime::Charging::Released(LyraHostBlockSize(block));
  LyraHostRelease(block);
}

}  // namespace

auto operator new(std::size_t size) -> void* {
  return AllocateOrFail(size, alignof(std::max_align_t));
}

auto operator new(std::size_t size, std::align_val_t alignment) -> void* {
  return AllocateOrFail(size, static_cast<std::size_t>(alignment));
}

void operator delete(void* block) noexcept {
  Release(block);
}

// The C library gives a block back by its address alone, whatever it was
// aligned to, so the alignment this form is handed goes unread.
// NOLINTNEXTLINE(readability-named-parameter)
void operator delete(void* block, std::align_val_t) noexcept {
  Release(block);
}
