// The allocation functions of a program built to count its run ([new.delete]),
// which charge each allocation the design and the library make to the owner of
// the run's work in force as it is made, as a JVM counts the bytes each thread
// allocates. Only the library built for counting holds this file, so a program
// built without asking allocates as the C++ library does.
//
// Every other form -- the array, the nothrow and the sized forms, and every
// deallocation function -- is the C++ library's: its allocation functions are
// defined in terms of these two, and its deallocation functions give a block
// back to the C library, which is where these take one from.

#include <cstddef>
#include <new>

#include "lyra/runtime/run_work.hpp"

// Defined in C, beside this file: a block of the C library's.
extern "C" auto LyraHostAllocate(std::size_t size, std::size_t alignment)
    -> void*;

namespace {

// [new.delete.single]: an allocation that cannot be made calls the new
// handler and tries again, and fails by `std::bad_alloc` where none is set.
auto AllocateOrFail(std::size_t size, std::size_t alignment) -> void* {
  while (true) {
    void* const allocated = LyraHostAllocate(size, alignment);
    if (allocated != nullptr) {
      lyra::runtime::Charging::Allocated(size);
      return allocated;
    }
    const std::new_handler handler = std::get_new_handler();
    if (handler == nullptr) {
      throw std::bad_alloc();
    }
    handler();
  }
}

}  // namespace

auto operator new(std::size_t size) -> void* {
  return AllocateOrFail(size, alignof(std::max_align_t));
}

auto operator new(std::size_t size, std::align_val_t alignment) -> void* {
  return AllocateOrFail(size, static_cast<std::size_t>(alignment));
}
