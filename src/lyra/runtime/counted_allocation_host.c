/*
 * Where the allocation functions of a program built to count its run take a
 * block from: the C library, which the C++ library's deallocation functions
 * give every block back to.
 */

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

/* Declared here because no header can serve both sides: the runtime's own C++
 * spells a declaration in a form C cannot read. The runtime's declaration is
 * the same prototype, spelled again there. */
void* LyraHostAllocate(size_t size, size_t alignment);

/* A block of `size` bytes at `alignment`, distinct for zero bytes as an
 * allocation function's must be, or null where the C library cannot give one.
 * `aligned_alloc` takes only a positive multiple of the alignment. */
void* LyraHostAllocate(size_t size, size_t alignment) {
  if (alignment <= _Alignof(max_align_t)) {
    return malloc(size == 0 ? 1 : size);
  }
  if (size > SIZE_MAX - alignment) {
    return NULL;
  }
  const size_t rounded = (size + alignment - 1) / alignment * alignment;
  return aligned_alloc(alignment, rounded == 0 ? alignment : rounded);
}
