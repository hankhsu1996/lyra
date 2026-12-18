/*
 * Blocks of the C library, taken and given back without the C++ allocation
 * functions: where the allocation functions of a program built to count its
 * run take each block from, and where what the counting keeps of the run is
 * held, so that none of it is counted.
 */

#include <malloc.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

/* Declared here because no header can serve both sides: the runtime's own C++
 * spells a declaration in a form C cannot read. The runtime's declarations are
 * the same prototypes, spelled again there. */
void* LyraHostAllocate(size_t size, size_t alignment);
size_t LyraHostBlockSize(void* block);
void LyraHostRelease(void* block);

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

/* The bytes `block`, one `LyraHostAllocate` gave, holds as the C library made
 * it, which depends only on what was asked for. */
size_t LyraHostBlockSize(void* block) {
  return malloc_usable_size(block);
}

void LyraHostRelease(void* block) {
  free(block);
}
