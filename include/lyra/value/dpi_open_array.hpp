#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <vector>

#include "lyra/value/unpacked_range.hpp"
#include "svdpi.h"

namespace lyra::value {

// The storage an open array formal's value is presented to C in, for one
// foreign call (LRM 35.5.6, Annex H.7): elements each in the C representation
// of the formal's element, in natural order (Annex H.7.3), and the coordinate
// system of each unpacked dimension, which is what a handle to an open array
// describes to the foreign side (Annex H.12). It owns its storage, built
// clear, so nothing here aliases the actual: the call site converts the actual
// into it before the call and back out of it after.
//
// Dimension 0 is the sole packed dimension, normalized to `[width-1:0]` where
// an element is in canonical form; dimensions 1 and up are the unpacked ones,
// each reporting the range the call site supplied (Annex H.7.5, H.7.6).
class DpiOpenArray {
 public:
  // Storage of clear elements, each `element_size` bytes at `element_align`.
  // `bounds` states the range of each unpacked dimension, left bound then
  // right, outermost first. `canonical_width` is an element's width where it
  // is a packed value in canonical form -- in the four-state domain where
  // `four_state` says -- and 0 where it is not. `addressable` says an element
  // is held in the representation a value of its type has on its own, which is
  // what lets the foreign side take the address of the array or of one element
  // (Annex H.12.4).
  DpiOpenArray(
      std::span<const std::int64_t> bounds, std::int64_t element_size,
      std::int64_t element_align, std::int64_t canonical_width, bool four_state,
      bool addressable);

  // The first element, where the call site writes the actual and reads it
  // back.
  [[nodiscard]] auto Data() noexcept -> void*;

  [[nodiscard]] auto Handle() -> svOpenArrayHandle {
    return this;
  }

  // The number of unpacked dimensions; the packed dimension is dimension 0 and
  // is not counted (Annex H.12.2).
  [[nodiscard]] auto Dimensions() const -> int {
    return static_cast<int>(dims_.size());
  }

  // The bounds of one dimension, or the empty range for a dimension the array
  // does not have -- from which every query derives a zero size and a zero
  // bound, so no query carries an out-of-range arm of its own.
  [[nodiscard]] auto Bounds(int dimension) const -> UnpackedRange;

  // The address and byte size of the whole array, which `svGetArrayPtr` and
  // `svSizeOfArray` answer. Both answer with nothing where an element is not
  // held in the representation a value of its type has on its own, which is
  // the null address Annex H.12.4 prescribes; they travel together so neither
  // caller re-checks the condition.
  [[nodiscard]] auto ArrayPtr() -> void*;
  [[nodiscard]] auto SizeOfArray() const -> std::size_t;

  // The address of one element, or null under the condition above or for
  // indices this array has no element at.
  [[nodiscard]] auto ElementAddress(std::span<const int> indices) -> void*;

  // The canonical groups of the element at the given indices, one index per
  // unpacked dimension and outermost first, in the state domain the caller
  // asked for. Empty for an index outside its dimension, an index count the
  // array does not have, an element not in canonical form, or a state domain
  // that is not the array's -- each a call the foreign side made against a
  // shape this array does not have.
  [[nodiscard]] auto BitElement(std::span<const int> indices)
      -> std::span<svBitVecVal>;
  [[nodiscard]] auto LogicElement(std::span<const int> indices)
      -> std::span<svLogicVecVal>;

 private:
  // The position of the element at the given indices in natural order, or
  // nothing where the index count or any index does not fit this array.
  [[nodiscard]] auto PositionOf(std::span<const int> indices) const
      -> std::optional<std::size_t>;

  // The one place a position becomes storage.
  [[nodiscard]] auto At(std::size_t position) -> std::byte*;

  // The element at `indices` as the canonical groups of `Word` it is held
  // as, where it is held as them in the state domain `four_state` names.
  template <typename Word>
  [[nodiscard]] auto Groups(std::span<const int> indices, bool four_state)
      -> std::span<Word>;

  std::vector<std::max_align_t> storage_;
  std::vector<UnpackedRange> dims_;
  // How far apart two neighbouring elements lie.
  std::size_t stride_;
  std::uint32_t canonical_width_;
  bool four_state_;
  bool addressable_;
};

// The storage as the code that fills it names it, by the C representation of
// one element, which is what `Data` points at.
template <typename T>
class DpiOpenArrayOf : public DpiOpenArray {
 public:
  using DpiOpenArray::DpiOpenArray;

  [[nodiscard]] auto Data() noexcept -> T* {
    return static_cast<T*>(DpiOpenArray::Data());
  }
};

}  // namespace lyra::value

// What the svdpi entries taking any number of indices (Annex H.12.3), which
// read a variable argument list and so are defined in C, are handed once they
// have read the `count` indices into `indices`: the address of an element,
// and the canonical groups of one in each state domain, how many of them
// written to `groups`. Each answers null, and no groups, where the element
// does not exist so.
extern "C" {
auto LyraSvElementAddress(svOpenArrayHandle h, const int* indices, int count)
    -> void*;
auto LyraSvBitElement(
    svOpenArrayHandle h, const int* indices, int count, int* groups)
    -> svBitVecVal*;
auto LyraSvLogicElement(
    svOpenArrayHandle h, const int* indices, int count, int* groups)
    -> svLogicVecVal*;
}
