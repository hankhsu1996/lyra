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
// Dimension 0 is the packed part, an element's bits normalized to
// `[packed_width-1:0]` where it has any; dimensions 1 and up are the unpacked
// ones, each reporting the range the call site supplied (Annex H.7.5, H.7.6).
class DpiOpenArray {
 public:
  // Storage of clear elements, each `element_size` bytes at `element_align`.
  // `ranges` states the range of each unpacked dimension, its left bound, its
  // right and its increment, outermost first, so that a dimension answers for
  // the kind of array it is as LRM 20.7 has the language's own queries answer
  // (Annex H.12.2). `packed_width` is how many bits the packed part is, in the
  // four-state domain where `four_state` says, and 0 where an element has none.
  // `canonical` says those bits are held as canonical groups (Annex H.7.7),
  // rather than as the C scalar of a one-bit or basic integer type (Annex
  // H.7.4).
  DpiOpenArray(
      std::span<const std::int64_t> ranges, std::int64_t element_size,
      std::int64_t element_align, std::int64_t packed_width, bool four_state,
      bool canonical);

  // The first element, where the call site writes the actual and reads it
  // back, and where the foreign side takes the array as one C array.
  [[nodiscard]] auto Data() noexcept -> void*;

  // The byte size of the whole array.
  [[nodiscard]] auto SizeOfArray() const -> std::size_t;

  [[nodiscard]] auto Handle() -> svOpenArrayHandle {
    return this;
  }

  // The number of unpacked dimensions; the packed dimension is dimension 0 and
  // is not counted (Annex H.12.2).
  [[nodiscard]] auto Dimensions() const -> int {
    return static_cast<int>(dims_.size());
  }

  // The range of one dimension, or that of a dimension holding nothing for one
  // the array does not have. LRM 20.7 answers 'x there, which a C int cannot
  // hold; a walk from the low bound of this one to its high visits no index.
  [[nodiscard]] auto Range(int dimension) const -> UnpackedRange;

  // The address of the element at the given indices, one index per unpacked
  // dimension and outermost first, or null where this array has none there.
  [[nodiscard]] auto ElementAddress(std::span<const int> indices) -> void*;

  // Copies the element at `indices` out to `groups` in canonical form (Annex
  // H.12.5), its low `limit` groups where it has more, and answers how many
  // that was. None are copied where the array has no element there, or where
  // an element has no bits in the state domain `Group` is of. The bits of the
  // last group above the element's width are undetermined.
  template <typename Group>
  auto CopyToCanonical(
      std::span<const int> indices, Group* groups,
      std::size_t limit = std::dynamic_extent) -> std::size_t;

  // The reverse: the element takes its low groups from `groups` and keeps the
  // bits above them.
  template <typename Group>
  void CopyFromCanonical(
      std::span<const int> indices, const Group* groups,
      std::size_t limit = std::dynamic_extent);

 private:
  // The position of the element at the given indices in natural order, or
  // nothing where the index count or any index does not fit this array.
  [[nodiscard]] auto PositionOf(std::span<const int> indices) const
      -> std::optional<std::size_t>;

  // The one place a position becomes storage.
  [[nodiscard]] auto At(std::size_t position) -> std::byte*;

  // The element at `indices` where it has a packed part in the state domain
  // `four_state` names, or null.
  [[nodiscard]] auto PackedElement(
      std::span<const int> indices, bool four_state) -> std::byte*;

  std::vector<std::max_align_t> storage_;
  std::vector<UnpackedRange> dims_;
  // How far apart two neighbouring elements lie.
  std::size_t stride_;
  std::uint32_t packed_width_;
  bool four_state_;
  bool canonical_;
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

// The svdpi entries taking any number of indices (Annex H.12.3) read a
// variable argument list and so are defined in C; each hands the `count`
// indices it read to its counterpart here, which does what the entry says.
extern "C" {
auto LyraSvElementAddress(svOpenArrayHandle h, const int* indices, int count)
    -> void*;
void LyraSvGetBitVecVal(
    svOpenArrayHandle s, const int* indices, int count, svBitVecVal* d);
void LyraSvGetLogicVecVal(
    svOpenArrayHandle s, const int* indices, int count, svLogicVecVal* d);
void LyraSvPutBitVecVal(
    svOpenArrayHandle d, const int* indices, int count, const svBitVecVal* s);
void LyraSvPutLogicVecVal(
    svOpenArrayHandle d, const int* indices, int count, const svLogicVecVal* s);
auto LyraSvGetBit(svOpenArrayHandle s, const int* indices, int count) -> svBit;
auto LyraSvGetLogic(svOpenArrayHandle s, const int* indices, int count)
    -> svLogic;
void LyraSvPutBit(
    svOpenArrayHandle d, const int* indices, int count, svBit value);
void LyraSvPutLogic(
    svOpenArrayHandle d, const int* indices, int count, svLogic value);
}
