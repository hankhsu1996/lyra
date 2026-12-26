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
// describes to the foreign side (Annex H.12). It owns its storage, so nothing
// here aliases the actual: the call site converts the actual into it before the
// call and back out of it after.
//
// Dimension 0 is the packed part, an element's bits normalized to
// `[packed_width-1:0]` where it has any; dimensions 1 and up are the unpacked
// ones, each reporting the range the call site supplied (Annex H.7.5, H.7.6).
//
// The subarrays of one dimension may differ in size, as those of an array of
// dynamic arrays do (LRM 7.5). The elements stay in natural order with nothing
// between them, and the dimension keeps where each subarray starts, so an array
// whose subarrays all have one size is one C array.
class DpiOpenArray {
 public:
  // The shape of an array and of its elements, each `element_size` bytes at
  // `element_align`. `ranges` states the range of each unpacked dimension, its
  // left bound, its right and its increment, outermost first, so that a
  // dimension answers for the kind of array it is as LRM 20.7 has the
  // language's own queries answer (Annex H.12.2); one whose subarrays are sized
  // one by one is stated holding none. `packed_width` is how many bits the
  // packed part is, in the four-state domain where `four_state` says, and 0
  // where an element has none. `canonical` says those bits are held as
  // canonical groups (Annex H.7.7), rather than as the C scalar of a one-bit or
  // basic integer type (Annex H.7.4).
  DpiOpenArray(
      std::span<const std::int64_t> ranges, std::int64_t element_size,
      std::int64_t element_align, std::int64_t packed_width, bool four_state,
      bool canonical);

  // Gives `dimension` its next subarray in natural order, of `count` elements.
  // The range the dimension reports is its longest subarray's: LRM 20.7.1 has
  // no answer for a dimension of more than one size, and a walk over that range
  // reaches every element.
  void AppendSubarray(std::int64_t dimension, std::int64_t count);

  // Gives the shape its elements, clear, and answers where the first lies,
  // which is where the call site writes the actual and reads it back.
  [[nodiscard]] auto Allocate() -> void*;

  // The array as one C array, and its byte size: null and 0 where its
  // subarrays differ in size, which no C array's do (Annex H.12.4).
  [[nodiscard]] auto Data() noexcept -> void*;
  [[nodiscard]] auto SizeOfArray() const -> std::size_t;

  [[nodiscard]] auto Handle() -> svOpenArrayHandle {
    return this;
  }

  // How many indices name an element.
  [[nodiscard]] auto UnpackedDimensions() const -> int {
    return static_cast<int>(dims_.size());
  }

  // How many dimensions the array has, the packed part one of them (LRM 20.7,
  // Annex H.12.2). An element held as the C scalar of a one-bit type is a
  // scalar, which has no dimension.
  [[nodiscard]] auto Dimensions() const -> int {
    const bool has_packed_dimension = canonical_ || packed_width_ > 1;
    return UnpackedDimensions() + (has_packed_dimension ? 1 : 0);
  }

  // The range of one dimension, or that of a dimension holding nothing for one
  // the array does not have. LRM 20.7 answers 'x there, which a C int cannot
  // hold; a walk from the low bound of this one to its high visits no index.
  // Dimension 0 is the packed part, which of a scalar is the one bit it is.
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
  // One unpacked dimension: a run of subarrays, one for each element of the
  // dimension above. `starts` holds how many elements lie before each subarray
  // and, last, before the end of them all, and is empty where every subarray
  // has the size of `range`.
  struct Dimension {
    UnpackedRange range;
    std::vector<std::size_t> starts;

    [[nodiscard]] auto Start(std::size_t subarray) const -> std::size_t;
    [[nodiscard]] auto HasOneSize() const -> bool;
  };

  // How many elements the array has.
  [[nodiscard]] auto Elements() const -> std::size_t;

  // Whether the elements lie as those of a C array do.
  [[nodiscard]] auto IsOneCArray() const -> bool;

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
  std::vector<Dimension> dims_;
  // How far apart two neighbouring elements lie.
  std::size_t stride_;
  std::uint32_t packed_width_;
  bool four_state_;
  bool canonical_;
};

// The storage as the code that fills it names it, by the C representation of
// one element.
template <typename T>
class DpiOpenArrayOf : public DpiOpenArray {
 public:
  using DpiOpenArray::DpiOpenArray;

  [[nodiscard]] auto Allocate() -> T* {
    return static_cast<T*>(DpiOpenArray::Allocate());
  }
};

}  // namespace lyra::value

// The svdpi entries taking any number of indices (Annex H.12.3) read a
// variable argument list and so are defined in C; each hands the `count`
// indices it read to its counterpart here, which does what the entry says. An
// element of `h` has as many indices as `h` has unpacked dimensions.
extern "C" {
auto LyraSvUnpackedDimensions(svOpenArrayHandle h) -> int;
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
