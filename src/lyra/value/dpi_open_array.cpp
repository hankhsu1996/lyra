#include "lyra/value/dpi_open_array.hpp"

#include <array>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <vector>

#include "lyra/support/dpi_abi.hpp"
#include "lyra/value/layout.hpp"
#include "lyra/value/unpacked_range.hpp"
#include "svdpi.h"

namespace lyra::value {

DpiOpenArray::DpiOpenArray(
    std::span<const std::int64_t> bounds, std::int64_t element_size,
    std::int64_t element_align, std::int64_t canonical_width, bool four_state,
    bool addressable)
    : dims_(UnpackedRangesOf(bounds)),
      stride_(AlignTo(
          static_cast<std::size_t>(element_size),
          static_cast<std::size_t>(element_align))),
      canonical_width_(static_cast<std::uint32_t>(canonical_width)),
      four_state_(four_state),
      addressable_(addressable) {
  const std::size_t bytes = ElementsSpanned(dims_) * stride_;
  storage_.resize(
      (bytes + sizeof(std::max_align_t) - 1) / sizeof(std::max_align_t));
}

auto DpiOpenArray::Data() noexcept -> void* {
  return storage_.data();
}

auto DpiOpenArray::Bounds(int dimension) const -> UnpackedRange {
  if (dimension == 0 && canonical_width_ > 0) {
    return UnpackedRange{
        .left = static_cast<std::int64_t>(canonical_width_) - 1, .right = 0};
  }
  if (dimension < 1 || static_cast<std::size_t>(dimension) > dims_.size()) {
    return UnpackedRange{.left = 0, .right = -1};
  }
  return dims_[static_cast<std::size_t>(dimension) - 1];
}

auto DpiOpenArray::PositionOf(std::span<const int> indices) const
    -> std::optional<std::size_t> {
  if (indices.size() != dims_.size()) {
    return std::nullopt;
  }
  std::size_t position = 0;
  for (std::size_t d = 0; d < dims_.size(); ++d) {
    const UnpackedRange& range = dims_[d];
    const std::int64_t offset = std::int64_t{indices[d]} - range.Low();
    if (offset < 0 || static_cast<std::size_t>(offset) >= range.Count()) {
      return std::nullopt;
    }
    position = (position * range.Count()) + static_cast<std::size_t>(offset);
  }
  return position;
}

auto DpiOpenArray::At(std::size_t position) -> std::byte* {
  return std::as_writable_bytes(std::span{storage_})
      .subspan(position * stride_, stride_)
      .data();
}

auto DpiOpenArray::ArrayPtr() -> void* {
  return addressable_ ? Data() : nullptr;
}

auto DpiOpenArray::SizeOfArray() const -> std::size_t {
  return addressable_ ? ElementsSpanned(dims_) * stride_ : 0;
}

auto DpiOpenArray::ElementAddress(std::span<const int> indices) -> void* {
  const std::optional<std::size_t> position = PositionOf(indices);
  if (!addressable_ || !position.has_value()) {
    return nullptr;
  }
  return At(*position);
}

template <typename Word>
auto DpiOpenArray::Groups(std::span<const int> indices, bool four_state)
    -> std::span<Word> {
  const std::optional<std::size_t> position = PositionOf(indices);
  if (canonical_width_ == 0 || four_state != four_state_ ||
      !position.has_value()) {
    return {};
  }
  void* const element = At(*position);
  return {
      static_cast<Word*>(element), support::CanonicalGroups(canonical_width_)};
}

auto DpiOpenArray::BitElement(std::span<const int> indices)
    -> std::span<svBitVecVal> {
  return Groups<svBitVecVal>(indices, false);
}

auto DpiOpenArray::LogicElement(std::span<const int> indices)
    -> std::span<svLogicVecVal> {
  return Groups<svLogicVecVal>(indices, true);
}

}  // namespace lyra::value

namespace {

using lyra::value::DpiOpenArray;

[[nodiscard]] auto Array(svOpenArrayHandle handle) -> DpiOpenArray* {
  return static_cast<DpiOpenArray*>(handle);
}

// The declared bounds a query reports, or the empty range for a null handle --
// the svdpi surface answers rather than faults.
[[nodiscard]] auto Bounds(svOpenArrayHandle handle, int dimension)
    -> lyra::value::UnpackedRange {
  if (handle == nullptr) {
    return lyra::value::UnpackedRange{.left = 0, .right = -1};
  }
  return Array(handle)->Bounds(dimension);
}

// The element the foreign side named, as the canonical groups of the state
// domain the calling entry works in. An empty result is every way the named
// element can fail to exist so -- a null handle, an index outside its
// dimension, the wrong index count, an element not in canonical form, the
// other state domain -- so no entry tests those separately.
[[nodiscard]] auto BitElementOf(
    svOpenArrayHandle handle, std::span<const int> indices)
    -> std::span<svBitVecVal> {
  return handle == nullptr ? std::span<svBitVecVal>{}
                           : Array(handle)->BitElement(indices);
}

[[nodiscard]] auto LogicElementOf(
    svOpenArrayHandle handle, std::span<const int> indices)
    -> std::span<svLogicVecVal> {
  return handle == nullptr ? std::span<svLogicVecVal>{}
                           : Array(handle)->LogicElement(indices);
}

[[nodiscard]] auto AddressOf(
    svOpenArrayHandle handle, std::span<const int> indices) -> void* {
  return handle == nullptr ? nullptr : Array(handle)->ElementAddress(indices);
}

// Copies one element's canonical groups between the array and a caller
// buffer. An element that does not exist leaves the destination untouched,
// the same non-answer the addressing entries give as a null.
template <typename Word>
void CopyOut(std::span<Word> source, Word* destination) {
  if (source.empty() || destination == nullptr) {
    return;
  }
  const std::span<Word> out{destination, source.size()};
  for (std::size_t i = 0; i < source.size(); ++i) {
    out[i] = source[i];
  }
}

template <typename Word>
void CopyIn(std::span<Word> destination, const Word* source) {
  if (destination.empty() || source == nullptr) {
    return;
  }
  const std::span<const Word> in{source, destination.size()};
  for (std::size_t i = 0; i < destination.size(); ++i) {
    destination[i] = in[i];
  }
}

// A one-bit element's `svBit` / `svLogic` scalar is the select of its bit 0
// (Annex H.10.1.1, H.11.5).
[[nodiscard]] auto ScalarBitOf(std::span<svBitVecVal> element) -> svBit {
  return element.empty() ? 0U : svGetBitselBit(element.data(), 0);
}

[[nodiscard]] auto ScalarLogicOf(std::span<svLogicVecVal> element) -> svLogic {
  return element.empty() ? 0U : svGetBitselLogic(element.data(), 0);
}

void PutScalarBit(std::span<svBitVecVal> element, svBit value) {
  if (!element.empty()) {
    svPutBitselBit(element.data(), 0, value);
  }
}

void PutScalarLogic(std::span<svLogicVecVal> element, svLogic value) {
  if (!element.empty()) {
    svPutBitselLogic(element.data(), 0, value);
  }
}

}  // namespace

// The Annex H.12 open-array surface, linked into the simulation binary and
// resolved against the user's C by name. A handle is the storage the call site
// built from the actual; every entry takes the declared indices the SV source
// uses and resolves them against that storage's own dimensions. Errors follow
// the svdpi contract -- a null handle, a dimension the array does not have, or
// an index outside its range yields a zero, a null, or an untouched
// destination rather than a fault -- and never throw across the C boundary.
//
// The forms taking any number of indices read a variable argument list, which
// C reads; they are defined in C over the three entries at the end, which take
// the indices as an array.
extern "C" {

auto svDimensions(const svOpenArrayHandle h) -> int {
  return h == nullptr ? 0 : Array(h)->Dimensions();
}

auto svLeft(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(Bounds(h, d).left);
}

auto svRight(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(Bounds(h, d).right);
}

auto svLow(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(Bounds(h, d).Low());
}

auto svHigh(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(Bounds(h, d).High());
}

auto svIncrement(const svOpenArrayHandle h, int d) -> int {
  return Bounds(h, d).IsAscending() ? -1 : 1;
}

auto svSize(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(Bounds(h, d).Count());
}

auto svGetArrayPtr(const svOpenArrayHandle h) -> void* {
  return h == nullptr ? nullptr : Array(h)->ArrayPtr();
}

auto svSizeOfArray(const svOpenArrayHandle h) -> int {
  return h == nullptr ? 0 : static_cast<int>(Array(h)->SizeOfArray());
}

auto svGetArrElemPtr1(const svOpenArrayHandle h, int indx1) -> void* {
  return AddressOf(h, std::array{indx1});
}

auto svGetArrElemPtr2(const svOpenArrayHandle h, int indx1, int indx2)
    -> void* {
  return AddressOf(h, std::array{indx1, indx2});
}

auto svGetArrElemPtr3(
    const svOpenArrayHandle h, int indx1, int indx2, int indx3) -> void* {
  return AddressOf(h, std::array{indx1, indx2, indx3});
}

void svGetBitArrElem1VecVal(
    svBitVecVal* d, const svOpenArrayHandle s, int indx1) {
  CopyOut(BitElementOf(s, std::array{indx1}), d);
}

void svGetBitArrElem2VecVal(
    svBitVecVal* d, const svOpenArrayHandle s, int indx1, int indx2) {
  CopyOut(BitElementOf(s, std::array{indx1, indx2}), d);
}

void svGetBitArrElem3VecVal(
    svBitVecVal* d, const svOpenArrayHandle s, int indx1, int indx2,
    int indx3) {
  CopyOut(BitElementOf(s, std::array{indx1, indx2, indx3}), d);
}

void svGetLogicArrElem1VecVal(
    svLogicVecVal* d, const svOpenArrayHandle s, int indx1) {
  CopyOut(LogicElementOf(s, std::array{indx1}), d);
}

void svGetLogicArrElem2VecVal(
    svLogicVecVal* d, const svOpenArrayHandle s, int indx1, int indx2) {
  CopyOut(LogicElementOf(s, std::array{indx1, indx2}), d);
}

void svGetLogicArrElem3VecVal(
    svLogicVecVal* d, const svOpenArrayHandle s, int indx1, int indx2,
    int indx3) {
  CopyOut(LogicElementOf(s, std::array{indx1, indx2, indx3}), d);
}

void svPutBitArrElem1VecVal(
    const svOpenArrayHandle d, const svBitVecVal* s, int indx1) {
  CopyIn(BitElementOf(d, std::array{indx1}), s);
}

void svPutBitArrElem2VecVal(
    const svOpenArrayHandle d, const svBitVecVal* s, int indx1, int indx2) {
  CopyIn(BitElementOf(d, std::array{indx1, indx2}), s);
}

void svPutBitArrElem3VecVal(
    const svOpenArrayHandle d, const svBitVecVal* s, int indx1, int indx2,
    int indx3) {
  CopyIn(BitElementOf(d, std::array{indx1, indx2, indx3}), s);
}

void svPutLogicArrElem1VecVal(
    const svOpenArrayHandle d, const svLogicVecVal* s, int indx1) {
  CopyIn(LogicElementOf(d, std::array{indx1}), s);
}

void svPutLogicArrElem2VecVal(
    const svOpenArrayHandle d, const svLogicVecVal* s, int indx1, int indx2) {
  CopyIn(LogicElementOf(d, std::array{indx1, indx2}), s);
}

void svPutLogicArrElem3VecVal(
    const svOpenArrayHandle d, const svLogicVecVal* s, int indx1, int indx2,
    int indx3) {
  CopyIn(LogicElementOf(d, std::array{indx1, indx2, indx3}), s);
}

auto svGetBitArrElem1(const svOpenArrayHandle s, int indx1) -> svBit {
  return ScalarBitOf(BitElementOf(s, std::array{indx1}));
}

auto svGetBitArrElem2(const svOpenArrayHandle s, int indx1, int indx2)
    -> svBit {
  return ScalarBitOf(BitElementOf(s, std::array{indx1, indx2}));
}

auto svGetBitArrElem3(
    const svOpenArrayHandle s, int indx1, int indx2, int indx3) -> svBit {
  return ScalarBitOf(BitElementOf(s, std::array{indx1, indx2, indx3}));
}

auto svGetLogicArrElem1(const svOpenArrayHandle s, int indx1) -> svLogic {
  return ScalarLogicOf(LogicElementOf(s, std::array{indx1}));
}

auto svGetLogicArrElem2(const svOpenArrayHandle s, int indx1, int indx2)
    -> svLogic {
  return ScalarLogicOf(LogicElementOf(s, std::array{indx1, indx2}));
}

auto svGetLogicArrElem3(
    const svOpenArrayHandle s, int indx1, int indx2, int indx3) -> svLogic {
  return ScalarLogicOf(LogicElementOf(s, std::array{indx1, indx2, indx3}));
}

void svPutBitArrElem1(const svOpenArrayHandle d, svBit value, int indx1) {
  PutScalarBit(BitElementOf(d, std::array{indx1}), value);
}

void svPutBitArrElem2(
    const svOpenArrayHandle d, svBit value, int indx1, int indx2) {
  PutScalarBit(BitElementOf(d, std::array{indx1, indx2}), value);
}

void svPutBitArrElem3(
    const svOpenArrayHandle d, svBit value, int indx1, int indx2, int indx3) {
  PutScalarBit(BitElementOf(d, std::array{indx1, indx2, indx3}), value);
}

void svPutLogicArrElem1(const svOpenArrayHandle d, svLogic value, int indx1) {
  PutScalarLogic(LogicElementOf(d, std::array{indx1}), value);
}

void svPutLogicArrElem2(
    const svOpenArrayHandle d, svLogic value, int indx1, int indx2) {
  PutScalarLogic(LogicElementOf(d, std::array{indx1, indx2}), value);
}

void svPutLogicArrElem3(
    const svOpenArrayHandle d, svLogic value, int indx1, int indx2, int indx3) {
  PutScalarLogic(LogicElementOf(d, std::array{indx1, indx2, indx3}), value);
}

auto LyraSvElementAddress(svOpenArrayHandle h, const int* indices, int count)
    -> void* {
  return AddressOf(h, std::span{indices, static_cast<std::size_t>(count)});
}

auto LyraSvBitElement(
    svOpenArrayHandle h, const int* indices, int count, int* groups)
    -> svBitVecVal* {
  const std::span<svBitVecVal> element =
      BitElementOf(h, std::span{indices, static_cast<std::size_t>(count)});
  *groups = static_cast<int>(element.size());
  return element.data();
}

auto LyraSvLogicElement(
    svOpenArrayHandle h, const int* indices, int count, int* groups)
    -> svLogicVecVal* {
  const std::span<svLogicVecVal> element =
      LogicElementOf(h, std::span{indices, static_cast<std::size_t>(count)});
  *groups = static_cast<int>(element.size());
  return element.data();
}

}  // extern "C"
