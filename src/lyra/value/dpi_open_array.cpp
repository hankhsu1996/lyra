#include "lyra/value/dpi_open_array.hpp"

#include <algorithm>
#include <array>
#include <concepts>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/support/dpi_abi.hpp"
#include "lyra/support/range_direction.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/layout.hpp"
#include "lyra/value/unpacked_range.hpp"
#include "svdpi.h"

namespace lyra::value {

namespace {

constexpr std::size_t kGroupBits = 32;

template <std::unsigned_integral Integer>
auto LoadAs(const std::byte* at) -> std::uint64_t {
  Integer integer = 0;
  std::memcpy(&integer, at, sizeof(integer));
  return integer;
}

template <std::unsigned_integral Integer>
void StoreAs(std::byte* at, std::uint64_t value) {
  const auto integer = static_cast<Integer>(value);
  std::memcpy(at, &integer, sizeof(integer));
}

// The C scalar a type of `width` bits is held as, a one-bit one in a byte of
// its own (LRM Annex H.7.4).
auto LoadScalar(const std::byte* at, std::uint32_t width) -> std::uint64_t {
  if (width <= 8) return LoadAs<std::uint8_t>(at);
  if (width <= 16) return LoadAs<std::uint16_t>(at);
  if (width <= 32) return LoadAs<std::uint32_t>(at);
  return LoadAs<std::uint64_t>(at);
}

void StoreScalar(std::byte* at, std::uint32_t width, std::uint64_t value) {
  if (width <= 8) {
    StoreAs<std::uint8_t>(at, value);
  } else if (width <= 16) {
    StoreAs<std::uint16_t>(at, value);
  } else if (width <= 32) {
    StoreAs<std::uint32_t>(at, value);
  } else {
    StoreAs<std::uint64_t>(at, value);
  }
}

// A two-state element held as a C scalar, to and from its canonical groups.
void ScalarToGroups(
    const std::byte* scalar, std::uint32_t width,
    std::span<svBitVecVal> groups) {
  const std::uint64_t bits = LoadScalar(scalar, width);
  for (std::size_t g = 0; g < groups.size(); ++g) {
    groups[g] = static_cast<svBitVecVal>(bits >> (kGroupBits * g));
  }
}

// The bits of the last group above the width are undetermined (LRM Annex
// H.7.7), and an svBit is 0 or 1, so they stay out of the scalar.
void GroupsToScalar(
    std::span<const svBitVecVal> groups, std::byte* scalar,
    std::uint32_t width) {
  std::uint64_t bits = LoadScalar(scalar, width);
  for (std::size_t g = 0; g < groups.size(); ++g) {
    const std::size_t shift = kGroupBits * g;
    bits &= ~(LowBits(kGroupBits) << shift);
    bits |= std::uint64_t{groups[g]} << shift;
  }
  StoreScalar(scalar, width, bits & LowBits(width));
}

// A four-state one, which is an svLogic and so one bit of one group.
void ScalarToGroups(
    const std::byte* scalar, std::uint32_t width,
    std::span<svLogicVecVal> groups) {
  const auto value = static_cast<svLogic>(LoadScalar(scalar, width));
  for (svLogicVecVal& group : groups) {
    group = svLogicVecVal{.aval = 0, .bval = 0};
    svPutBitselLogic(&group, 0, value);
  }
}

void GroupsToScalar(
    std::span<const svLogicVecVal> groups, std::byte* scalar,
    std::uint32_t width) {
  for (const svLogicVecVal& group : groups) {
    StoreScalar(scalar, width, svGetBitselLogic(&group, 0));
  }
}

}  // namespace

DpiOpenArray::DpiOpenArray(
    std::span<const std::int64_t> ranges, std::int64_t element_size,
    std::int64_t element_align, std::int64_t packed_width, bool four_state,
    bool canonical)
    : stride_(AlignTo(
          static_cast<std::size_t>(element_size),
          static_cast<std::size_t>(element_align))),
      packed_width_(static_cast<std::uint32_t>(packed_width)),
      four_state_(four_state),
      canonical_(canonical) {
  for (const UnpackedRange& range : UnpackedRangesOf(ranges)) {
    dims_.push_back(Dimension{.range = range, .starts = {}});
  }
}

auto DpiOpenArray::Dimension::Start(std::size_t subarray) const -> std::size_t {
  return starts.empty() ? subarray * range.Count() : starts[subarray];
}

auto DpiOpenArray::Dimension::HasOneSize() const -> bool {
  return starts.empty() || starts.back() == (starts.size() - 1) * range.Count();
}

void DpiOpenArray::AppendSubarray(std::int64_t dimension, std::int64_t count) {
  auto& [range, starts] = dims_[static_cast<std::size_t>(dimension) - 1];
  if (starts.empty()) {
    starts.push_back(0);
  }
  starts.push_back(starts.back() + static_cast<std::size_t>(count));
  range.right = std::max(range.right, count - 1);
}

auto DpiOpenArray::Allocate() -> void* {
  storage_.resize(
      ((Elements() * stride_) + sizeof(std::max_align_t) - 1) /
      sizeof(std::max_align_t));
  return storage_.data();
}

auto DpiOpenArray::Elements() const -> std::size_t {
  std::size_t count = 1;
  for (const Dimension& dimension : dims_) {
    count = dimension.starts.empty() ? count * dimension.range.Count()
                                     : dimension.starts.back();
  }
  return count;
}

auto DpiOpenArray::IsOneCArray() const -> bool {
  return std::ranges::all_of(dims_, &Dimension::HasOneSize);
}

auto DpiOpenArray::Data() noexcept -> void* {
  return IsOneCArray() ? storage_.data() : nullptr;
}

auto DpiOpenArray::Range(int dimension) const -> UnpackedRange {
  if (dimension == 0 && packed_width_ > 0) {
    return UnpackedRange{
        .left = static_cast<std::int64_t>(packed_width_) - 1,
        .right = 0,
        .direction = support::RangeDirection::kDescending};
  }
  if (dimension < 1 || static_cast<std::size_t>(dimension) > dims_.size()) {
    return kEmptyRange;
  }
  return dims_[static_cast<std::size_t>(dimension) - 1].range;
}

auto DpiOpenArray::PositionOf(std::span<const int> indices) const
    -> std::optional<std::size_t> {
  if (indices.size() != dims_.size()) {
    return std::nullopt;
  }
  std::size_t position = 0;
  for (std::size_t d = 0; d < dims_.size(); ++d) {
    const Dimension& dimension = dims_[d];
    const std::int64_t offset =
        std::int64_t{indices[d]} - dimension.range.Low();
    const std::size_t start = dimension.Start(position);
    const std::size_t count = dimension.Start(position + 1) - start;
    if (offset < 0 || static_cast<std::size_t>(offset) >= count) {
      return std::nullopt;
    }
    position = start + static_cast<std::size_t>(offset);
  }
  return position;
}

auto DpiOpenArray::At(std::size_t position) -> std::byte* {
  return std::as_writable_bytes(std::span{storage_})
      .subspan(position * stride_, stride_)
      .data();
}

auto DpiOpenArray::SizeOfArray() const -> std::size_t {
  return IsOneCArray() ? Elements() * stride_ : 0;
}

auto DpiOpenArray::ElementAddress(std::span<const int> indices) -> void* {
  const std::optional<std::size_t> position = PositionOf(indices);
  return position.has_value() ? At(*position) : nullptr;
}

auto DpiOpenArray::PackedElement(std::span<const int> indices, bool four_state)
    -> std::byte* {
  if (packed_width_ == 0 || four_state != four_state_) {
    return nullptr;
  }
  const std::optional<std::size_t> position = PositionOf(indices);
  return position.has_value() ? At(*position) : nullptr;
}

template <typename Group>
auto DpiOpenArray::CopyToCanonical(
    std::span<const int> indices, Group* groups, std::size_t limit)
    -> std::size_t {
  std::byte* const element =
      PackedElement(indices, std::same_as<Group, svLogicVecVal>);
  if (element == nullptr || groups == nullptr) {
    return 0;
  }
  const std::size_t count =
      std::min(support::CanonicalGroups(packed_width_), limit);
  if (canonical_) {
    std::memcpy(groups, element, count * sizeof(Group));
  } else {
    ScalarToGroups(element, packed_width_, std::span{groups, count});
  }
  return count;
}

template <typename Group>
void DpiOpenArray::CopyFromCanonical(
    std::span<const int> indices, const Group* groups, std::size_t limit) {
  std::byte* const element =
      PackedElement(indices, std::same_as<Group, svLogicVecVal>);
  if (element == nullptr || groups == nullptr) {
    return;
  }
  const std::size_t count =
      std::min(support::CanonicalGroups(packed_width_), limit);
  if (canonical_) {
    std::memcpy(element, groups, count * sizeof(Group));
  } else {
    GroupsToScalar(std::span{groups, count}, element, packed_width_);
  }
}

}  // namespace lyra::value

namespace {

using lyra::value::DpiOpenArray;

[[nodiscard]] auto Array(svOpenArrayHandle handle) -> DpiOpenArray* {
  return static_cast<DpiOpenArray*>(handle);
}

// The range a query reports of, that of a dimension holding nothing for a null
// handle -- the svdpi surface answers rather than faults.
[[nodiscard]] auto RangeOf(svOpenArrayHandle handle, int dimension)
    -> lyra::value::UnpackedRange {
  if (handle == nullptr) {
    return lyra::value::kEmptyRange;
  }
  return Array(handle)->Range(dimension);
}

[[nodiscard]] auto AddressOf(
    svOpenArrayHandle handle, std::span<const int> indices) -> void* {
  return handle == nullptr ? nullptr : Array(handle)->ElementAddress(indices);
}

// Copies one element's value to and from a caller's canonical groups. An
// element that does not exist, a null handle's among them, leaves the
// destination untouched, the same non-answer the addressing entries give as a
// null.
template <typename Group>
void GetVecVal(
    svOpenArrayHandle handle, std::span<const int> indices, Group* groups) {
  if (handle != nullptr) {
    Array(handle)->CopyToCanonical(indices, groups);
  }
}

template <typename Group>
void PutVecVal(
    svOpenArrayHandle handle, std::span<const int> indices,
    const Group* groups) {
  if (handle != nullptr) {
    Array(handle)->CopyFromCanonical(indices, groups);
  }
}

// An element's `svBit` or `svLogic` scalar is the select of its bit 0 (Annex
// H.10.1.1, H.11.5), 0 where it does not exist.
[[nodiscard]] auto GetBit(
    svOpenArrayHandle handle, std::span<const int> indices) -> svBit {
  svBitVecVal low = 0;
  if (handle != nullptr) {
    Array(handle)->CopyToCanonical(indices, &low, 1);
  }
  return svGetBitselBit(&low, 0);
}

[[nodiscard]] auto GetLogic(
    svOpenArrayHandle handle, std::span<const int> indices) -> svLogic {
  svLogicVecVal low{.aval = 0, .bval = 0};
  if (handle != nullptr) {
    Array(handle)->CopyToCanonical(indices, &low, 1);
  }
  return svGetBitselLogic(&low, 0);
}

void PutBit(
    svOpenArrayHandle handle, std::span<const int> indices, svBit value) {
  svBitVecVal low = 0;
  if (handle != nullptr &&
      Array(handle)->CopyToCanonical(indices, &low, 1) != 0) {
    svPutBitselBit(&low, 0, value);
    Array(handle)->CopyFromCanonical(indices, &low, 1);
  }
}

void PutLogic(
    svOpenArrayHandle handle, std::span<const int> indices, svLogic value) {
  svLogicVecVal low{.aval = 0, .bval = 0};
  if (handle != nullptr &&
      Array(handle)->CopyToCanonical(indices, &low, 1) != 0) {
    svPutBitselLogic(&low, 0, value);
    Array(handle)->CopyFromCanonical(indices, &low, 1);
  }
}

[[nodiscard]] auto Indices(const int* indices, int count)
    -> std::span<const int> {
  return {indices, static_cast<std::size_t>(count)};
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
// C reads; they are defined in C over the entries at the end, which take the
// indices as an array.
extern "C" {

auto svDimensions(const svOpenArrayHandle h) -> int {
  return h == nullptr ? 0 : Array(h)->Dimensions();
}

auto svLeft(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(RangeOf(h, d).left);
}

auto svRight(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(RangeOf(h, d).right);
}

auto svLow(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(RangeOf(h, d).Low());
}

auto svHigh(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(RangeOf(h, d).High());
}

auto svIncrement(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(lyra::support::IncrementOf(RangeOf(h, d).direction));
}

auto svSize(const svOpenArrayHandle h, int d) -> int {
  return static_cast<int>(RangeOf(h, d).Count());
}

auto svGetArrayPtr(const svOpenArrayHandle h) -> void* {
  return h == nullptr ? nullptr : Array(h)->Data();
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
  GetVecVal(s, std::array{indx1}, d);
}

void svGetBitArrElem2VecVal(
    svBitVecVal* d, const svOpenArrayHandle s, int indx1, int indx2) {
  GetVecVal(s, std::array{indx1, indx2}, d);
}

void svGetBitArrElem3VecVal(
    svBitVecVal* d, const svOpenArrayHandle s, int indx1, int indx2,
    int indx3) {
  GetVecVal(s, std::array{indx1, indx2, indx3}, d);
}

void svGetLogicArrElem1VecVal(
    svLogicVecVal* d, const svOpenArrayHandle s, int indx1) {
  GetVecVal(s, std::array{indx1}, d);
}

void svGetLogicArrElem2VecVal(
    svLogicVecVal* d, const svOpenArrayHandle s, int indx1, int indx2) {
  GetVecVal(s, std::array{indx1, indx2}, d);
}

void svGetLogicArrElem3VecVal(
    svLogicVecVal* d, const svOpenArrayHandle s, int indx1, int indx2,
    int indx3) {
  GetVecVal(s, std::array{indx1, indx2, indx3}, d);
}

void svPutBitArrElem1VecVal(
    const svOpenArrayHandle d, const svBitVecVal* s, int indx1) {
  PutVecVal(d, std::array{indx1}, s);
}

void svPutBitArrElem2VecVal(
    const svOpenArrayHandle d, const svBitVecVal* s, int indx1, int indx2) {
  PutVecVal(d, std::array{indx1, indx2}, s);
}

void svPutBitArrElem3VecVal(
    const svOpenArrayHandle d, const svBitVecVal* s, int indx1, int indx2,
    int indx3) {
  PutVecVal(d, std::array{indx1, indx2, indx3}, s);
}

void svPutLogicArrElem1VecVal(
    const svOpenArrayHandle d, const svLogicVecVal* s, int indx1) {
  PutVecVal(d, std::array{indx1}, s);
}

void svPutLogicArrElem2VecVal(
    const svOpenArrayHandle d, const svLogicVecVal* s, int indx1, int indx2) {
  PutVecVal(d, std::array{indx1, indx2}, s);
}

void svPutLogicArrElem3VecVal(
    const svOpenArrayHandle d, const svLogicVecVal* s, int indx1, int indx2,
    int indx3) {
  PutVecVal(d, std::array{indx1, indx2, indx3}, s);
}

auto svGetBitArrElem1(const svOpenArrayHandle s, int indx1) -> svBit {
  return GetBit(s, std::array{indx1});
}

auto svGetBitArrElem2(const svOpenArrayHandle s, int indx1, int indx2)
    -> svBit {
  return GetBit(s, std::array{indx1, indx2});
}

auto svGetBitArrElem3(
    const svOpenArrayHandle s, int indx1, int indx2, int indx3) -> svBit {
  return GetBit(s, std::array{indx1, indx2, indx3});
}

auto svGetLogicArrElem1(const svOpenArrayHandle s, int indx1) -> svLogic {
  return GetLogic(s, std::array{indx1});
}

auto svGetLogicArrElem2(const svOpenArrayHandle s, int indx1, int indx2)
    -> svLogic {
  return GetLogic(s, std::array{indx1, indx2});
}

auto svGetLogicArrElem3(
    const svOpenArrayHandle s, int indx1, int indx2, int indx3) -> svLogic {
  return GetLogic(s, std::array{indx1, indx2, indx3});
}

void svPutBitArrElem1(const svOpenArrayHandle d, svBit value, int indx1) {
  PutBit(d, std::array{indx1}, value);
}

void svPutBitArrElem2(
    const svOpenArrayHandle d, svBit value, int indx1, int indx2) {
  PutBit(d, std::array{indx1, indx2}, value);
}

void svPutBitArrElem3(
    const svOpenArrayHandle d, svBit value, int indx1, int indx2, int indx3) {
  PutBit(d, std::array{indx1, indx2, indx3}, value);
}

void svPutLogicArrElem1(const svOpenArrayHandle d, svLogic value, int indx1) {
  PutLogic(d, std::array{indx1}, value);
}

void svPutLogicArrElem2(
    const svOpenArrayHandle d, svLogic value, int indx1, int indx2) {
  PutLogic(d, std::array{indx1, indx2}, value);
}

void svPutLogicArrElem3(
    const svOpenArrayHandle d, svLogic value, int indx1, int indx2, int indx3) {
  PutLogic(d, std::array{indx1, indx2, indx3}, value);
}

auto LyraSvUnpackedDimensions(svOpenArrayHandle h) -> int {
  return h == nullptr ? 0 : Array(h)->UnpackedDimensions();
}

auto LyraSvElementAddress(svOpenArrayHandle h, const int* indices, int count)
    -> void* {
  return AddressOf(h, Indices(indices, count));
}

void LyraSvGetBitVecVal(
    svOpenArrayHandle s, const int* indices, int count, svBitVecVal* d) {
  GetVecVal(s, Indices(indices, count), d);
}

void LyraSvGetLogicVecVal(
    svOpenArrayHandle s, const int* indices, int count, svLogicVecVal* d) {
  GetVecVal(s, Indices(indices, count), d);
}

void LyraSvPutBitVecVal(
    svOpenArrayHandle d, const int* indices, int count, const svBitVecVal* s) {
  PutVecVal(d, Indices(indices, count), s);
}

void LyraSvPutLogicVecVal(
    svOpenArrayHandle d, const int* indices, int count,
    const svLogicVecVal* s) {
  PutVecVal(d, Indices(indices, count), s);
}

auto LyraSvGetBit(svOpenArrayHandle s, const int* indices, int count) -> svBit {
  return GetBit(s, Indices(indices, count));
}

auto LyraSvGetLogic(svOpenArrayHandle s, const int* indices, int count)
    -> svLogic {
  return GetLogic(s, Indices(indices, count));
}

void LyraSvPutBit(
    svOpenArrayHandle d, const int* indices, int count, svBit value) {
  PutBit(d, Indices(indices, count), value);
}

void LyraSvPutLogic(
    svOpenArrayHandle d, const int* indices, int count, svLogic value) {
  PutLogic(d, Indices(indices, count), value);
}

}  // extern "C"
