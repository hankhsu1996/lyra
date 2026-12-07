#pragma once

#include <bit>
#include <cmath>
#include <cstdint>
#include <string>
#include <type_traits>

#include "lyra/support/float_width.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/value/concepts.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/scalar.hpp"

namespace lyra::value {

// Runtime representation of the SystemVerilog real family (LRM 6.12).
// `RealValue<double>` is `real` / `realtime` (LRM 6.12.1 makes them one type);
// `RealValue<float>` is `shortreal`. The two differ only in host precision, so
// one template carries both. The operator surface mirrors LRM Table 11-1, and
// adds the case equality the front end gives real operands.
template <typename Host>
class RealValue {
 public:
  using HostType = Host;

  constexpr RealValue() = default;
  constexpr explicit RealValue(Host v) : v_(v) {
  }

  // LRM 6.12.1: a `shortreal` <-> `real` reshape is a host float-precision
  // cast. Explicit so the two precisions never convert implicitly.
  template <typename Other>
  constexpr explicit RealValue(const RealValue<Other>& o)
      : v_(static_cast<Host>(o.Value())) {
  }

  [[nodiscard]] constexpr auto Value() const -> Host {
    return v_;
  }

  // LRM 6.12.1: an integral value of any width, as the real nearest the
  // number it is, with its x and z bits read as 0; the other way, a real
  // rounds to the nearest integer, ties away from zero, which
  // is kept to the integral type's width as a number carried into it is.
  [[nodiscard]] static auto ConvertFromIntegral(AnyConstIntegralView auto value)
      -> RealValue {
    return RealValue{ToFloating<Host>(value)};
  }
  template <IntegralValue I>
  [[nodiscard]] static auto ConvertFromIntegral(const I& value) -> RealValue {
    return ConvertFromIntegral(value.View());
  }
  template <IntegralValue I>
  [[nodiscard]] auto ToIntegral() const -> I {
    I out = I::Zero();
    RoundInto(out.AsMutableWords().MutableView());
    return out;
  }
  template <
      PlaneWord WrittenWord, std::size_t kWrittenValueWords,
      std::size_t kWrittenUnknownWords>
  void RoundInto(
      IntegralViewOf<WrittenWord, kWrittenValueWords, kWrittenUnknownWords> out)
      const {
    FromFloating(out, std::round(v_));
  }

  // LRM 20.5 `$rtoi` drops the fraction instead of rounding it, so a value
  // moves toward zero rather than toward the nearest integer, kept to 64 bits
  // as a number carried into one is.
  [[nodiscard]] auto Truncate() const -> std::int64_t {
    LongInt out = LongInt::Zero();
    FromFloating(out.AsMutableWords().MutableView(), std::trunc(v_));
    return ToInt64(out.View());
  }

  // LRM 20.5 `$realtobits` / `$bitstoreal`: the IEEE 754 pattern the value is
  // stored as, carried as an integer. This preserves the bits where LRM 6.12.1
  // conversion preserves the number, so the two are different operations on
  // the same pair of types and a value carried out and back is unchanged.
  [[nodiscard]] auto ToBits() const -> std::int64_t {
    return static_cast<std::int64_t>(std::bit_cast<BitsType>(v_));
  }
  [[nodiscard]] static auto FromBits(std::int64_t bits) -> RealValue {
    return RealValue{std::bit_cast<Host>(static_cast<BitsType>(bits))};
  }

  // LRM 11.3.1 arithmetic on real produces real.
  [[nodiscard]] auto operator+(const RealValue& o) const -> RealValue {
    return RealValue{static_cast<Host>(v_ + o.v_)};
  }
  [[nodiscard]] auto operator-(const RealValue& o) const -> RealValue {
    return RealValue{static_cast<Host>(v_ - o.v_)};
  }
  [[nodiscard]] auto operator*(const RealValue& o) const -> RealValue {
    return RealValue{static_cast<Host>(v_ * o.v_)};
  }
  [[nodiscard]] auto operator/(const RealValue& o) const -> RealValue {
    return RealValue{static_cast<Host>(v_ / o.v_)};
  }
  [[nodiscard]] auto operator-() const -> RealValue {
    return RealValue{static_cast<Host>(-v_)};
  }
  // LRM 11.4.3 `**` on real operands and the LRM 20.8.2 `$pow` row ask for the
  // same operation, so both spellings arrive here.
  [[nodiscard]] auto Pow(const RealValue& o) const -> RealValue {
    return RealValue{static_cast<Host>(std::pow(v_, o.v_))};
  }

  // LRM 20.8.2 Table 20-4 cross-lists each of these with one C standard math
  // library function and defines its behavior to be that function's, edge
  // cases included, so each one delegates rather than deciding anything of its
  // own.
  [[nodiscard]] auto Ln() const -> RealValue {
    return RealValue{static_cast<Host>(std::log(v_))};
  }
  [[nodiscard]] auto Log10() const -> RealValue {
    return RealValue{static_cast<Host>(std::log10(v_))};
  }
  [[nodiscard]] auto Exp() const -> RealValue {
    return RealValue{static_cast<Host>(std::exp(v_))};
  }
  [[nodiscard]] auto Sqrt() const -> RealValue {
    return RealValue{static_cast<Host>(std::sqrt(v_))};
  }
  [[nodiscard]] auto Floor() const -> RealValue {
    return RealValue{static_cast<Host>(std::floor(v_))};
  }
  [[nodiscard]] auto Ceil() const -> RealValue {
    return RealValue{static_cast<Host>(std::ceil(v_))};
  }
  [[nodiscard]] auto Sin() const -> RealValue {
    return RealValue{static_cast<Host>(std::sin(v_))};
  }
  [[nodiscard]] auto Cos() const -> RealValue {
    return RealValue{static_cast<Host>(std::cos(v_))};
  }
  [[nodiscard]] auto Tan() const -> RealValue {
    return RealValue{static_cast<Host>(std::tan(v_))};
  }
  [[nodiscard]] auto Asin() const -> RealValue {
    return RealValue{static_cast<Host>(std::asin(v_))};
  }
  [[nodiscard]] auto Acos() const -> RealValue {
    return RealValue{static_cast<Host>(std::acos(v_))};
  }
  [[nodiscard]] auto Atan() const -> RealValue {
    return RealValue{static_cast<Host>(std::atan(v_))};
  }
  [[nodiscard]] auto Atan2(const RealValue& o) const -> RealValue {
    return RealValue{static_cast<Host>(std::atan2(v_, o.v_))};
  }
  [[nodiscard]] auto Hypot(const RealValue& o) const -> RealValue {
    return RealValue{static_cast<Host>(std::hypot(v_, o.v_))};
  }
  [[nodiscard]] auto Sinh() const -> RealValue {
    return RealValue{static_cast<Host>(std::sinh(v_))};
  }
  [[nodiscard]] auto Cosh() const -> RealValue {
    return RealValue{static_cast<Host>(std::cosh(v_))};
  }
  [[nodiscard]] auto Tanh() const -> RealValue {
    return RealValue{static_cast<Host>(std::tanh(v_))};
  }
  [[nodiscard]] auto Asinh() const -> RealValue {
    return RealValue{static_cast<Host>(std::asinh(v_))};
  }
  [[nodiscard]] auto Acosh() const -> RealValue {
    return RealValue{static_cast<Host>(std::acosh(v_))};
  }
  [[nodiscard]] auto Atanh() const -> RealValue {
    return RealValue{static_cast<Host>(std::atanh(v_))};
  }

  // LRM 11.4.1 Table 11-1: `+= -= *= /=` apply to real operands.
  auto operator+=(const RealValue& o) -> RealValue& {
    v_ = static_cast<Host>(v_ + o.v_);
    return *this;
  }
  auto operator-=(const RealValue& o) -> RealValue& {
    v_ = static_cast<Host>(v_ - o.v_);
    return *this;
  }
  auto operator*=(const RealValue& o) -> RealValue& {
    v_ = static_cast<Host>(v_ * o.v_);
    return *this;
  }
  auto operator/=(const RealValue& o) -> RealValue& {
    v_ = static_cast<Host>(v_ / o.v_);
    return *this;
  }

  // LRM 11.4.2: increment / decrement on a real operand changes it by 1.0.
  auto operator++() -> RealValue& {
    v_ = static_cast<Host>(v_ + 1);
    return *this;
  }
  auto operator--() -> RealValue& {
    v_ = static_cast<Host>(v_ - 1);
    return *this;
  }
  auto operator++(int) -> RealValue {
    RealValue old = *this;
    ++(*this);
    return old;
  }
  auto operator--(int) -> RealValue {
    RealValue old = *this;
    --(*this);
    return old;
  }

  // LRM 11.4.4 relational: a bit (real carries no x/z).
  [[nodiscard]] auto operator<(const RealValue& o) const -> Bit {
    return Bit::FromBool(v_ < o.v_);
  }
  [[nodiscard]] auto operator<=(const RealValue& o) const -> Bit {
    return Bit::FromBool(v_ <= o.v_);
  }
  [[nodiscard]] auto operator>(const RealValue& o) const -> Bit {
    return Bit::FromBool(v_ > o.v_);
  }
  [[nodiscard]] auto operator>=(const RealValue& o) const -> Bit {
    return Bit::FromBool(v_ >= o.v_);
  }

  // LRM 11.4.5 `==` / `!=` (Any data type), compared as real values.
  [[nodiscard]] auto operator==(const RealValue& o) const -> Bit {
    return Bit::FromBool(v_ == o.v_);
  }
  [[nodiscard]] auto operator!=(const RealValue& o) const -> Bit {
    return Bit::FromBool(v_ != o.v_);
  }

  // LRM Table 11-1 gives `===` no real operand, and the front end accepts one
  // and compares the two as values, so `+0.0` and `-0.0` are equal and a NaN
  // equals nothing.
  [[nodiscard]] auto CaseEqual(const RealValue& o) const -> Bit {
    return Bit::FromBool(v_ == o.v_);
  }

  // LRM 9.4.2 update event predicate (engine change-detection hook): compares
  // the raw bit pattern, so +0.0 / -0.0 differ and a NaN classifies by its
  // bits, both required for "did the storage cell's bits change". This is an
  // engine hook, not an SV operator, and differs from `===` on exactly those
  // two.
  [[nodiscard]] auto IsBitIdentical(const RealValue& o) const -> bool {
    return std::bit_cast<BitsType>(v_) == std::bit_cast<BitsType>(o.v_);
  }

  // LRM 6.12 reals have no X/Z plane.
  [[nodiscard]] static auto HasUnknown() -> bool {
    return false;
  }

  // LRM 11.4.7 / 12.4: a real in a boolean context is true when non-zero.
  explicit operator bool() const {
    return v_ != Host{0};
  }

  // A real read as the C float of its width, which it is (LRM 6.12), as a
  // real crossing to a foreign call is (LRM 35.5.6).
  explicit operator Host() const {
    return v_;
  }

 private:
  using BitsType =
      std::conditional_t<sizeof(Host) == 8, std::uint64_t, std::uint32_t>;

  Host v_ = Host{0};
};

using Real = RealValue<double>;
using ShortReal = RealValue<float>;

template <typename T>
inline constexpr bool kIsReal = false;
template <typename Host>
inline constexpr bool kIsReal<RealValue<Host>> = true;

// LRM 6.12.1: a `shortreal` read as a `real` or the other way, the host's own
// float-precision conversion.
template <typename To, typename Host>
  requires kIsReal<To>
[[nodiscard]] auto Convert(const RealValue<Host>& from) -> To {
  return To{from};
}

// LRM 21.2.1 real formatting. Delegates to the host-precision formatter
// (`Formatter<double>` / `Formatter<float>`); the %f / %e / %g precision comes
// from the spec, not the host width.
template <typename Host>
struct Formatter<RealValue<Host>> {
  static auto Format(
      const FormatSpec& spec, const RealValue<Host>& value,
      const FormatContext& ctx) -> std::string {
    return Formatter<Host>::Format(spec, value.Value(), ctx);
  }
};

// Generated code lays a real out as the scalar it is and copies it as its
// bytes, so the class is that scalar and nothing besides.
static_assert(
    support::Layout{.size = sizeof(Real), .align = alignof(Real)} ==
        FactsOf(RealScalar{.width = support::FloatWidth::k64}).layout &&
    std::is_trivially_copyable_v<Real>);
static_assert(
    support::Layout{.size = sizeof(ShortReal), .align = alignof(ShortReal)} ==
        FactsOf(RealScalar{.width = support::FloatWidth::k32}).layout &&
    std::is_trivially_copyable_v<ShortReal>);

static_assert(LyraValue<Real>);
static_assert(LyraValue<ShortReal>);
static_assert(Ordered<Real>);
static_assert(Ordered<ShortReal>);
static_assert(CaseEqualComparable<Real>);
static_assert(CaseEqualComparable<ShortReal>);

}  // namespace lyra::value
