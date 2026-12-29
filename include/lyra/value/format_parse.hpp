#pragma once

#include <cstddef>
#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/value/format.hpp"

namespace lyra::value {

// What a format directive carries ahead of its conversion character. LRM
// 21.2.1.2 admits a non-negative field width alone; the wider set is the C
// formatting LRM 21.2.1.1 Table 21-2 grants the real conversions, so a
// precision and a fill reach only those. The front end also accepts a
// justification on every conversion that fills a field, where LRM 21.2.1.2
// defines none. `-1` on width or precision means the directive left it unset,
// so the formatter uses its per-kind default.
struct FormatModifiers {
  std::int32_t width = -1;
  std::int32_t precision = -1;
  bool zero_pad = false;
  bool left_align = false;
};

// One piece of a parsed format string. A directive is a stretch of literal
// text, a `%m` hierarchical-name directive (LRM 21.2.1.5) or a `%l` library
// binding directive (LRM 33.7), neither of which consumes an operand, or a
// value directive that consumes one operand and formats it under `kind`.
struct FormatDirective {
  enum class Role : std::uint8_t {
    kLiteral,
    kModulePath,
    kLibraryBinding,
    kValue,
  };
  Role role = Role::kLiteral;
  std::string literal;
  FormatKind kind = FormatKind::kDecimal;
  FormatModifiers modifiers;
};

// The ways a directive can be malformed. Reported as a plain value rather than
// a diagnostic because the same parse runs at simulation time, where the
// compile-time diagnostic vocabulary does not exist.
enum class FormatParseError : std::uint8_t {
  kNone,
  kUnknownSpecifier,
  kWidthOverflow,
  kPrecisionOverflow,
  kModifierNotPermitted,
};

// What a width or a precision too great for a field to have is told as,
// whenever the format string is parsed.
inline constexpr std::string_view kFieldNumberTooGreat =
    "a field width or a precision above 2147483647 in a format string is not "
    "yet supported";

// Either the directives or the first malformed one, never both. `error_offset`
// locates the offending `%` within the format text, so a compile-time caller
// can resolve it against the format string's source span.
struct FormatParseResult {
  std::vector<FormatDirective> directives;
  FormatParseError error = FormatParseError::kNone;
  std::size_t error_offset = 0;
};

// Parse an SV format string into directives (LRM 21.2.1.1). The grammar has no
// dependency on the compile-time diagnostic layer, so one parse serves both a
// literal format string, whose directives are known at compile time, and one
// carried as a value and known only at simulation time (LRM 21.3.3).
[[nodiscard]] auto ParseFormatString(std::string_view text)
    -> FormatParseResult;

}  // namespace lyra::value
