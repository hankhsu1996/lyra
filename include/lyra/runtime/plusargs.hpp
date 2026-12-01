#pragma once

#include <concepts>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/base/source_location.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/scan.hpp"
#include "lyra/value/string.hpp"
#include "lyra/value/tuple.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// Which words of a command line are plusargs, with the `+` that marks one
// removed (LRM 21.6). The program's own name leads the words and is no
// argument. Every way of starting a simulation classifies its words through
// this, so the answer is decided once.
[[nodiscard]] auto PlusargsFrom(std::span<const std::string> words)
    -> std::vector<std::string>;

// The remainder, after `prefix`, of the first of `plusargs` that starts with
// it, searched in the order given (LRM 21.6), or none.
[[nodiscard]] auto MatchPlusargPrefix(
    std::span<const std::string> plusargs, std::string_view prefix)
    -> std::optional<std::string_view>;

// LRM 21.6 $test$plusargs. Returns 1 on prefix match, 0 otherwise, as an SV
// `int`.
auto TestPlusargs(RuntimeEffects& runtime, const value::String& user_string)
    -> value::Int;

// LRM 21.6 $value$plusargs. `user_string` is "plusarg_string format_string",
// the plusarg string written as a $display format is, so `%%` stands for one
// percent sign. Where a plusarg starts with the plusarg string, what remains of
// it is read whole as the format's conversion names -- a number by `%d`, `%o`,
// `%h`, `%x` or `%b`, a real number by `%e`, `%f` or `%g`, the text itself by
// `%s`, each letter in either case and after a leading `0` -- and that is the
// match; none where no plusarg matches. A remainder holding a character its
// conversion does not take, a white space among them, is the value 'bx. Where
// no string remains nothing is converted, and the variable takes its type's
// zero or empty string whatever the format. A user string naming no conversion,
// or one LRM 21.6 does not list, is refused where a plusarg matches it.
struct MatchedPlusarg {
  std::optional<value::ScanField> converted;
};
[[nodiscard]] auto MatchValuePlusarg(
    std::span<const std::string> plusargs, std::string_view user_string)
    -> std::optional<MatchedPlusarg>;

// The same, over the run's own plusargs.
[[nodiscard]] auto MatchValuePlusarg(
    RuntimeEffects& runtime, const value::String& user_string)
    -> std::optional<MatchedPlusarg>;

// The field as a real or as text, converted as the language converts its kind
// to that one: a number becomes the real nearest it (LRM 6.12.1). A field the
// language converts to no value of that kind -- a number or a real as text,
// text as a real (LRM 6.16) -- is refused when the run meets it, since only the
// run knows which conversion the format names (LRM 21.6).
[[nodiscard]] auto PlusargFieldAsReal(const value::ScanField& field)
    -> value::Real;
[[nodiscard]] auto PlusargFieldAsText(const value::ScanField& field)
    -> value::String;

// The field stored into `out` as a value of its type, written where it lies,
// since an integral value may be too wide for a frame to hold a second copy.
template <value::IntegralValue T>
void StorePlusargField(const value::ScanField& field, T& out) {
  value::StoreField(field, out.AsMutableWords().MutableView());
}
template <typename T>
  requires value::kIsReal<T>
void StorePlusargField(const value::ScanField& field, T& out) {
  out = value::Convert<T>(PlusargFieldAsReal(field));
}
template <std::same_as<value::String> T>
void StorePlusargField(const value::ScanField& field, T& out) {
  out = PlusargFieldAsText(field);
}

// LRM 21.6 $value$plusargs converting to `T`, a type the library defines:
// whether a plusarg matched, beside the field converted to `T` -- or `T`'s zero
// or empty string where nothing was converted, which the variable takes where
// no string remained and nothing reads where no plusarg matched. A format
// refused is reported where the call is written.
template <typename T>
auto ValuePlusargs(
    RuntimeEffects& runtime, const value::String& user_string,
    base::SourceLocation at) -> value::Tuple<value::Int, T> {
  const base::SourceLocationScope bound(at);
  value::Tuple<value::Int, T> answer;
  const std::optional<MatchedPlusarg> match =
      MatchValuePlusarg(runtime, user_string);
  answer.template Component<0>() = value::Int::FromBool(match.has_value());
  if (match.has_value() && match->converted.has_value()) {
    StorePlusargField(*match->converted, answer.template Component<1>());
  }
  return answer;
}

}  // namespace lyra::runtime
