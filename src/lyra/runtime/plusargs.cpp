#include "lyra/runtime/plusargs.hpp"

#include <cctype>
#include <cstddef>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/runtime/command_line.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/scan.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

namespace {

// LRM 21.6: the user string is "plusarg_string format_string". The plusarg
// string runs to the first `%` that is not half of a `%%`, which stands for one
// percent sign as it does in a $display format (LRM 21.2.1); the letter after
// that `%`, past an optional leading `0`, names the conversion.
struct ParsedUserString {
  std::string prefix;
  std::optional<char> letter;
};

auto ParseUserString(std::string_view user) -> ParsedUserString {
  ParsedUserString parsed;
  std::size_t at = 0;
  while (at < user.size()) {
    if (user[at] != '%') {
      parsed.prefix.push_back(user[at]);
      ++at;
      continue;
    }
    if (at + 1 < user.size() && user[at + 1] == '%') {
      parsed.prefix.push_back('%');
      at += 2;
      continue;
    }
    std::size_t letter_at = at + 1;
    if (letter_at < user.size() && user[letter_at] == '0') {
      ++letter_at;
    }
    if (letter_at < user.size()) {
      parsed.letter = user[letter_at];
    }
    return parsed;
  }
  return parsed;
}

// A remainder `read` takes to its last character, or the value 'bx where one
// is illegal for its conversion (LRM 21.6).
template <typename Read>
auto ReadWhole(std::string_view remainder, const Read& read)
    -> value::ScanField {
  value::StringScanInput input(remainder);
  std::optional<value::ScanField> field = read(input);
  if (!field.has_value() || input.Peek() != value::ScanInput::kNoByte) {
    return value::FilledField(value::FourStateBit::kUnknown);
  }
  return *std::move(field);
}

// The remainder of a matching plusarg read by the conversion `letter` names,
// in either case, or nothing where no string remains: LRM 21.6 stores a zero
// or an empty string there whatever the format, which is no field of
// characters a conversion rejects, and so not 'bx.
auto ReadRemainder(std::string_view remainder, char letter)
    -> std::optional<value::ScanField> {
  const auto read = [&](auto convert) -> std::optional<value::ScanField> {
    if (remainder.empty()) return std::nullopt;
    return convert();
  };
  const auto number = [&](value::NumberBase base) {
    return read([&] {
      return ReadWhole(remainder, [&](value::ScanInput& input) {
        return value::ReadNumberField(input, base, 0);
      });
    });
  };
  const auto conversion =
      static_cast<char>(std::tolower(static_cast<unsigned char>(letter)));
  switch (conversion) {
    case 's':
      return read([&] {
        return value::ScanField{value::String(std::string(remainder))};
      });
    case 'd':
      return number(value::NumberBase::kDecimal);
    case 'o':
      return number(value::NumberBase::kOctal);
    case 'h':
    case 'x':
      return number(value::NumberBase::kHexadecimal);
    case 'b':
      return number(value::NumberBase::kBinary);
    case 'e':
    case 'f':
    case 'g':
      return read([&] {
        return ReadWhole(remainder, [](value::ScanInput& input) {
          return value::ReadRealField(input, 0);
        });
      });
    default:
      throw SimulationError(
          "'%{}' is not a format '$value$plusargs' converts by", letter);
  }
}

}  // namespace

auto PlusargsFrom(std::span<const std::string> words)
    -> std::vector<std::string> {
  std::vector<std::string> plusargs;
  const auto arguments = words | std::views::drop(1);
  for (const std::string& argument : arguments) {
    if (argument.starts_with("+")) {
      plusargs.emplace_back(argument.substr(1));
    }
  }
  return plusargs;
}

auto MatchPlusargPrefix(
    std::span<const std::string> plusargs, std::string_view prefix)
    -> std::optional<std::string_view> {
  for (const std::string& token : plusargs) {
    const std::string_view content{token};
    if (content.starts_with(prefix)) {
      return content.substr(prefix.size());
    }
  }
  return std::nullopt;
}

auto TestPlusargs(RuntimeEffects& runtime, const value::String& user_string)
    -> value::Int {
  const auto match =
      MatchPlusargPrefix(runtime.CommandLine().Plusargs(), user_string.View());
  return value::Int::FromBool(match.has_value());
}

auto MatchValuePlusarg(
    std::span<const std::string> plusargs, std::string_view user_string)
    -> std::optional<MatchedPlusarg> {
  const ParsedUserString parsed = ParseUserString(user_string);
  const auto match = MatchPlusargPrefix(plusargs, parsed.prefix);
  if (!match.has_value()) return std::nullopt;
  if (!parsed.letter.has_value()) {
    throw SimulationError(
        "the first argument of '$value$plusargs' names no format to convert "
        "the plusarg by");
  }
  return MatchedPlusarg{.converted = ReadRemainder(*match, *parsed.letter)};
}

auto MatchValuePlusarg(
    RuntimeEffects& runtime, const value::String& user_string)
    -> std::optional<MatchedPlusarg> {
  return MatchValuePlusarg(
      runtime.CommandLine().Plusargs(), user_string.View());
}

auto PlusargFieldAsReal(const value::ScanField& field) -> value::Real {
  return std::visit(
      Overloaded{
          [](const value::WrittenWords& number) {
            return value::Real::ConvertFromIntegral(number.View());
          },
          [](const value::Real& real) { return real; },
          [](const value::String&) -> value::Real {
            throw SimulationError(
                "text read by '$value$plusargs' does not convert to a real "
                "number");
          },
      },
      field);
}

auto PlusargFieldAsText(const value::ScanField& field) -> value::String {
  return std::visit(
      Overloaded{
          [](const value::WrittenWords&) -> value::String {
            throw SimulationError(
                "a number read by '$value$plusargs' does not convert to text");
          },
          [](const value::Real&) -> value::String {
            throw SimulationError(
                "a real number read by '$value$plusargs' does not convert to "
                "text");
          },
          [](const value::String& text) { return text; },
      },
      field);
}

}  // namespace lyra::runtime
