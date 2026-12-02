#include "lyra/backend/cpp/string_literal.hpp"

#include <cstddef>
#include <string_view>

#include "lyra/backend/cpp/target_text.hpp"

namespace lyra::backend::cpp {

namespace {

constexpr std::string_view kOctalDigits = "01234567";

// A control character is written as the three-digit octal escape C++ reads
// back: an octal escape ends after three digits, so a digit that follows it in
// the text stays a character of its own, where a hexadecimal escape would read
// on into it.
void WriteOctalEscape(unsigned char c, TargetText& out) {
  out += "\\";
  out += kOctalDigits.substr(static_cast<std::size_t>(c >> 6U), 1);
  out += kOctalDigits.substr(static_cast<std::size_t>((c >> 3U) & 7U), 1);
  out += kOctalDigits.substr(static_cast<std::size_t>(c & 7U), 1);
}

}  // namespace

void WriteCStringLiteral(std::string_view s, TargetText& out) {
  out += "\"";
  for (char c : s) {
    switch (c) {
      case '"':
        out += "\\\"";
        break;
      case '\\':
        out += "\\\\";
        break;
      case '\n':
        out += "\\n";
        break;
      case '\t':
        out += "\\t";
        break;
      case '\r':
        out += "\\r";
        break;
      default:
        if (static_cast<unsigned char>(c) < 0x20) {
          WriteOctalEscape(static_cast<unsigned char>(c), out);
        } else {
          out += std::string_view{&c, 1};
        }
        break;
    }
  }
  out += "\"";
}

}  // namespace lyra::backend::cpp
