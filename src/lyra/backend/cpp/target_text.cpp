#include "lyra/backend/cpp/target_text.hpp"

#include <algorithm>
#include <array>
#include <charconv>
#include <cstddef>
#include <cstdint>
#include <format>
#include <iterator>
#include <limits>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>

#include "lyra/backend/cpp/api.hpp"
#include "lyra/backend/cpp/string_literal.hpp"
#include "lyra/base/internal_error.hpp"

namespace lyra::backend::cpp {

namespace {

// Indentation is copied from a fixed run of spaces rather than built a space at
// a time.
constexpr std::string_view kSpaces = "                                ";

constexpr std::size_t kSpacesPerLevel = 2;

// The marks of the line what follows stands at: the file's own, or a line of
// the source. Which `#line` a line of the file needs is known only once the
// file's text is final, so a mark stands in its place until then. The
// compiler refuses either as written, so a file whose directives were never
// worked out does not build.
constexpr std::string_view kOwnLinesMark = "#line __lyra_own_lines__";
constexpr std::string_view kSourceLineMark = "#line __lyra_source_line__ ";

constexpr std::string_view kLineDirective = "#line ";

// `line` as it stands after `opening`, which says what the text is of it.
auto LineNamed(std::string_view opening, const SourceLine& line)
    -> std::string {
  std::string text(opening);
  std::format_to(std::back_inserter(text), "{} {}", line.line, line.file);
  return text;
}

auto LineDirective(const SourceLine& line) -> std::string {
  return LineNamed(kLineDirective, line);
}

auto SourceLineMark(const SourceLine& line) -> std::string {
  return LineNamed(kSourceLineMark, line);
}

// The source line `text` marks, or nothing where it is no such mark.
auto MarkedLine(std::string_view text) -> std::optional<SourceLine> {
  if (!text.starts_with(kSourceLineMark)) {
    return std::nullopt;
  }
  text.remove_prefix(kSourceLineMark.size());
  const std::size_t space = text.find(' ');
  if (space == std::string_view::npos) {
    return std::nullopt;
  }
  const std::string_view digits = text.substr(0, space);
  SourceLine marked{.file = std::string(text.substr(space + 1)), .line = 0};
  const std::from_chars_result number = std::from_chars(
      std::to_address(digits.begin()), std::to_address(digits.end()),
      marked.line);
  if (number.ec != std::errc{} || number.ptr != std::to_address(digits.end())) {
    return std::nullopt;
  }
  return marked;
}

// Wide enough for any 64-bit value in any base this target writes, sign
// included.
constexpr std::size_t kNumberRoom = 72;

template <typename Integer>
void AppendNumber(TargetText& out, Integer value, int base) {
  std::array<char, kNumberRoom> room{};
  const std::to_chars_result result = std::to_chars(
      std::to_address(room.begin()), std::to_address(room.end()), value, base);
  if (result.ec != std::errc{}) {
    throw InternalError(
        "backend::cpp: a whole number did not fit the room kept for writing "
        "one -- please report this as a bug");
  }
  out += std::string_view(std::to_address(room.begin()), result.ptr);
}

}  // namespace

auto TargetText::operator+=(std::string_view text) -> TargetText& {
  // An empty write is not a section's first byte, so it does not write the
  // section's blank line.
  if (text.empty()) {
    return *this;
  }
  PayWhatIsOwed();
  text_ += text;
  return *this;
}

void TargetText::OpenLine() {
  std::size_t remaining = depth_ * kSpacesPerLevel;
  if (remaining == 0) {
    return;
  }
  PayWhatIsOwed();
  while (remaining > kSpaces.size()) {
    text_ += kSpaces;
    remaining -= kSpaces.size();
  }
  text_ += kSpaces.substr(0, remaining);
}

void TargetText::Indent() {
  ++depth_;
}

void TargetText::Outdent() {
  --depth_;
}

void TargetText::PayWhatIsOwed() {
  text_.append(owed_blank_lines_, '\n');
  owed_blank_lines_ = 0;
  MoveToLine();
}

void TargetText::MoveToLine() {
  if (source_line_ == marked_line_) {
    return;
  }
  if (!text_.empty() && text_.back() != '\n') {
    text_ += '\n';
  }
  text_ += source_line_.has_value() ? SourceLineMark(*source_line_)
                                    : std::string(kOwnLinesMark);
  text_ += '\n';
  marked_line_ = source_line_;
}

// Each line stands at the source line marked last before it, and a line the
// compiler would read at another is preceded by the `#line` it needs, as
// Bison works out the number of each line it copies from a grammar in the one
// pass writing its output. A blank line holds no code, so it needs none. Every
// line written ends with a newline, as a preprocessor's output does.
auto ResolveLineDirectives(std::string_view file, std::string_view text)
    -> std::string {
  TargetText own_file;
  WriteCStringLiteral(file, own_file);
  std::string resolved;
  resolved.reserve(text.size());
  // The line the next line of `resolved` is, and the source line the compiler
  // reads it at.
  std::uint32_t physical = 1;
  SourceLine read_at{.file = std::string(own_file.View()), .line = 1};
  std::optional<SourceLine> marked;
  const auto write_line = [&](std::string_view line) {
    resolved += line;
    resolved += '\n';
    ++physical;
    ++read_at.line;
  };
  std::size_t start = 0;
  while (start < text.size()) {
    const std::size_t end = std::min(text.find('\n', start), text.size());
    const std::string_view line = text.substr(start, end - start);
    start = end + 1;
    const std::string_view mark =
        line.substr(std::min(line.find_first_not_of(' '), line.size()));
    if (mark == kOwnLinesMark) {
      marked.reset();
      continue;
    }
    if (std::optional<SourceLine> named = MarkedLine(mark)) {
      marked = std::move(named);
      continue;
    }
    if (!line.empty()) {
      // A line of the file's own stands at the line it is written on, which
      // is one further down where a directive goes first.
      SourceLine wanted = marked.value_or(
          SourceLine{.file = std::string(own_file.View()), .line = physical});
      if (read_at != wanted) {
        if (!marked.has_value()) ++wanted.line;
        write_line(LineDirective(wanted));
        read_at = std::move(wanted);
      }
    }
    write_line(line);
  }
  return resolved;
}

void WriteNumber(TargetText& out, std::uint64_t value, int base) {
  AppendNumber(out, value, base);
}

void WriteNumber(TargetText& out, std::int64_t value, int base) {
  AppendNumber(out, value, base);
}

void WriteInt64Constant(TargetText& out, std::int64_t value) {
  if (value == std::numeric_limits<std::int64_t>::min()) {
    out += "(-9223372036854775807LL - 1)";
    return;
  }
  WriteNumber(out, value, 10);
  out += "LL";
}

}  // namespace lyra::backend::cpp
