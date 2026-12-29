#pragma once

#include <concepts>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <type_traits>
#include <utility>
#include <variant>

#include "lyra/support/library_decl.hpp"

namespace lyra::backend::cpp {

// A class some text names without needing it complete, declared together with
// the definition its objects carry: `class sv_class_c1_D; extern const
// ObjectDefinition sv_definition_sv_class_c1_D;`.
struct ForwardClass {
  std::string cpp_class;
  std::string cpp_definition;

  auto operator<=>(const ForwardClass&) const = default;
};

// A constant of the runtime library's type `type` that the text names by
// itself, `extern const Typespec sv_typespec_t6_pair_t;`: the typespec of a
// typedef (LRM 37.25), which only the bodies building the scope declaring the
// typedef define, so no header every body writes alike can declare it, or what
// a namespace states of itself (LRM 37.10), of which all a call of its
// `context` import reads is the address.
struct ForwardConstant {
  support::LibraryDecl type;
  std::string cpp_constant;

  auto operator<=>(const ForwardConstant&) const = default;
};

// What some text names that the file holding the text declares itself, in the
// namespace of the unit declaring it, rather than including anything of that
// unit. It holds each name as C++ spells it where that unit writes it, so a
// file declaring it forward and the file defining it name the same entity.
struct ForwardDeclaration {
  std::string cpp_namespace;
  std::variant<ForwardClass, ForwardConstant> declared;

  auto operator<=>(const ForwardDeclaration&) const = default;
};

// A line of the source text a line of the target stands at: the file, as the
// C string literal a `#line` names it by, and the line.
struct SourceLine {
  std::string file;
  std::uint32_t line = 0;

  auto operator==(const SourceLine&) const -> bool = default;
};

// An output file, written front to back. It also keeps five things writers
// would otherwise have to pass around: the current indentation, which
// `OpenLine` applies; the blank lines between sections, which are written only
// once the next section actually writes something; the source line what is
// written next stands at, marked the same way; the files what was written
// needs included ahead of it; and what it names that it only needs declared.
// Whoever lays the text into a file reads the last two once the text is whole.
class TargetText {
 public:
  auto operator+=(std::string_view text) -> TargetText&;

  // Lays text written elsewhere into this one, with what it needs included and
  // declared.
  auto operator+=(const TargetText& written) -> TargetText& {
    *this += written.View();
    required_files_.insert(
        written.required_files_.begin(), written.required_files_.end());
    declared_forward_.insert(
        written.declared_forward_.begin(), written.declared_forward_.end());
    return *this;
  }

  // States that what is being written needs `file` included ahead of it: a
  // type it names has to be defined there before this text is read. The writer
  // naming the type says so as it names it, since that is where the need
  // arises.
  void Require(std::string file) {
    required_files_.insert(std::move(file));
  }

  // States that what is being written names something it needs only declared,
  // which the file holding it then declares itself rather than including
  // anything of the unit declaring it.
  void DeclareForward(ForwardDeclaration declaration) {
    declared_forward_.insert(std::move(declaration));
  }

  [[nodiscard]] auto RequiredFiles() const -> const std::set<std::string>& {
    return required_files_;
  }

  [[nodiscard]] auto DeclaredForward() const
      -> const std::set<ForwardDeclaration>& {
    return declared_forward_;
  }

  // Starts a line at the current indentation; the writer ends it with a
  // newline.
  void OpenLine();

  void Indent();
  void Outdent();

  // Sets the indentation to `depth` until this is destroyed, then restores
  // it. A function body is written at depth 1 wherever it appears, a
  // lambda inside a deeply nested statement included.
  class BodyDepth {
   public:
    BodyDepth(TargetText& out, std::size_t depth)
        : out_(out), outer_depth_(out.depth_) {
      out.depth_ = depth;
    }
    ~BodyDepth() {
      out_.depth_ = outer_depth_;
    }
    BodyDepth(const BodyDepth&) = delete;
    BodyDepth(BodyDepth&&) = delete;
    auto operator=(const BodyDepth&) -> BodyDepth& = delete;
    auto operator=(BodyDepth&&) -> BodyDepth& = delete;

   private:
    TargetText& out_;
    std::size_t outer_depth_;
  };

  // A section of the file, set apart from what comes before by a blank line.
  // The blank line is written just before the section's first byte, so an
  // empty section writes nothing at all. A section inside another adds a blank
  // line of its own.
  class Section {
   public:
    explicit Section(TargetText& out)
        : out_(out), length_at_open_(out.text_.size()) {
      ++out.owed_blank_lines_;
    }
    ~Section() {
      if (out_.text_.size() == length_at_open_) {
        --out_.owed_blank_lines_;
      }
    }
    Section(const Section&) = delete;
    Section(Section&&) = delete;
    auto operator=(const Section&) -> Section& = delete;
    auto operator=(Section&&) -> Section& = delete;

   private:
    TargetText& out_;
    std::size_t length_at_open_;
  };

  // Stands what is written from here at `line` of the source until this is
  // destroyed, then where it stood before, as clang's `ApplyDebugLocation`
  // gives the code emitted within a scope its statement's location: every
  // line of a statement written over several, and what its nested statements
  // leave after them, stands at the statement's line. Handed no line it
  // changes nothing, and what is written stands where the text around it
  // does.
  class ApplySourceLine {
   public:
    ApplySourceLine(TargetText& out, std::optional<SourceLine> line)
        : out_(out), outer_(out.source_line_) {
      if (line.has_value()) {
        out.source_line_ = std::move(line);
      }
    }
    ~ApplySourceLine() {
      out_.source_line_ = std::move(outer_);
    }
    ApplySourceLine(const ApplySourceLine&) = delete;
    ApplySourceLine(ApplySourceLine&&) = delete;
    auto operator=(const ApplySourceLine&) -> ApplySourceLine& = delete;
    auto operator=(ApplySourceLine&&) -> ApplySourceLine& = delete;

   private:
    TargetText& out_;
    std::optional<SourceLine> outer_;
  };

  // A definition's source line: the whole definition stands there, and what
  // follows it stands at the file's own lines again, marked as it ends, since
  // the text is laid into its file as written and nothing after it in this
  // text would mark it.
  class ApplyDefinitionLine {
   public:
    ApplyDefinitionLine(TargetText& out, std::optional<SourceLine> line)
        : out_(out), outer_(out.source_line_) {
      if (line.has_value()) {
        out.source_line_ = std::move(line);
      }
    }
    ~ApplyDefinitionLine() {
      out_.source_line_ = std::move(outer_);
      out_.MoveToLine();
    }
    ApplyDefinitionLine(const ApplyDefinitionLine&) = delete;
    ApplyDefinitionLine(ApplyDefinitionLine&&) = delete;
    auto operator=(const ApplyDefinitionLine&) -> ApplyDefinitionLine& = delete;
    auto operator=(ApplyDefinitionLine&&) -> ApplyDefinitionLine& = delete;

   private:
    TargetText& out_;
    std::optional<SourceLine> outer_;
  };

  [[nodiscard]] auto View() const -> std::string_view {
    return text_;
  }
  [[nodiscard]] auto Take() && -> std::string {
    return std::move(text_);
  }

 private:
  void PayWhatIsOwed();
  // Marks the source line what is written next stands at, where it is not the
  // one marked last, on a line of its own, as clang's preprocessed output
  // moves to the line of the next token. A line is entered between two pieces
  // of syntax, so where a line is under way -- a statement written after an
  // `else` -- the mark starts a line. Which `#line` each line of the file needs
  // is worked out from the marks once the file's text is final.
  void MoveToLine();

  std::string text_;
  std::size_t depth_ = 0;
  std::size_t owed_blank_lines_ = 0;
  // The source line what is written next stands at, and the one marked last;
  // nothing for the file's own lines.
  std::optional<SourceLine> source_line_;
  std::optional<SourceLine> marked_line_;
  std::set<std::string> required_files_;
  std::set<ForwardDeclaration> declared_forward_;
};

// Writes an integer in the given base.
void WriteNumber(TargetText& out, std::uint64_t value, int base);
void WriteNumber(TargetText& out, std::int64_t value, int base);

// Writes `value` as a `long long` constant. The most negative one has no
// literal of its own, since its magnitude is no `long long`, so it is written
// as the difference that makes it.
void WriteInt64Constant(TargetText& out, std::int64_t value);

// An integer `Write` writes as decimal digits. `char` and `bool` are left out:
// a piece of syntax never means either one as a number.
template <typename T>
concept WholeNumber =
    std::integral<T> && !std::same_as<std::remove_cv_t<T>, bool> &&
    !std::same_as<std::remove_cv_t<T>, char>;

inline void WriteOne(TargetText& out, std::string_view text) {
  out += text;
}

// A literal, which a function writing pieces of any type is handed as the array
// it is.
template <typename Literal>
  requires std::is_bounded_array_v<Literal>
void WriteOne(TargetText& out, const Literal& literal) {
  out += std::string_view(std::data(literal));
}

template <WholeNumber Number>
void WriteOne(TargetText& out, Number value) {
  if constexpr (std::signed_integral<Number>) {
    WriteNumber(out, static_cast<std::int64_t>(value), 10);
  } else {
    WriteNumber(out, static_cast<std::uint64_t>(value), 10);
  }
}

// Writes the pieces left to right: text as is, integers as digits, and names
// and types the way their own types say to.
template <typename... Pieces>
void Write(TargetText& out, const Pieces&... pieces) {
  (WriteOne(out, pieces), ...);
}

// A list: each item written by `write_item`, with the separator between each
// pair of them. An empty list writes nothing.
template <typename Items, typename WriteItem>
void WriteSeparated(
    TargetText& out, const Items& items, std::string_view separator,
    WriteItem write_item) {
  bool first = true;
  for (const auto& item : items) {
    if (!first) out += separator;
    write_item(item);
    first = false;
  }
}

// A function body in braces: `write_contents` writes its lines at the depth a
// body opens at, and nothing follows the closing brace.
template <typename WriteContents>
void WriteBody(TargetText& out, WriteContents write_contents) {
  out += "{\n";
  {
    const TargetText::BodyDepth body(out, 1);
    write_contents();
  }
  out += "}";
}

// The pieces as a string, for text that is not output, such as a file name.
template <typename... Pieces>
[[nodiscard]] auto TextOf(const Pieces&... pieces) -> std::string {
  TargetText text;
  Write(text, pieces...);
  return std::move(text).Take();
}

}  // namespace lyra::backend::cpp
