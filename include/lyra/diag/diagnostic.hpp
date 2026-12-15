#pragma once

#include <compare>
#include <expected>
#include <string>
#include <utility>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::diag {

// A message: what it is, where it stands, what it says, and the notes that
// say more, each at a span of its own. Its kind follows from its code. Where
// it stands is a piece of the source as the work raising it numbered it, and
// stays so until the message is shown, so a message kept from an earlier build
// is shown where its piece lies now, as rustc keeps what a query reported.
struct Diagnostic {
  // More said about the message, which has no code of its own.
  struct Note {
    source::SpanId span;
    std::string message;

    auto operator<=>(const Note&) const -> std::strong_ordering = default;
  };

  DiagCode code{};
  source::SpanId span;
  std::string message;
  std::vector<Note> notes;

  [[nodiscard]] auto Kind() const -> DiagKind {
    return DiagCodeKind(code);
  }

  auto operator<=>(const Diagnostic&) const -> std::strong_ordering = default;

  auto WithNote(
      source::SpanId note_span, base::DiagMessage msg) && -> Diagnostic {
    notes.push_back(
        Note{.span = note_span, .message = std::move(msg).TakeText()});
    return std::move(*this);
  }

  auto WithNote(base::DiagMessage msg) && -> Diagnostic {
    return std::move(*this).WithNote(source::SpanId{}, std::move(msg));
  }

  template <typename... Args>
  auto WithNote(
      source::SpanId note_span, base::DiagFormatFor<Args...> format,
      Args&&... args) && -> Diagnostic {
    return std::move(*this).WithNote(
        note_span, base::DiagMessage(format, std::forward<Args>(args)...));
  }

  template <typename... Args>
  auto WithNote(
      base::DiagFormatFor<Args...> format, Args&&... args) && -> Diagnostic {
    return std::move(*this).WithNote(
        base::DiagMessage(format, std::forward<Args>(args)...));
  }
};

template <typename T>
using Result = std::expected<T, Diagnostic>;

// `diagnostic`, standing at `span` where it stands at none of its own: the
// construct whose lowering or translation it was raised in, which a site deeper
// in that work does not hold.
inline auto WithFallbackSpan(Diagnostic diagnostic, source::SpanId span)
    -> Diagnostic {
  if (!diagnostic.span.IsValid()) {
    diagnostic.span = span;
  }
  return diagnostic;
}

// The same for what a piece of that work answered, where it failed.
template <typename T>
auto WithFallbackSpan(Result<T> result, source::SpanId span) -> Result<T> {
  if (!result) {
    return std::unexpected(WithFallbackSpan(std::move(result.error()), span));
  }
  return result;
}

// Builds a diagnostic for the report-and-continue path (a warning, or a
// diagnostic handed straight to a sink).
inline auto Make(source::SpanId span, DiagCode code, base::DiagMessage msg)
    -> Diagnostic {
  return Diagnostic{
      .code = code,
      .span = span,
      .message = std::move(msg).TakeText(),
      .notes = {},
  };
}

inline auto Make(DiagCode code, base::DiagMessage msg) -> Diagnostic {
  return Make(source::SpanId{}, code, std::move(msg));
}

template <typename... Args>
auto Make(
    source::SpanId span, DiagCode code, base::DiagFormatFor<Args...> format,
    Args&&... args) -> Diagnostic {
  return Make(
      span, code, base::DiagMessage(format, std::forward<Args>(args)...));
}

template <typename... Args>
auto Make(DiagCode code, base::DiagFormatFor<Args...> format, Args&&... args)
    -> Diagnostic {
  return Make(
      source::SpanId{}, code,
      base::DiagMessage(format, std::forward<Args>(args)...));
}

// Builds a std::unexpected for the recoverable-failure path, so a lowering call
// site reads `return diag::Fail(...)` instead of
// `return std::unexpected(diag::Make(...))`.
inline auto Fail(source::SpanId span, DiagCode code, base::DiagMessage msg)
    -> std::unexpected<Diagnostic> {
  return std::unexpected(Make(span, code, std::move(msg)));
}

inline auto Fail(DiagCode code, base::DiagMessage msg)
    -> std::unexpected<Diagnostic> {
  return std::unexpected(Make(code, std::move(msg)));
}

template <typename... Args>
auto Fail(
    source::SpanId span, DiagCode code, base::DiagFormatFor<Args...> format,
    Args&&... args) -> std::unexpected<Diagnostic> {
  return std::unexpected(
      Make(span, code, base::DiagMessage(format, std::forward<Args>(args)...)));
}

template <typename... Args>
auto Fail(DiagCode code, base::DiagFormatFor<Args...> format, Args&&... args)
    -> std::unexpected<Diagnostic> {
  return std::unexpected(
      Make(code, base::DiagMessage(format, std::forward<Args>(args)...)));
}

}  // namespace lyra::diag
