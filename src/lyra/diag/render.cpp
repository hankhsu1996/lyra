#include "lyra/diag/render.hpp"

#include <cstdint>
#include <format>
#include <string>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/diagnostic_renderer.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/source/span.hpp"

namespace lyra::diag {

namespace {

// What a message says, with what its kind adds that the word it opens with
// does not carry: that the failure is the compiler's own.
auto Said(DiagKind kind, const std::string& message) -> std::string {
  switch (kind) {
    case DiagKind::kInternalError:
      return "internal error: " + message;
    case DiagKind::kError:
    case DiagKind::kUnsupported:
    case DiagKind::kHostError:
    case DiagKind::kWarning:
    case DiagKind::kNote:
      return message;
  }
  throw InternalError("diag::Said: invalid DiagKind");
}

}  // namespace

auto RenderDiagnostic(
    const DiagnosticSink::Entry& entry, const DiagnosticRenderer& renderer)
    -> std::string {
  const Diagnostic& diag = entry.diagnostic;
  std::string out = renderer.EmitDiagnostic(
      diag.Kind(), entry.SpanOf(diag.span), Said(diag.Kind(), diag.message));
  for (const auto& note : diag.notes) {
    out += renderer.EmitDiagnostic(
        DiagKind::kNote, entry.SpanOf(note.span), note.message);
  }
  return out;
}

auto RenderDiagnostics(
    const DiagnosticSink& sink, const DiagnosticRenderer& renderer)
    -> std::string {
  std::string out;
  for (const DiagnosticSink::Entry& entry : sink.Entries()) {
    out += RenderDiagnostic(entry, renderer);
  }
  const std::uint32_t error_count = sink.ErrorCount();
  const std::uint32_t warning_count = sink.WarningCount();
  // Said where the errors stop, and counted with none of them, so the count is
  // of what the reader was shown.
  if (sink.TooManyErrors()) {
    out += renderer.EmitDiagnostic(
        DiagKind::kError, source::Span{},
        "too many errors emitted, stopping now");
    out += renderer.EmitDiagnostic(
        DiagKind::kNote, source::Span{},
        "give '--error-limit 0' to show every error");
  }
  if (error_count == 0 && warning_count == 0) {
    return out;
  }
  std::string summary;
  if (warning_count > 0) {
    summary += std::format(
        "{} warning{}", warning_count, warning_count == 1 ? "" : "s");
  }
  if (warning_count > 0 && error_count > 0) {
    summary += " and ";
  }
  if (error_count > 0) {
    summary +=
        std::format("{} error{}", error_count, error_count == 1 ? "" : "s");
  }
  out += std::format("{} generated.\n", summary);
  // Asked once for the run, however many of its failures were the compiler's
  // own.
  if (sink.HasInternalErrors()) {
    out += std::format("{}\n", BugReportRequest());
  }
  return out;
}

}  // namespace lyra::diag
