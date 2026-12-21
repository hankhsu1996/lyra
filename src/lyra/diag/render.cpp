#include "lyra/diag/render.hpp"

#include <cstdint>
#include <format>
#include <string>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/diagnostic_renderer.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/diag/sink.hpp"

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

auto CountsOf(const DiagnosticSink& sink) -> MessageCounts {
  return MessageCounts{
      .errors = sink.ErrorCount(),
      .warnings = sink.WarningCount(),
      .internal_errors = sink.HasInternalErrors()};
}

auto RenderSummary(const DiagnosticSink& sink) -> std::string {
  return RenderSummary(CountsOf(sink));
}

auto RenderSummary(const MessageCounts& counts) -> std::string {
  std::string out;
  const std::uint32_t error_count = counts.errors;
  const std::uint32_t warning_count = counts.warnings;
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
  if (counts.internal_errors) {
    out += std::format("{}\n", BugReportRequest());
  }
  return out;
}

}  // namespace lyra::diag
