#include "lyra/frontend/slang_diagnostic_renderer.hpp"

#include <cstdint>
#include <memory>
#include <string>
#include <string_view>

#include <slang/diagnostics/DiagnosticEngine.h>
#include <slang/diagnostics/Diagnostics.h>
#include <slang/diagnostics/TextDiagnosticClient.h>
#include <slang/text/SourceLocation.h>
#include <slang/text/SourceManager.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/source/span.hpp"

namespace lyra::frontend {

namespace {

// The code a message of Lyra's is issued under. slang knows a message by its
// code, and one it has no entry for is ignored until it is given a text and a
// severity, so this is one slang has none for: the text is whatever Lyra says,
// and the severity is set for each message as it is shown.
constexpr slang::DiagCode kLyraMessage{
    slang::DiagSubsystem::General, UINT16_MAX};

// slang says a message is one of four things, and those are the words it
// shows. What more Lyra distinguishes is said in the message itself.
auto SeverityOf(diag::DiagKind kind) -> slang::DiagnosticSeverity {
  switch (kind) {
    case diag::DiagKind::kError:
    case diag::DiagKind::kUnsupported:
    case diag::DiagKind::kHostError:
    case diag::DiagKind::kInternalError:
      return slang::DiagnosticSeverity::Error;
    case diag::DiagKind::kWarning:
      return slang::DiagnosticSeverity::Warning;
    case diag::DiagKind::kNote:
      return slang::DiagnosticSeverity::Note;
  }
  throw InternalError("SeverityOf: invalid DiagKind");
}

}  // namespace

// One engine and one printer for as long as messages are shown, so what slang
// says once for a run of messages -- which file included the one they are in
// -- is said once here too.
struct SlangDiagnosticRenderer::Printer {
  Printer(const slang::SourceManager& sources, bool use_color)
      : engine(sources) {
    client->showColors(use_color);
    engine.addClient(client);
    engine.setMessage(kLyraMessage, "{}");
  }

  slang::DiagnosticEngine engine;
  std::shared_ptr<slang::TextDiagnosticClient> client =
      std::make_shared<slang::TextDiagnosticClient>();
};

SlangDiagnosticRenderer::SlangDiagnosticRenderer(
    const slang::SourceManager& sources, bool use_color)
    : printer_(std::make_shared<Printer>(sources, use_color)) {
}

auto SlangDiagnosticRenderer::EmitDiagnostic(
    diag::DiagKind kind, source::Span span, std::string_view message) const
    -> std::string {
  const slang::SourceLocation start = ShownLocation(span);

  printer_->client->clear();
  printer_->engine.setSeverity(kLyraMessage, SeverityOf(kind));

  slang::Diagnostic shown(kLyraMessage, start);
  shown << message;
  if (span.end != span.start) {
    shown << slang::SourceRange{start, UnpackedLocation(span.end)};
  }
  printer_->engine.issue(shown);
  return printer_->client->getString();
}

}  // namespace lyra::frontend
