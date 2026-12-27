#include "lyra/frontend/reporter.hpp"

#include <cstdint>
#include <memory>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include <slang/diagnostics/DiagnosticClient.h>
#include <slang/diagnostics/DiagnosticEngine.h>
#include <slang/diagnostics/Diagnostics.h>
#include <slang/diagnostics/MetaDiags.h>
#include <slang/diagnostics/TextDiagnosticClient.h>
#include <slang/diagnostics/WaiverManager.h>
#include <slang/driver/Driver.h>
#include <slang/text/SourceLocation.h>
#include <slang/text/SourceManager.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/diag/render.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/status/status.hpp"

namespace lyra::frontend {

namespace {

// The front end numbers its own general messages from zero, a few of them, and
// Lyra's stand in the upper half.
constexpr std::uint16_t kFirstOwnCode = 0x8000;
constexpr slang::DiagCode kNote{slang::DiagSubsystem::General, UINT16_MAX};

constexpr auto CodeOf(diag::DiagCode code) -> slang::DiagCode {
  return {
      slang::DiagSubsystem::General,
      static_cast<std::uint16_t>(kFirstOwnCode + std::to_underlying(code))};
}

// The front end says a message is one of four things, and those are the words
// it shows. What more Lyra distinguishes is said in the message itself.
auto SeverityOf(diag::DiagKind kind) -> slang::DiagnosticSeverity {
  switch (diag::DefaultLevel(kind)) {
    case diag::Level::kIgnored:
      return slang::DiagnosticSeverity::Ignored;
    case diag::Level::kWarning:
      return slang::DiagnosticSeverity::Warning;
    case diag::Level::kError:
      return slang::DiagnosticSeverity::Error;
    case diag::Level::kFatal:
      return slang::DiagnosticSeverity::Fatal;
  }
  throw InternalError("SeverityOf: invalid Level");
}

// What a message of `kind` says around the text it is given: the word it opens
// with does not carry that a failure is the compiler's own.
auto FormOf(diag::DiagKind kind) -> std::string_view {
  switch (kind) {
    case diag::DiagKind::kInternalError:
      return "internal error: {}";
    case diag::DiagKind::kError:
    case diag::DiagKind::kUnsupported:
    case diag::DiagKind::kHostError:
    case diag::DiagKind::kWarning:
      return "{}";
  }
  throw InternalError("FormOf: invalid DiagKind");
}

auto DiagnosticAt(
    slang::DiagCode code, source::Span span, const std::string& message)
    -> slang::Diagnostic {
  const slang::SourceLocation start = ShownLocation(span);
  slang::Diagnostic said(code, start);
  said << message;
  if (span.end != span.start) {
    said << slang::SourceRange{start, UnpackedLocation(span.end)};
  }
  return said;
}

// Hands `failure` to `client` as an error past every option, waiver and limit
// `engine` holds, as the engine itself says it stopped at its limit.
void ReportFailure(
    const slang::DiagnosticEngine& engine, slang::DiagnosticClient& client,
    const slang::Diagnostic& failure) {
  slang::ReportedDiagnostic reported(failure, slang::DiagnosticSeverity::Error);
  reported.location =
      engine.getSourceManager().getFullyExpandedLoc(failure.location);
  reported.ranges = failure.ranges;
  reported.formattedMessage = engine.formatMessage(failure);
  client.report(reported);
}

}  // namespace

void AddOwnDiagnostics(slang::DiagnosticEngine& engine) {
  for (const diag::DiagCode code : diag::EveryDiagCode()) {
    const diag::DiagCodeInfo& info = diag::Info(code);
    engine.addCustomDiagnostic(
        CodeOf(code), info.option, SeverityOf(info.kind), FormOf(info.kind));
  }
  engine.addCustomDiagnostic(kNote, "", slang::DiagnosticSeverity::Note, "{}");
}

auto KnownDiagnostics() -> std::vector<slang::DiagCode> {
  std::vector<slang::DiagCode> known(
      slang::DiagCode::KnownCodes.begin(), slang::DiagCode::KnownCodes.end());
  for (const diag::DiagCode code : diag::EveryDiagCode()) {
    if (!diag::Info(code).option.empty()) {
      known.push_back(CodeOf(code));
    }
  }
  return known;
}

// Shows each message as the front end shows one, the moment it comes, and
// keeps it.
class Reporter::Client final : public slang::TextDiagnosticClient {
 public:
  void report(const slang::ReportedDiagnostic& diagnostic) override {
    slang::TextDiagnosticClient::report(diagnostic);
    Append(getString());
    clear();
    const slang::DiagCode code = diagnostic.originalDiagnostic.code;
    level_ = LevelOf(diagnostic.severity, code);
    switch (level_) {
      // A note is told as part of the message it is on.
      case diag::Level::kIgnored:
        return;
      case diag::Level::kWarning:
        ++shown_.counts.warnings;
        return;
      case diag::Level::kError:
        ++shown_.counts.errors;
        if (code == CodeOf(diag::DiagCode::kInternalFailure)) {
          shown_.counts.internal_errors = true;
        }
        return;
      // Said in place of the error past the limit, so the count stays of what
      // was shown.
      case diag::Level::kFatal:
        return;
    }
  }

  // What the message `issue` hands an engine was told as.
  template <typename Issuing>
  auto ToldAs(Issuing issue) -> diag::Level {
    level_ = diag::Level::kIgnored;
    issue();
    return level_;
  }

  void Append(std::string_view text) {
    status::Print(text);
    shown_.text += text;
  }

  void Count(const diag::MessageCounts& more) {
    shown_.counts.errors += more.errors;
    shown_.counts.warnings += more.warnings;
    shown_.counts.internal_errors =
        shown_.counts.internal_errors || more.internal_errors;
  }

  [[nodiscard]] auto Shown() const -> const ShownMessages& {
    return shown_;
  }

 private:
  // The front end calls some of its own errors fatal, which are errors of the
  // design like any other; the one that ends the account is the limit's.
  static auto LevelOf(slang::DiagnosticSeverity severity, slang::DiagCode code)
      -> diag::Level {
    switch (severity) {
      case slang::DiagnosticSeverity::Ignored:
      case slang::DiagnosticSeverity::Note:
        return diag::Level::kIgnored;
      case slang::DiagnosticSeverity::Warning:
        return diag::Level::kWarning;
      case slang::DiagnosticSeverity::Error:
        return diag::Level::kError;
      case slang::DiagnosticSeverity::Fatal:
        return code == slang::diag::TooManyErrors ? diag::Level::kFatal
                                                  : diag::Level::kError;
    }
    throw InternalError("LevelOf: invalid severity");
  }

  ShownMessages shown_;
  diag::Level level_ = diag::Level::kIgnored;
};

Reporter::Reporter(slang::driver::Driver& driver)
    : driver_(&driver), client_(std::make_shared<Client>()) {
  driver.diagEngine.clearClients();
  driver.diagEngine.addClient(client_);
  driver.textDiagClient = client_;
  AddOwnDiagnostics(driver.diagEngine);
}

auto Reporter::Show(const diag::DiagnosticSink::Entry& entry) -> diag::Level {
  const diag::Diagnostic& said = entry.diagnostic;
  slang::DiagnosticEngine& engine = driver_->diagEngine;
  const slang::Diagnostic message =
      DiagnosticAt(CodeOf(said.code), entry.SpanOf(said.span), said.message);
  const diag::Level level = client_->ToldAs([&] {
    switch (said.Kind()) {
      case diag::DiagKind::kInternalError:
        ReportFailure(engine, *client_, message);
        return;
      case diag::DiagKind::kError:
      case diag::DiagKind::kUnsupported:
      case diag::DiagKind::kHostError:
      case diag::DiagKind::kWarning:
        engine.issue(message);
        return;
    }
  });
  switch (level) {
    case diag::Level::kIgnored:
    case diag::Level::kFatal:
      break;
    case diag::Level::kWarning:
    case diag::Level::kError:
      // Issued on its own rather than as part of the message, since the front
      // end drops a note standing at no piece of source.
      for (const diag::Diagnostic::Note& note : said.notes) {
        engine.issue(
            DiagnosticAt(kNote, entry.SpanOf(note.span), note.message));
      }
      break;
  }
  return level;
}

void Reporter::operator()(diag::Diagnostic raised) {
  (*this)(nullptr, std::move(raised));
}

void Reporter::operator()(
    std::shared_ptr<const source::SpanTable> spans, diag::Diagnostic raised) {
  Show({.spans = std::move(spans), .diagnostic = std::move(raised)});
}

void Reporter::ShowAgain(const ShownMessages& earlier) {
  client_->Append(earlier.text);
  client_->Count(earlier.counts);
}

void Reporter::ListUnusedWaivers() {
  const std::shared_ptr<slang::WaiverManager> waivers =
      driver_->diagEngine.getWaiverManager();
  if (waivers == nullptr ||
      !driver_->options.printUnusedWaivers.value_or(false)) {
    return;
  }
  if (const std::string unused = waivers->getSummary(true); !unused.empty()) {
    client_->Append(unused + "\n");
  }
}

auto Reporter::Shown() const -> const ShownMessages& {
  return client_->Shown();
}

}  // namespace lyra::frontend
