#include "lyra/runtime/diagnostic.hpp"

#include <cstdint>
#include <format>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/output_stream.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/plusargs.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

namespace {

// The word a severity task's own line opens with: the severity it names (LRM
// 20.10).
auto SeverityText(Severity s) -> std::string_view {
  switch (s) {
    case Severity::kInfo:
      return "info";
    case Severity::kWarning:
      return "warning";
    case Severity::kError:
      return "error";
    case Severity::kFatal:
      return "fatal";
  }
  return "info";
}

// The word a report of the tool's own opens with, one of the three every
// compiler's message opens with. A fatal one ends the run as `$fatal` does, and
// says so as an error.
auto ToolSeverityText(Severity s) -> std::string_view {
  switch (s) {
    case Severity::kInfo:
      return "note";
    case Severity::kWarning:
      return "warning";
    case Severity::kError:
    case Severity::kFatal:
      return "error";
  }
  return "note";
}

// A count and its noun, singular for one.
auto Counted(std::uint64_t count, std::string_view noun) -> std::string {
  return std::format("{} {}{}", count, noun, count == 1 ? "" : "s");
}

}  // namespace

auto ReadWarningRepeatLimit(std::span<const std::string> plusargs)
    -> WarningRepeatLimit {
  WarningRepeatLimit read;
  for (const std::string& argument : plusargs) {
    const std::string_view text(argument);
    if (!text.starts_with(kWarningRepeatLimitOption)) {
      continue;
    }
    const std::string_view given =
        text.substr(kWarningRepeatLimitOption.size());
    const std::optional<std::uint64_t> count = CountOf(given);
    read = {
        .shown = count == 0 ? std::nullopt : count,
        .unread = count.has_value() ? std::nullopt
                                    : std::optional{std::string(given)}};
  }
  return read;
}

DiagnosticDispatcher::DiagnosticDispatcher(
    FileTable& files, std::optional<std::uint64_t> warning_repeat_limit)
    : files_(&files), warning_repeat_limit_(warning_repeat_limit) {
}

void DiagnosticDispatcher::Write(std::string_view text) {
  files_->WriteToStandardError(text);
}

void DiagnosticDispatcher::SetContextSource(ContextSource context) {
  context_ = std::move(context);
}

void DiagnosticDispatcher::EmitInfo(
    const lyra::value::ByteString& text, const lyra::value::String& scope,
    base::SourceLocation at) {
  EmitInScope(Severity::kInfo, text.View(), scope.View(), at);
}

void DiagnosticDispatcher::EmitWarning(
    const lyra::value::ByteString& text, const lyra::value::String& scope,
    base::SourceLocation at) {
  EmitInScope(Severity::kWarning, text.View(), scope.View(), at);
}

void DiagnosticDispatcher::EmitError(
    const lyra::value::ByteString& text, const lyra::value::String& scope,
    base::SourceLocation at) {
  EmitInScope(Severity::kError, text.View(), scope.View(), at);
}

void DiagnosticDispatcher::EmitFatal(
    const lyra::value::ByteString& text, const lyra::value::String& scope,
    base::SourceLocation at) {
  EmitInScope(Severity::kFatal, text.View(), scope.View(), at);
}

void DiagnosticDispatcher::ReportInfo(
    const lyra::value::ByteString& text, base::SourceLocation at) {
  EmitUnderProcedure(Severity::kInfo, at, text.View(), {});
}

void DiagnosticDispatcher::ReportWarning(
    const lyra::value::ByteString& text, base::SourceLocation at) {
  EmitUnderProcedure(Severity::kWarning, at, text.View(), {});
}

void DiagnosticDispatcher::ReportError(
    const lyra::value::ByteString& text, base::SourceLocation at) {
  EmitUnderProcedure(Severity::kError, at, text.View(), {});
}

void DiagnosticDispatcher::ReportFatal(
    const lyra::value::ByteString& text, base::SourceLocation at) {
  EmitUnderProcedure(Severity::kFatal, at, text.View(), {});
}

void DiagnosticDispatcher::Report(
    Severity severity, const base::DiagMessage& message,
    std::span<const base::DiagMessage> notes) {
  EmitUnderProcedure(
      severity, base::BoundSourceLocation(message.Text()), message.Text(),
      notes);
}

void DiagnosticDispatcher::ReportOnce(
    Severity severity, const base::DiagMessage& message,
    std::span<const base::DiagMessage> notes) {
  base::StringOutputStream first_line;
  PrintReport(
      first_line, base::BoundSourceLocation(message.Text()),
      ToolSeverityText(severity), message.Text(), std::nullopt, {});
  if (reported_once_.insert(std::move(first_line).Text()).second) {
    Report(severity, message, notes);
  }
}

void DiagnosticDispatcher::Report(
    base::NoSourceLocation no_location, Severity severity,
    const base::DiagMessage& message,
    std::span<const base::DiagMessage> notes) {
  EmitUnderProcedure(
      severity, static_cast<base::SourceLocation>(no_location), message.Text(),
      notes);
}

void DiagnosticDispatcher::ReportAt(
    base::SourceLocation at, Severity severity,
    const base::DiagMessage& message) {
  EmitUnderProcedure(severity, at, message.Text(), {});
}

void DiagnosticDispatcher::ReportInternalError(
    base::SourceLocation at, std::string_view invariant) {
  EmitUnderProcedure(
      Severity::kError, at, std::format("internal error: {}", invariant), {});
  Line(BugReportRequest());
}

void DiagnosticDispatcher::Line(std::string_view line) {
  Write(std::format("{}\n", line));
}

void DiagnosticDispatcher::ReportWarningsNotShown() {
  if (warnings_not_shown_ == 0) {
    return;
  }
  Emit(
      Severity::kInfo, ToolSeverityText(Severity::kInfo), {},
      base::DiagMessage(
          "{} repeated at {} {} not shown",
          Counted(warnings_not_shown_, "warning"),
          Counted(places_not_shown_, "place"),
          warnings_not_shown_ == 1 ? "was" : "were")
          .Text(),
      std::nullopt, {});
}

auto DiagnosticDispatcher::ReportedFatal() const -> bool {
  return reported_fatal_;
}

// The report the design's code makes names the scope that code is written in,
// which is the call's to state (LRM 20.10), and the time, which is the run's.
void DiagnosticDispatcher::EmitInScope(
    Severity severity, std::string_view body, std::string_view scope,
    base::SourceLocation at) {
  Emit(
      severity, SeverityText(severity), at, body,
      context_ ? std::optional<
                     ContextNote>{{.scope = scope, .time = context_().time}}
               : std::nullopt,
      {});
}

// A report of the tool's own is placed where the operation it is about was
// written. One about no place -- the tool failed the design under no statement
// of its own -- is placed where the procedure it is made under is written, and
// is no place a repeat limit can count by. The last warning a limit shows says
// so under it, where the reader sees which warning is meant.
void DiagnosticDispatcher::EmitUnderProcedure(
    Severity severity, base::SourceLocation at, std::string_view body,
    std::span<const base::DiagMessage> notes) {
  const Context context = context_ ? context_() : Context{};
  const base::SourceLocation place = at.IsValid() ? at : context.written_at;
  const std::string_view word = ToolSeverityText(severity);
  const std::optional<ContextNote> context_note =
      context_ ? std::optional{ContextNoteOf(context)} : std::nullopt;
  if (!warning_repeat_limit_.has_value() || severity != Severity::kWarning ||
      !at.IsValid()) {
    Emit(severity, word, place, body, context_note, notes);
    return;
  }
  const std::uint64_t limit = *warning_repeat_limit_;
  base::StringOutputStream first_line;
  PrintReport(first_line, place, word, body, std::nullopt, {});
  const std::uint64_t made = ++warnings_made_[std::move(first_line).Text()];
  if (made < limit) {
    Emit(severity, word, place, body, context_note, notes);
    return;
  }
  if (made == limit) {
    const base::DiagMessage not_again("this warning is not shown again");
    std::vector<base::DiagMessage> last(notes.begin(), notes.end());
    last.push_back(not_again);
    Emit(severity, word, place, body, context_note, last);
    return;
  }
  if (made == limit + 1) {
    ++places_not_shown_;
  }
  ++warnings_not_shown_;
}

void DiagnosticDispatcher::Emit(
    Severity severity, std::string_view word, base::SourceLocation at,
    std::string_view body, const std::optional<ContextNote>& context,
    std::span<const base::DiagMessage> notes) {
  if (severity == Severity::kFatal) {
    reported_fatal_ = true;
  }
  std::vector<std::string_view> note_texts;
  note_texts.reserve(notes.size());
  for (const base::DiagMessage& note : notes) {
    note_texts.push_back(note.Text());
  }
  base::StringOutputStream text;
  PrintReport(text, at, word, body, context, note_texts);
  Write(std::move(text).Text());
}

auto ContextNoteOf(const DiagnosticDispatcher::Context& context) noexcept
    -> ContextNote {
  if (context.scope == nullptr) {
    return {.scope = std::monostate{}, .time = context.time};
  }
  return {.scope = std::cref(*context.scope), .time = context.time};
}

// Which scope and what time are context, so they are a note of their own.
void PrintReport(
    base::OutputStream& out, base::SourceLocation at, std::string_view word,
    std::string_view body, const std::optional<ContextNote>& context,
    std::span<const std::string_view> notes) {
  if (at.IsValid()) {
    at.Print(out);
    out.Write(": ");
  }
  out.Write(word);
  out.Write(": ");
  out.Write(body);
  out.Write("\n");
  if (context.has_value()) {
    out.Write("note: ");
    std::visit(
        Overloaded{
            [](std::monostate) {},
            [&](std::string_view named) {
              out.Write("in '");
              out.Write(named);
              out.Write("' ");
            },
            [&](std::reference_wrapper<const Scope> scope) {
              out.Write("in '");
              scope.get().PrintHierarchicalPath(out);
              out.Write("' ");
            }},
        context->scope);
    out.Write("at time ");
    out.WriteDecimal(std::uint64_t{context->time});
    out.Write("\n");
  }
  for (const std::string_view note : notes) {
    out.Write("note: ");
    out.Write(note);
    out.Write("\n");
  }
}

auto SourceLocationText(base::SourceLocation at) -> std::string {
  base::StringOutputStream out;
  at.Print(out);
  return std::move(out).Text();
}

}  // namespace lyra::runtime
