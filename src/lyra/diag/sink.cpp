#include "lyra/diag/sink.hpp"

#include <algorithm>
#include <cstddef>
#include <memory>
#include <ranges>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::diag {

namespace {

// Whether two kept messages say the same thing at the same places, each place
// read through its own message's spans.
auto ShownAlike(const DiagnosticSink::Entry& a, const DiagnosticSink::Entry& b)
    -> bool {
  const Diagnostic& x = a.diagnostic;
  const Diagnostic& y = b.diagnostic;
  return x.code == y.code && x.message == y.message &&
         a.SpanOf(x.span) == b.SpanOf(y.span) &&
         x.notes.size() == y.notes.size() &&
         std::ranges::all_of(
             std::views::zip(x.notes, y.notes), [&](const auto& pair) {
               const auto& [p, q] = pair;
               return p.message == q.message &&
                      a.SpanOf(p.span) == b.SpanOf(q.span);
             });
}

// What a run says in place of the first error past its reader's limit, as
// clang says it in place of the error that crossed its own. It is counted with
// none of the errors, so the count is of what the reader was shown.
auto StoppedAtTheLimit() -> DiagnosticSink::Entry {
  return DiagnosticSink::Entry{
      .spans = nullptr,
      .diagnostic =
          Make(
              DiagCode::kErrorTooManyErrors,
              "too many errors emitted, stopping now")
              .WithNote("give '--error-limit 0' to show every error")};
}

}  // namespace

auto DiagnosticSink::Entry::SpanOf(source::SpanId id) const -> source::Span {
  if (spans != nullptr) {
    return spans->SpanOf(id);
  }
  // A piece of a numbering means something only beside that numbering's
  // spans, so one kept without them was carried past them, which is this
  // compiler's defect.
  if (id.IsValid()) {
    throw InternalError(
        "DiagnosticSink::Entry::SpanOf: a message stands at a piece of source "
        "with no spans to read it");
  }
  return source::Span{};
}

void DiagnosticSink::Report(
    std::shared_ptr<const source::SpanTable> spans, Diagnostic raised) {
  Keep(Entry{.spans = std::move(spans), .diagnostic = std::move(raised)});
}

void DiagnosticSink::Keep(Entry entry) {
  std::vector<std::size_t>& alike =
      by_text_[{entry.diagnostic.code, entry.diagnostic.message}];
  for (const std::size_t kept : alike) {
    if (ShownAlike(entries_[kept], entry)) return;
  }
  switch (entry.diagnostic.Kind()) {
    case DiagKind::kError:
    case DiagKind::kUnsupported:
    case DiagKind::kHostError:
      if (!too_many_errors_ && error_limit_ != 0 &&
          error_count_ == error_limit_) {
        too_many_errors_ = true;
        Emit(StoppedAtTheLimit());
      }
      if (too_many_errors_) return;
      ++error_count_;
      break;
    case DiagKind::kInternalError:
      ++error_count_;
      has_internal_errors_ = true;
      break;
    case DiagKind::kWarning:
      if (too_many_errors_) return;
      ++warning_count_;
      break;
    case DiagKind::kNote:
      if (too_many_errors_) return;
      break;
  }
  alike.push_back(entries_.size());
  Emit(std::move(entry));
}

void DiagnosticSink::Emit(Entry entry) {
  entries_.push_back(std::move(entry));
  consumer_(entries_.back());
}

}  // namespace lyra::diag
