#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <map>
#include <memory>
#include <string>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::diag {

// What a piece of work reported, kept in the order it was reported, each
// message beside the spans that read where it stands, which the message keeps
// alive until it is shown. One text lowered several times -- a block a loop
// builds once per index -- reports the same thing at the same place each time,
// so a report already kept is not kept again, as the front end keeps one of a
// diagnostic every instance raises alike.
//
// A run's sink keeps as many errors as its reader asked to see. In place of
// the one after the last it keeps a message saying it stopped, and from then
// on no error or warning is kept, as a C++ compiler stops reporting once it
// has said there are too many. The compiler's own failure is kept whatever the
// limit, since it is no error of the design the reader is bounding and the run
// has to say it happened.
//
// A run's sink also tells its consumer of each message the moment it is kept,
// as clang's diagnostic engine hands each one to its consumer, so the reader
// sees a message when the run has it.
class DiagnosticSink {
 public:
  // A message as it is kept: the message, and the spans of the numbering it
  // stands in, which nothing has where it stands at no piece of source.
  struct Entry {
    std::shared_ptr<const source::SpanTable> spans;
    Diagnostic diagnostic;

    // The front end's span of `id`, a piece of this message's numbering.
    [[nodiscard]] auto SpanOf(source::SpanId id) const -> source::Span;
  };

  using Consumer = std::function<void(const Entry&)>;

  // A sink keeping every error, for work whose messages stand at no piece of
  // source.
  DiagnosticSink() = default;

  // A sink keeping at most `error_limit` errors, or every one where it is
  // zero, which is what the front end's option of that name means.
  explicit DiagnosticSink(std::uint32_t error_limit)
      : error_limit_(error_limit) {
  }

  // The same, telling `consumer` of each message as it is kept.
  DiagnosticSink(std::uint32_t error_limit, Consumer consumer)
      : consumer_(std::move(consumer)), error_limit_(error_limit) {
  }

  // A sink for work that numbers the source it reports on in `spans`: a
  // lowering, or a reader of a file outside every lowering.
  explicit DiagnosticSink(std::shared_ptr<const source::SpanTable> spans)
      : spans_(std::move(spans)) {
  }

  // Keeps `raised`, which stands in this sink's numbering.
  void Report(Diagnostic raised) {
    Report(spans_, std::move(raised));
  }

  // Keeps `raised`, which stands in the numbering `spans` holds: work that
  // numbers what it reports by itself, outside the work this sink is for.
  void Report(
      std::shared_ptr<const source::SpanTable> spans, Diagnostic raised);

  // Reports what `other` kept, in its order, as though each had been
  // reported here, each still read through its own spans.
  void Merge(DiagnosticSink other) {
    for (Entry& entry : other.entries_) {
      Keep(std::move(entry));
    }
  }

  [[nodiscard]] auto HasErrors() const -> bool {
    return error_count_ > 0;
  }

  [[nodiscard]] auto ErrorCount() const -> std::uint32_t {
    return error_count_;
  }

  [[nodiscard]] auto WarningCount() const -> std::uint32_t {
    return warning_count_;
  }

  // Whether any of the errors was the compiler's own failure, which a caller
  // answers with a different exit status than a design it refused.
  [[nodiscard]] auto HasInternalErrors() const -> bool {
    return has_internal_errors_;
  }

  // Whether an error came past the limit, after which the sink keeps nothing
  // but the compiler's own failure.
  [[nodiscard]] auto TooManyErrors() const -> bool {
    return too_many_errors_;
  }

  [[nodiscard]] auto Entries() const -> const std::vector<Entry>& {
    return entries_;
  }

 private:
  void Keep(Entry entry);

  // Keeps `entry` and tells the consumer of it.
  void Emit(Entry entry);

  // A sink nothing reads as it goes, such as one unit's, which joins a run's
  // sink later, tells nobody.
  Consumer consumer_ = [](const Entry&) {};
  std::shared_ptr<const source::SpanTable> spans_;
  std::vector<Entry> entries_;
  // The entries kept so far by what they say, so a message raised again at
  // the same place is found among those saying the same.
  std::map<std::pair<DiagCode, std::string>, std::vector<std::size_t>> by_text_;
  std::uint32_t error_limit_ = 0;
  std::uint32_t error_count_ = 0;
  std::uint32_t warning_count_ = 0;
  bool has_internal_errors_ = false;
  bool too_many_errors_ = false;
};

}  // namespace lyra::diag
