#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <map>
#include <memory>
#include <string>
#include <utility>
#include <vector>

#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::diag {

// What a message was told as, which its code only gives the default of: the
// reader may have turned a warning off or made it an error.
enum class Level : std::uint8_t {
  // Not told at all.
  kIgnored,
  kWarning,
  kError,
  // An error past as many as the reader asked to see, after which nothing of
  // the design is told.
  kFatal,
};

// What a message of `kind` is told as where nobody says otherwise.
auto DefaultLevel(DiagKind kind) -> Level;

// What a piece of work reported, kept in the order it was reported, each
// message beside the spans that read where it stands, which the message keeps
// alive until it is shown. One text lowered several times -- a block a loop
// builds once per index -- reports the same thing at the same place each time,
// so a report already kept is not kept again, as the front end keeps one of a
// diagnostic every instance raises alike.
//
// A run's sink hands each message to its consumer the moment it is kept, as
// clang's diagnostic engine hands each one to its consumer, so the reader sees
// a message when the run has it. The consumer answers with what the message was
// told as, which is what decides whether the run may go on. A message it told
// nobody of is kept like any other, so the same one raised again is not handed
// over twice.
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

  using Consumer = std::function<Level(const Entry&)>;

  // A sink nobody reads as it goes, for work whose messages stand at no piece
  // of source.
  DiagnosticSink() = default;

  // A run's sink, whose reader `consumer` tells of each message as it is kept.
  explicit DiagnosticSink(Consumer consumer) : consumer_(std::move(consumer)) {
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

  // Whether a message was told as an error.
  [[nodiscard]] auto HasErrors() const -> bool {
    return has_errors_;
  }

  // Whether an error came past as many as the reader asked to see, after which
  // work that could only report more is not worth doing.
  [[nodiscard]] auto TooManyErrors() const -> bool {
    return too_many_errors_;
  }

  [[nodiscard]] auto Entries() const -> const std::vector<Entry>& {
    return entries_;
  }

 private:
  void Keep(Entry entry);

  // A sink nobody reads as it goes, such as one unit's, joins a run's sink
  // later, and until then each message is what its code says.
  Consumer consumer_ = [](const Entry& entry) {
    return DefaultLevel(entry.diagnostic.Kind());
  };
  std::shared_ptr<const source::SpanTable> spans_;
  std::vector<Entry> entries_;
  // The entries kept so far by what they say, so a message raised again at
  // the same place is found among those saying the same.
  std::map<std::pair<DiagCode, std::string>, std::vector<std::size_t>> by_text_;
  bool has_errors_ = false;
  bool too_many_errors_ = false;
};

}  // namespace lyra::diag
