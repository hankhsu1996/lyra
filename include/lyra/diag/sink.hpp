#pragma once

#include <cstdint>
#include <set>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"

namespace lyra::diag {

// What a piece of work reported, kept in the order it was reported. One text
// lowered several times -- a block a loop builds once per index -- reports the
// same thing each time, so a report already kept is not kept again, as the
// front end keeps one of a diagnostic every instance raises alike.
//
// A run's sink keeps as many errors as its reader asked to see: the one
// after the last is not kept, and from then on no error or warning is, as a C++
// compiler stops reporting once it has said there are too many. The
// compiler's own failure is kept whatever the limit, since it is no error of
// the design the reader is bounding and the run has to say it happened.
class DiagnosticSink {
 public:
  // A sink keeping every error.
  DiagnosticSink() = default;

  // A sink keeping at most `error_limit` errors, or every one where it is
  // zero, which is what the front end's option of that name means.
  explicit DiagnosticSink(std::uint32_t error_limit)
      : error_limit_(error_limit) {
  }

  void Report(Diagnostic diag) {
    if (kept_.contains(diag)) return;
    switch (diag.primary.kind) {
      case DiagKind::kError:
      case DiagKind::kUnsupported:
      case DiagKind::kHostError:
        if (!too_many_errors_ && error_limit_ != 0 &&
            error_count_ == error_limit_) {
          too_many_errors_ = true;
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
    kept_.insert(diag);
    diagnostics_.push_back(std::move(diag));
  }

  // Reports what `other` kept, in its order, as though each had been
  // reported here.
  void Merge(DiagnosticSink other) {
    for (Diagnostic& diag : other.diagnostics_) {
      Report(std::move(diag));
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

  [[nodiscard]] auto Diagnostics() const -> const std::vector<Diagnostic>& {
    return diagnostics_;
  }

 private:
  std::vector<Diagnostic> diagnostics_;
  std::set<Diagnostic> kept_;
  std::uint32_t error_limit_ = 0;
  std::uint32_t error_count_ = 0;
  std::uint32_t warning_count_ = 0;
  bool has_internal_errors_ = false;
  bool too_many_errors_ = false;
};

}  // namespace lyra::diag
