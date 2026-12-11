#pragma once

#include <exception>
#include <stdexcept>
#include <string>
#include <string_view>

#include "lyra/base/source_location.hpp"

namespace lyra {

// Exception for compiler/runtime invariant violations: "impossible" states,
// unimplemented paths the rest of the pipeline must not reach. User-source
// errors must use diag::Diagnostic / diag::Result, not InternalError.
// Callers pass the bare invariant message (typically `"FunctionName: short
// detail"`); the constructor appends the bug-report URL, since every one of
// these is a defect to report. Naming it as an internal error is left to
// whichever surface reports it, so the reader never sees the label twice.
//
// Raised while a design runs, it keeps the place of the design's statement
// being carried out, read off what is bound as it is raised: the report comes
// once it has left every scope that bound one, and a defect the user can tie to
// a statement is one they can reduce to a case.
class InternalError final : public std::logic_error {
 public:
  explicit InternalError(std::string message);
  InternalError(const InternalError&) = default;
  auto operator=(const InternalError&) -> InternalError& = default;
  InternalError(InternalError&&) = default;
  auto operator=(InternalError&&) -> InternalError& = default;
  // Defined in this class's own source file, because a class whose virtual
  // functions are all written in a header is emitted into every translation
  // unit that builds one -- and a thrown type reaches every unit that can
  // raise it.
  ~InternalError() override;

  // The invariant alone, for a surface that reports several of these and asks
  // for the bug report once.
  [[nodiscard]] auto Invariant() const -> std::string_view;

  // No place where nothing was bound.
  [[nodiscard]] auto At() const -> base::SourceLocation {
    return at_;
  }

 private:
  base::SourceLocation at_{};
};

// What every one of these asks of the reader, as `what()` ends with it.
auto BugReportRequest() -> std::string_view;

// The defect an exception of a kind the tool does not raise is, once it reaches
// the top of a thread. Made where it is caught, it keeps the place bound there,
// since nothing of the tool's ran where it was thrown.
auto UnhandledException(const std::exception& escaped) -> InternalError;

}  // namespace lyra
