#pragma once

#include <exception>
#include <optional>
#include <string_view>
#include <type_traits>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/diag/source_span.hpp"

namespace lyra::diag {

// What the compiler is working on, said by whoever is walking it. A failure is
// raised far below the walk, at a site holding an id or a type and neither a
// location nor the unit, so the walk says where it is and the failure collects
// what was said above it.
//
// What is said is a place, a name, or both. A place is a piece of source being
// worked on -- a declaration, a statement, an expression -- and a failure is
// reported at the innermost one, the rest only being wider views of the same
// spot. Work on what was lowered from no source says no place, which leaves the
// failure standing where the work around it does. A name is what the source
// cannot show: which unit, since one module may be compiled as several, which
// lowering of a design element, before the units are found, which rewrite of a
// unit, or which function, since several functions may be lowered from one
// piece of source and one may be lowered from none. A function says both, as
// clang's crash report names a declaration together with where it stands: its
// name, and the piece of source its body was declared at, which a failure in it
// that nothing narrower places stands at. Every name is kept and the report
// carries them on its one line.
//
// One of these lives on the stack for as long as the work it names. When an
// exception leaves the work through it, it adds what it said to its thread's
// trail for whoever catches the exception to take. Nothing is composed unless
// that happens.
class FailureContext {
 public:
  // The piece of source being worked on.
  explicit FailureContext(SourceSpan place);
  ~FailureContext();

  // Work on something named, which the name outlives. A unit is named as it is
  // compiled; a lowering is named by the instance it is lowered for, which is
  // all there is to name it by until units are found; a pass is one rewrite of
  // a unit; a function is one of the lowered program, which the compiler may
  // have named, standing at `declared_at`, its body's piece of source, or at no
  // place where its body was declared nowhere.
  static auto InUnit(std::string_view name) -> FailureContext;
  static auto InLowering(std::string_view name) -> FailureContext;
  static auto InPass(std::string_view name) -> FailureContext;
  static auto InFunction(std::string_view name, SourceSpan declared_at)
      -> FailureContext;

  FailureContext(const FailureContext&) = delete;
  auto operator=(const FailureContext&) -> FailureContext& = delete;
  FailureContext(FailureContext&&) = delete;
  auto operator=(FailureContext&&) -> FailureContext& = delete;

 private:
  struct Named {
    std::string_view what;
    std::string_view name;
  };

  FailureContext(std::optional<Named> named, SourceSpan place);

  std::optional<Named> named_;
  SourceSpan place_;
  int exceptions_in_flight_;
};

// While a node naming a piece of source is worked on, `current` -- what the
// work builds and refuses stands at -- is that piece, and a failure meanwhile
// stands there too, as clang's `ApplyDebugLocation` sets the location code is
// generated at for one construct. A node naming none leaves both to the node
// around it.
class ApplySourceSpan {
 public:
  ApplySourceSpan(SourceSpan& current, SourceSpan span)
      : current_(&current), around_(current), at_(span) {
    if (span != SourceSpan{}) {
      current = span;
    }
  }
  ~ApplySourceSpan() {
    *current_ = around_;
  }

  ApplySourceSpan(const ApplySourceSpan&) = delete;
  auto operator=(const ApplySourceSpan&) -> ApplySourceSpan& = delete;
  ApplySourceSpan(ApplySourceSpan&&) = delete;
  auto operator=(ApplySourceSpan&&) -> ApplySourceSpan& = delete;

 private:
  SourceSpan* current_;
  SourceSpan around_;
  FailureContext at_;
};

// The compiler's own failure as a report: what `failure` says and the names the
// work on this thread gave as the exception left it, standing at the innermost
// place it gave. `failure` is anything that should not have been thrown -- a
// broken invariant, or an exception from a library. What was said is taken, so
// the next failure on this thread starts from nothing.
auto InternalFailure(const std::exception& failure) -> Diagnostic;

// Runs `work`, which answers with what it made or with nothing where it
// reported why into `sink`, as a piece of work whose failure stays its own:
// the compiler's own failure inside it is reported there too, and the work
// answers nothing. This is where a failure stops unwinding, so it is used where
// what lies outside the work is unaffected by the work having broken.
template <typename Work>
auto ContainFailure(DiagnosticSink& sink, Work work)
    -> std::invoke_result_t<Work> {
  try {
    return work();
  } catch (const std::exception& failure) {
    sink.Report(InternalFailure(failure));
    return std::nullopt;
  }
}

}  // namespace lyra::diag
