#pragma once

#include <exception>
#include <memory>
#include <optional>
#include <string_view>
#include <type_traits>
#include <utility>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::diag {

// What the compiler is working on, said by whoever is walking it. A failure is
// raised far below the walk, at a site holding an id or a type and neither a
// location nor the unit, so the walk says where it is and the failure collects
// what was said above it.
//
// What is said is a span, a name, or both. A span is a piece of source being
// worked on -- a declaration, a statement, an expression -- and a failure is
// reported at the innermost one, the rest only being wider views of the same
// spot. Work on what was lowered from no source says no span, which leaves the
// failure standing where the work around it does. A name is what the source
// cannot show: which unit, since one module may be compiled as several, which
// lowering of a design element, before the units are found, which rewrite of a
// unit, or which function, since several functions may be lowered from one
// piece of source and one may be lowered from none. A function says both, as
// clang's crash report names a declaration together with where it stands: its
// name, and the piece of source its body was declared at, which a failure in it
// that nothing narrower locates stands at. Every name is kept and the report
// carries them on its one line.
//
// One of these lives on the stack for as long as the work it names. When an
// exception leaves the work through it, it adds what it said to its thread's
// trail for whoever catches the exception to take. Nothing is composed unless
// that happens.
class FailureContext {
 public:
  // The piece of source being worked on.
  explicit FailureContext(source::SpanId span);
  ~FailureContext();

  // The work goes on at another piece of source, done with the one it was at.
  // Every build walks every expression of a body, so such a walk keeps one
  // context and moves it rather than making one at each.
  void MoveTo(source::SpanId span) {
    span_ = span;
  }

  // Work on something named, which the name outlives. A unit is named as it is
  // compiled; a lowering is named by the instance it is lowered for, which is
  // all there is to name it by until units are found; a pass is one rewrite of
  // a unit; a function is one of the lowered program, which the compiler may
  // have named, standing at `declared_at`, its body's piece of source, or at no
  // span where its body was declared nowhere.
  static auto InUnit(std::string_view name) -> FailureContext;
  static auto InLowering(std::string_view name) -> FailureContext;
  static auto InPass(std::string_view name) -> FailureContext;
  static auto InFunction(std::string_view name, source::SpanId declared_at)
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

  FailureContext(std::optional<Named> named, source::SpanId span);

  std::optional<Named> named_;
  source::SpanId span_;
  int exceptions_in_flight_;
};

// While a node naming a piece of source is worked on, `current` -- what the
// work builds and refuses stands at -- is that piece, and a failure meanwhile
// stands there too, as clang's `ApplyDebugLocation` sets the location code is
// generated at for one construct. A node naming none leaves both to the node
// around it.
class ApplySpanId {
 public:
  ApplySpanId(source::SpanId& current, source::SpanId span)
      : current_(&current), around_(current), failure_context_(span) {
    if (span.IsValid()) {
      current = span;
    }
  }
  ~ApplySpanId() {
    *current_ = around_;
  }

  ApplySpanId(const ApplySpanId&) = delete;
  auto operator=(const ApplySpanId&) -> ApplySpanId& = delete;
  ApplySpanId(ApplySpanId&&) = delete;
  auto operator=(ApplySpanId&&) -> ApplySpanId& = delete;

 private:
  source::SpanId* current_;
  source::SpanId around_;
  FailureContext failure_context_;
};

// The compiler's own failure as a report: what `failure` says and the names the
// work on this thread gave as the exception left it, standing at the innermost
// span it gave. `failure` is anything that should not have been thrown -- a
// broken invariant, or an exception from a library. What was said is taken, so
// the next failure on this thread starts from nothing.
auto InternalFailure(const std::exception& failure) -> Diagnostic;

// Runs `work`, which answers with what it made, or with the empty value of
// what it answers -- no value, or false -- where it reported why into `sink`,
// as a piece of work whose failure stays its own: the compiler's own failure
// inside it is reported there too, and the work answers that empty value. This
// is where a failure stops unwinding, so it is used where what lies outside the
// work is unaffected by the work having broken, and `sink` has to read every
// piece of source the work may be at.
template <typename Work>
auto ContainFailure(DiagnosticSink& sink, Work work)
    -> std::invoke_result_t<Work> {
  try {
    return work();
  } catch (const std::exception& failure) {
    sink.Report(InternalFailure(failure));
    return {};
  }
}

// The same for work on one lowering, whose pieces of source only that
// lowering's `spans` read: `work` reports into a sink of its own whose
// messages keep `spans` beside them, and what it reported then joins `sink`.
template <typename Work>
auto ContainFailure(
    std::shared_ptr<const source::SpanTable> spans, DiagnosticSink& sink,
    Work work) -> std::invoke_result_t<Work, DiagnosticSink&> {
  DiagnosticSink lowering_sink(std::move(spans));
  auto made =
      ContainFailure(lowering_sink, [&] { return work(lowering_sink); });
  sink.Merge(std::move(lowering_sink));
  return made;
}

}  // namespace lyra::diag
