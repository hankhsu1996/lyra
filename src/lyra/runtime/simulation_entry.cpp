#include "lyra/runtime/simulation_entry.hpp"

#include <array>
#include <cstddef>
#include <cstdio>
#include <cstdlib>
#include <exception>
#include <memory>
#include <optional>
#include <sanitizer/common_interface_defs.h>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/fault_watch.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/memory_watch.hpp"
#include "lyra/runtime/ambient_run_context.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/design.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/hierarchy_segment.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/plusargs.hpp"
#include "lyra/runtime/run_options.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/signal_watcher.hpp"
#include "lyra/value/array_report.hpp"

namespace lyra::runtime {

namespace {

// For as long as the run lasts, what an array says of a read or a write --
// that a bounded queue dropped what the design wrote past its bound (LRM
// 7.10.5), that a write through an invalid index was ignored (LRM 7.8.6,
// 7.10.1), or that a read through an invalid index or one naming no entry read
// the element default (LRM 7.8.6) -- is said as one of the run's own reports,
// placed and timed like any other.
class ArrayReports {
 public:
  ArrayReports() : replaced_(value::ListenForArrayReports(&Say)) {
  }
  ~ArrayReports() {
    value::ListenForArrayReports(replaced_);
  }
  ArrayReports(const ArrayReports&) = delete;
  auto operator=(const ArrayReports&) -> ArrayReports& = delete;
  ArrayReports(ArrayReports&&) = delete;
  auto operator=(ArrayReports&&) -> ArrayReports& = delete;

 private:
  static void Say(value::ArrayReport report) {
    AmbientRunContext::Current().Effects().Diagnostic().Report(
        Severity::kWarning, MessageOf(report));
  }
  static auto MessageOf(value::ArrayReport report) -> base::DiagMessage {
    switch (report) {
      case value::ArrayReport::kQueueGrewPastItsBound:
        return base::DiagMessage(
            "a bounded queue grew past its declared bound, and the elements "
            "past it were dropped");
      case value::ArrayReport::kQueueWrittenAtAnInvalidIndex:
        return base::DiagMessage(
            "a queue was written at an invalid index, and the write was "
            "ignored");
      case value::ArrayReport::kAssociativeArrayReadAtAnInvalidIndex:
        return base::DiagMessage(
            "an associative array was read at an index holding x or z, and "
            "the element default was read");
      case value::ArrayReport::kAssociativeArrayReadAtAMissingEntry:
        return base::DiagMessage(
            "an associative array was read at an index naming no entry, and "
            "the element default was read");
      case value::ArrayReport::kAssociativeArrayWrittenAtAnInvalidIndex:
        return base::DiagMessage(
            "an associative array was written at an index holding x or z, "
            "and the write was ignored");
    }
    throw InternalError("runtime: unknown array report");
  }

  value::ArrayReportListener replaced_;
};

// Builds the design `make` answers with and resolves its references, which
// precede the simulation (LRM 3.12), and answers whether it did. The design's
// own code runs as it is built -- a function a generate loop's bound calls (LRM
// 13.4.3, 27.4) -- on no thread, as its static initialization does. What leaves
// it has no activation to land in and no final procedure to reach, so an error
// is reported and the design is not built.
auto BuildDesign(Runtime& runtime, const RootFactory& make) -> bool {
  bool built = false;
  runtime.EnterNoThread(NoThreadContext{});
  RunAsLanding(runtime, [&] {
    runtime.BindDesign(
        std::make_unique<Design>(make(nullptr, HierarchySegment{})));
    built = true;
  });
  runtime.LeaveNoThread();
  return built;
}

// Builds the design and drives it to completion. The run accounts for a
// design's own run-time error and for a failure of the tool discovered while it
// is under way, so what is reported here is what happened outside that: an
// invariant the engine established for itself.
auto RunSimulation(Runtime& runtime, const RootFactory& make) -> int {
  try {
    if (!BuildDesign(runtime, make)) return EXIT_FAILURE;
    // Foreign code reaches the run with plain C arguments and nothing to find
    // it by, so what it resolves a scope against is anchored for as long as the
    // run lasts -- which starts at the first thing a run does, initializing
    // state, since a context import can already be reached from there (LRM
    // 10.5, 35.5.3).
    const AmbientRunContext run_context{runtime.DesignRoot(), runtime};
    const ArrayReports array_reports;
    return runtime.Run();
  } catch (const std::exception&) {
    ReportRaisedError(runtime, std::current_exception());
    return EXIT_FAILURE;
  }
}

// A fault that is no overflow says nothing of why: the signal's own action
// does.
void EndOnFault() noexcept {
  SignalWatcher::EndForACrash(std::nullopt);
}

void EndOnOverflow() noexcept {
  constexpr std::array<std::string_view, 1> kAdvice{
      "what the design was running needed more stack than the program was "
      "started with; start it with a larger one"};
  SignalWatcher::EndForACrash(
      SignalWatcher::CrashReport{
          .message = "the simulation ran out of stack", .notes = kAdvice});
}

void EndOnRefusal() noexcept {
  SignalWatcher::EndForACrash(
      SignalWatcher::CrashReport{
          .message = "the simulation ran out of memory", .notes = {}});
}

}  // namespace

// A program built to check its memory links the address sanitizer, which ends
// the process itself when it has reported, calling this first where one is
// registered. A program built without it links none of this, so the
// declaration is weak and nothing is registered.
#pragma weak __sanitizer_set_death_callback

auto RunDesignRoot(
    int argc, char** argv, const RootFactory& make, std::string_view notices)
    -> int {
  // A program built to count charges its run from its start: to the run itself
  // until a scope or a procedure takes over, so its own setting up is in it.
  if constexpr (kKeepsStatistics) {
    KeptWork& kept = TheKeptWork();
    Charging::Begin(kept.UsageOf(ProcedureRef(kNoProcedure)), kept.held);
  }
  // Every ending the process can still act on -- a fault, a report of the
  // checker, a refused request for memory, and, for as long as the run lasts,
  // a stop from outside or foreign code's `exit` on any thread --
  // delivers what the run had finished before it ends.
  base::InstallOutOfMemoryHandler(EndOnRefusal);
  // The simulation runs on the stack of the thread the program starts on. A
  // foreign task runs on a stack of its own, which is not registered.
  static std::array<std::byte, base::kAltStackSize> alt_stack;
  base::InstallFaultHandler(EndOnFault, EndOnOverflow);
  base::RegisterThreadStack(alt_stack);
  if (__sanitizer_set_death_callback != nullptr) {
    __sanitizer_set_death_callback(EndOnFault);
  }

  const std::span<char*> args{argv, static_cast<std::size_t>(argc)};
  std::vector<std::string> words{args.begin(), args.end()};
  if (IsGiven(PlusargsFrom(words), RunOption::kLicenses)) {
    std::fwrite(notices.data(), 1, notices.size(), stdout);
    return EXIT_SUCCESS;
  }
  Runtime runtime{RuntimeOptions{.command_line = std::move(words)}};
  // The run owns the process's signals from the moment it can be asked where
  // it is, as its reports can: building the design is where a large one asks
  // for most of its memory, and an ending there says the time as a report made
  // there does.
  const SignalWatcher signal_watcher{runtime};

  return RunSimulation(runtime, make);
}

auto RunDesignRoot(
    int argc, char** argv, OwnedObject<Scope> (*make)(Scope*, HierarchySegment),
    std::string_view notices) -> int {
  return RunDesignRoot(argc, argv, RootFactory(make), notices);
}
}  // namespace lyra::runtime
