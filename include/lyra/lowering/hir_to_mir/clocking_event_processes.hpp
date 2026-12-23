#pragma once

#include <map>
#include <memory>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/clocking_event_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::hir_to_mir {

// The code of the process running what one clocking event has evaluated, and
// where the source writes the event.
struct ClockingEventProcess {
  mir::CallableCode code;
  source::SpanId written_at;
};

// The processes of what `ctor_frame` stands on, an object or a namespace, that
// run what its clocking events have evaluated at each tick: its concurrent
// assertions (LRM 16.5) and the histories of its sampled value functions (LRM
// 16.9.3). Nothing those do waits on its own, and LRM 4.7 leaves the order
// among them open, so an event has one process, which waits for the event and
// then runs, in the Observed region, whatever was written into it, for ever.
//
// Non-movable: the frames it hands out refer to the processes it holds.
class ClockingEventProcesses {
 public:
  ClockingEventProcesses(UnitLowerer& owner, const WalkFrame& ctor_frame);

  ClockingEventProcesses(const ClockingEventProcesses&) = delete;
  auto operator=(const ClockingEventProcesses&)
      -> ClockingEventProcesses& = delete;
  ClockingEventProcesses(ClockingEventProcesses&&) = delete;
  auto operator=(ClockingEventProcesses&&) -> ClockingEventProcesses& = delete;
  ~ClockingEventProcesses() = default;

  // Where the next thing a tick of `clock` runs is written, its expressions
  // lowered by `reader`. The first asked for an event writes its wait, since
  // every expression naming one event waits for the same.
  template <ExprLowerer Lowerer>
  [[nodiscard]] auto AtTick(Lowerer& reader, const hir::ClockingEvent& clock)
      -> diag::Result<WalkFrame>;

  // Every process, in the order of the events' numbers. Single-use.
  [[nodiscard]] auto Build() -> std::vector<ClockingEventProcess>;

 private:
  struct Process {
    Process(
        mir::CompilationUnit& unit, const WalkFrame& ctor_frame,
        source::SpanId event_written_at);

    source::SpanId written_at;
    mir::CallableCode code;
    CallableBindings bindings;
    mir::Block each_tick;
    WalkFrame frame;
  };

  UnitLowerer* owner_;
  WalkFrame ctor_frame_;
  std::map<hir::ClockingEventId, std::unique_ptr<Process>> by_event_;
};

}  // namespace lyra::lowering::hir_to_mir
