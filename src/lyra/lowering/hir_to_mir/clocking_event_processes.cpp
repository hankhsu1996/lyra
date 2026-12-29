#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"

#include <expected>
#include <memory>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Where the source writes `event`, which is where its first entry's operand
// stands.
template <ExprLowerer Lowerer>
auto WrittenAt(const Lowerer& reader, const hir::EventControl& event)
    -> source::SpanId {
  const hir::ExprId operand = std::visit(
      Overloaded{
          [](const hir::ValueChange& change) { return change.signal; },
          [](const hir::NamedEventTrigger& trigger) { return trigger.event; }},
      event.entries.front().occurrence);
  return reader.HirExprs().Get(operand).span;
}

}  // namespace

ClockingEventProcesses::Process::Process(
    mir::CompilationUnit& unit, const WalkFrame& ctor_frame,
    source::SpanId event_written_at)
    : written_at(event_written_at),
      code(mir::CallableCode::Defined(event_written_at)),
      bindings(unit, code),
      frame(ctor_frame.WithSpan(event_written_at)
                .WithBindings(&bindings)
                .WithBlock(&each_tick)) {
  // A namespace has no object for its process to run on (LRM 26.2).
  if (ctor_frame.current_class.cls != nullptr) {
    code.params = {bindings.Declare(
        ReceiverOrigin{}, ctor_frame.current_class.cls->self_pointer_type)};
  }
  code.result_type = unit.builtins.coroutine_void;
}

ClockingEventProcesses::ClockingEventProcesses(
    UnitLowerer& owner, const WalkFrame& ctor_frame)
    : owner_(&owner), ctor_frame_(ctor_frame) {
}

template <ExprLowerer Lowerer>
auto ClockingEventProcesses::AtTick(
    Lowerer& reader, const hir::ClockingEvent& clock)
    -> diag::Result<WalkFrame> {
  if (const auto found = by_event_.find(clock.id); found != by_event_.end()) {
    return found->second->frame;
  }
  auto process = std::make_unique<Process>(
      owner_->Unit(), ctor_frame_, WrittenAt(reader, clock.control));
  mir::Builder body = process->frame.Builder();
  auto wait = BuildEventWaitStmt(reader, process->frame, body, clock.control);
  if (!wait) return std::unexpected(std::move(wait.error()));
  body.AppendStmt(*std::move(wait));
  return by_event_.emplace(clock.id, std::move(process)).first->second->frame;
}

auto ClockingEventProcesses::Build() -> std::vector<ClockingEventProcess> {
  std::vector<ClockingEventProcess> built;
  built.reserve(by_event_.size());
  for (auto& [event, process] : by_event_) {
    mir::Builder entry = process->frame.Builder().Into(process->code.Body());
    entry.AppendStmt(
        mir::ForStmt{
            .init = {},
            .condition = std::nullopt,
            .step = {},
            .scope = entry.AddScope(std::move(process->each_tick))});
    entry.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
    built.push_back(
        ClockingEventProcess{
            .code = std::move(process->code),
            .written_at = process->written_at});
  }
  return built;
}

template auto ClockingEventProcesses::AtTick(
    ProcessLowerer&, const hir::ClockingEvent&) -> diag::Result<WalkFrame>;
template auto ClockingEventProcesses::AtTick(
    const StructuralScopeLowerer&, const hir::ClockingEvent&)
    -> diag::Result<WalkFrame>;

}  // namespace lyra::lowering::hir_to_mir
