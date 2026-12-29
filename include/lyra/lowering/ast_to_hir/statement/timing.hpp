#pragma once

// Lowering of the timing controls themselves (LRM 9.4), wherever the grammar
// puts one, and of the statements that carry one:
//   - TimedStatement (LRM 9.4)
//   - SignalEventControl and EventListControl (`@e`, `@(...)`)
//   - WaitStatement (LRM 9.4.3)
//   - WaitOrderStatement (LRM 15.5.4)
//   - EventTriggerStatement (LRM 15.5.1)
//   - a blocking assignment carrying a control (LRM 9.4.5)

#include <slang/ast/SemanticFacts.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/support/event_edge.hpp"

namespace slang::ast {
class AssignmentExpression;
class EventTriggerStatement;
class TimedStatement;
class TimingControl;
class WaitOrderStatement;
class WaitStatement;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// Which transition of an event's operand the event is (LRM 9.4.2).
auto LowerEventEdge(slang::ast::EdgeKind kind) -> support::EventEdge;

// LRM A.6.5 `delay_or_event_control`: the control a statement carries towards
// deciding when its effect happens. Every position the grammar admits one reads
// it here -- an assignment between its operator and its right-hand side, a
// nonblocking event trigger after its operator -- so that a blocking form
// suspends the procedure at it and a nonblocking one says which slot's NBA
// region the effect lands in.
auto LowerDelayOrEventControl(
    ExprLowerer& lowerer, WalkFrame frame, const slang::ast::TimingControl& tc,
    source::Span span) -> diag::Result<hir::DelayOrEventControl>;

// An `event_control` (LRM 9.4.2), each of whose entries waits for a change in a
// value or for an event to be triggered (LRM 15.5.2). A clocking event is one
// of these by whichever of LRM 16.9.3's rules supplied it -- events the source
// wrote, or the clocking event another instance's clocking block publishes --
// so counting its ticks needs no second vocabulary. One a sampled value
// function counts ticks of may stand outside any procedure, so it is lowered
// wherever an expression is.
auto LowerEventControl(
    ExprLowerer& lowerer, WalkFrame frame, const ClockingEvent& clock,
    source::Span span) -> diag::Result<hir::EventControl>;

// The same, of the control the source wrote as `written`, read where `frame`
// stands.
auto LowerEventControl(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::TimingControl& written, source::Span span)
    -> diag::Result<hir::EventControl>;

// A blocking assignment carrying an intra-assignment delay or event control
// (LRM 9.4.5).
auto LowerDelayedAssignStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::AssignmentExpression& as, source::Span span)
    -> diag::Result<hir::Stmt>;

auto LowerTimedStmt(
    ProcessLowerer& proc, WalkFrame frame, const slang::ast::TimedStatement& ts,
    source::Span span) -> diag::Result<hir::Stmt>;

auto LowerEventTriggerStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::EventTriggerStatement& et, source::Span span)
    -> diag::Result<hir::Stmt>;

auto LowerWaitStmt(
    ProcessLowerer& proc, WalkFrame frame, const slang::ast::WaitStatement& w,
    source::Span span) -> diag::Result<hir::Stmt>;

auto LowerWaitOrderStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::WaitOrderStatement& w, source::Span span)
    -> diag::Result<hir::Stmt>;

}  // namespace lyra::lowering::ast_to_hir
