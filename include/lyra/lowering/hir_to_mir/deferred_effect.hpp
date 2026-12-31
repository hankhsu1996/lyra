#pragma once

#include <concepts>
#include <cstddef>
#include <expected>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"

namespace lyra::lowering::hir_to_mir {

// `closure`, which performs the effects of `statements` statements, made where
// this slot's NBA region keeps its effects and kept there (LRM 4.4.2.4). Each
// statement's effect is an event of the slot (LRM 4.3), however many one
// closure performs, so the region is told how many.
auto KeepInThisSlot(
    ExprLowerer& lowerer, const WalkFrame& frame, std::size_t statements,
    mir::Expr closure) -> mir::Expr;

// The effect is due in a region this statement can name: this slot's, or the
// one `delay` names. The closure is made where that region's effects say and
// kept by them, and the procedure carries on (LRM 4.4.2.4, 9.4.5).
auto KeepInDueRegion(
    ExprLowerer& lowerer, WalkFrame frame,
    const std::optional<hir::DelayControl>& delay, mir::Expr closure)
    -> diag::Result<mir::Expr>;

// The effect is due in the slot an occurrence of `event` falls in, the first
// one or, where the source repeats it, the one `repeat_count` counts to, which
// nothing here can compute (LRM 9.4.5). The closure is kept as it is made and
// handed over beside an execution that waits the control out. A count is read
// once, here, and one of none makes the effect due in this slot.
auto SubmitOnceDue(
    ExprLowerer& lowerer, WalkFrame frame, const hir::EventControl& event,
    std::optional<hir::ExprId> repeat_count, mir::Expr closure)
    -> diag::Result<mir::Expr>;

// The virtual interface a synchronous drive names its clocking block through,
// where it does: its target and its landing are both of the instance that
// holds (LRM 14.16, 25.9), and each names the handle. Nothing for every other
// assignment.
[[nodiscard]] auto DriveHandleOf(
    const ExprLowerer& lowerer, const hir::AssignExpr& assign)
    -> std::optional<hir::ExprId>;

// The wait for `drive` to land, in `carrier`'s body: the scope declaring its
// block lands it, on the instance its target is reached on, waiting for the
// occurrence its count of cycles names and then for the output's skew, and
// returns in the Re-NBA region the drive writes in (LRM 14.16). The count and
// the instance are read in `outer_frame`, where the statement is reached, as
// every operand of a deferred effect is.
[[nodiscard]] auto BuildDriveLandingStmt(
    ExprLowerer& lowerer, const WalkFrame& outer_frame, ClosureBuilder& carrier,
    const hir::ClockingDriveControl& drive) -> diag::Result<mir::Stmt>;

// Takes `started`, the coroutine a body answers once called, on as an execution
// of no lineage, run by the entry `run`: the standard makes no process of what
// it carries out, so nothing that names processes may find it (LRM 9.6.1,
// 9.6.3).
auto RunWithoutLineage(
    ExprLowerer& lowerer, const WalkFrame& frame, support::BuiltinFn run,
    mir::Expr started) -> mir::Expr;

// The two halves a deferred effect is written as, which the standard's own
// division settles: `capture` reads everything the effect needs into the
// closure it is handed, where the statement is reached, and answers with it;
// `apply` then states the effect against what was captured, by appending to the
// body it is handed. Appending is what stating an effect is, because one
// statement's effect may be several writes -- an `apply` answering with a value
// would have it built and dropped, leaving a body that does nothing.
template <typename Capture, typename Apply>
concept DeferredEffectPlan = requires(
    Capture capture, Apply apply, ClosureBuilder& closure, mir::Builder body) {
  { apply(body, *capture(closure)) } -> std::same_as<void>;
};

// An effect the source wrote as one statement and the standard makes due later
// (LRM 4.4.2.4): a nonblocking assignment's update, a nonblocking event
// trigger. Everything the effect needs is read where the statement is reached
// and only the applying waits, and one statement's whole effect goes in one of
// these, so a control it carries is read once however many places it writes.
// Where the body runs as a function call, the statement first asks whether the
// thread calling it may schedule past the call's return (LRM 13.4.4).
//
// A control says when the effect is due and nothing of what it is (LRM 9.4.5),
// so the closure is the same under each and only who keeps it until then
// differs. A synchronous drive is no such control but an operation of its
// block (LRM 14.16): an execution carries it, run inside each occurrence it
// waits for, where the runtime runs what an occurrence woke in the order it
// began to wait, so drives of one block maturing together land in the order
// they were made (LRM 14.16.2).
template <typename Capture, typename Apply>
  requires DeferredEffectPlan<Capture, Apply>
auto BuildDeferredEffect(
    ExprLowerer& lowerer, WalkFrame frame,
    const std::optional<hir::NonBlockingControl>& control, Capture capture,
    Apply apply) -> diag::Result<mir::Expr> {
  AppendScheduleAfterReturnRequirement(lowerer.Owner(), frame);
  const auto effect = [&] -> diag::Result<mir::Expr> {
    ClosureBuilder closure(
        lowerer.Owner().Unit(), frame, support::ClosureKind::kFn);
    auto captured = capture(closure);
    if (!captured) return std::unexpected(std::move(captured.error()));
    apply(closure.Body(), *captured);
    return closure.BuildVoid();
  };
  const auto keep_in_region = [&](const std::optional<hir::DelayControl>& delay)
      -> diag::Result<mir::Expr> {
    auto closure = effect();
    if (!closure) return std::unexpected(std::move(closure.error()));
    return KeepInDueRegion(lowerer, frame, delay, *std::move(closure));
  };
  const auto submit_once_due =
      [&](const hir::EventControl& event,
          std::optional<hir::ExprId> repeat_count) -> diag::Result<mir::Expr> {
    auto closure = effect();
    if (!closure) return std::unexpected(std::move(closure.error()));
    return SubmitOnceDue(
        lowerer, frame, event, repeat_count, *std::move(closure));
  };
  if (!control.has_value()) return keep_in_region(std::nullopt);
  return std::visit(
      Overloaded{
          [&](const hir::DelayOrEventControl& written) {
            return std::visit(
                Overloaded{
                    [&](const hir::DelayControl& delay) {
                      return keep_in_region(delay);
                    },
                    [&](const hir::EventControl& event) {
                      return submit_once_due(event, std::nullopt);
                    },
                    [&](const hir::RepeatedEventControl& repeated) {
                      return submit_once_due(repeated.event, repeated.count);
                    }},
                written);
          },
          [&](const hir::ClockingDriveControl& drive)
              -> diag::Result<mir::Expr> {
            ClosureBuilder carrier(
                lowerer.Owner().Unit(), frame, support::ClosureKind::kFnOnce);
            auto captured = capture(carrier);
            if (!captured) return std::unexpected(std::move(captured.error()));
            auto landing =
                BuildDriveLandingStmt(lowerer, frame, carrier, drive);
            if (!landing) return std::unexpected(std::move(landing.error()));
            carrier.Body().AppendStmt(*std::move(landing));
            apply(carrier.Body(), *captured);
            return RunWithoutLineage(
                lowerer, frame, support::BuiltinFn::kRunObserving,
                carrier.BuildCallOnce());
          }},
      *control);
}

}  // namespace lyra::lowering::hir_to_mir
