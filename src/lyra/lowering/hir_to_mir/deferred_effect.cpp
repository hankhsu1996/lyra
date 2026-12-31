#include "lyra/lowering/hir_to_mir/deferred_effect.hpp"

#include <cstddef>
#include <expected>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/clocking_block_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/loops.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The member access of a drive's target whose instance its landing is made on,
// which the drive names (LRM 14.16).
auto TargetAccessOf(
    const ExprLowerer& lowerer, const hir::InstanceOfTarget& target)
    -> const hir::InterfaceMemberAccessExpr& {
  const auto* access = std::get_if<hir::InterfaceMemberAccessExpr>(
      &lowerer.HirExprs().Get(target.access).data);
  if (access == nullptr) {
    throw InternalError(
        "TargetAccessOf: a drive landed on the instance its target reaches "
        "through a virtual interface names that target's member access");
  }
  return *access;
}

// The effects of the NBA region of the slot a delay names (LRM 9.4.5).
auto BuildNbaEffectsAfterCall(
    ExprLowerer& lowerer, WalkFrame frame, const hir::DelayControl& delay)
    -> diag::Result<mir::Expr> {
  auto& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  auto duration_or =
      lowerer.LowerExpr(lowerer.HirExprs().Get(delay.duration), frame);
  if (!duration_or) return std::unexpected(std::move(duration_or.error()));
  DelayRead read = ReadDelayAmount(
      unit, block, block.Add(*std::move(duration_or)), lowerer.Resolution(),
      {.integral = support::BuiltinFn::kNbaEffectsAfter,
       .real = support::BuiltinFn::kNbaEffectsAfterReal});
  return BuildRegionEffectsCallExpr(
      lowerer.Owner(), block, read.entry, std::move(read.operands));
}

// The call of what lands a drive, made in the carrier's body on the instance
// the drive reaches, read where the drive is reached and carried in (LRM
// 14.16): this scope's own object for its own block, the end of a route for a
// block a name reaches, or the instance the target's member access reached
// through a virtual interface.
auto BuildLandingCallee(
    ExprLowerer& lowerer, const WalkFrame& outer_frame, ClosureBuilder& carrier,
    const hir::ClockingLanding& landing) -> diag::Result<mir::Callee> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder body = carrier.Body();
  const auto object_of = [&](const hir::LandingReceiver& receiver) {
    return std::visit(
        Overloaded{
            [&](const hir::RoutedObjectRef& routed)
                -> diag::Result<mir::ExprId> {
              return outer_frame.Builder().AsValue(
                  unit.types, lowerer.EnclosingScopeLowerer().RouteEnd(
                                  outer_frame, routed.id));
            },
            [&](const hir::InstanceOfTarget& target)
                -> diag::Result<mir::ExprId> {
              return HeldInterfaceObject(
                  lowerer, outer_frame,
                  TargetAccessOf(lowerer, target).instance);
            }},
        receiver);
  };
  return std::visit(
      Overloaded{
          [&](const hir::ClockingOutputLanding& own)
              -> diag::Result<mir::Callee> {
            mir::Direct direct =
                lowerer.EnclosingScopeLowerer().TranslateClockingLanding(own);
            direct.receiver = BuildObjectDeref(
                unit, body,
                BuildEnclosingScopeReceiver(
                    carrier.Frame(), unit, mir::EnclosingHops{.value = 0}));
            return direct;
          },
          [&](const hir::PublishedLanding& published)
              -> diag::Result<mir::Callee> {
            auto object = object_of(published.receiver);
            if (!object) return std::unexpected(std::move(object.error()));
            const mir::ExprId held = SnapshotValueIntoClosure(
                unit_lowerer, outer_frame, carrier, *object);
            const mir::VirtualSlot slot = unit_lowerer.PublishedSubroutineSlot(
                published.scope_class, published.callable);
            return mir::Virtual{
                .receiver = BuildObjectDeref(
                    unit, body, AsIntroducer(unit, body, held, slot)),
                .slot = slot};
          }},
      landing);
}

// The wait for `event`, or for as many occurrences of it as `repeat_count`
// says, built into `due`'s body. LRM 9.4.5 reads the count once where the
// statement is reached, so it is lowered in the outer frame and carried in.
auto BuildDueWaitStmt(
    ExprLowerer& lowerer, const WalkFrame& outer_frame, ClosureBuilder& due,
    const hir::EventControl& event, std::optional<hir::ExprId> repeat_count)
    -> diag::Result<mir::Stmt> {
  const WalkFrame due_frame = due.Frame();
  mir::Builder body = due.Body();
  if (!repeat_count.has_value()) {
    return BuildEventWaitStmt(lowerer, due_frame, body, event);
  }
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  auto count =
      lowerer.LowerExpr(lowerer.HirExprs().Get(*repeat_count), outer_frame);
  if (!count) return std::unexpected(std::move(count.error()));
  const mir::ExprId trip_count = SnapshotValueIntoClosure(
      unit_lowerer, outer_frame, due,
      BuildTripCount(
          unit, outer_frame, outer_frame.Builder().Add(*std::move(count))));
  return BuildRepeatedEventWaitStmt(lowerer, due_frame, trip_count, event);
}

}  // namespace

auto KeepInThisSlot(
    ExprLowerer& lowerer, const WalkFrame& frame, std::size_t statements,
    mir::Expr closure) -> mir::Expr {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  mir::Expr effects = BuildRegionEffectsCallExpr(
      lowerer.Owner(), block, support::BuiltinFn::kNbaEffects,
      {mir::BuildMachineWord(unit, block, statements)});
  return BuildEmplacedClosure(
      unit, frame, std::move(effects), std::move(closure));
}

auto KeepInDueRegion(
    ExprLowerer& lowerer, WalkFrame frame,
    const std::optional<hir::DelayControl>& delay, mir::Expr closure)
    -> diag::Result<mir::Expr> {
  if (!delay.has_value()) {
    return KeepInThisSlot(lowerer, frame, 1, std::move(closure));
  }
  auto effects = BuildNbaEffectsAfterCall(lowerer, frame, *delay);
  if (!effects) return std::unexpected(std::move(effects.error()));
  return BuildEmplacedClosure(
      lowerer.Owner().Unit(), frame, *std::move(effects), std::move(closure));
}

auto SubmitOnceDue(
    ExprLowerer& lowerer, WalkFrame frame, const hir::EventControl& event,
    std::optional<hir::ExprId> repeat_count, mir::Expr closure)
    -> diag::Result<mir::Expr> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId update = BuildKeptClosure(unit, block, std::move(closure));
  ClosureBuilder due(unit, frame, support::ClosureKind::kFnOnce);
  auto wait = BuildDueWaitStmt(lowerer, frame, due, event, repeat_count);
  if (!wait) return std::unexpected(std::move(wait.error()));
  due.Body().AppendStmt(*std::move(wait));
  const mir::ExprId started = block.Add(due.BuildCallOnce());
  return mir::MakeRuntimeCall(
      unit, block, mir::Direct{.target = support::BuiltinFn::kSubmitNbaOnceDue},
      {started, update}, unit.builtins.void_type);
}

auto BuildDriveLandingStmt(
    ExprLowerer& lowerer, const WalkFrame& outer_frame, ClosureBuilder& carrier,
    const hir::ClockingDriveControl& drive) -> diag::Result<mir::Stmt> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder outer = outer_frame.Builder();
  mir::Builder body = carrier.Body();
  const mir::TypeId count_type = unit.builtins.longint_type;
  mir::ExprId count = mir::BuildIntegralLiteral(
      unit, outer, count_type,
      mir::BlankIntegralConstant(unit.types.Get(count_type).Integral()));
  if (drive.cycles.has_value()) {
    auto cycles =
        lowerer.LowerExpr(lowerer.HirExprs().Get(*drive.cycles), outer_frame);
    if (!cycles) return std::unexpected(std::move(cycles.error()));
    const mir::ExprId trip_count =
        BuildTripCount(unit, outer_frame, outer.Add(*std::move(cycles)));
    count = outer.Add(
        mir::MakeBuiltinCall(
            unit, outer.Body(), support::BuiltinFn::kIntegralFromInt,
            std::nullopt, {trip_count}, count_type));
  }
  const mir::ExprId cycles =
      SnapshotValueIntoClosure(unit_lowerer, outer_frame, carrier, count);
  auto landing =
      BuildLandingCallee(lowerer, outer_frame, carrier, drive.landing);
  if (!landing) return std::unexpected(std::move(landing.error()));
  const mir::ExprId landed = body.Add(
      mir::MakeCallExpr(
          *std::move(landing), {cycles},
          SubroutineCallType(
              unit, hir::SubroutineKind::kTask, unit.builtins.void_type)));
  return BuildAwaitStmt(unit_lowerer, body, landed);
}

auto DriveHandleOf(const ExprLowerer& lowerer, const hir::AssignExpr& assign)
    -> std::optional<hir::ExprId> {
  const auto* deferred = std::get_if<hir::NonBlockingEffect>(&assign.timing);
  if (deferred == nullptr || !deferred->control.has_value()) {
    return std::nullopt;
  }
  const auto* drive =
      std::get_if<hir::ClockingDriveControl>(&*deferred->control);
  if (drive == nullptr) return std::nullopt;
  const auto* published = std::get_if<hir::PublishedLanding>(&drive->landing);
  if (published == nullptr) return std::nullopt;
  const auto* target = std::get_if<hir::InstanceOfTarget>(&published->receiver);
  if (target == nullptr) return std::nullopt;
  return TargetAccessOf(lowerer, *target).instance.handle;
}

auto RunWithoutLineage(
    ExprLowerer& lowerer, const WalkFrame& frame, support::BuiltinFn run,
    mir::Expr started) -> mir::Expr {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId started_id = block.Add(std::move(started));
  return mir::MakeRuntimeCall(
      unit, block, mir::Direct{.target = run}, {started_id},
      unit.builtins.void_type);
}

}  // namespace lyra::lowering::hir_to_mir
