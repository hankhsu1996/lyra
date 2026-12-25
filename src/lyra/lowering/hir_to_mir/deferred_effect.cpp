#include "lyra/lowering/hir_to_mir/deferred_effect.hpp"

#include <expected>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/loops.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The member access of a drive's target whose instance its landing is made on,
// which the drive names (LRM 14.16).
auto TargetAccessOf(
    const ProcessLowerer& process, const hir::InstanceOfTarget& target)
    -> const hir::InterfaceMemberAccessExpr& {
  const auto* access = std::get_if<hir::InterfaceMemberAccessExpr>(
      &process.HirExprs().Get(target.access).data);
  if (access == nullptr) {
    throw InternalError(
        "TargetAccessOf: a drive landed on the instance its target reaches "
        "through a virtual interface names that target's member access");
  }
  return *access;
}

// The effects of the NBA region of the slot a delay names (LRM 9.4.5).
auto BuildNbaEffectsAfterCall(
    ProcessLowerer& process, WalkFrame frame, const hir::DelayControl& delay)
    -> diag::Result<mir::Expr> {
  auto& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  auto duration_or =
      process.LowerExpr(process.HirBody().exprs.Get(delay.duration), frame);
  if (!duration_or) return std::unexpected(std::move(duration_or.error()));
  DelayRead read = ReadDelayAmount(
      unit, block, block.Add(*std::move(duration_or)), process.Resolution(),
      {.integral = support::BuiltinFn::kNbaEffectsAfter,
       .real = support::BuiltinFn::kNbaEffectsAfterReal});
  return BuildRegionEffectsCallExpr(
      process.Owner(), block, read.entry, std::move(read.operands));
}

// The call of what lands a drive, made in the carrier's body on the instance
// the drive reaches, read where the drive is reached and carried in (LRM
// 14.16): this scope's own object for its own block, the end of a route for a
// block a name reaches, or the instance the target's member access reached
// through a virtual interface.
auto BuildLandingCallee(
    ProcessLowerer& process, const WalkFrame& outer_frame,
    ClosureBuilder& carrier, const hir::ClockingLanding& landing)
    -> mir::Callee {
  UnitLowerer& unit_lowerer = process.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder body = carrier.Body();
  const auto object_of = [&](const hir::LandingReceiver& receiver) {
    return std::visit(
        Overloaded{
            [&](const hir::RoutedObjectRef& routed) -> mir::ExprId {
              return outer_frame.Builder().AsValue(
                  unit.types, process.EnclosingScopeLowerer().RouteEnd(
                                  outer_frame, routed.id));
            },
            [&](const hir::InstanceOfTarget& target) -> mir::ExprId {
              const auto bound = process.HeldInterfaceBoundTo(
                  TargetAccessOf(process, target).instance.handle);
              if (!bound.has_value()) {
                throw InternalError(
                    "BuildLandingCallee: a drive through a virtual interface "
                    "binds the instance it reaches before its target is "
                    "lowered");
              }
              return *bound;
            }},
        receiver);
  };
  return std::visit(
      Overloaded{
          [&](const hir::ClockingOutputLanding& own) -> mir::Callee {
            mir::Direct direct =
                process.EnclosingScopeLowerer().TranslateClockingLanding(own);
            direct.receiver = BuildObjectDeref(
                unit, body,
                BuildEnclosingScopeReceiver(
                    carrier.Frame(), unit, mir::EnclosingHops{.value = 0}));
            return direct;
          },
          [&](const hir::PublishedLanding& published) -> mir::Callee {
            const mir::ExprId held = SnapshotValueIntoClosure(
                unit_lowerer, outer_frame, carrier,
                object_of(published.receiver));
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
    ProcessLowerer& process, const WalkFrame& outer_frame, ClosureBuilder& due,
    const hir::EventControl& event, std::optional<hir::ExprId> repeat_count)
    -> diag::Result<mir::Stmt> {
  const WalkFrame due_frame = due.Frame();
  mir::Builder body = due.Body();
  if (!repeat_count.has_value()) {
    return BuildEventWaitStmt(process, due_frame, body, event);
  }
  UnitLowerer& unit_lowerer = process.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  auto count = process.LowerExpr(
      process.HirBody().exprs.Get(*repeat_count), outer_frame);
  if (!count) return std::unexpected(std::move(count.error()));
  const mir::ExprId trip_count = SnapshotValueIntoClosure(
      unit_lowerer, outer_frame, due,
      BuildRepeatTripCount(
          unit, outer_frame, outer_frame.Builder().Add(*std::move(count))));
  mir::Block each;
  mir::Builder each_block = body.Into(each);
  auto wait = BuildEventWaitStmt(
      process, due_frame.WithBlock(&each), each_block, event);
  if (!wait) return std::unexpected(std::move(wait.error()));
  each_block.AppendStmt(*std::move(wait));
  return BuildRepeatLoopStmt(
      unit, due_frame, trip_count,
      due_frame.bindings->DeclareAnonymous(unit.builtins.machine_int64),
      body.AddScope(std::move(each)));
}

}  // namespace

auto KeepInDueRegion(
    ProcessLowerer& process, WalkFrame frame,
    const std::optional<hir::DelayControl>& delay, mir::Expr closure)
    -> diag::Result<mir::Expr> {
  // An effect carrying no control is due in this slot's NBA region (LRM
  // 4.4.2.4).
  auto effects = delay.has_value()
                     ? BuildNbaEffectsAfterCall(process, frame, *delay)
                     : diag::Result<mir::Expr>(BuildRegionEffectsCallExpr(
                           process.Owner(), frame.Builder(),
                           support::BuiltinFn::kNbaEffects));
  if (!effects) return std::unexpected(std::move(effects.error()));
  return BuildEmplacedClosure(
      process.Owner().Unit(), frame, *std::move(effects), std::move(closure));
}

auto SubmitOnceDue(
    ProcessLowerer& process, WalkFrame frame, const hir::EventControl& event,
    std::optional<hir::ExprId> repeat_count, mir::Expr closure)
    -> diag::Result<mir::Expr> {
  mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId update = BuildKeptClosure(unit, block, std::move(closure));
  ClosureBuilder due(unit, frame, support::ClosureKind::kFnOnce);
  auto wait = BuildDueWaitStmt(process, frame, due, event, repeat_count);
  if (!wait) return std::unexpected(std::move(wait.error()));
  due.Body().AppendStmt(*std::move(wait));
  const mir::ExprId started = block.Add(due.BuildCallOnce());
  return mir::MakeCallExpr(
      mir::Direct{
          .target = support::BuiltinFn::kSubmitNbaOnceDue,
          .receiver = block.Add(BuildCurrentRuntimeCallExpr(unit))},
      {started, update}, unit.builtins.void_type);
}

auto BuildDriveLandingStmt(
    ProcessLowerer& process, const WalkFrame& outer_frame,
    ClosureBuilder& carrier, const hir::ClockingDriveControl& drive)
    -> diag::Result<mir::Stmt> {
  UnitLowerer& unit_lowerer = process.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder outer = outer_frame.Builder();
  mir::Builder body = carrier.Body();
  mir::ExprId count = mir::BuildIntLiteral(unit, outer, 0);
  if (drive.cycles.has_value()) {
    auto cycles = process.LowerExpr(
        process.HirBody().exprs.Get(*drive.cycles), outer_frame);
    if (!cycles) return std::unexpected(std::move(cycles.error()));
    count = outer.Add(*std::move(cycles));
  }
  const mir::ExprId cycles = SnapshotValueIntoClosure(
      unit_lowerer, outer_frame, carrier,
      ConvertToType(unit, outer, count, unit.builtins.int_type));
  const mir::ExprId landed = body.Add(
      mir::Expr{
          .data =
              mir::CallExpr{
                  .callee = BuildLandingCallee(
                      process, outer_frame, carrier, drive.landing),
                  .arguments = {cycles}},
          .type = SubroutineCallType(
              unit, hir::SubroutineKind::kTask,
              CompletionPayloadType(unit, {}))});
  return BuildAwaitStmt(unit_lowerer, body, landed);
}

auto DriveInstanceOf(
    ProcessLowerer& process, const WalkFrame& frame,
    const hir::AssignExpr& assign)
    -> diag::Result<std::optional<DriveInstance>> {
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
  const hir::InterfaceMemberAccessExpr& access =
      TargetAccessOf(process, *target);
  auto object = HeldInterfaceObject(process, frame, access.instance);
  if (!object) return std::unexpected(std::move(object.error()));
  return DriveInstance{
      .handle = access.instance.handle,
      .object = EvaluatedOnce(frame, *object)};
}

auto RunWithoutLineage(
    ProcessLowerer& process, const WalkFrame& frame, support::BuiltinFn run,
    mir::Expr started) -> mir::Expr {
  mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId started_id = block.Add(std::move(started));
  return mir::MakeCallExpr(
      mir::Direct{
          .target = run,
          .receiver = block.Add(BuildCurrentRuntimeCallExpr(unit))},
      {started_id}, unit.builtins.void_type);
}

}  // namespace lyra::lowering::hir_to_mir
