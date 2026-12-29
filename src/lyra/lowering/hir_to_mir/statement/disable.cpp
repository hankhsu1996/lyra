#include "lyra/lowering/hir_to_mir/statement/disable.hpp"

#include <expected>
#include <functional>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/named_scope.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

auto CancellationTargetType(const mir::CompilationUnit& unit) -> mir::TypeId {
  return mir::LibraryTypeOf(
      unit.types, support::LibraryDecl::kCancellationTarget);
}

// The target of `scope`, a named scope of the body.
auto TargetOf(const ProcessLowerer& process, hir::ProceduralScopeId scope)
    -> const StaticStorageHome& {
  const std::optional<StaticStorageHome>& target =
      process.Scopes().Get(scope).disable_target;
  if (!target.has_value()) {
    throw InternalError(
        "TargetOf: the named scope owns no disable target, so the source named "
        "it nothing and no name could have reached it -- please report this as "
        "a bug");
  }
  return *target;
}

// The position of an activation whose innermost named scope is `scope`, none
// where it stands outside every one.
auto PositionIn(
    ProcessLowerer& process, const WalkFrame& frame,
    std::optional<hir::ProceduralScopeId> scope) -> mir::ExprId {
  if (scope.has_value()) {
    return CancellationTarget(process, frame, TargetOf(process, *scope));
  }
  return frame.Builder().Add(
      mir::Expr{
          .data = mir::NullLiteral{},
          .type = ActivationPositionType(process.Owner().Unit().types)});
}

auto OwnActivationOf(const WalkFrame& frame) -> const OwnActivation& {
  if (!frame.activation.has_value()) {
    throw InternalError(
        "OwnActivationOf: code entering a named scope runs in no activation a "
        "`disable` can find -- please report this as a bug");
  }
  return *frame.activation;
}

// The variable saying where the activation `frame`'s code runs in stands, as a
// place.
auto PositionPlace(const ProcessLowerer& process, const WalkFrame& frame)
    -> mir::ExprId {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const ActivationOfInstance&) {
            const StaticCellBinding& position = process.ProcessPosition();
            return block.Add(BuildStaticStorageAccess(
                unit, frame, position.home, position.cell_type,
                mir::EnclosingHops{}));
          },
          [&](const ActivationOfCall& own) {
            return block.LocalPlace(
                own.position, ActivationPositionType(unit.types));
          }},
      OwnActivationOf(frame));
}

// The cell of the activation the instance keeps for the static process
// `process` lowers.
auto KeptActivation(const ProcessLowerer& process) -> const StaticCellBinding& {
  const std::optional<StaticCellBinding>& kept = process.ProcessActivation();
  if (!kept.has_value()) {
    throw InternalError(
        "KeptActivation: a static process entering a named scope keeps no "
        "activation -- please report this as a bug");
  }
  return *kept;
}

// The address of the activation `frame`'s code runs in.
auto ActivationAddress(ProcessLowerer& process, const WalkFrame& frame)
    -> mir::ExprId {
  mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const ActivationOfInstance&) {
            return block.Add(BuildStaticStorageAddress(
                unit, block, frame, KeptActivation(process)));
          },
          [&](const ActivationOfCall& own) {
            const mir::TypeId call = mir::LibraryTypeOf(
                unit.types, support::LibraryDecl::kCancellableCall);
            return block.Add(
                mir::MakeAddressOfExpr(
                    block.LocalPlace(own.call, call),
                    mir::BorrowedPointerTo(
                        unit.types, call, support::Mutability::kMutable)));
          }},
      OwnActivationOf(frame));
}

// The address of `position`, a variable saying where an activation stands.
auto PositionAddress(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId position)
    -> mir::ExprId {
  return block.Add(
      mir::MakeAddressOfExpr(
          position, mir::BorrowedPointerTo(
                        unit.types, ActivationPositionType(unit.types),
                        support::Mutability::kMutable)));
}

auto CancellableBodyAddress(ProcessLowerer& process, const WalkFrame& frame)
    -> mir::ExprId {
  mir::Builder block = frame.Builder();
  return block.Add(BuildStaticStorageAddress(
      process.Owner().Unit(), block, frame, process.CancellableBody()));
}

// Appends to `frame`'s block that the activation it runs in now stands inside
// `scope`, or outside every named scope.
void StandInside(
    ProcessLowerer& process, const WalkFrame& frame,
    std::optional<hir::ProceduralScopeId> scope) {
  mir::Builder block = frame.Builder();
  const mir::ExprId position = PositionPlace(process, frame);
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeAssignExpr(
                  process.Owner().Unit().builtins, position,
                  PositionIn(process, frame, scope)))});
}

// The named scope around `scope` in the same activation.
auto ScopeAround(const NamedScopeAround& scope)
    -> std::optional<hir::ProceduralScopeId> {
  if (scope.outer == nullptr) return std::nullopt;
  return scope.outer->scope;
}

// What receives a departure leaving `scope`: the activation stands outside it
// again, and the departure lands here where the `disable` it carries does, and
// is raised again otherwise.
auto BuildLanding(
    ProcessLowerer& process, const WalkFrame& frame,
    const NamedScopeAround& scope, mir::LocalId caught, mir::TypeId effect_type)
    -> mir::Block {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Block handler;
  const WalkFrame handler_frame = frame.WithBlock(&handler);
  mir::Builder block = handler_frame.Builder();
  StandInside(process, handler_frame, ScopeAround(scope));
  const mir::ExprId effect = block.ReadLocal(caught, effect_type);
  const mir::ExprId activation = ActivationAddress(process, handler_frame);
  const mir::ExprId target = PositionIn(process, handler_frame, scope.scope);
  const mir::ExprId lands = block.Add(
      mir::MakeRuntimeCall(
          unit, block,
          mir::Direct{.target = support::BuiltinFn::kRegionLandsEffect},
          {effect, activation, target}, unit.builtins.bit1));
  const mir::ExprId declined = BuildLogicalNot(unit, block, lands);

  mir::Block decline;
  mir::Builder decline_builder = block.Into(decline);
  decline_builder.AppendStmt(
      mir::RaiseStmt{.effect = decline_builder.ReadLocal(caught, effect_type)});
  block.AppendStmt(
      mir::IfStmt{
          .condition = ReduceToCondition(unit, block, declined),
          .then_scope = block.AddScope(std::move(decline)),
          .else_scope = std::nullopt});
  return handler;
}

// The named scope `target` names, where the code of `frame` is written inside
// it in the same activation, and null otherwise.
auto EnclosingScopeNamed(
    const WalkFrame& frame, const hir::DisableTarget& target)
    -> const NamedScopeAround* {
  return std::visit(
      Overloaded{
          [&](const hir::DirectDisableTarget& named) {
            const NamedScopeAround* around = frame.named_scopes;
            while (around != nullptr && around->scope != named.scope) {
              around = around->outer;
            }
            return around;
          },
          [](const hir::RoutedDisableTarget&) -> const NamedScopeAround* {
            return nullptr;
          }},
      target);
}

}  // namespace

auto CancellationTarget(
    ProcessLowerer& process, const WalkFrame& frame,
    const StaticStorageHome& target) -> mir::ExprId {
  mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  return block.Add(BuildStaticStorageAddress(
      unit, block, frame, target, CancellationTargetType(unit)));
}

auto NamedTarget(
    ProcessLowerer& process, const WalkFrame& frame,
    const hir::DisableTarget& target) -> mir::ExprId {
  return std::visit(
      Overloaded{
          [&](const hir::DirectDisableTarget& t) {
            return CancellationTarget(
                process, frame, TargetOf(process, t.scope));
          },
          [&](const hir::RoutedDisableTarget& t) {
            return frame.Builder().AsValue(
                process.Owner().Unit().types,
                process.EnclosingScopeLowerer().RouteEnd(frame, t.target.id));
          }},
      target);
}

void PlaceCancellationTargets(
    ProcessLowerer& process, const WalkFrame& frame,
    const CancellableBodyCell& body) {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  for (const NamedScope& named : body.scopes) {
    const mir::ExprId target = block.Add(BuildStaticStorageAccess(
        unit, frame, TargetOf(process, named.scope),
        CancellationTargetType(unit), mir::EnclosingHops{}));
    const mir::ExprId written_in = CancellableBodyAddress(process, frame);
    const mir::ExprId outer = PositionIn(process, frame, named.outer);
    const mir::ExprId outermost_of_process =
        BuildMachineBool(unit, block, named.outermost_of_process);
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeRuntimeCall(
                    unit, block,
                    mir::Direct{
                        .target = support::BuiltinFn::kCancellationTargetPlace,
                        .receiver = target},
                    {written_in, outer, outermost_of_process},
                    unit.builtins.void_type))});
  }
}

void EnrollProcessActivation(ProcessLowerer& process, const WalkFrame& frame) {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  const WalkFrame own = frame.WithActivation(ActivationOfInstance{});
  mir::Builder block = own.Builder();
  const StaticCellBinding& kept = KeptActivation(process);
  const mir::ExprId activation = block.Add(BuildStaticStorageAccess(
      unit, own, kept.home, kept.cell_type, mir::EnclosingHops{}));
  const mir::ExprId body = CancellableBodyAddress(process, own);
  const mir::ExprId position =
      PositionAddress(unit, block, PositionPlace(process, own));
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeRuntimeCall(
                  unit, block,
                  mir::Direct{
                      .target =
                          support::BuiltinFn::kCancellableActivationEnroll,
                      .receiver = activation},
                  {body, position}, unit.builtins.void_type))});
}

auto BeginActivation(ProcessLowerer& process, const WalkFrame& frame)
    -> WalkFrame {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::LocalId position =
      DeclareLocal(frame, PositionIn(process, frame, std::nullopt));
  const mir::ExprId body = CancellableBodyAddress(process, frame);
  const mir::ExprId position_address = PositionAddress(
      unit, block,
      block.LocalPlace(position, ActivationPositionType(unit.types)));
  const mir::LocalId call = DeclareLocal(
      frame, block.Add(
                 mir::MakeCallExpr(
                     mir::Construct{}, {body, position_address},
                     mir::LibraryTypeOf(
                         unit.types, support::LibraryDecl::kCancellableCall))));
  return frame.WithActivation(
      ActivationOfCall{.position = position, .call = call});
}

auto BeginActivationOf(
    ProcessLowerer& process, const WalkFrame& frame, hir::StmtId stmt)
    -> WalkFrame {
  return process.EntersNamedScope(stmt) ? BeginActivation(process, frame)
                                        : frame;
}

auto BuildScope(
    ProcessLowerer& process, const WalkFrame& frame,
    hir::ProceduralScopeId scope,
    const std::function<diag::Result<void>(const WalkFrame& inside)>& lower)
    -> diag::Result<mir::Stmt> {
  mir::Block around;
  const WalkFrame around_frame = frame.WithBlock(&around);
  if (!process.Scopes().Get(scope).disable_target.has_value()) {
    if (auto lowered = lower(around_frame); !lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    return mir::Stmt{
        .data = mir::BlockStmt{
            .scope = frame.Builder().AddScope(std::move(around))}};
  }

  BreakTarget after(*frame.bindings);
  const NamedScopeAround named{
      .scope = scope, .leaves = &after, .outer = frame.named_scopes};
  const NormalCleanup leave{
      .emit =
          [&](const WalkFrame& at) {
            StandInside(process, at, ScopeAround(named));
          },
      .outer = frame.normal_cleanups};
  StandInside(process, around_frame, scope);

  mir::Block body;
  const WalkFrame inside =
      around_frame.WithBlock(&body).WithNormalCleanup(leave).WithNamedScope(
          named);
  if (auto lowered = lower(inside); !lowered) {
    return std::unexpected(std::move(lowered.error()));
  }
  leave.emit(inside);

  UnitLowerer& unit_lowerer = process.Owner();
  const mir::TypeId effect_type = mir::LibraryTypeOf(
      unit_lowerer.Unit().types, support::LibraryDecl::kControlEffect);
  const BindingOriginId origin = SynthesizedOrigin{
      .owner_site = unit_lowerer.NextSynthesizedSite(), .ordinal = 0};
  const mir::LocalId caught = frame.bindings->Declare(origin, effect_type);
  mir::Block handler =
      BuildLanding(process, around_frame, named, caught, effect_type);
  mir::Builder around_block = around_frame.Builder();
  const mir::BlockId body_id = around_block.AddScope(std::move(body));
  around_block.AppendStmt(
      mir::TryStmt{
          .body = body_id,
          .caught = caught,
          .handler = around_block.AddScope(std::move(handler))});
  return mir::Stmt{
      .data = mir::BlockStmt{
          .scope = frame.Builder().AddScope(std::move(around)),
          .break_label = after.Label()}};
}

auto LowerDisableStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::DisableStmt& d)
    -> diag::Result<mir::Stmt> {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId target = NamedTarget(process, frame, d.target);
  const auto call = [&](support::BuiltinFn entry,
                        std::vector<mir::ExprId> operands) {
    return mir::ExprStmt{
        .expr = block.Add(
            mir::MakeRuntimeCall(
                unit, block, mir::Direct{.target = entry}, std::move(operands),
                unit.builtins.void_type))};
  };
  const NamedScopeAround* enclosing = EnclosingScopeNamed(frame, d.target);
  if (enclosing == nullptr) {
    return mir::Stmt{.data = call(support::BuiltinFn::kDisable, {target})};
  }
  // Leaving by a `disable` is no way a covergroup samples a block's end on (LRM
  // 19.3), so the jump runs nothing the scopes it passes owe their ends.
  block.AppendStmt(call(
      frame.runs_as_function_call ? support::BuiltinFn::kDisableInCall
                                  : support::BuiltinFn::kDisableEnclosing,
      {target, ActivationAddress(process, frame)}));
  StandInside(process, frame, ScopeAround(*enclosing));
  return mir::Stmt{.data = mir::BreakStmt{.target = enclosing->leaves->Name()}};
}

}  // namespace lyra::lowering::hir_to_mir
