#include "lyra/lowering/hir_to_mir/continuous_assign.hpp"

#include <cstddef>
#include <cstdint>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/continuous_assign.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/net_declaration.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A field of the enclosing class a drive keeps: the driver a net target is
// written through, and for a drive carrying a delay the value last scheduled
// and the timer it propagates through.
struct ClassField {
  mir::FieldId field;
  mir::TypeId type;
};

// The driver a place of a net is written through. A driver of a net that
// resolves its positions drives the positions its place names, and is given
// the whole of that part each time as a value of the type it stands for: the
// part itself where it is integral, and its positions otherwise. The one
// driver of an unresolved net is written where its place lies within the
// net's value.
struct PositionsDrive {
  ClassField driver;
};
struct WholeDrive {
  ClassField driver;
};
using NetDrive = std::variant<PositionsDrive, WholeDrive>;

auto AddField(mir::Class& mir_class, mir::TypeId type) -> ClassField {
  return ClassField{
      .field = mir_class.fields.Add(mir::FieldDecl{.type = type}),
      .type = type};
}

// The access reaching `field` of the object `frame`'s body runs on.
auto FieldOfSelf(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder block, const ClassField& field) -> mir::ExprId {
  return BuildOwnFieldExpr(
      unit, block, frame,
      mir::ClassFieldTarget{
          .owner = frame.current_class.id, .slot = field.field},
      field.type);
}

// `target = value`, appended to `block`.
void AppendAssign(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId target,
    mir::ExprId value) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr =
              block.Add(mir::MakeAssignExpr(unit.builtins, target, value))});
}

// States to the variable `place` lies in that a continuous assignment drives
// it (LRM 10.3). Which storage a write lands in is known only where it lands,
// so the variable is named by a reference to the whole of it; storage no
// variable holds takes the statement and has nothing to be told.
auto StateContinuousDriver(
    mir::CompilationUnit& unit, mir::Builder block, const AccessPath& place)
    -> mir::Stmt {
  const mir::ExprId whole = PathReference(
      unit, block, AccessPath{.owner = place.owner, .descent = {}});
  return mir::Stmt{
      .label = std::nullopt,
      .data = mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kDrivesContinuously},
                  {whole}, unit.builtins.void_type))}};
}

// The entry telling a driver that what it gives is the whole of the object
// `source` names, unchanged: a variable, a net, or an input port declared as a
// variable, named whole, of the type the drive writes. A net this drive alone
// decides then shows that object where it lies, which only the built design
// says (LRM 23.3.3 has a port connection be a continuous assignment, and
// LRM 4.8 leaves open when its target sees the update). Any other source is
// evaluated and given.
auto CarriedObjectEntry(
    const UnitLowerer& owner, const hir::StructuralScope& scope,
    const hir::Expr& source, hir::TypeId written_type)
    -> std::optional<support::BuiltinFn> {
  const auto named = WholeRoutedTarget(owner, scope, source);
  if (!named.has_value() || source.type != written_type) return std::nullopt;
  return std::visit(
      Overloaded{
          [](const hir::VariableStorage&) -> std::optional<support::BuiltinFn> {
            return support::BuiltinFn::kDriveFromVariable;
          },
          [](const hir::NetStorage&) -> std::optional<support::BuiltinFn> {
            return support::BuiltinFn::kDriveFromNet;
          },
          [](const hir::ReferenceStorage&)
              -> std::optional<support::BuiltinFn> {
            return support::BuiltinFn::kDriveFromReference;
          },
          [](const hir::BorrowedObjectStorage&)
              -> std::optional<support::BuiltinFn> { return std::nullopt; }},
      hir::CellOf(scope.routes.values.Get(named->id).leaf).storage);
}

// Whether `target` names the whole of a net declared with no packed
// dimension, the one target whose changes take a gate's delays (LRM 10.3.3,
// 28.16). A bit of a vector net is a scalar's worth of bits and still a part
// of a vector net.
auto IsScalarNet(
    const UnitLowerer& owner, const hir::StructuralScope& scope,
    const hir::Expr& target) -> bool {
  const auto named = WholeRoutedTarget(owner, scope, target);
  return named.has_value() &&
         std::holds_alternative<hir::NetStorage>(
             hir::CellOf(scope.routes.values.Get(named->id).leaf).storage) &&
         owner.Hir().types.Get(target.type).Is<hir::ScalarBitType>();
}

// The steps of the scope's precision one written delay amount is, read where
// `frame` stands as a delay control reads it (LRM 9.4.1, 3.14.1).
auto DelayTicksOf(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    hir::ExprId amount) -> diag::Result<mir::ExprId> {
  mir::Builder block = frame.Builder();
  auto lowered = lowerer.LowerExpr(lowerer.HirScope().exprs.Get(amount), frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return BuildDelayTicks(
      lowerer.Owner().Unit(), block, block.Add(*std::move(lowered)),
      lowerer.Resolution());
}

// The delay a change of the drive to `changed_to` takes, of the delays it is
// written with, where `frame` stands (LRM 10.3.3, 28.16). One delay is every
// change's; of several, the value changed to picks, and given two the
// turn-off delay is the lesser of them.
auto PropagationDelayOf(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const DriveDelay& delay, mir::ExprId changed_to)
    -> diag::Result<mir::ExprId> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto ticks = [&](hir::ExprId amount) -> diag::Result<mir::ExprId> {
    auto lowered = DelayTicksOf(lowerer, frame, amount);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return EvaluatedOnce(frame, *lowered);
  };
  const auto pick = [&](mir::ExprId rise, mir::ExprId fall,
                        mir::ExprId turn_off) -> mir::ExprId {
    return block.Add(
        mir::MakeCallExpr(
            mir::Direct{.target = delay.propagation_delay},
            {changed_to, rise, fall, turn_off}, unit.builtins.machine_word));
  };
  return std::visit(
      Overloaded{
          [&](const hir::SingleDelay& d) -> diag::Result<mir::ExprId> {
            return DelayTicksOf(lowerer, frame, d.amount);
          },
          [&](const hir::RiseFallDelay& d) -> diag::Result<mir::ExprId> {
            auto rise = ticks(d.rise);
            if (!rise) return std::unexpected(std::move(rise.error()));
            auto fall = ticks(d.fall);
            if (!fall) return std::unexpected(std::move(fall.error()));
            const mir::ExprId rise_is_lesser = block.Add(
                mir::Expr{
                    .data =
                        mir::BinaryExpr{
                            .op = mir::BinaryOp::kLessThan,
                            .lhs = *rise,
                            .rhs = *fall},
                    .type = unit.builtins.machine_bool});
            const mir::ExprId lesser = block.Add(
                mir::Expr{
                    .data =
                        mir::ConditionalExpr{
                            .condition = rise_is_lesser,
                            .then_value = *rise,
                            .else_value = *fall},
                    .type = unit.builtins.machine_word});
            return pick(*rise, *fall, lesser);
          },
          [&](const hir::RiseFallTurnOffDelay& d) -> diag::Result<mir::ExprId> {
            auto rise = ticks(d.rise);
            if (!rise) return std::unexpected(std::move(rise.error()));
            auto fall = ticks(d.fall);
            if (!fall) return std::unexpected(std::move(fall.error()));
            auto turn_off = ticks(d.turn_off);
            if (!turn_off) return std::unexpected(std::move(turn_off.error()));
            return pick(*rise, *fall, *turn_off);
          }},
      delay.delay);
}

// Arms `timer` with the delay a change to `changed_to` takes, where `frame`
// stands: the event pending is replaced by this one.
auto AppendArm(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const DriveDelay& delay, const ClassField& timer, mir::ExprId changed_to)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  auto ticks = PropagationDelayOf(lowerer, frame, delay, changed_to);
  if (!ticks) return std::unexpected(std::move(ticks.error()));
  const mir::ExprId runtime =
      block.Add(BuildCurrentRuntimeCallExpr(lowerer.Owner().Unit()));
  const mir::ExprId precision_power = mir::BuildMachineIntLiteral(
      unit, block,
      std::int64_t{lowerer.HirScope().time_resolution.precision_power});
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kTimerArm,
                      .receiver = FieldOfSelf(unit, frame, block, timer)},
                  {runtime, *ticks, precision_power},
                  unit.builtins.void_type))});
  return {};
}

}  // namespace

// LRM 10.3.2: the assignment is evaluated again whenever an operand of its
// right-hand side changes, its own update included (LRM 4.9.1). HIR keeps
// continuous assignment as a distinct scope-level node so source diagnostics
// retain provenance; at HIR -> MIR the lowering builds the runtime shape as a
// coroutine body `forever { <store>; wait on reads; }`,
// which the caller registers as a continuous driver. The body executes once
// when it starts (the natural fall-through of the eternal loop) before the
// first wait, which is the evaluation LRM 4.9.1 asks for to propagate constant
// values.
//
// The target is an lvalue (LRM Table 10-1), and where each store lands follows
// the type of the place it reaches. A net accepts no store, only a drive (LRM
// 6.5): the assignment acquires a driver for it at Resolve and every store
// re-roots onto that driver's contribution, so several assignments to one net
// install independent drivers the net resolves. A place that names only part
// of a net drives only the positions that part is (LRM 6.6.7), which are all
// its driver contributes to. Every other place is written where it is named. A
// drive of a whole net from the whole of an object of its type may find at its
// turn that the net shows that object, and then ends there.
auto LowerContinuousAssign(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& resolve_frame, const WalkFrame& init_frame,
    const hir::ContinuousAssign& src) -> diag::Result<mir::CallableCode> {
  const hir::StructuralScope& hir_scope = lowerer.HirScope();
  const hir::Expr& hir_lhs = hir_scope.exprs.Get(src.lhs);
  std::optional<DriveDelay> delay;
  if (src.delay.has_value()) {
    // LRM 10.3.3 and 28.16 say which of several delays a change takes only of
    // a scalar net and a vector net, both of which hold an integral value.
    const bool chooses = !std::holds_alternative<hir::SingleDelay>(*src.delay);
    if (chooses &&
        !lowerer.Owner().Hir().types.Get(hir_lhs.type).IsIntegral()) {
      return diag::Fail(
          src.span, diag::DiagCode::kUnsupportedContinuousAssignForm,
          "rise, fall and turn-off delays on a target holding no integral "
          "value are not yet supported, since the standard chooses among them "
          "only for a scalar or a vector net");
    }
    delay = DriveDelay{
        .delay = *src.delay,
        .propagation_delay = IsScalarNet(lowerer.Owner(), hir_scope, hir_lhs)
                                 ? support::BuiltinFn::kScalarPropagationDelay
                                 : support::BuiltinFn::kVectorPropagationDelay};
  }
  const hir::Expr& hir_rhs = hir_scope.exprs.Get(src.rhs);
  return LowerContinuousDrive(
      lowerer, ctor_frame, resolve_frame, init_frame,
      [&](const WalkFrame& frame) {
        return LowerLvalue(lowerer, hir_lhs, frame);
      },
      &hir_rhs, src.strength, delay, src.sensitivity_list);
}

auto LowerContinuousDrive(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& resolve_frame, const WalkFrame& init_frame,
    const DriveDestination& destination, const DriveSource& source,
    support::DriveStrength drive_strength,
    const std::optional<DriveDelay>& delay,
    std::span<const hir::SensitivityEntry> sensitivity)
    -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const mir::TypeId self_ptr_type =
      ctor_frame.current_class.cls->self_pointer_type;

  // What each place of the target is driven through: a net accepts no store,
  // only a drive, so each place that is one acquires a driver in Resolve, held
  // in a field of the enclosing class, and a variable has none. The place's
  // root decides it: the source may have named a whole net or a part of one,
  // and a part of a net is still a net.
  std::vector<std::optional<NetDrive>> drivers;
  // Whether this drive gives the whole of a net the whole of an object, which
  // the net is told as the design is built and asked at the drive's turn
  // whether it shows that object.
  bool carrying = false;
  {
    mir::Builder resolve_block = resolve_frame.Builder();
    auto named = destination(resolve_frame);
    if (!named) return std::unexpected(std::move(named.error()));
    for (const AccessPath& place_path :
         PlacesWritten(unit, resolve_block, *named)) {
      // A property of an object is a variable's storage, never a net's, so
      // only a place can be a net, which takes a value only through a driver.
      const auto* place = std::get_if<mir::ExprId>(&place_path.owner);
      const mir::Type* holder =
          place == nullptr ? nullptr
                           : &unit.types.Get(resolve_block.Get(*place).type);
      const std::optional<support::NetDriving> driving =
          holder == nullptr ? std::nullopt : holder->Driving();
      if (!driving.has_value()) {
        drivers.emplace_back(std::nullopt);
        continue;
      }
      drivers.emplace_back(
          std::visit(
              Overloaded{
                  // The positions a place of a net names are fixed where the
                  // design is built, since a target selects only by constant
                  // expressions (LRM A.8.5), so they are stated once, as the
                  // driver attaches.
                  [&](const support::DrivenByPositions& positions) -> NetDrive {
                    const AccessPath settled =
                        Settled(unit, resolve_frame, place_path);
                    const mir::ExprId strength0 = BuildStrengthOperand(
                        unit, resolve_block, drive_strength.strength0);
                    const mir::ExprId strength1 = BuildStrengthOperand(
                        unit, resolve_block, drive_strength.strength1);
                    const PositionsOfPart at =
                        PositionsWithinNet(unit, resolve_frame, settled);
                    const mir::TypeId part =
                        PathValueType(unit, resolve_block.Body(), settled);
                    const mir::TypeId given =
                        unit.types.Get(part).IsIntegral()
                            ? part
                            : mir::PositionsTypeOf(unit, part);
                    const ClassField driver = AddField(
                        *resolve_frame.current_class.cls,
                        mir::LibraryTypeOf(
                            unit.types, positions.driver, given));
                    const mir::ExprId attach = resolve_block.Add(
                        mir::MakeNetAttachDriverCallExpr(
                            OwnerPlace(settled), strength0, strength1, at.first,
                            at.reached_first, at.reached_count, given,
                            driver.type));
                    AppendAssign(
                        unit, resolve_block,
                        FieldOfSelf(unit, resolve_frame, resolve_block, driver),
                        attach);
                    return PositionsDrive{.driver = driver};
                  },
                  // The one driver of a net no net type resolves drives the
                  // whole of it, and may write part of it; such a net has no
                  // strength levels (LRM 6.6.7, 28.12).
                  [&](const support::DrivenWhole& whole) -> NetDrive {
                    const ClassField driver = AddField(
                        *resolve_frame.current_class.cls,
                        mir::LibraryTypeOf(
                            unit.types, whole.driver, holder->ValueType()));
                    const mir::ExprId attach = resolve_block.Add(
                        mir::MakeNetAttachWholeDriverCallExpr(
                            *place, driver.type));
                    AppendAssign(
                        unit, resolve_block,
                        FieldOfSelf(unit, resolve_frame, resolve_block, driver),
                        attach);
                    return WholeDrive{.driver = driver};
                  }},
              *driving));
    }

    // A drive carrying a delay gives what its source held a while ago, and so
    // does a program's own, which runs once the design has settled while what
    // it reads may be written there (LRM 24.3.1); in neither does the source
    // show what the drive gives, so no net shows its source in its place.
    // A value no expression wrote is no object's, so nothing shows it.
    const auto* whole = std::get_if<AccessPath>(&named->form);
    const auto* const* written = std::get_if<const hir::Expr*>(&source);
    const std::optional<support::BuiltinFn> carried =
        delay.has_value() || hir::IsProgram(lowerer.Owner().Hir().definition) ||
                whole == nullptr || !whole->descent.empty() ||
                !drivers.front().has_value() || written == nullptr
            ? std::nullopt
            : CarriedObjectEntry(
                  lowerer.Owner(), lowerer.HirScope(), **written,
                  named->source_type);
    if (carried.has_value()) {
      auto object = lowerer.LowerAccessPath(**written, resolve_frame);
      if (!object) return std::unexpected(std::move(object.error()));
      const mir::ExprId place = OwnerPlace(*object);
      const mir::TypeId pointer_type = unit.types.Intern(
          mir::Type{mir::PointerType{
              .pointee = resolve_block.Get(place).type,
              .ownership = mir::PointerOwnership::kBorrowed}});
      carrying = true;
      const mir::ExprId object_address =
          resolve_block.Add(mir::MakeAddressOfExpr(place, pointer_type));
      // The net named again, since its driver's attach took the place named
      // first.
      auto net = destination(resolve_frame);
      if (!net) return std::unexpected(std::move(net.error()));
      resolve_block.AppendStmt(
          mir::ExprStmt{
              .expr = resolve_block.Add(
                  mir::MakeDriveFromCallExpr(
                      OwnerPlace(std::get<AccessPath>(net->form)),
                      object_address, *carried, unit.builtins.void_type))});
    }
  }

  // Writes `value` to the target where `frame` stands: each place its share, a
  // net's re-rooted onto its driver's contribution.
  const auto store = [&](const WalkFrame& frame,
                         mir::ExprId value) -> diag::Result<void> {
    mir::Builder block = frame.Builder();
    auto named = destination(frame);
    if (!named) return std::unexpected(std::move(named.error()));
    auto shares = Shares(lowerer.Owner(), frame, *named, value);
    if (!shares) return std::unexpected(std::move(shares.error()));
    for (std::size_t i = 0; i < shares->size(); ++i) {
      Share& share = (*shares)[i];
      const std::optional<NetDrive>& drive = drivers[i];
      if (drive.has_value()) {
        std::visit(
            Overloaded{
                [&](const PositionsDrive& to) {
                  share.place = AccessPath{
                      .owner = FieldOfSelf(unit, frame, block, to.driver),
                      .descent = {}};
                  share.value = BuildToPositions(
                      unit, block, share.value,
                      unit.types.Get(to.driver.type).ValueType());
                },
                [&](const WholeDrive& to) {
                  share.place.owner =
                      FieldOfSelf(unit, frame, block, to.driver);
                }},
            *drive);
      }
      block.AppendStmt(
          mir::ExprStmt{
              .expr = block.Add(
                  BuildStoreExpr(unit, block, share.place, share.value))});
    }
    return {};
  };
  // The right-hand side, read where `frame` stands.
  const auto evaluate =
      [&](const WalkFrame& frame) -> diag::Result<mir::ExprId> {
    mir::Builder block = frame.Builder();
    return std::visit(
        Overloaded{
            [&](const hir::Expr* expr) -> diag::Result<mir::ExprId> {
              auto value = lowerer.LowerExpr(*expr, frame);
              if (!value) return std::unexpected(std::move(value.error()));
              return block.AsValue(unit.types, block.Add(*std::move(value)));
            },
            [&](const BuiltDriveValue& built) -> diag::Result<mir::ExprId> {
              return block.AsValue(unit.types, built(frame));
            }},
        source);
  };

  // A variable shows, once nothing overrides it, what its continuous driver
  // last produced (LRM 10.6.2), so the variable each place lies in is told it
  // has one. It is told while the scope initializes, by when every reference a
  // place may be reached through is bound. A net keeps each driver's
  // contribution by itself.
  {
    mir::Builder init_block = init_frame.Builder();
    auto named = destination(init_frame);
    if (!named) return std::unexpected(std::move(named.error()));
    const std::vector<AccessPath> places =
        PlacesWritten(unit, init_block, *named);
    for (std::size_t i = 0; i < places.size(); ++i) {
      if (drivers[i].has_value()) continue;
      init_block.AppendStmt(StateContinuousDriver(unit, init_block, places[i]));
    }
  }

  mir::CallableCode code = mir::CallableCode::Defined(ctor_frame.span);
  CallableBindings bindings(unit, code);
  const mir::LocalId self_id =
      bindings.Declare(ReceiverOrigin{}, self_ptr_type);
  const WalkFrame entry_frame =
      ctor_frame.WithBindings(&bindings).WithBlock(&code.Body());

  mir::Block body_block;
  mir::Builder body_block_builder = entry_frame.Builder().Into(body_block);
  const WalkFrame body_frame = entry_frame.WithBlock(&body_block);

  if (!delay.has_value()) {
    auto value = evaluate(body_frame);
    if (!value) return std::unexpected(std::move(value.error()));
    if (auto stored = store(body_frame, *value); !stored) {
      return std::unexpected(std::move(stored.error()));
    }
    auto waited = BuildContinuousWaitStmt(
        body_block_builder, body_frame, lowerer, sensitivity);
    if (!waited) return std::unexpected(std::move(waited.error()));
    body_block_builder.AppendStmt(*std::move(waited));
  } else {
    // LRM 10.3.3: each value computed reaches the target the delay it takes
    // later, unless a different one is computed first. The value last
    // scheduled is kept, and a timer holds the one propagation pending, which
    // arming it again replaces; a change to the value already on its way puts
    // nothing off. The timer's firing writes the kept value, which is always
    // the pending one's, so it is bound once rather than handed a value per
    // change.
    mir::Builder entry = entry_frame.Builder();
    auto first = evaluate(entry_frame);
    if (!first) return std::unexpected(std::move(first.error()));
    mir::Class& mir_class = *ctor_frame.current_class.cls;
    const ClassField scheduled = AddField(mir_class, entry.Get(*first).type);
    const ClassField timer = AddField(
        mir_class,
        mir::LibraryTypeOf(unit.types, support::LibraryDecl::kTimer));

    ClosureBuilder propagation(unit, entry_frame, support::ClosureKind::kFn);
    if (auto stored = store(
            propagation.Frame(),
            propagation.Body().AsValue(
                unit.types,
                FieldOfSelf(
                    unit, propagation.Frame(), propagation.Body(), scheduled)));
        !stored) {
      return std::unexpected(std::move(stored.error()));
    }
    const mir::ExprId fire =
        BuildKeptClosure(unit, entry, propagation.BuildVoid());
    entry.AppendStmt(
        mir::ExprStmt{
            .expr = entry.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target = support::BuiltinFn::kTimerBind,
                        .receiver =
                            FieldOfSelf(unit, entry_frame, entry, timer)},
                    {fire}, unit.builtins.void_type))});

    // LRM 4.9.1: the evaluation at time zero is scheduled whatever it is, as
    // an assignment with no delay stores it whatever it is. What it schedules
    // that the driver already gives lands as no change.
    AppendAssign(
        unit, entry, FieldOfSelf(unit, entry_frame, entry, scheduled), *first);
    if (auto armed = AppendArm(
            lowerer, entry_frame, *delay, timer,
            entry.AsValue(
                unit.types, FieldOfSelf(unit, entry_frame, entry, scheduled)));
        !armed) {
      return std::unexpected(std::move(armed.error()));
    }

    auto waited = BuildContinuousWaitStmt(
        body_block_builder, body_frame, lowerer, sensitivity);
    if (!waited) return std::unexpected(std::move(waited.error()));
    body_block_builder.AppendStmt(*std::move(waited));
    auto value = evaluate(body_frame);
    if (!value) return std::unexpected(std::move(value.error()));
    const mir::TypeId value_type = scheduled.type;
    const mir::LocalId changed_to = DeclareLocal(body_frame, *value);
    // A value differs from the one scheduled where its bits do -- an unknown
    // bit matching only the same unknown, a real its own pattern -- which is
    // what decides whether a write changes a variable, too (LRM 4.3).
    const mir::ExprId changed_value =
        body_block_builder.ReadLocal(changed_to, value_type);
    const mir::ExprId scheduled_value = body_block_builder.AsValue(
        unit.types,
        FieldOfSelf(unit, body_frame, body_block_builder, scheduled));
    const mir::ExprId differs = BuildConditionNot(
        unit, body_block_builder,
        BuildValueOperation(
            unit, body_block_builder, support::ChangeTestItem::kBitIdentical,
            changed_value, {scheduled_value}, unit.builtins.machine_bool));
    mir::Block rescheduled;
    mir::Builder rescheduled_builder = entry.Into(rescheduled);
    const WalkFrame rescheduled_frame = body_frame.WithBlock(&rescheduled);
    const mir::ExprId rescheduled_target =
        FieldOfSelf(unit, rescheduled_frame, rescheduled_builder, scheduled);
    const mir::ExprId rescheduled_value =
        rescheduled_builder.ReadLocal(changed_to, value_type);
    AppendAssign(
        unit, rescheduled_builder, rescheduled_target, rescheduled_value);
    if (auto armed = AppendArm(
            lowerer, rescheduled_frame, *delay, timer,
            rescheduled_builder.ReadLocal(changed_to, value_type));
        !armed) {
      return std::unexpected(std::move(armed.error()));
    }
    body_block_builder.AppendStmt(
        mir::IfStmt{
            .condition = differs,
            .then_scope = body_block_builder.AddScope(std::move(rescheduled)),
            .else_scope = std::nullopt});
  }

  // A drive carrying the whole of an object first asks, at its turn, whether
  // its net now shows that object, which leaves it nothing to do.
  if (carrying) {
    mir::Builder entry = entry_frame.Builder();
    auto named = destination(entry_frame);
    if (!named) return std::unexpected(std::move(named.error()));
    mir::Block leave;
    mir::Builder leave_builder = entry.Into(leave);
    leave_builder.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
    const mir::ExprId shows = entry.Add(
        mir::MakeShowSourceCallExpr(
            OwnerPlace(std::get<AccessPath>(named->form)),
            unit.builtins.machine_bool));
    entry.AppendStmt(
        mir::IfStmt{
            .condition = shows,
            .then_scope = entry.AddScope(std::move(leave)),
            .else_scope = std::nullopt});
  }

  mir::Builder entry_builder = entry_frame.Builder();
  const mir::BlockId body_scope_id =
      entry_builder.AddScope(std::move(body_block));
  entry_builder.AppendStmt(
      mir::ForStmt{
          .init = {},
          .condition = std::nullopt,
          .step = {},
          .scope = body_scope_id});
  entry_builder.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  code.params = {self_id};
  code.result_type = unit.builtins.coroutine_void;
  return code;
}

}  // namespace lyra::lowering::hir_to_mir
