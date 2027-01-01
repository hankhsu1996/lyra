#include "lyra/lowering/hir_to_mir/continuous_assign.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/continuous_assign.hpp"
#include "lyra/hir/delay3.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/access_summary.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/demanded_reads.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/net_declaration.hpp"
#include "lyra/lowering/hir_to_mir/only_accesses_storage.hpp"
#include "lyra/lowering/hir_to_mir/process_code.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/synthesized_body.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/mir/whole_select.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/process_hints.hpp"
#include "lyra/support/scope_execution.hpp"
#include "lyra/support/strength_level.hpp"
#include "lyra/support/waits_on_every_input.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A field of the enclosing class a drive keeps: the driver a net target is
// written through, and for a drive carrying a delay the value last scheduled
// and the timer it propagates through.
struct ClassField {
  mir::FieldId field;
  mir::TypeId type;
};

// How one place of a drive's target is written. A variable's is stored where
// it lies. A place that is part of a net resolving its positions is written
// through a driver of the positions it names, which the net resolves with its
// other drivers (LRM 6.6.7), given the whole of that part each time as a value
// of the type it stands for: the part itself where it is integral, and its
// positions otherwise; a three-state driver is given with it whether it drives
// them (LRM 28.6). A driver of a whole net is written with a value of the
// net's type, and the one driver of a net no net type resolves may be written
// in part, where the place lies within that value.
struct PlaceStore {};
struct PositionsDrive {
  ClassField driver;
};
struct WholeDrive {
  ClassField driver;
};
using PlaceWrite = std::variant<PlaceStore, PositionsDrive, WholeDrive>;

// Whether the place `write` writes takes a drive's value and enable, as a
// driver of a net's positions does; every other place takes the value the
// drive's output holds (LRM 28.6).
auto TakesPositions(const PlaceWrite& write) -> bool {
  return std::visit(
      Overloaded{
          [](const PlaceStore&) { return false; },
          [](const PositionsDrive&) { return true; },
          [](const WholeDrive&) { return false; }},
      write);
}

// What a drive gives where a body stands: its value, and for a three-state
// driver whether it drives it.
struct ValueAndEnable {
  mir::ExprId value;
  std::optional<mir::ExprId> enable;
};

// `given` as nodes each of which may stand at several places. A three-state
// driver's value and enable are both read by its driver and by its output
// (LRM 28.6), so each is evaluated once; a value given alone is read once.
auto HeldOnce(const WalkFrame& frame, const ValueAndEnable& given)
    -> ValueAndEnable {
  if (!given.enable.has_value()) return given;
  return ValueAndEnable{
      .value = EvaluatedOnce(frame, given.value),
      .enable = EvaluatedOnce(frame, *given.enable)};
}

// Whether the one-bit `value` is `bit`, as a machine boolean: its bits
// identical to that constant's, as a case equality compares (LRM 11.4.5).
auto IsBit(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value,
    value::FourStateBit bit) -> mir::ExprId {
  return BuildBitIdentity(
      unit, block, value,
      BuildFilledValue(unit, block, block.Get(value).type, bit));
}

// What an output gives once it drives `bit` at high impedance, which is
// driving nothing (LRM 10.3.4, 28.3.2), `other` being the other of 0 and 1.
// One giving only a value gives a z in place of `bit`. A three-state driver
// given `bit` drives nothing, and given an x drives `other` or nothing, an L
// or an H (LRM 28.12.2), so its enable becomes x where its value becomes
// `other`.
auto DrivenAtHighImpedance(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const ValueAndEnable& given, value::FourStateBit bit,
    value::FourStateBit other) -> ValueAndEnable {
  mir::Builder block = frame.Builder();
  const mir::TypeId type = block.Get(given.value).type;
  const mir::ExprId value = EvaluatedOnce(frame, given.value);
  if (!given.enable.has_value()) {
    const std::array arms{mir::SelectedValue{
        .selected = IsBit(unit, block, value, bit),
        .value = BuildFilledValue(
            unit, block, type, value::FourStateBit::kHighImpedance)}};
    return ValueAndEnable{
        .value =
            EvaluatedOnce(frame, BuildSelectionChain(block, arms, value, type)),
        .enable = std::nullopt};
  }
  const mir::ExprId enable = *given.enable;
  const std::array enable_arms{
      mir::SelectedValue{
          .selected = IsBit(unit, block, enable, value::FourStateBit::kZero),
          .value = enable},
      mir::SelectedValue{
          .selected = IsBit(unit, block, value, bit),
          .value =
              BuildFilledValue(unit, block, type, value::FourStateBit::kZero)},
      mir::SelectedValue{
          .selected = IsBit(unit, block, value, value::FourStateBit::kUnknown),
          .value = BuildFilledValue(
              unit, block, type, value::FourStateBit::kUnknown)}};
  const std::array value_arms{mir::SelectedValue{
      .selected = IsBit(unit, block, value, value::FourStateBit::kUnknown),
      .value = BuildFilledValue(unit, block, type, other)}};
  return ValueAndEnable{
      .value = EvaluatedOnce(
          frame, BuildSelectionChain(block, value_arms, value, type)),
      .enable = EvaluatedOnce(
          frame, BuildSelectionChain(block, enable_arms, enable, type))};
}

// What an output driven at `strength` gives: where it drives a 0 or a 1 at
// high impedance, what `DrivenAtHighImpedance` makes of that, and otherwise
// what it was given.
auto DrivenAtStrength(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    ValueAndEnable given, support::DriveStrength strength) -> ValueAndEnable {
  if (strength.strength0 == support::StrengthLevel::kHighImpedance) {
    given = DrivenAtHighImpedance(
        unit, frame, given, value::FourStateBit::kZero,
        value::FourStateBit::kOne);
  }
  if (strength.strength1 == support::StrengthLevel::kHighImpedance) {
    given = DrivenAtHighImpedance(
        unit, frame, given, value::FourStateBit::kOne,
        value::FourStateBit::kZero);
  }
  return given;
}

// The value a drive's output takes, which is what a target keeping no strength
// holds and what picks among its delays (LRM 28.16): what it gives, and for a
// three-state driver that where it is enabled and z where it is not. Where its
// enable is unknown the output is the value or z, an L or an H at whatever
// strengths it drives (LRM 28.6, 28.12.2), which as a value with no strength
// is an x.
auto OutputValue(
    const mir::CompilationUnit& unit, mir::Builder block,
    const ValueAndEnable& given) -> mir::ExprId {
  if (!given.enable.has_value()) return given.value;
  const mir::TypeId type = block.Get(given.value).type;
  const std::array arms{
      mir::SelectedValue{
          .selected =
              IsBit(unit, block, *given.enable, value::FourStateBit::kOne),
          .value = given.value},
      mir::SelectedValue{
          .selected =
              IsBit(unit, block, *given.enable, value::FourStateBit::kZero),
          .value = BuildFilledValue(
              unit, block, type, value::FourStateBit::kHighImpedance)}};
  return BuildSelectionChain(
      block, arms,
      BuildFilledValue(unit, block, type, value::FourStateBit::kUnknown), type);
}

// Of the pairs a drive may give at its strengths that drive its output alike,
// the one a delayed drive keeps, so that two evaluations differ only where
// what they drive does (LRM 10.3.3). A drive giving only a value gives one
// pair for each output. A three-state driver disabled drives nothing with its
// value, so that is kept as 0; and where its value is x it drives an x from
// its 0 strength to its 1 strength whether its enable is 1 or unknown (LRM
// 28.12.2), so its enable is kept as 1.
auto CanonicalForm(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const ValueAndEnable& given) -> ValueAndEnable {
  if (!given.enable.has_value()) return given;
  mir::Builder block = frame.Builder();
  const mir::TypeId type = block.Get(given.value).type;
  const mir::ExprId zero =
      BuildFilledValue(unit, block, type, value::FourStateBit::kZero);
  const mir::ExprId disabled = EvaluatedOnce(
      frame, IsBit(unit, block, *given.enable, value::FourStateBit::kZero));
  const std::array value_arms{
      mir::SelectedValue{.selected = disabled, .value = zero}};
  const std::array enable_arms{
      mir::SelectedValue{.selected = disabled, .value = zero},
      mir::SelectedValue{
          .selected =
              IsBit(unit, block, given.value, value::FourStateBit::kUnknown),
          .value =
              BuildFilledValue(unit, block, type, value::FourStateBit::kOne)}};
  return ValueAndEnable{
      .value = BuildSelectionChain(block, value_arms, given.value, type),
      .enable = BuildSelectionChain(block, enable_arms, *given.enable, type)};
}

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

// `target = value`, appended to `block`: the object a field holds replaced,
// where a store to a driver's field would set what the driver gives.
void AppendAssign(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId target,
    mir::ExprId value) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr =
              block.Add(mir::MakeAssignExpr(unit.builtins, target, value))});
}

// `place = value`, appended to `block`.
void AppendStore(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& place, mir::ExprId value) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(BuildStoreExpr(unit, block, place, value))});
}

// Tells the variable `place` lies in that a continuous assignment drives it
// (LRM 10.3), appended to `block`. Which storage a write lands in is known
// only where it lands, so the variable is named by a reference to the whole
// of it; storage no variable holds takes the statement and has nothing to be
// told.
void AppendDrivesContinuously(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& place) {
  const mir::ExprId whole = PathReference(
      unit, block, AccessPath{.owner = place.owner, .descent = {}});
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kDrivesContinuously},
                  {whole}, unit.builtins.void_type))});
}

// Whether `source` names an object a drive can give unchanged -- a variable,
// however it is held or named, or a net -- or bits of one, fixed as its scope
// is built and as many as it has. Naming any other source may run code, and
// what it gives is evaluated.
auto NamesCarriableObject(
    const UnitLowerer& owner, const hir::StructuralScope& scope,
    hir::ExprId source) -> bool {
  const hir::Place place = hir::PlaceOf(scope.code.exprs, source);
  const bool fixed = std::ranges::all_of(
      place.projections, [](const hir::Projection& projection) {
        return std::visit(
            Overloaded{
                [](const hir::SubsliceProjection& range) {
                  return std::holds_alternative<hir::RangeConstantBounds>(
                      range.bounds);
                },
                [](const hir::FieldProjection&) { return true; },
                [](const hir::IndexProjection&) { return false; },
                [](const hir::PropertyProjection&) { return false; },
                [](const hir::InterfaceComponentProjection&) { return false; }},
            projection.kind);
      });
  const hir::Expr& base = scope.code.exprs.Get(place.base);
  const bool as_many =
      place.projections.empty() ||
      mir::BitsSpanTheWhole(
          owner.Unit(), owner.TranslateType(scope.code.exprs.Get(source).type),
          owner.TranslateType(base.type));
  const auto named = WholeRoutedTarget(owner, scope, base);
  if (!named.has_value() || !fixed || !as_many) return false;
  return std::visit(
      Overloaded{
          [](const hir::VariableStorage&) { return true; },
          [](const hir::ConstantStorage&) { return true; },
          [](const hir::DrivenVariableStorage&) { return true; },
          [](const hir::NetStorage&) { return true; },
          [](const hir::ReferenceStorage&) { return true; },
          [](const hir::OwnedInstanceStorage&) { return false; },
          [](const hir::InterfacePortStorage&) { return false; }},
      hir::CellOf(scope.routes.values.Get(named->id).leaf).storage);
}

// Whether `target` names the whole of a net declared with no packed
// dimension, the one target a continuous assignment drives as a gate drives
// its output (LRM 10.3.3, 10.3.4, 28.16). A bit of a vector net is a scalar's
// worth of bits and still a part of a vector net.
auto IsScalarNet(
    const UnitLowerer& owner, const hir::StructuralScope& scope,
    const hir::Expr& target) -> bool {
  const auto named = WholeRoutedTarget(owner, scope, target);
  return named.has_value() &&
         std::holds_alternative<hir::NetStorage>(
             hir::CellOf(scope.routes.values.Get(named->id).leaf).storage) &&
         owner.Hir().types.Get(target.type).Is<hir::ScalarBitType>();
}

// Whether code run as `execution` says runs in the active region set, which is
// where every drive the run carries is updated (LRM 4.9.1): a program's runs
// in the reactive one (LRM 24.3.1).
auto RunsInActiveRegionSet(support::ScopeExecution execution) -> bool {
  switch (execution) {
    case support::ScopeExecution::kDesign:
      return true;
    case support::ScopeExecution::kProgram:
      return false;
  }
  throw InternalError("RunsInActiveRegionSet: an execution of no kind");
}

// Whether `drive` gives what its source holds as it holds it. An output driven
// at high impedance gives a z in place of the value it does not drive (LRM
// 28.3.2, 10.3.4); a drive carrying a delay gives what its source held a while
// ago, and so does one a program instance evaluates, which updates its target
// in the reactive region set while what it reads may be written in the active
// one (LRM 24.3.2); and a value no expression wrote is no object's.
auto GivesItsSourceAsItIs(const ContinuousDrive& drive) -> bool {
  const bool output_at_high_impedance =
      drive.transition == TransitionOf::kOutput &&
      (drive.strength.strength0 == support::StrengthLevel::kHighImpedance ||
       drive.strength.strength1 == support::StrengthLevel::kHighImpedance);
  return std::holds_alternative<hir::ExprId>(drive.source) &&
         !drive.delay.has_value() &&
         RunsInActiveRegionSet(drive.evaluated_in) && !output_at_high_impedance;
}

// Attaches `drive` in `resolve_frame`'s body as the one statement it is, where
// it gives the whole of `named` the whole of an object of `named`'s type as
// that object holds it, and `named` is a net or a driven variable, which holds
// a value the object's can be kept with, and answers whether it did. A `ref`
// port's name holds none, so an assignment to it is evaluated and written to
// the variable it stands for (LRM 23.3.3.2). The run then carries the drive
// (LRM 23.3.3 has a port connection be a continuous assignment), and only the
// built design says which of the names so joined may be kept in one place (LRM
// 4.8 leaves open when the target of an assignment sees the update). A net
// resolving positions is told the strengths the drive gives a 0 and a 1 at (LRM
// 28.11); one no net type resolves has none (LRM 6.6.7, 28.12), and neither has
// a variable.
auto TryAttachCarriedDrive(
    const StructuralScopeLowerer& lowerer, const WalkFrame& resolve_frame,
    const ContinuousDrive& drive, const Lvalue& named) -> diag::Result<bool> {
  const auto* target = std::get_if<AccessPath>(&named.form);
  if (target == nullptr) return false;
  const auto* root = std::get_if<mir::ExprId>(&target->owner);
  if (root == nullptr || !GivesItsSourceAsItIs(drive)) return false;
  const auto source_id = std::get<hir::ExprId>(drive.source);
  const hir::Expr& source = lowerer.HirScope().code.exprs.Get(source_id);
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = resolve_frame.Builder();
  const mir::Type& destination = unit.types.Get(block.Get(*root).type);
  if (!destination.Defines(support::BuiltinFn::kDriveFrom) ||
      !NamesTheWhole(unit, block.Body(), *target) ||
      source.type != named.source_type ||
      !NamesCarriableObject(lowerer.Owner(), lowerer.HirScope(), source_id)) {
    return false;
  }
  const std::optional<support::NetDriving> driving = destination.Driving();
  auto object = lowerer.Expressions().LowerAccessPath(source, resolve_frame);
  if (!object) return std::unexpected(std::move(object.error()));
  // A select is unsigned whatever it is taken on (LRM 11.8.1), so two of one
  // type may name objects of two.
  if (!NamesTheWhole(unit, block.Body(), *object) ||
      OwnerValueType(unit, block.Body(), object->owner) !=
          OwnerValueType(unit, block.Body(), target->owner)) {
    return false;
  }
  const mir::ExprId place = OwnerPlace(*object);
  const mir::TypeId pointer_type = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = block.Get(place).type,
          .ownership = mir::PointerOwnership::kBorrowed}});
  std::vector<mir::ExprId> arguments{
      block.Add(mir::MakeAddressOfExpr(place, pointer_type))};
  if (driving.has_value()) {
    std::visit(
        Overloaded{
            [&](const support::ResolvedNetDriving&) {
              arguments.push_back(
                  BuildStrengthOperand(unit, block, drive.strength.strength0));
              arguments.push_back(
                  BuildStrengthOperand(unit, block, drive.strength.strength1));
            },
            [](const support::UnresolvedNetDriving&) {}},
        *driving);
  }
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeDriveFromCallExpr(
                  *root, std::move(arguments), unit.builtins.void_type))});
  return true;
}

// The steps of the scope's precision one written delay amount is, read where
// `frame` stands as a delay control reads it (LRM 9.4.1, 3.14.1).
auto DelayTicksOf(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    hir::ExprId amount) -> diag::Result<mir::ExprId> {
  mir::Builder block = frame.Builder();
  auto lowered = lowerer.Expressions().LowerExpr(
      lowerer.HirScope().code.exprs.Get(amount), frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return BuildDelayTicks(
      lowerer.Owner().Unit(), block, block.Add(*std::move(lowered)),
      lowerer.Resolution());
}

// `DelayTicksOf` held once, as one of several delays a change picks among.
auto HeldDelayTicksOf(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    hir::ExprId amount) -> diag::Result<mir::ExprId> {
  auto lowered = DelayTicksOf(lowerer, frame, amount);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return EvaluatedOnce(frame, *lowered);
}

// The entry that picks, of several delays, the one a transition of
// `transition` to a value takes: a gate's rule, which a scalar net's is (LRM
// 28.16), or a vector net's (LRM 10.3.3).
auto PropagationDelayEntry(TransitionOf transition) -> support::BuiltinFn {
  switch (transition) {
    case TransitionOf::kOutput:
      return support::BuiltinFn::kScalarPropagationDelay;
    case TransitionOf::kGivenValue:
      return support::BuiltinFn::kVectorPropagationDelay;
  }
  throw InternalError("PropagationDelayEntry: unknown transition");
}

// Of `rise`, `fall` and `turn_off`, the delay a transition of `transition` to
// `changed_to` takes.
auto DelayPicked(
    const mir::CompilationUnit& unit, mir::Builder block,
    TransitionOf transition, mir::ExprId changed_to, mir::ExprId rise,
    mir::ExprId fall, mir::ExprId turn_off) -> mir::ExprId {
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = PropagationDelayEntry(transition)},
          {changed_to, rise, fall, turn_off}, unit.builtins.machine_word));
}

// The delay a change of the drive to `changed_to` takes, of the delays it is
// written with, where `frame` stands (LRM 10.3.3, 28.16). One delay is every
// change's; of several, the value changed to picks, and given two the
// turn-off delay is the lesser of them.
auto PropagationDelayOf(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::Delay3& delay, TransitionOf transition, mir::ExprId changed_to)
    -> diag::Result<mir::ExprId> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const hir::SingleDelay& d) -> diag::Result<mir::ExprId> {
            return DelayTicksOf(lowerer, frame, d.amount);
          },
          [&](const hir::RiseFallDelay& d) -> diag::Result<mir::ExprId> {
            auto rise = HeldDelayTicksOf(lowerer, frame, d.rise);
            if (!rise) return std::unexpected(std::move(rise.error()));
            auto fall = HeldDelayTicksOf(lowerer, frame, d.fall);
            if (!fall) return std::unexpected(std::move(fall.error()));
            const std::array rise_if_lesser{mir::SelectedValue{
                .selected = block.Add(
                    mir::MakeBinary(
                        unit, block.Body(), mir::BinaryOp::kLessThan, *rise,
                        *fall, unit.builtins.machine_bool)),
                .value = *rise}};
            return DelayPicked(
                unit, block, transition, changed_to, *rise, *fall,
                BuildSelectionChain(
                    block, rise_if_lesser, *fall, unit.builtins.machine_word));
          },
          [&](const hir::RiseFallTurnOffDelay& d) -> diag::Result<mir::ExprId> {
            auto rise = HeldDelayTicksOf(lowerer, frame, d.rise);
            if (!rise) return std::unexpected(std::move(rise.error()));
            auto fall = HeldDelayTicksOf(lowerer, frame, d.fall);
            if (!fall) return std::unexpected(std::move(fall.error()));
            auto turn_off = HeldDelayTicksOf(lowerer, frame, d.turn_off);
            if (!turn_off) return std::unexpected(std::move(turn_off.error()));
            return DelayPicked(
                unit, block, transition, changed_to, *rise, *fall, *turn_off);
          }},
      delay);
}

// Arms `timer` with the delay a change to `changed_to` takes, where `frame`
// stands: the event pending is replaced by this one.
auto AppendArm(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::Delay3& delay, TransitionOf transition, const ClassField& timer,
    mir::ExprId changed_to) -> diag::Result<void> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  auto ticks =
      PropagationDelayOf(lowerer, frame, delay, transition, changed_to);
  if (!ticks) return std::unexpected(std::move(ticks.error()));
  const mir::ExprId precision_power = mir::BuildMachineIntLiteral(
      unit, block,
      std::int64_t{lowerer.HirScope().time_resolution.precision_power});
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeRuntimeCall(
                  unit, block,
                  mir::Direct{
                      .target = support::BuiltinFn::kTimerArm,
                      .receiver = FieldOfSelf(unit, frame, block, timer)},
                  {*ticks, precision_power}, unit.builtins.void_type))});
  return {};
}

// A field holding a driver, set in `resolve_frame`'s body to what `attach`
// returns.
auto KeepDriver(
    const mir::CompilationUnit& unit, const WalkFrame& resolve_frame,
    mir::TypeId type, mir::ExprId attach) -> ClassField {
  const ClassField driver = AddField(*resolve_frame.current_class.cls, type);
  mir::Builder block = resolve_frame.Builder();
  AppendAssign(
      unit, block, FieldOfSelf(unit, resolve_frame, block, driver), attach);
  return driver;
}

// `~value`.
auto BitwiseNot(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value)
    -> mir::ExprId {
  return block.Add(
      mir::MakeUnary(
          unit, block.Body(), mir::UnaryOp::kBitwiseNot, value,
          block.Get(value).type));
}

// A value no expression of the scope wrote, built where `frame` stands.
auto BuiltValue(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const BuiltDriveValue& build) -> diag::Result<mir::ExprId> {
  auto value = build(frame);
  if (!value) return std::unexpected(std::move(value.error()));
  return frame.Builder().AsValue(unit.types, *value);
}

// One place of a drive's target and what it takes of what the drive gives.
struct PlaceShare {
  AccessPath place;
  ValueAndEnable taken;
};

// `given` cut into the share each place of `named` takes of it, in the order
// of its places, of which there are `places`, as there were when its drivers
// attached.
auto CutAcross(
    ExprLowerer& lowerer, const WalkFrame& frame, const Lvalue& named,
    const ValueAndEnable& given, std::size_t places)
    -> diag::Result<std::vector<PlaceShare>> {
  auto values = Shares(lowerer, frame, named, given.value);
  if (!values) return std::unexpected(std::move(values.error()));
  if (values->size() != places) {
    throw InternalError(
        "CutAcross: the target names a different number of places in a body "
        "than at Resolve");
  }
  std::optional<std::vector<Share>> enables;
  if (given.enable.has_value()) {
    auto cut = Shares(lowerer, frame, named, *given.enable);
    if (!cut) return std::unexpected(std::move(cut.error()));
    enables = *std::move(cut);
  }
  std::vector<PlaceShare> shares;
  for (std::size_t i = 0; i < values->size(); ++i) {
    shares.push_back(
        PlaceShare{
            .place = (*values)[i].place,
            .taken = ValueAndEnable{
                .value = (*values)[i].value,
                .enable = enables.transform([i](const std::vector<Share>& cut) {
                  return cut[i].value;
                })}});
  }
  return shares;
}

// The fields a drive carrying a delay keeps (LRM 10.3.3): the value last
// scheduled, with whether a three-state driver drives it, and the timer its
// propagation is pending on.
struct ScheduledFields {
  ClassField value;
  std::optional<ClassField> enable;
  ClassField timer;
};

// A local holding a value, and the value's type.
struct HeldLocal {
  mir::LocalId local;
  mir::TypeId type;
};

// `value` held in a local of the body `frame` stands in.
auto HeldInLocal(const WalkFrame& frame, mir::ExprId value) -> HeldLocal {
  return HeldLocal{
      .local = DeclareLocal(frame, value),
      .type = frame.Builder().Get(value).type};
}

// A value a drive gives, with its enable, each held in a local.
struct HeldLocals {
  HeldLocal value;
  std::optional<HeldLocal> enable;
};

auto ReadLocals(mir::Builder block, const HeldLocals& held) -> ValueAndEnable {
  return ValueAndEnable{
      .value = block.ReadLocal(held.value.local, held.value.type),
      .enable = held.enable.transform([&](const HeldLocal& enable) {
        return block.ReadLocal(enable.local, enable.type);
      })};
}

// One continuous drive the run does not carry, as it is lowered. Its Resolve
// step is written as it is made: how each place of `named`, its target, is
// written, with a driver for each place that is part of a net. Its Initialize
// step and its body are written after, each in a frame of its own.
class ContinuousDriveLowerer {
 public:
  static auto Attach(
      const StructuralScopeLowerer& lowerer, const WalkFrame& resolve_frame,
      const ContinuousDrive& drive, const Lvalue& named)
      -> ContinuousDriveLowerer;

  // Tells the variable each place that is no net lies in that this drive
  // drives it, in `init_frame`'s body. A variable shows, once nothing
  // overrides it, what its continuous driver last produced (LRM 10.6.2), and
  // it is told while the scope initializes, by when every reference a place
  // may be reached through is bound. A net keeps each driver's contribution by
  // itself.
  [[nodiscard]] auto TellVariablesDriven(const WalkFrame& init_frame) const
      -> diag::Result<void>;

  // The drive's body, a coroutine on the enclosing object, waiting for what
  // the record `accesses` states it reads.
  [[nodiscard]] auto BuildBody(
      const WalkFrame& ctor_frame, mir::ConstantId accesses) const
      -> diag::Result<mir::CallableCode>;

  // Whether each pass of the drive reads the variables it waits for, writes
  // what that gives as it runs, and does nothing else, so a pass run again
  // with none of them changed writes what is there. A function of the source
  // reads what its own text says, and one waited for by comparing its value is
  // not told apart from the storage around it.
  [[nodiscard]] auto OnlyReadsWhatItWaitsFor() const -> bool;

  // The record of what the drive accesses: what it reads, which it waits for,
  // and, where the run is told ahead what it accesses, the places it writes as
  // each pass of it runs; `only_reads_what_it_waits_for` is the answer above.
  [[nodiscard]] auto RecordAccesses(
      const WalkFrame& ctor_frame, bool only_reads_what_it_waits_for) const
      -> diag::Result<mir::ConstantId>;

  // Whether the run is told ahead what the drive accesses: where the unit
  // states what its processes write, and never of a delayed drive, which writes
  // from a timer and not as it runs.
  [[nodiscard]] auto TellsItsAccesses() const -> bool;

  // The function saying which of what the drive waits for what it gives rests
  // on, or why there is none.
  [[nodiscard]] auto BuildDemanded(const WalkFrame& ctor_frame) const
      -> diag::Result<DemandedCode>;

 private:
  ContinuousDriveLowerer(
      const StructuralScopeLowerer& lowerer, const ContinuousDrive& drive)
      : lowerer_(&lowerer), drive_(&drive) {
  }

  [[nodiscard]] auto Unit() const -> mir::CompilationUnit& {
    return lowerer_->Owner().Unit();
  }

  // Whether the drive is a three-state driver's (LRM 28.6).
  [[nodiscard]] auto ThreeState() const -> bool {
    const auto* built = std::get_if<BuiltDrive>(&drive_->source);
    return built != nullptr && built->enable.has_value();
  }

  // How `place` is written, with the driver it is written through attached in
  // `resolve_frame`'s body where it is part of a net. The place's root decides
  // it, since a part of a net is still a net.
  [[nodiscard]] auto AttachPlace(
      const WalkFrame& resolve_frame, const AccessPath& place) const
      -> PlaceWrite;

  // A driver of the positions `place` names. They are fixed where the design
  // is built, since a target selects only by constant expressions (LRM
  // A.8.5), so they are stated once, as the driver attaches; so is whether it
  // is a three-state one.
  [[nodiscard]] auto AttachPositionsDriver(
      const WalkFrame& resolve_frame, const AccessPath& place,
      const support::ResolvedNetDriving& driving) const -> PlaceWrite;

  // A driver of the whole of the net `root` holds, which resolves positions:
  // it gives a value of the net's own type, so nothing is stated of which
  // positions it drives.
  [[nodiscard]] auto AttachWholeDriver(
      const WalkFrame& resolve_frame, mir::ExprId root, const mir::Type& holder,
      const support::ResolvedNetDriving& driving) const -> PlaceWrite;

  // The one driver of the net `root` holds, which no net type resolves: it
  // drives the whole of the net, and may write part of it; such a net has no
  // strength levels (LRM 6.6.7, 28.12).
  [[nodiscard]] auto AttachOneDriver(
      const WalkFrame& resolve_frame, mir::ExprId root, const mir::Type& holder,
      const support::UnresolvedNetDriving& driving) const -> PlaceWrite;

  // What the drive gives, read where `frame` stands: for an output, what it
  // drives at its strengths, and otherwise the value it is given. That is what
  // its delays pick from too.
  [[nodiscard]] auto Evaluate(const WalkFrame& frame) const
      -> diag::Result<ValueAndEnable>;

  // `given` as it reaches `named`. An expression of the scope is of its
  // target's type already; a built value is converted as an assignment
  // converts it (LRM 23.3.3), and a three-state driver drives every bit the
  // conversion adds, which holds the 0 that fills it.
  [[nodiscard]] auto AtTarget(
      mir::Builder block, const Lvalue& named,
      const ValueAndEnable& given) const -> ValueAndEnable;

  // The share of `given` each place of `named` takes, in the order of its
  // places: a driver of a net's positions the value and whether it drives
  // it, and any other place the value its output takes (LRM 28.6).
  [[nodiscard]] auto SharesOf(
      const WalkFrame& frame, const Lvalue& named,
      const ValueAndEnable& given) const
      -> diag::Result<std::vector<PlaceShare>>;

  // Writes `given` to the target where `frame` stands: each place its share,
  // a net's onto its driver's contribution.
  [[nodiscard]] auto Store(const WalkFrame& frame, const ValueAndEnable& given)
      const -> diag::Result<void>;

  // `share` written as `write` writes its place, where `frame` stands.
  void AppendWrite(
      const WalkFrame& frame, const PlaceWrite& write,
      const PlaceShare& share) const;

  // The body, appended to `entry_frame`'s block: what it does once as it
  // starts -- binds its timer and schedules its first value, where it carries
  // a delay, and makes its wait on the reads `accesses` states -- and then, for
  // ever, its step.
  [[nodiscard]] auto AppendBody(
      const WalkFrame& entry_frame, mir::ConstantId accesses) const
      -> diag::Result<void>;

  // `<store>; stop at wait;`, appended to `body_frame`'s block.
  [[nodiscard]] auto AppendUndelayed(
      const WalkFrame& body_frame, HeldWait wait) const -> diag::Result<void>;

  // The fields of the drive carrying `delay`, with its timer bound in
  // `entry_frame`'s block and the evaluation at time zero scheduled.
  [[nodiscard]] auto AppendFirstScheduled(
      const WalkFrame& entry_frame, const hir::Delay3& delay) const
      -> diag::Result<ScheduledFields>;

  // `stop at wait;` then each new value scheduled, appended to
  // `body_frame`'s block.
  [[nodiscard]] auto AppendRescheduled(
      const WalkFrame& body_frame, HeldWait wait, const hir::Delay3& delay,
      const ScheduledFields& scheduled) const -> diag::Result<void>;

  // What was last scheduled, read where `frame` stands.
  [[nodiscard]] auto ReadScheduled(
      const WalkFrame& frame, const ScheduledFields& scheduled) const
      -> ValueAndEnable;

  // `given` scheduled, where `frame` stands.
  void Schedule(
      const WalkFrame& frame, const ScheduledFields& scheduled,
      const ValueAndEnable& given) const;

  const StructuralScopeLowerer* lowerer_;
  const ContinuousDrive* drive_;
  // How each place of the target is written, in the order of its places.
  std::vector<PlaceWrite> writes_;
};

auto ContinuousDriveLowerer::Attach(
    const StructuralScopeLowerer& lowerer, const WalkFrame& resolve_frame,
    const ContinuousDrive& drive, const Lvalue& named)
    -> ContinuousDriveLowerer {
  ContinuousDriveLowerer lowering(lowerer, drive);
  for (const AccessPath& place :
       PlacesWritten(lowering.Unit(), resolve_frame.Builder(), named)) {
    lowering.writes_.push_back(lowering.AttachPlace(resolve_frame, place));
  }
  return lowering;
}

auto ContinuousDriveLowerer::AttachPlace(
    const WalkFrame& resolve_frame, const AccessPath& place) const
    -> PlaceWrite {
  // A property of an object is a variable's storage, never a net's, so only a
  // place can be a net.
  const auto* root = std::get_if<mir::ExprId>(&place.owner);
  if (root == nullptr) return PlaceStore{};
  const mir::Type& holder =
      Unit().types.Get(resolve_frame.Builder().Get(*root).type);
  const std::optional<support::NetDriving> driving = holder.Driving();
  if (!driving.has_value()) return PlaceStore{};
  return std::visit(
      Overloaded{
          [&](const support::ResolvedNetDriving& resolved) {
            // A three-state driver says of each position whether it drives it
            // (LRM 28.6), which a value of the net's type has no room for.
            return !ThreeState() &&
                           NamesTheWhole(
                               Unit(), resolve_frame.Builder().Body(), place)
                       ? AttachWholeDriver(
                             resolve_frame, *root, holder, resolved)
                       : AttachPositionsDriver(resolve_frame, place, resolved);
          },
          [&](const support::UnresolvedNetDriving& unresolved) {
            return AttachOneDriver(resolve_frame, *root, holder, unresolved);
          }},
      *driving);
}

auto ContinuousDriveLowerer::AttachPositionsDriver(
    const WalkFrame& resolve_frame, const AccessPath& place,
    const support::ResolvedNetDriving& driving) const -> PlaceWrite {
  mir::CompilationUnit& unit = Unit();
  mir::Builder block = resolve_frame.Builder();
  const AccessPath settled = Settled(unit, resolve_frame, place);
  const mir::ExprId strength0 =
      BuildStrengthOperand(unit, block, drive_->strength.strength0);
  const mir::ExprId strength1 =
      BuildStrengthOperand(unit, block, drive_->strength.strength1);
  const PositionsOfPart at = PositionsWithinNet(unit, resolve_frame, settled);
  const mir::TypeId part = PathValueType(unit, block.Body(), settled);
  const mir::TypeId given_type = unit.types.Get(part).IsIntegral()
                                     ? part
                                     : mir::PositionsTypeOf(unit, part);
  const bool three_state = ThreeState();
  const mir::TypeId driver_type = mir::LibraryTypeOf(
      unit.types,
      three_state ? driving.three_state_driver : driving.part_driver,
      given_type);
  return PositionsDrive{
      .driver = KeepDriver(
          unit, resolve_frame, driver_type,
          block.Add(
              mir::MakeNetAttachPositionsDriverCallExpr(
                  OwnerPlace(settled), strength0, strength1, at.first,
                  at.reached_first, at.reached_count, given_type,
                  three_state ? support::BuiltinFn::kAttachThreeStateDriver
                              : support::BuiltinFn::kAttachPartDriver,
                  driver_type)))};
}

auto ContinuousDriveLowerer::AttachWholeDriver(
    const WalkFrame& resolve_frame, mir::ExprId root, const mir::Type& holder,
    const support::ResolvedNetDriving& driving) const -> PlaceWrite {
  mir::CompilationUnit& unit = Unit();
  mir::Builder block = resolve_frame.Builder();
  const mir::TypeId driver_type =
      mir::LibraryTypeOf(unit.types, driving.whole_driver, holder.ValueType());
  const mir::ExprId strength0 =
      BuildStrengthOperand(unit, block, drive_->strength.strength0);
  const mir::ExprId strength1 =
      BuildStrengthOperand(unit, block, drive_->strength.strength1);
  return WholeDrive{
      .driver = KeepDriver(
          unit, resolve_frame, driver_type,
          block.Add(
              mir::MakeNetAttachWholeDriverCallExpr(
                  root, strength0, strength1, driver_type)))};
}

auto ContinuousDriveLowerer::AttachOneDriver(
    const WalkFrame& resolve_frame, mir::ExprId root, const mir::Type& holder,
    const support::UnresolvedNetDriving& driving) const -> PlaceWrite {
  mir::CompilationUnit& unit = Unit();
  const mir::TypeId driver_type =
      mir::LibraryTypeOf(unit.types, driving.driver, holder.ValueType());
  return WholeDrive{
      .driver = KeepDriver(
          unit, resolve_frame, driver_type,
          resolve_frame.Builder().Add(
              mir::MakeUnresolvedNetAttachDriverCallExpr(root, driver_type)))};
}

auto ContinuousDriveLowerer::TellVariablesDriven(
    const WalkFrame& init_frame) const -> diag::Result<void> {
  mir::Builder block = init_frame.Builder();
  auto named = drive_->destination(init_frame);
  if (!named) return std::unexpected(std::move(named.error()));
  const std::vector<AccessPath> places = PlacesWritten(Unit(), block, *named);
  if (places.size() != writes_.size()) {
    throw InternalError(
        "ContinuousDriveLowerer: the target names a different number of "
        "places at Initialize than at Resolve");
  }
  for (std::size_t i = 0; i < places.size(); ++i) {
    std::visit(
        Overloaded{
            [&](const PlaceStore&) {
              AppendDrivesContinuously(Unit(), block, places[i]);
            },
            [](const PositionsDrive&) {}, [](const WholeDrive&) {}},
        writes_[i]);
  }
  return {};
}

auto ContinuousDriveLowerer::Evaluate(const WalkFrame& frame) const
    -> diag::Result<ValueAndEnable> {
  const mir::CompilationUnit& unit = Unit();
  auto given = std::visit(
      Overloaded{
          [&](hir::ExprId expr) -> diag::Result<ValueAndEnable> {
            auto value = lowerer_->Expressions().LowerExpr(
                lowerer_->HirScope().code.exprs.Get(expr), frame);
            if (!value) return std::unexpected(std::move(value.error()));
            mir::Builder block = frame.Builder();
            return ValueAndEnable{
                .value =
                    block.AsValue(unit.types, block.Add(*std::move(value))),
                .enable = std::nullopt};
          },
          [&](const BuiltDrive& built) -> diag::Result<ValueAndEnable> {
            auto value = BuiltValue(unit, frame, built.value);
            if (!value) return std::unexpected(std::move(value.error()));
            std::optional<mir::ExprId> enable;
            if (built.enable.has_value()) {
              auto built_enable = BuiltValue(unit, frame, *built.enable);
              if (!built_enable) {
                return std::unexpected(std::move(built_enable.error()));
              }
              enable = *built_enable;
            }
            return HeldOnce(
                frame, ValueAndEnable{.value = *value, .enable = enable});
          }},
      drive_->source);
  if (!given) return std::unexpected(std::move(given.error()));
  switch (drive_->transition) {
    case TransitionOf::kOutput:
      return DrivenAtStrength(unit, frame, *given, drive_->strength);
    case TransitionOf::kGivenValue:
      return *std::move(given);
  }
  throw InternalError("ContinuousDriveLowerer::Evaluate: unknown transition");
}

auto ContinuousDriveLowerer::AtTarget(
    mir::Builder block, const Lvalue& named, const ValueAndEnable& given) const
    -> ValueAndEnable {
  const mir::CompilationUnit& unit = Unit();
  return std::visit(
      Overloaded{
          [&](hir::ExprId) { return given; },
          [&](const BuiltDrive&) {
            return ValueAndEnable{
                .value = ConvertToType(unit, block, given.value, named.type),
                .enable = given.enable.transform([&](mir::ExprId enable) {
                  return BitwiseNot(
                      unit, block,
                      ConvertToType(
                          unit, block, BitwiseNot(unit, block, enable),
                          named.type));
                })};
          }},
      drive_->source);
}

auto ContinuousDriveLowerer::SharesOf(
    const WalkFrame& frame, const Lvalue& named,
    const ValueAndEnable& given) const
    -> diag::Result<std::vector<PlaceShare>> {
  ExprLowerer expr_lowerer = lowerer_->Expressions();
  mir::Builder block = frame.Builder();
  // A value given alone is what its output takes too, so one cut serves every
  // place.
  if (!given.enable.has_value()) {
    return CutAcross(
        expr_lowerer, frame, named, AtTarget(block, named, given),
        writes_.size());
  }
  std::vector<PlaceShare> to_positions;
  if (std::ranges::any_of(writes_, TakesPositions)) {
    auto cut = CutAcross(
        expr_lowerer, frame, named, AtTarget(block, named, given),
        writes_.size());
    if (!cut) return std::unexpected(std::move(cut.error()));
    to_positions = *std::move(cut);
  }
  std::vector<PlaceShare> to_output;
  if (!std::ranges::all_of(writes_, TakesPositions)) {
    auto cut = CutAcross(
        expr_lowerer, frame, named,
        AtTarget(
            block, named,
            ValueAndEnable{
                .value = OutputValue(Unit(), block, given),
                .enable = std::nullopt}),
        writes_.size());
    if (!cut) return std::unexpected(std::move(cut.error()));
    to_output = *std::move(cut);
  }
  std::vector<PlaceShare> shares;
  for (std::size_t i = 0; i < writes_.size(); ++i) {
    shares.push_back(
        TakesPositions(writes_[i]) ? to_positions[i] : to_output[i]);
  }
  return shares;
}

auto ContinuousDriveLowerer::Store(
    const WalkFrame& frame, const ValueAndEnable& given) const
    -> diag::Result<void> {
  auto named = drive_->destination(frame);
  if (!named) return std::unexpected(std::move(named.error()));
  auto shares = SharesOf(frame, *named, given);
  if (!shares) return std::unexpected(std::move(shares.error()));
  for (std::size_t i = 0; i < writes_.size(); ++i) {
    AppendWrite(frame, writes_[i], (*shares)[i]);
  }
  return {};
}

void ContinuousDriveLowerer::AppendWrite(
    const WalkFrame& frame, const PlaceWrite& write,
    const PlaceShare& share) const {
  const mir::CompilationUnit& unit = Unit();
  mir::Builder block = frame.Builder();
  std::visit(
      Overloaded{
          [&](const PlaceStore&) {
            AppendStore(unit, block, share.place, share.taken.value);
          },
          [&](const PositionsDrive& to) {
            const mir::ExprId driver =
                FieldOfSelf(unit, frame, block, to.driver);
            const mir::TypeId stands_for =
                unit.types.Get(to.driver.type).ValueType();
            const mir::ExprId value =
                BuildToPositions(unit, block, share.taken.value, stands_for);
            if (!share.taken.enable.has_value()) {
              AppendStore(
                  unit, block, AccessPath{.owner = driver, .descent = {}},
                  value);
              return;
            }
            block.AppendStmt(
                mir::ExprStmt{
                    .expr = block.Add(
                        mir::MakeCallExpr(
                            mir::Direct{
                                .target = support::BuiltinFn::kSetWithEnable,
                                .receiver = driver},
                            {value,
                             BuildToPositions(
                                 unit, block, *share.taken.enable, stands_for)},
                            unit.builtins.void_type))});
          },
          [&](const WholeDrive& to) {
            const mir::ExprId driver =
                FieldOfSelf(unit, frame, block, to.driver);
            if (!NamesTheWhole(unit, block.Body(), share.place)) {
              AppendStore(
                  unit, block,
                  AccessPath{.owner = driver, .descent = share.place.descent},
                  share.taken.value);
              return;
            }
            // A select of the whole is unsigned whatever the net is (LRM
            // 11.8.1), and the driver takes a value of the net's type.
            AppendStore(
                unit, block, AccessPath{.owner = driver, .descent = {}},
                ConvertToType(
                    unit, block, share.taken.value,
                    unit.types.Get(to.driver.type).ValueType()));
          }},
      write);
}

auto ContinuousDriveLowerer::AppendUndelayed(
    const WalkFrame& body_frame, HeldWait wait) const -> diag::Result<void> {
  auto given = Evaluate(body_frame);
  if (!given) return std::unexpected(std::move(given.error()));
  if (auto stored = Store(body_frame, *given); !stored) return stored;
  mir::Builder block = body_frame.Builder();
  block.AppendStmt(BuildParkStmt(lowerer_->Owner(), block, wait));
  return {};
}

auto ContinuousDriveLowerer::ReadScheduled(
    const WalkFrame& frame, const ScheduledFields& scheduled) const
    -> ValueAndEnable {
  const mir::CompilationUnit& unit = Unit();
  mir::Builder block = frame.Builder();
  return HeldOnce(
      frame,
      ValueAndEnable{
          .value = block.AsValue(
              unit.types, FieldOfSelf(unit, frame, block, scheduled.value)),
          .enable = scheduled.enable.transform([&](const ClassField& enable) {
            return block.AsValue(
                unit.types, FieldOfSelf(unit, frame, block, enable));
          })});
}

void ContinuousDriveLowerer::Schedule(
    const WalkFrame& frame, const ScheduledFields& scheduled,
    const ValueAndEnable& given) const {
  const mir::CompilationUnit& unit = Unit();
  mir::Builder block = frame.Builder();
  AppendAssign(
      unit, block, FieldOfSelf(unit, frame, block, scheduled.value),
      given.value);
  if (scheduled.enable.has_value()) {
    AppendAssign(
        unit, block, FieldOfSelf(unit, frame, block, *scheduled.enable),
        *given.enable);
  }
}

// LRM 10.3.3: each value computed reaches the target the delay it takes
// later, unless a different one is computed first. The value last scheduled
// is kept, and a timer holds the one propagation pending, which arming it
// again replaces; a change to the value already on its way puts nothing off.
// The timer's firing writes the kept value, which is always the pending
// one's, so it is bound once rather than handed a value per change.
//
// A three-state driver's value and enable are kept together, as the one pair
// of those driving its output alike, so that a change of either that leaves
// what it drives as it was puts nothing off either.
auto ContinuousDriveLowerer::AppendFirstScheduled(
    const WalkFrame& entry_frame, const hir::Delay3& delay) const
    -> diag::Result<ScheduledFields> {
  mir::CompilationUnit& unit = Unit();
  mir::Builder entry = entry_frame.Builder();
  auto evaluated = Evaluate(entry_frame);
  if (!evaluated) return std::unexpected(std::move(evaluated.error()));
  const ValueAndEnable first = CanonicalForm(unit, entry_frame, *evaluated);
  mir::Class& mir_class = *entry_frame.current_class.cls;
  const ScheduledFields scheduled{
      .value = AddField(mir_class, entry.Get(first.value).type),
      .enable = first.enable.transform([&](mir::ExprId enable) {
        return AddField(mir_class, entry.Get(enable).type);
      }),
      .timer = AddField(
          mir_class,
          mir::LibraryTypeOf(unit.types, support::LibraryDecl::kTimer))};

  ClosureBuilder propagation(unit, entry_frame, support::ClosureKind::kFn);
  if (auto stored = Store(
          propagation.Frame(), ReadScheduled(propagation.Frame(), scheduled));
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
                      .receiver = FieldOfSelf(
                          unit, entry_frame, entry, scheduled.timer)},
                  {fire}, unit.builtins.void_type))});

  // LRM 4.9.1: the evaluation at time zero is scheduled whatever it is, as an
  // assignment with no delay stores it whatever it is. What it schedules that
  // the driver already gives lands as no change.
  Schedule(entry_frame, scheduled, first);
  if (auto armed = AppendArm(
          *lowerer_, entry_frame, delay, drive_->transition, scheduled.timer,
          OutputValue(unit, entry, ReadScheduled(entry_frame, scheduled)));
      !armed) {
    return std::unexpected(std::move(armed.error()));
  }
  return scheduled;
}

auto ContinuousDriveLowerer::AppendRescheduled(
    const WalkFrame& body_frame, HeldWait wait, const hir::Delay3& delay,
    const ScheduledFields& scheduled) const -> diag::Result<void> {
  mir::CompilationUnit& unit = Unit();
  mir::Builder body = body_frame.Builder();
  body.AppendStmt(BuildParkStmt(lowerer_->Owner(), body, wait));
  auto now = Evaluate(body_frame);
  if (!now) return std::unexpected(std::move(now.error()));
  const ValueAndEnable now_canonical = CanonicalForm(unit, body_frame, *now);
  // Each held in a local, which the test and the rescheduling both read.
  const HeldLocals held{
      .value = HeldInLocal(body_frame, now_canonical.value),
      .enable = now_canonical.enable.transform(
          [&](mir::ExprId enable) { return HeldInLocal(body_frame, enable); })};
  // A value differs from the one scheduled where its bits do -- an unknown
  // bit matching only the same unknown, a real its own pattern -- which is
  // what decides whether a write changes a variable, too (LRM 4.3).
  const ValueAndEnable now_read = ReadLocals(body, held);
  const ValueAndEnable scheduled_read = ReadScheduled(body_frame, scheduled);
  std::vector<mir::ExprId> unchanged{
      BuildBitIdentity(unit, body, now_read.value, scheduled_read.value)};
  if (now_read.enable.has_value()) {
    unchanged.push_back(
        BuildBitIdentity(unit, body, *now_read.enable, *scheduled_read.enable));
  }
  const mir::ExprId differs =
      BuildConditionNot(unit, body, AllHold(unit, body, unchanged));
  mir::Block rescheduled;
  mir::Builder rescheduled_builder = body.Into(rescheduled);
  const WalkFrame rescheduled_frame = body_frame.WithBlock(&rescheduled);
  Schedule(rescheduled_frame, scheduled, ReadLocals(rescheduled_builder, held));
  if (auto armed = AppendArm(
          *lowerer_, rescheduled_frame, delay, drive_->transition,
          scheduled.timer,
          OutputValue(
              unit, rescheduled_builder,
              ReadLocals(rescheduled_builder, held)));
      !armed) {
    return armed;
  }
  body.AppendIfThen(differs, std::move(rescheduled));
  return {};
}

auto ContinuousDriveLowerer::AppendBody(
    const WalkFrame& entry_frame, mir::ConstantId accesses) const
    -> diag::Result<void> {
  const std::optional<hir::Delay3>& delay = drive_->delay;
  std::optional<ScheduledFields> scheduled;
  if (delay.has_value()) {
    auto first = AppendFirstScheduled(entry_frame, *delay);
    if (!first) return std::unexpected(std::move(first.error()));
    scheduled = *std::move(first);
  }
  const HeldWait wait = HoldContinuousWait(entry_frame, Unit(), accesses);
  if (auto looped = AppendForever(
          entry_frame,
          [&](const WalkFrame& body_frame) {
            return scheduled.has_value()
                       ? AppendRescheduled(body_frame, wait, *delay, *scheduled)
                       : AppendUndelayed(body_frame, wait);
          });
      !looped) {
    return looped;
  }
  entry_frame.Builder().AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  return {};
}

auto ContinuousDriveLowerer::BuildBody(
    const WalkFrame& ctor_frame, mir::ConstantId accesses) const
    -> diag::Result<mir::CallableCode> {
  return ScopeCoroutine(
      lowerer_->Owner(), ctor_frame, ctor_frame.span, {},
      Unit().builtins.void_type,
      [&](const WalkFrame& entry_frame, std::span<const mir::LocalId>)
          -> diag::Result<void> { return AppendBody(entry_frame, accesses); });
}

auto ContinuousDriveLowerer::OnlyReadsWhatItWaitsFor() const -> bool {
  const auto* source = std::get_if<hir::ExprId>(&drive_->source);
  const hir::ExpressionArenas& code = lowerer_->HirScope().code;
  if (source == nullptr || drive_->delay.has_value() ||
      !OnlyAccessesStorage(lowerer_->Owner().Hir(), code, *source) ||
      !std::ranges::all_of(
          drive_->sensitivity, [](const hir::StaticPrefix& read) {
            return std::holds_alternative<hir::WholeCell>(read.part) ||
                   hir::PositionsOf(read.part).change_told;
          })) {
    return false;
  }
  ExprLowerer expr_lowerer = lowerer_->Expressions();
  return !DemandedReads(
              expr_lowerer, code.Trees(),
              NumberedAsRecorded(drive_->sensitivity), {})
              .WhyUnread(*source)
              .has_value();
}

auto ContinuousDriveLowerer::TellsItsAccesses() const -> bool {
  return !drive_->delay.has_value() &&
         lowerer_->Owner().ProcessHints().States(support::ProcessHint::kWrites);
}

auto ContinuousDriveLowerer::RecordAccesses(
    const WalkFrame& ctor_frame, bool only_reads_what_it_waits_for) const
    -> diag::Result<mir::ConstantId> {
  UnitLowerer& unit_lowerer = lowerer_->Owner();
  AccessSummaryBuilder record(
      unit_lowerer, lowerer_, ctor_frame,
      [&](const WalkFrame& frame, mir::ExprId on) {
        return RestoreImplicitParameters(
            unit_lowerer, frame,
            unit_lowerer.GetClassShape(ctor_frame.current_class.id),
            CallableForm::kInstanceMember, on);
      });
  ExprLowerer expr_lowerer = lowerer_->Expressions();
  if (TellsItsAccesses()) {
    if (auto stated = StateDriveWritten(
            expr_lowerer, record, drive_->destination, drive_->writes);
        !stated) {
      return std::unexpected(std::move(stated.error()));
    }
  }
  if (auto stated = StateReads(expr_lowerer, record, drive_->sensitivity);
      !stated) {
    return std::unexpected(std::move(stated.error()));
  }
  if (only_reads_what_it_waits_for) record.SetOnlyAccessesStorage();
  return InternSummary(Unit(), std::move(record).Build());
}

auto ContinuousDriveLowerer::BuildDemanded(const WalkFrame& ctor_frame) const
    -> diag::Result<DemandedCode> {
  using support::WaitsOnEveryInput;
  const auto none = [](WaitsOnEveryInput why) -> DemandedCode {
    return std::unexpected(why);
  };
  UnitLowerer& unit_lowerer = lowerer_->Owner();
  const support::ProcessHints& hints = unit_lowerer.ProcessHints();
  const auto* source = std::get_if<hir::ExprId>(&drive_->source);
  const hir::ExpressionArenas& code = lowerer_->HirScope().code;
  if (!hints.States(support::ProcessHint::kWrites) ||
      !hints.States(support::ProcessHint::kDemanded)) {
    return none(WaitsOnEveryInput::kNotStated);
  }
  // A delayed drive's value is on its way after it has run.
  if (drive_->delay.has_value()) return none(WaitsOnEveryInput::kAssignsLater);
  if (source == nullptr) return none(WaitsOnEveryInput::kHoldsAnUnreadForm);
  if (!OnlyAccessesStorage(unit_lowerer.Hir(), code, *source)) {
    return none(WaitsOnEveryInput::kMayDoMoreThanAssign);
  }
  ExprLowerer expr_lowerer = lowerer_->Expressions();
  DemandedReads reads(
      expr_lowerer, code.Trees(), NumberedAsRecorded(drive_->sensitivity), {});
  if (!reads.ListsAWhole()) return none(WaitsOnEveryInput::kWaitsOnPartsAlone);
  if (const std::optional<WaitsOnEveryInput> why = reads.WhyUnread(*source)) {
    return none(*why);
  }
  if (!reads.MayLeaveAnyOut(*source)) {
    return none(WaitsOnEveryInput::kEveryInputCounts);
  }
  return BuildDemandedCode(
             unit_lowerer, ctor_frame,
             [&](const WalkFrame& frame,
                 mir::LocalId answer) -> diag::Result<void> {
               auto given = Evaluate(frame);
               if (!given) return std::unexpected(std::move(given.error()));
               auto named = drive_->destination(frame);
               if (!named) return std::unexpected(std::move(named.error()));
               auto shares = SharesOf(frame, *named, *given);
               if (!shares) return std::unexpected(std::move(shares.error()));
               for (std::size_t i = 0; i < writes_.size(); ++i) {
                 const PlaceShare& share = (*shares)[i];
                 std::visit(
                     Overloaded{
                         [&](const PlaceStore&) {
                           ReturnUnlessHeld(
                               Unit(), frame.Builder(),
                               Share{
                                   .place = share.place,
                                   .value = share.taken.value});
                         },
                         // What a net shows is not what this drive gives it,
                         // and only the drive writes its own driver.
                         [](const PositionsDrive&) {},
                         [](const WholeDrive&) {}},
                     writes_[i]);
               }
               return reads.AddDemandedBy(frame, *source, answer);
             })
      .transform([](mir::CallableCode demanded) {
        return DemandedCode(std::move(demanded));
      });
}

}  // namespace

auto LowerContinuousAssign(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& resolve_frame, const WalkFrame& init_frame,
    const hir::ContinuousAssign& src, support::ScopeExecution evaluated_in)
    -> diag::Result<LoweredDrive> {
  const diag::FailureContext at(src.span);
  const hir::StructuralScope& hir_scope = lowerer.HirScope();
  const hir::Expr& hir_lhs = hir_scope.code.exprs.Get(src.lhs);
  // LRM 10.3.3 and 28.16 say which of several delays a change takes only of a
  // scalar net and a vector net, both of which hold an integral value.
  if (src.delay.has_value() &&
      !std::holds_alternative<hir::SingleDelay>(*src.delay) &&
      !lowerer.Owner().Hir().types.Get(hir_lhs.type).IsIntegral()) {
    return diag::Fail(
        src.span, diag::DiagCode::kUnsupportedContinuousAssignForm,
        "rise, fall and turn-off delays on a target holding no integral "
        "value are not yet supported, since the standard chooses among them "
        "only for a scalar or a vector net");
  }
  return LowerContinuousDrive(
      lowerer, ctor_frame, resolve_frame, init_frame,
      ContinuousDrive{
          .destination =
              [&](const WalkFrame& frame) {
                ExprLowerer expr_lowerer = lowerer.Expressions();
                return LowerLvalue(expr_lowerer, hir_lhs, frame);
              },
          .source = src.rhs,
          .strength = src.strength,
          .transition = IsScalarNet(lowerer.Owner(), hir_scope, hir_lhs)
                            ? TransitionOf::kOutput
                            : TransitionOf::kGivenValue,
          .delay = src.delay,
          .sensitivity = src.sensitivity_list,
          .writes = std::span<const hir::StaticPrefix>(src.writes),
          .evaluated_in = evaluated_in});
}

auto LowerContinuousDrive(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& resolve_frame, const WalkFrame& init_frame,
    const ContinuousDrive& drive) -> diag::Result<LoweredDrive> {
  auto named = drive.destination(resolve_frame);
  if (!named) return std::unexpected(std::move(named.error()));
  auto carried = TryAttachCarriedDrive(lowerer, resolve_frame, drive, *named);
  if (!carried) return std::unexpected(std::move(carried.error()));
  if (*carried) return CarriedDrive{};
  const ContinuousDriveLowerer lowering =
      ContinuousDriveLowerer::Attach(lowerer, resolve_frame, drive, *named);
  if (auto told = lowering.TellVariablesDriven(init_frame); !told) {
    return std::unexpected(std::move(told.error()));
  }
  const bool only_reads = lowering.OnlyReadsWhatItWaitsFor();
  auto accesses = lowering.RecordAccesses(ctor_frame, only_reads);
  if (!accesses) return std::unexpected(std::move(accesses.error()));
  auto body = lowering.BuildBody(ctor_frame, *accesses);
  if (!body) return std::unexpected(std::move(body.error()));
  body->is_idempotent = only_reads;
  auto demanded = lowering.BuildDemanded(ctor_frame);
  if (!demanded) return std::unexpected(std::move(demanded.error()));
  return ProcessCode{
      .body = *std::move(body),
      .summary =
          lowering.TellsItsAccesses() ? std::optional{*accesses} : std::nullopt,
      .demanded = *std::move(demanded),
      .activation = std::nullopt};
}

}  // namespace lyra::lowering::hir_to_mir
