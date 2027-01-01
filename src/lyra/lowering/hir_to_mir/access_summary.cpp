#include "lyra/lowering/hir_to_mir/access_summary.hpp"

#include <algorithm>
#include <array>
#include <cstdint>
#include <expected>
#include <iterator>
#include <optional>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/subroutine_call.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/dispatch_table.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/local_ref.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/access_summary.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/part_step.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

template <typename Enum>
auto NumberOf(Enum value) -> mir::ConstantValue {
  return mir::NumberConstant(std::to_underlying(value));
}

// A location as it is built up: where it starts, and its steps so far.
struct LocationSteps {
  support::LocationBase base = support::LocationBase::kObject;
  std::optional<mir::ConstantValue> address;
  std::vector<mir::ConstantValue> ops;

  void Step(
      const mir::CompilationUnit& unit, support::LocationOpKind kind,
      mir::ConstantValue value) {
    mir::LibraryRecordBuilder<abi::LocationOp> op(unit);
    op.Set(&abi::LocationOp::kind, NumberOf(kind));
    op.Set(&abi::LocationOp::value, std::move(value));
    ops.push_back(std::move(op).Build());
  }

  [[nodiscard]] auto Build(
      const mir::CompilationUnit& unit) && -> mir::ConstantValue {
    mir::LibraryRecordBuilder<abi::Location> location(unit);
    location.Set(&abi::Location::base, NumberOf(base));
    location.Set(
        &abi::Location::address,
        std::move(address).value_or(mir::NullConstant()));
    location.Set(
        &abi::Location::ops,
        mir::ViewOf(
            unit,
            mir::LibraryTypeOf(unit.types, support::LibraryDecl::kLocationOp),
            std::move(ops)));
    return std::move(location).Build();
  }
};

[[noreturn]] void NoStep() {
  throw InternalError(
      "LocationOf: what a body names is reached by more than the steps a "
      "location takes -- please report this as a bug");
}

class LocationBuilder {
 public:
  LocationBuilder(
      const mir::CompilationUnit& unit, const mir::Block& body,
      std::optional<mir::LocalId> on)
      : unit_(&unit), body_(&body), on_(on) {
  }

  // The steps to the value `pointer` is, an address. A place the lowering
  // builds reaches its storage by a closed set of forms, each a step, as LLVM's
  // debug-info salvage turns only the address computations it knows into
  // location operations; any other form is refused.
  void ToValue(mir::ExprId pointer) {
    const mir::ExprData& data = body_->exprs.Get(pointer).data;
    if (const auto* copy = std::get_if<mir::CopyExpr>(&data)) {
      if (const auto* local = LocalNamedBy(copy->place)) {
        if (local->var != on_) NoStep();
        return;
      }
      ToPlace(copy->place);
      steps_.Step(
          *unit_, support::LocationOpKind::kDeref, mir::NumberConstant(0));
    } else if (const auto* cast = std::get_if<mir::CastExpr>(&data)) {
      ToValue(cast->operand);
    } else if (const auto* address = std::get_if<mir::AddressOfExpr>(&data)) {
      ToPlace(address->operand);
    } else if (const auto* call = std::get_if<mir::CallExpr>(&data)) {
      ToRunTimeClassStep(*call);
    } else {
      NoStep();
    }
  }

  // The steps to the address of the place `place` names.
  void ToPlace(mir::ExprId place) {
    const mir::Expr& expr = body_->exprs.Get(place);
    if (const auto* deref = std::get_if<mir::DerefExpr>(&expr.data)) {
      ToValue(deref->pointer);
    } else if (
        const auto* field = std::get_if<mir::FieldAccessExpr>(&expr.data)) {
      const auto* member = std::get_if<mir::ClassFieldTarget>(&field->field);
      if (member == nullptr) NoStep();
      ToPlace(field->receiver);
      steps_.Step(
          *unit_, support::LocationOpKind::kOffset,
          mir::ConstantValue{mir::OffsetOfValue{.member = *member}});
    } else if (const auto* reference =
                   std::get_if<mir::ReferenceExpr>(&expr.data);
               reference != nullptr &&
               (std::holds_alternative<mir::StaticVariableRef>(
                    reference->target) ||
                std::holds_alternative<mir::StaticDataRef>(reference->target) ||
                std::holds_alternative<mir::StaticPropertyRef>(
                    reference->target))) {
      StartAt(reference->target, expr.type);
    } else {
      NoStep();
    }
  }

  [[nodiscard]] auto Build() && -> mir::ConstantValue {
    return std::move(steps_).Build(*unit_);
  }

 private:
  [[nodiscard]] auto LocalNamedBy(mir::ExprId place) const
      -> const mir::LocalRef* {
    const auto* reference =
        std::get_if<mir::ReferenceExpr>(&body_->exprs.Get(place).data);
    return reference == nullptr
               ? nullptr
               : std::get_if<mir::LocalRef>(&reference->target);
  }

  void StartAt(const mir::ReferenceTarget& target, mir::TypeId type) {
    steps_.base = support::LocationBase::kAddress;
    steps_.address = mir::AddressConstant(target, type);
  }

  // The number a step into a run-time class names, which the text fixes.
  [[nodiscard]] auto FixedNumber(mir::ExprId number) const
      -> mir::ConstantValue {
    const auto* literal =
        std::get_if<mir::MachineIntLiteral>(&body_->exprs.Get(number).data);
    if (literal == nullptr) NoStep();
    return mir::NumberConstant(literal->value);
  }

  // A step into what the library keeps for a run-time class, as the library
  // entry `call` names takes it: on the run-time class its first argument
  // points at, and at the number its second names where it names one.
  void ToRunTimeClassStep(const mir::CallExpr& call) {
    struct RunTimeClassStep {
      support::BuiltinFn entry;
      support::LocationOpKind step;
      bool numbered;
    };
    static constexpr std::array kSteps{
        RunTimeClassStep{
            .entry = support::BuiltinFn::kRunTimeClassInstance,
            .step = support::LocationOpKind::kRunTimeClassInstance,
            .numbered = true},
        RunTimeClassStep{
            .entry = support::BuiltinFn::kRunTimeClassResolvedClass,
            .step = support::LocationOpKind::kRunTimeClassResolvedClass,
            .numbered = true},
        RunTimeClassStep{
            .entry = support::BuiltinFn::kRunTimeClassResolvedStatic,
            .step = support::LocationOpKind::kRunTimeClassResolvedStatic,
            .numbered = true},
        RunTimeClassStep{
            .entry = support::BuiltinFn::kRunTimeClassPrimarySuper,
            .step = support::LocationOpKind::kRunTimeClassPrimarySuper,
            .numbered = true},
        RunTimeClassStep{
            .entry = support::BuiltinFn::kRunTimeClassStatics,
            .step = support::LocationOpKind::kRunTimeClassStatics,
            .numbered = false}};
    const auto* direct = std::get_if<mir::Direct>(&call.callee);
    const auto* builtin =
        direct == nullptr ? nullptr
                          : std::get_if<support::BuiltinFn>(&direct->target);
    if (builtin == nullptr) NoStep();
    const auto* step =
        std::ranges::find(kSteps, *builtin, &RunTimeClassStep::entry);
    if (step == kSteps.end() ||
        call.arguments.size() != (step->numbered ? 2U : 1U)) {
      NoStep();
    }
    ToValue(call.arguments.front());
    steps_.Step(
        *unit_, step->step,
        step->numbered ? FixedNumber(call.arguments[1])
                       : mir::NumberConstant(0));
  }

  const mir::CompilationUnit* unit_;
  const mir::Block* body_;
  std::optional<mir::LocalId> on_;
  LocationSteps steps_;
};

// What a value of `type` is watched at: what the library reaches a write to it
// through, read off the storage the erased address it is handed holds. One per
// type the unit watches, shared by every record naming storage of that type.
auto ReportsToFunction(UnitLowerer& unit_lowerer, mir::TypeId type)
    -> mir::ConstantValue {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  std::unordered_map<mir::TypeId, mir::CallableId>& made =
      unit_lowerer.ReportsToByType();
  auto found = made.find(type);
  if (found == made.end()) {
    mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
    const mir::TypeId erased =
        mir::ErasedPointer(unit.types, support::Mutability::kReadOnly);
    const mir::LocalId storage = code.AddLocal(erased);
    code.params.push_back(storage);
    code.result_type =
        mir::LibraryTypeOf(unit.types, support::LibraryDecl::kWatchedPlace);
    mir::Builder block(code.Body(), source::SpanId{});
    const mir::TypeId pointer =
        mir::BorrowedPointerTo(unit.types, type, support::Mutability::kMutable);
    const mir::ExprId place = block.Deref(
        unit.types,
        block.Add(
            mir::Expr{
                .data =
                    mir::CastExpr{.operand = block.ReadLocal(storage, erased)},
                .type = pointer}),
        type);
    block.AppendStmt(
        mir::ReturnStmt{
            .value = block.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target = support::BuiltinFn::kReportsTo,
                        .receiver = place},
                    {}, code.result_type))});
    found =
        made.emplace(type, unit.AddNamespaceCallable(std::move(code))).first;
  }
  return mir::AddressConstant(
      mir::FunctionRef{.callable = found->second},
      mir::FunctionTypeOf(unit.types, unit.callables.Get(found->second).code));
}

// A position the text fixes.
auto FixedPosition(const mir::CompilationUnit& unit, std::int64_t number)
    -> mir::ConstantValue {
  mir::LibraryRecordBuilder<abi::Position> stated(unit);
  stated.Set(&abi::Position::kind, NumberOf(support::PositionKind::kConstant));
  stated.Set(&abi::Position::value, mir::NumberConstant(number));
  stated.Set(&abi::Position::field, mir::NullConstant());
  return std::move(stated).Build();
}

// The positions of a static prefix: the steps into the storage, and the run
// taken of what they reach.
struct PrefixPositions {
  std::vector<mir::ConstantValue> steps;
  mir::ConstantValue first;
  mir::ConstantValue count;
};

// The static prefix taking `positions` of the storage of type `storage` at
// `location`.
auto StaticPrefixOf(
    UnitLowerer& unit_lowerer, mir::ConstantValue location, mir::TypeId storage,
    PrefixPositions positions) -> mir::LibraryRecordBuilder<abi::StaticPrefix> {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::LibraryRecordBuilder<abi::StaticPrefix> prefix(unit);
  prefix.Set(&abi::StaticPrefix::storage, std::move(location));
  prefix.Set(
      &abi::StaticPrefix::reports_to, ReportsToFunction(unit_lowerer, storage));
  prefix.Set(
      &abi::StaticPrefix::steps,
      mir::ViewOf(
          unit, mir::LibraryTypeOf(unit.types, support::LibraryDecl::kPosition),
          std::move(positions.steps)));
  prefix.Set(&abi::StaticPrefix::first, std::move(positions.first));
  prefix.Set(&abi::StaticPrefix::count, std::move(positions.count));
  return prefix;
}

auto RecordOf(const mir::CompilationUnit& unit, AccessSummaryParts parts)
    -> mir::ConstantValue {
  using abi::AccessSummary;
  const auto table = [&](support::LibraryDecl element,
                         std::vector<mir::ConstantValue> entries) {
    return mir::ViewOf(
        unit, mir::LibraryTypeOf(unit.types, element), std::move(entries));
  };
  mir::LibraryRecordBuilder<AccessSummary> summary(unit);
  summary.Set(
      &AccessSummary::reads,
      table(support::LibraryDecl::kStaticPrefix, std::move(parts.reads)));
  summary.Set(
      &AccessSummary::compared_reads, table(
                                          support::LibraryDecl::kStaticPrefix,
                                          std::move(parts.compared_reads)));
  summary.Set(
      &AccessSummary::declared_statics, table(
                                            support::LibraryDecl::kStaticPrefix,
                                            std::move(parts.declared_statics)));
  summary.Set(
      &AccessSummary::writes,
      table(support::LibraryDecl::kWrittenPart, std::move(parts.writes)));
  summary.Set(
      &AccessSummary::calls,
      table(support::LibraryDecl::kCallSite, std::move(parts.calls)));
  summary.Set(&AccessSummary::observe, std::move(parts.observe));
  summary.Set(&AccessSummary::unreportable, std::move(parts.unreportable));
  summary.Set(&AccessSummary::trampoline, std::move(parts.trampoline));
  summary.Set(
      &AccessSummary::only_accesses_storage,
      mir::NumberConstant(parts.only_accesses_storage ? 1 : 0));
  return std::move(summary).Build();
}

// A location from nothing, for a body entered on no object.
auto NoLocation(const mir::CompilationUnit& unit) -> mir::ConstantValue {
  LocationSteps steps;
  steps.base = support::LocationBase::kAddress;
  return std::move(steps).Build(unit);
}

[[noreturn]] void EnteredAnotherWay() {
  throw InternalError(
      "CallSiteOf: a body an implicit list follows is entered other than by "
      "name, by dispatch or as a method a run-time class resolves -- please "
      "report this as a bug");
}

// The call of the library that reads, off a run-time class, the code `code`
// calls through, which stands there with its prototype erased.
auto ResolvedMethodRead(const mir::Block& body, mir::ExprId code)
    -> const mir::CallExpr& {
  const auto* as_prototype =
      std::get_if<mir::CastExpr>(&body.exprs.Get(code).data);
  if (as_prototype == nullptr) EnteredAnotherWay();
  const mir::CallExpr* read = mir::BuiltinCallOf(
      body.exprs.Get(as_prototype->operand),
      support::BuiltinFn::kRunTimeClassResolvedMethod);
  if (read == nullptr) EnteredAnotherWay();
  return *read;
}

// The number `number` names, which the text fixes.
auto FixedNumber(const mir::Block& body, mir::ExprId number)
    -> mir::ConstantValue {
  const auto* literal =
      std::get_if<mir::MachineIntLiteral>(&body.exprs.Get(number).data);
  if (literal == nullptr) EnteredAnotherWay();
  return mir::NumberConstant(literal->value);
}

// The call `entered` names, made in `body`, whose expressions it reads, on
// what the body runs on, `on`: the object the callee is entered on, and which
// body that is, named where the call fixes it and otherwise by where the
// callee's object publishes it, and whether the call stands in an action block.
auto CallSiteOf(
    const mir::CompilationUnit& unit, const mir::Block& body,
    std::optional<mir::LocalId> on, const ResolvedCallee& entered,
    bool in_action) -> mir::ConstantValue {
  using abi::CallSite;
  mir::LibraryRecordBuilder<CallSite> site(unit);
  site.Set(&CallSite::in_action, mir::NumberConstant(in_action ? 1 : 0));
  const auto entered_on = [&](std::optional<mir::ExprId> object) {
    site.Set(
        &CallSite::on, object.has_value() ? LocationOf(unit, body, *object, on)
                                          : NoLocation(unit));
  };
  std::visit(
      Overloaded{
          [&](const mir::Direct& direct) {
            const auto* target =
                std::get_if<mir::CallableTarget>(&direct.target);
            if (target == nullptr) {
              throw InternalError(
                  "CallSiteOf: a body an implicit list follows is named by no "
                  "callable -- please report this as a bug");
            }
            entered_on(
                direct.receiver.has_value() ? direct.receiver
                                            : entered.leading);
            site.Set(&CallSite::kind, NumberOf(support::CalleeKind::kNamed));
            site.Set(
                &CallSite::named,
                mir::ConstantValue{mir::StaticDataAddress(
                    unit,
                    mir::CallableAccesses{.callable = target->callable})});
            site.Set(&CallSite::interface, mir::NullConstant());
            site.Set(&CallSite::position, mir::NumberConstant(0));
          },
          [&](const mir::Virtual& dispatched) {
            entered_on(dispatched.receiver);
            const mir::ClassId introducing =
                mir::DeclaringClassOf(unit, dispatched.slot.introduced_by);
            site.Set(&CallSite::named, mir::NullConstant());
            site.Set(
                &CallSite::position,
                mir::NumberConstant(
                    mir::IntroducedPosition(unit, dispatched.slot)));
            if (unit.GetClass(introducing).is_interface) {
              site.Set(
                  &CallSite::kind,
                  NumberOf(support::CalleeKind::kThroughInterface));
              site.Set(
                  &CallSite::interface,
                  mir::ConstantValue{mir::StaticDataAddress(
                      unit, mir::ClassDefinition{.cls = introducing})});
              return;
            }
            site.Set(
                &CallSite::kind, NumberOf(support::CalleeKind::kPublished));
            site.Set(&CallSite::interface, mir::NullConstant());
          },
          [&](const mir::Indirect& through) {
            const mir::CallExpr& read = ResolvedMethodRead(body, through.code);
            entered_on(read.arguments.at(0));
            site.Set(&CallSite::kind, NumberOf(support::CalleeKind::kResolved));
            site.Set(&CallSite::named, mir::NullConstant());
            site.Set(&CallSite::interface, mir::NullConstant());
            site.Set(
                &CallSite::position, FixedNumber(body, read.arguments.at(1)));
          },
          [](const mir::Construct&) { EnteredAnotherWay(); }},
      entered.callee);
  return std::move(site).Build();
}

}  // namespace

auto LocationOf(
    const mir::CompilationUnit& unit, const mir::Block& body,
    mir::ExprId reached, std::optional<mir::LocalId> on) -> mir::ConstantValue {
  LocationBuilder location(unit, body, on);
  if (mir::IsPlace(body.exprs.Get(reached).data)) {
    location.ToPlace(reached);
  } else {
    location.ToValue(reached);
  }
  return std::move(location).Build();
}

auto InternWholeStoragePrefix(
    UnitLowerer& unit_lowerer, const mir::StorageLocation& location,
    mir::TypeId storage) -> mir::ConstantId {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  LocationSteps steps;
  std::visit(
      Overloaded{
          [&](const mir::ClassFieldTarget& field) {
            steps.Step(
                unit, support::LocationOpKind::kOffset,
                mir::ConstantValue{mir::OffsetOfValue{.member = field}});
          },
          [&](mir::StaticVariableId variable) {
            steps.base = support::LocationBase::kAddress;
            steps.address = mir::AddressConstant(
                mir::StaticVariableRef{.variable = variable}, storage);
          }},
      location);
  return StaticPrefixOf(
             unit_lowerer, std::move(steps).Build(unit), storage,
             PrefixPositions{
                 .steps = {},
                 .first = FixedPosition(unit, 0),
                 .count = FixedPosition(unit, support::kWholePartCount)})
      .Intern();
}

auto LandsAsTheBodyRuns(const hir::WrittenPart& written) -> bool {
  switch (written.lands) {
    case support::WriteLands::kAsTheBodyRuns:
      return true;
    case support::WriteLands::kInTheNbaRegion:
      return false;
  }
  throw InternalError("LandsAsTheBodyRuns: unknown WriteLands");
}

auto WritesAsTheBodyRuns(const hir::AccessSummary& summary)
    -> hir::AccessSummary {
  hir::AccessSummary writes{
      .reads = {},
      .writes = {},
      .declared_statics = {},
      .calls = summary.calls,
      .leaves_out_a_call = summary.leaves_out_a_call,
      .unreportable = summary.unreportable};
  std::ranges::copy_if(
      summary.writes, std::back_inserter(writes.writes), LandsAsTheBodyRuns);
  return writes;
}

auto TrampolineSummary(
    const mir::CompilationUnit& unit, mir::ConstantValue receiver,
    std::uint32_t position) -> mir::ConstantValue {
  mir::LibraryRecordBuilder<abi::Trampoline> trampoline(unit);
  trampoline.Set(&abi::Trampoline::receiver, std::move(receiver));
  trampoline.Set(&abi::Trampoline::position, mir::NumberConstant(position));
  const mir::ConstantId entered = std::move(trampoline).Intern();
  AccessSummaryParts parts;
  parts.trampoline = mir::AddressOf(unit, entered);
  return RecordOf(unit, std::move(parts));
}

auto CallingSummary(
    const mir::CompilationUnit& unit, const mir::CallableCode& code,
    const mir::Callee& callee) -> std::optional<mir::ConstantValue> {
  if (unit.types.Get(code.result_type).Is<mir::CoroutineType>()) {
    return std::nullopt;
  }
  AccessSummaryParts parts;
  parts.calls.push_back(CallSiteOf(
      unit, code.Body(), code.receiver,
      ResolvedCallee{.callee = callee, .leading = std::nullopt}, false));
  parts.only_accesses_storage = true;
  return RecordOf(unit, std::move(parts));
}

AccessSummaryBuilder::AccessSummaryBuilder(
    UnitLowerer& unit_lowerer, const StructuralScopeLowerer* scope,
    const WalkFrame& root, const Restore& restore)
    : unit_lowerer_(&unit_lowerer),
      scope_(scope),
      observe_(mir::CallableCode::Defined(root.span)),
      bindings_(unit_lowerer.Unit(), observe_),
      on_(observe_.AddLocal(
          mir::ErasedPointer(
              unit_lowerer.Unit().types, support::Mutability::kReadOnly))),
      observations_(observe_.AddLocal(
          mir::ErasedPointer(
              unit_lowerer.Unit().types, support::Mutability::kMutable))),
      restored_(Restored(root, restore)) {
}

auto AccessSummaryBuilder::Restored(
    const WalkFrame& root, const Restore& restore) -> BoundImplicitParameters {
  observe_.params = {on_, observations_};
  observe_.result_type = unit_lowerer_->Unit().builtins.void_type;
  const WalkFrame frame =
      root.WithBlock(&observe_.Body()).WithBindings(&bindings_);
  return restore(
      frame, frame.Builder().ReadLocal(on_, observe_.locals.Get(on_).type));
}

auto AccessSummaryBuilder::PositionOf(const hir::SettledPosition& position)
    -> mir::ConstantValue {
  const mir::CompilationUnit& unit = unit_lowerer_->Unit();
  return std::visit(
      Overloaded{
          [&](std::int64_t number) { return FixedPosition(unit, number); },
          [&](hir::DerivedPositionId derived) {
            if (scope_ == nullptr) {
              throw InternalError(
                  "AccessSummaryBuilder::PositionOf: a body inside no scope of "
                  "the design hierarchy names a position a scope derives for "
                  "each of its objects -- please report this as a bug");
            }
            mir::Builder block = Frame().Builder();
            const mir::ConstantId field = unit.constants.Intern(
                mir::ConstantDecl{
                    .type = mir::LibraryTypeOf(
                        unit.types, support::LibraryDecl::kLocation),
                    .value = LocationOf(
                        unit, block.Body(),
                        scope_->DerivedPositionPlace(Frame(), derived),
                        restored_.runs_on)});
            mir::LibraryRecordBuilder<abi::Position> stated(unit);
            stated.Set(
                &abi::Position::kind, NumberOf(support::PositionKind::kField));
            stated.Set(&abi::Position::value, mir::NumberConstant(0));
            stated.Set(&abi::Position::field, mir::AddressOf(unit, field));
            return std::move(stated).Build();
          }},
      position);
}

auto AccessSummaryBuilder::PrefixOf(
    mir::ExprId storage, const hir::PartPositions& part) -> mir::ConstantValue {
  const mir::CompilationUnit& unit = unit_lowerer_->Unit();
  mir::Builder block = Frame().Builder();
  std::vector<mir::ConstantValue> steps;
  steps.reserve(part.steps.size());
  for (const hir::SettledPosition& step : part.steps) {
    steps.push_back(PositionOf(step));
  }
  return StaticPrefixOf(
             *unit_lowerer_,
             LocationOf(unit, block.Body(), storage, restored_.runs_on),
             block.Get(storage).type,
             PrefixPositions{
                 .steps = std::move(steps),
                 .first = PositionOf(part.first),
                 .count = PositionOf(part.count)})
      .Build();
}

void AccessSummaryBuilder::AddRead(
    mir::ExprId storage, const hir::PartPositions& part) {
  parts_.reads.push_back(PrefixOf(storage, part));
}

auto AccessSummaryBuilder::AddCompared(
    mir::ExprId storage, const hir::PartPositions& part, const Observe& observe)
    -> diag::Result<void> {
  const mir::CompilationUnit& unit = unit_lowerer_->Unit();
  const auto index = static_cast<std::int64_t>(parts_.compared_reads.size());
  parts_.compared_reads.push_back(PrefixOf(storage, part));
  // Only a report listing what wakes a procedure watches the part, so only
  // one hands the observation somewhere to put the watch.
  mir::Builder block = Frame().Builder();
  const mir::TypeId erased = observe_.locals.Get(observations_).type;
  mir::Block observing;
  mir::Builder observing_block = block.Into(observing);
  auto observation = observe(Frame().WithBlock(&observing));
  if (!observation) return std::unexpected(std::move(observation.error()));
  observing_block.AppendStmt(
      mir::ExprStmt{
          .expr = observing_block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = support::BuiltinFn::kStoreObservation},
                  {observing_block.ReadLocal(observations_, erased),
                   mir::BuildMachineIntLiteral(unit, observing_block, index),
                   observing_block.ReadLocal(
                       *observation, unit.builtins.observation)},
                  unit.builtins.void_type))});
  block.AppendIfThen(
      block.Add(
          mir::MakeBinary(
              unit, block.Body(), mir::BinaryOp::kInequality,
              block.ReadLocal(observations_, erased),
              block.Add(mir::Expr{.data = mir::NullLiteral{}, .type = erased}),
              unit.builtins.machine_bool)),
      std::move(observing));
  return {};
}

void AccessSummaryBuilder::AddDeclaredStatic(
    mir::ExprId storage, const hir::PartPositions& part) {
  parts_.declared_statics.push_back(PrefixOf(storage, part));
}

void AccessSummaryBuilder::AddWritten(
    mir::ExprId storage, const hir::PartPositions& part,
    support::WriteLands lands, support::WriteReach reach) {
  const mir::CompilationUnit& unit = unit_lowerer_->Unit();
  mir::LibraryRecordBuilder<abi::WrittenPart> written(unit);
  written.Set(&abi::WrittenPart::prefix, PrefixOf(storage, part));
  written.Set(&abi::WrittenPart::lands, NumberOf(lands));
  written.Set(&abi::WrittenPart::reach, NumberOf(reach));
  parts_.writes.push_back(std::move(written).Build());
}

void AccessSummaryBuilder::AddCall(
    const ResolvedCallee& entered, bool in_action) {
  parts_.calls.push_back(CallSiteOf(
      unit_lowerer_->Unit(), Frame().Builder().Body(), restored_.runs_on,
      entered, in_action));
}

void AccessSummaryBuilder::SetOnlyAccessesStorage() {
  parts_.only_accesses_storage = true;
}

void AccessSummaryBuilder::Refuse(std::string_view why, source::SpanId at) {
  const mir::CompilationUnit& unit = unit_lowerer_->Unit();
  mir::LibraryRecordBuilder<abi::Refusal> refusal(unit);
  refusal.Set(
      &abi::Refusal::why,
      mir::ConstantValue{mir::CStringValue{.text = std::string{why}}});
  refusal.Set(
      &abi::Refusal::at,
      mir::ConstantValue{mir::SourceLocationAddress(unit, at)});
  const mir::ConstantId refused = std::move(refusal).Intern();
  unreportable_ = mir::AddressOf(unit, refused);
}

auto AccessSummaryBuilder::Build() && -> mir::ConstantValue {
  mir::CompilationUnit& unit = unit_lowerer_->Unit();
  if (unreportable_.has_value()) {
    // Nothing else is stated of a body whose reads cannot be.
    AccessSummaryParts refused;
    refused.unreportable = *std::move(unreportable_);
    return RecordOf(unit, std::move(refused));
  }
  // The observation is made only where the body compares a part, so a body
  // that compares nothing costs the build no code.
  if (!parts_.compared_reads.empty()) {
    Frame().Builder().AppendStmt(mir::ReturnStmt{.value = std::nullopt});
    // It names what the body it observes for names, so it goes where that
    // body's code does: with the scope the code counts from, since the code of
    // a class a scope declares is kept there and not with the class.
    const WalkFrame& root = restored_.frame;
    const mir::CallableId observe =
        root.current_class.cls != nullptr
            ? unit.AddClassCallable(
                  root.EnclosingClassAtHops(mir::EnclosingHops{0}).id,
                  std::nullopt, std::move(observe_))
            : unit.AddNamespaceCallable(std::move(observe_));
    parts_.observe = mir::AddressConstant(
        mir::FunctionRef{.callable = observe},
        mir::FunctionTypeOf(unit.types, unit.callables.Get(observe).code));
  }
  return RecordOf(unit, std::move(parts_));
}

auto InternSummary(const mir::CompilationUnit& unit, mir::ConstantValue record)
    -> mir::ConstantId {
  return unit.constants.Intern(
      mir::ConstantDecl{
          .type = mir::LibraryTypeOf(
              unit.types, support::LibraryDecl::kAccessSummary),
          .value = std::move(record)});
}

}  // namespace lyra::lowering::hir_to_mir
