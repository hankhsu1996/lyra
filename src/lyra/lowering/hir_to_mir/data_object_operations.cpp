#include "lyra/lowering/hir_to_mir/data_object_operations.hpp"

#include <cstdint>
#include <functional>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <vector>

#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/part_bodies.hpp"
#include "lyra/lowering/hir_to_mir/queue_bounds.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/procedural_continuous.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/force_targets.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/takeover_level.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The storage a body is handed, read once as the type it is, `Storage* at =
// (Storage*)storage;`, and named as `*at` in whichever block uses it, since a
// block names only its own expressions.
struct HeldStorage {
  mir::LocalId at;
  mir::TypeId pointer;
  mir::TypeId storage;

  [[nodiscard]] auto PlaceIn(
      const mir::TypePool& types, mir::Builder block) const -> mir::ExprId {
    return block.Deref(types, block.ReadLocal(at, pointer), storage);
  }
};

// Builds the bodies reaching a data object of one value type held in storage
// of one type.
class OperationsBuilder {
 public:
  OperationsBuilder(UnitLowerer& owner, hir::TypeId value, mir::TypeId storage)
      : owner_(&owner),
        value_(value),
        storage_(storage),
        driven_(owner.Unit().types.Get(storage).Driving().has_value()) {
  }

  auto Settle() -> mir::CallableCode;
  auto Read() -> mir::CallableCode;
  auto Write() -> mir::CallableCode;
  auto Force() -> mir::CallableCode;
  auto Release() -> mir::CallableCode;
  auto Subscribe() -> mir::CallableCode;

 private:
  // What a body appends to its block, handed the frame, the storage where the
  // body takes it, and what the reader gave.
  using Fill = std::function<void(
      const WalkFrame&, const std::optional<HeldStorage>&,
      std::span<const Handed>)>;

  // A body handed the storage where `takes_storage` says, then `handed`, then
  // where the reader's own call was made, at which what fails in it is
  // reported, whose statements `fill` appends. One answering what a takeover
  // came to answers it as a machine integer, `otherwise` wherever `fill`
  // answers nothing.
  auto Body(
      bool takes_storage, std::vector<mir::TypeId> handed,
      std::optional<support::TakeoverAnswer> otherwise, const Fill& fill)
      -> mir::CallableCode;

  // The bodies of the value's type, which take the selection from its first
  // step.
  void CallPartBody(
      mir::Builder block, mir::CallableId body,
      std::optional<mir::ExprId> value, const Handed& selection,
      const Handed& sink);

  // Appends to `frame`'s block `taken` where the reading the unit was built
  // under takes the part the selection names, handed where its positions start
  // and how many are asked for, and an answer of why not otherwise; the
  // selection is settled into the settler first.
  void WhereTaken(
      const WalkFrame& frame, const HeldStorage& storage,
      std::span<const Handed> given,
      const std::function<void(const WalkFrame&, const TakenPart&)>& taken);

  void Answer(mir::Builder block, support::TakeoverAnswer what);

  [[nodiscard]] auto Unit() const -> mir::CompilationUnit& {
    return owner_->Unit();
  }
  [[nodiscard]] auto ValueType() const -> mir::TypeId {
    return owner_->TranslateType(value_);
  }

  UnitLowerer* owner_;
  hir::TypeId value_;
  mir::TypeId storage_;
  // Whether the storage is a net's, which only its drivers give a value.
  bool driven_;
};

auto OperationsBuilder::Body(
    bool takes_storage, std::vector<mir::TypeId> handed,
    std::optional<support::TakeoverAnswer> otherwise, const Fill& fill)
    -> mir::CallableCode {
  mir::CompilationUnit& unit = Unit();
  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  CallableBindings bindings(unit, code);
  const mir::TypeId untyped = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = unit.builtins.void_type,
          .ownership = mir::PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kMutable}});
  const mir::TypeId typed = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = storage_,
          .ownership = mir::PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kMutable}});
  std::optional<mir::LocalId> storage;
  if (takes_storage) {
    storage = bindings.DeclareAnonymous(untyped);
    code.params.push_back(*storage);
  }
  std::vector<Handed> given;
  given.reserve(handed.size());
  for (const mir::TypeId type : handed) {
    given.push_back(
        Handed{.local = bindings.DeclareAnonymous(type), .type = type});
    code.params.push_back(given.back().local);
  }
  // No statement of the design makes what the reader asks for, so what fails
  // in it is reported where the reader's own call was made.
  DeclareCallerLocation(unit, true, bindings, code, code.params);
  code.result_type = otherwise.has_value() ? unit.builtins.machine_int64
                                           : unit.builtins.void_type;
  WalkFrame frame;
  frame.bindings = &bindings;
  frame.current_block = &code.Body();
  std::optional<HeldStorage> held;
  if (storage.has_value()) {
    mir::Builder block = frame.Builder();
    held = HeldStorage{
        .at = DeclareLocal(
            frame,
            block.Add(
                mir::Expr{
                    .data =
                        mir::CastExpr{
                            .operand = block.ReadLocal(*storage, untyped)},
                    .type = typed})),
        .pointer = typed,
        .storage = storage_};
  }
  fill(frame, held, given);
  if (otherwise.has_value()) {
    Answer(frame.Builder(), *otherwise);
  }
  return code;
}

void OperationsBuilder::CallPartBody(
    mir::Builder block, mir::CallableId body, std::optional<mir::ExprId> value,
    const Handed& selection, const Handed& sink) {
  std::vector<mir::ExprId> arguments;
  if (value.has_value()) arguments.push_back(*value);
  arguments.push_back(selection.ReadIn(block));
  arguments.push_back(mir::BuildMachineIntLiteral(Unit(), block, 0));
  arguments.push_back(sink.ReadIn(block));
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = mir::CallableTarget{.callable = body}},
                  std::move(arguments), Unit().builtins.void_type))});
}

void OperationsBuilder::Answer(
    mir::Builder block, support::TakeoverAnswer what) {
  block.AppendStmt(
      mir::ReturnStmt{
          .value = mir::BuildMachineIntLiteral(
              Unit(), block, static_cast<std::int64_t>(what))});
}

// A net's selection settles nothing, since a reader reaches a net only through
// what it shows.
auto OperationsBuilder::Settle() -> mir::CallableCode {
  return Body(
      false,
      {mir::LibraryTypeOf(Unit().types, support::LibraryDecl::kSelection),
       mir::LibraryTypeOf(
           Unit().types, support::LibraryDecl::kSelectionSettler)},
      std::nullopt,
      [&](const WalkFrame& frame, const std::optional<HeldStorage>&,
          std::span<const Handed> given) {
        if (driven_) return;
        CallPartBody(
            frame.Builder(), PartBodyOf(*owner_, value_, PartBody::kSettle),
            std::nullopt, given[0], given[1]);
      });
}

// What the storage shows -- a variable's value, what a net resolves to, what a
// port's binding holds -- handed to the reading body of its type by
// reference.
auto OperationsBuilder::Read() -> mir::CallableCode {
  return Body(
      true,
      {mir::LibraryTypeOf(Unit().types, support::LibraryDecl::kSelection),
       mir::LibraryTypeOf(
           Unit().types, support::LibraryDecl::kValueSerializer)},
      std::nullopt,
      [&](const WalkFrame& frame, const std::optional<HeldStorage>& storage,
          std::span<const Handed> given) {
        mir::CompilationUnit& unit = Unit();
        mir::Builder block = frame.Builder();
        const mir::TypeId value = ValueType();
        const mir::ExprId shown = PathAsPlace(
            unit, block,
            AccessPath{
                .owner = storage->PlaceIn(unit.types, block), .descent = {}});
        const mir::ExprId borrowed = block.Add(
            mir::Expr{
                .data = mir::BorrowExpr{.operand = shown},
                .type = unit.types.Intern(
                    mir::Type{mir::ReferenceType{
                        .referent = value,
                        .mutability = support::Mutability::kReadOnly}})});
        CallPartBody(
            block, PartBodyOf(*owner_, value_, PartBody::kRead), borrowed,
            given[0], given[1]);
      });
}

// A write lands as the design's own write through a reference to the variable
// does; a `ref` port's storage holds the reference it is bound to, which lends
// the one it holds (LRM 13.5.2). A variable a continuous assignment drives may
// be kept in one place with what the assignment gives it, and the write is of
// that variable alone, so it is kept apart first (LRM 38.34, 10.3.2). A net is
// written only by its drivers.
auto OperationsBuilder::Write() -> mir::CallableCode {
  return Body(
      true,
      {mir::LibraryTypeOf(Unit().types, support::LibraryDecl::kSelection),
       mir::LibraryTypeOf(
           Unit().types, support::LibraryDecl::kValueDeserializer)},
      std::nullopt,
      [&](const WalkFrame& frame, const std::optional<HeldStorage>& storage,
          std::span<const Handed> given) {
        if (driven_) return;
        mir::CompilationUnit& unit = Unit();
        mir::Builder block = frame.Builder();
        if (unit.types.Get(storage_).Defines(support::BuiltinFn::kUnshare)) {
          block.AppendStmt(
              mir::ExprStmt{
                  .expr = block.Add(
                      mir::MakeCallExpr(
                          mir::Direct{.target = support::BuiltinFn::kUnshare},
                          {block.AsValue(
                              unit.types, storage->PlaceIn(unit.types, block))},
                          unit.builtins.void_type))});
        }
        const mir::ExprId reference = ConvertToType(
            unit, block,
            PathReference(
                unit, block,
                AccessPath{
                    .owner = storage->PlaceIn(unit.types, block),
                    .descent = {}}),
            mir::VariableReferenceTo(
                unit.types, support::LibraryDecl::kVariableReference,
                ValueType(), support::Mutability::kMutable));
        CallPartBody(
            block, PartBodyOf(*owner_, value_, PartBody::kWrite), reference,
            given[0], given[1]);
      });
}

// A force from foreign code is a procedural force (LRM 38.34, 10.6.2): it
// takes over, at the force's level, the positions of the part a selection
// names that the reader handed -- counted from the first of that part, in the
// part's own numbering -- and drives them the value handed, once; a release
// ends that takeover there. Each answers what it came to as the reading the
// unit was built under has it. Under the standard's, only a whole variable is
// taken, and anything less is forbidden. Under the reading that takes a part
// of a variable, a part lying at a fixed position is taken there, and one lying
// at none answers that it is not yet carried out.
void OperationsBuilder::WhereTaken(
    const WalkFrame& frame, const HeldStorage& storage,
    std::span<const Handed> given,
    const std::function<void(const WalkFrame&, const TakenPart&)>& taken) {
  if (driven_) return;
  mir::CompilationUnit& unit = Unit();
  const bool takes_parts = support::TakesParts(owner_->Hir().force_targets);
  // Under the standard's reading only a whole variable holding a value is
  // taken; under the one taking parts, any variable something of which holds
  // one.
  if (!takes_parts && !TakesAWrittenValue(*owner_, value_)) {
    Answer(frame.Builder(), support::TakeoverAnswer::kForbidden);
    return;
  }
  if (!HasWrittenPart(*owner_, value_)) return;
  const Handed& selection = given[0];
  const Handed& settler = given[1];
  const Handed& within = given[2];
  const Handed& count = given[3];
  // The whole variable's takeover, built where `at` stands.
  const auto held_at = [&](const WalkFrame& at) -> std::optional<TakenPart> {
    auto held = TakeoverPart(
        unit, at,
        AccessPath{
            .owner = storage.PlaceIn(unit.types, at.Builder()), .descent = {}},
        source::SpanId{});
    if (!held) return std::nullopt;
    return *held;
  };
  mir::Builder block = frame.Builder();
  const std::optional<TakenPart> held = held_at(frame);
  if (!held.has_value()) return;
  CallPartBody(
      block, PartBodyOf(*owner_, value_, PartBody::kSettle), std::nullopt,
      selection, settler);
  // Each test is kept in a local of this block, which the nested tests read,
  // since a block names only its own expressions.
  const auto holds = [&](mir::ExprId test) {
    return DeclareLocal(frame, test);
  };
  const mir::TypeId machine_int = unit.builtins.machine_int64;
  const auto zero = [&](mir::Builder at) {
    return mir::BuildMachineIntLiteral(unit, at, 0);
  };
  std::vector<mir::LocalId> tests;
  if (takes_parts) {
    tests.push_back(holds(block.Add(
        mir::MakeCallExpr(
            mir::Direct{
                .target = support::BuiltinFn::kSettledFixed,
                .receiver = settler.PlaceIn(block)},
            {}, unit.builtins.machine_bool))));
  } else {
    const auto equal = [&](mir::ExprId lhs, mir::ExprId rhs) {
      return holds(
          mir::BuildMachineIntComparison(
              unit, block, mir::BinaryOp::kEquality, lhs, rhs));
    };
    tests.push_back(equal(
        block.Add(
            mir::MakeCallExpr(
                mir::Direct{
                    .target = support::BuiltinFn::kSelectionDepth,
                    .receiver = selection.PlaceIn(block)},
                {}, machine_int)),
        zero(block)));
    tests.push_back(equal(within.ReadIn(block), zero(block)));
    tests.push_back(equal(count.ReadIn(block), held->count));
  }
  mir::Block innermost;
  const WalkFrame at = frame.WithBlock(&innermost);
  mir::Builder taking = at.Builder();
  const std::optional<TakenPart> whole = held_at(at);
  taken(
      at, TakenPart{
              .holder = whole->holder,
              .first = mir::BuildMachineIntBinary(
                  unit, taking, mir::BinaryOp::kAdd,
                  taking.Add(
                      mir::MakeCallExpr(
                          mir::Direct{
                              .target = support::BuiltinFn::kSettledPositions,
                              .receiver = settler.PlaceIn(taking)},
                          {}, machine_int)),
                  within.ReadIn(taking)),
              .count = count.ReadIn(taking)});
  Answer(taking, support::TakeoverAnswer::kTaken);
  // The tests, innermost first, each the whole of the block the one around it
  // takes.
  mir::Block then = std::move(innermost);
  for (const mir::LocalId test : std::views::reverse(tests)) {
    mir::Block tested;
    mir::Builder inner = frame.WithBlock(&tested).Builder();
    inner.AppendStmt(
        mir::IfStmt{
            .condition = inner.ReadLocal(test, unit.builtins.machine_bool),
            .then_scope = inner.AddScope(std::move(then)),
            .else_scope = std::nullopt});
    then = std::move(tested);
  }
  block.AppendStmt(mir::BlockStmt{.scope = block.AddScope(std::move(then))});
  Answer(
      block, takes_parts ? support::TakeoverAnswer::kNotCarriedOut
                         : support::TakeoverAnswer::kForbidden);
}

// The value driven is one of the variable's type holding the value handed
// where the part lies, written there by the writing body of that type into a
// copy of what the variable holds, as the design's own force of a part drives
// the whole with the part written into it; the takeover reads none of the
// copy's other positions.
auto OperationsBuilder::Force() -> mir::CallableCode {
  mir::CompilationUnit& unit = Unit();
  const mir::TypeId machine_int = unit.builtins.machine_int64;
  return Body(
      true,
      {mir::LibraryTypeOf(unit.types, support::LibraryDecl::kSelection),
       mir::LibraryTypeOf(unit.types, support::LibraryDecl::kSelectionSettler),
       machine_int, machine_int,
       mir::LibraryTypeOf(
           unit.types, support::LibraryDecl::kValueDeserializer)},
      support::TakeoverAnswer::kNotCarriedOut,
      [&](const WalkFrame& frame, const std::optional<HeldStorage>& storage,
          std::span<const Handed> given) {
        WhereTaken(
            frame, *storage, given,
            [&](const WalkFrame& at, const TakenPart& part) {
              mir::Builder block = at.Builder();
              const mir::TypeId held = ValueType();
              const mir::LocalId driven = DeclareLocal(
                  at, PathValue(
                          unit, block,
                          AccessPath{.owner = part.holder, .descent = {}}));
              CallPartBody(
                  block, PartBodyOf(*owner_, value_, PartBody::kWrite),
                  PathReference(
                      unit, block,
                      AccessPath{
                          .owner = block.LocalPlace(driven, held),
                          .descent = {}}),
                  given[0], given[4]);
              const mir::ExprId generation = block.Add(
                  mir::MakeBeginTakeoverCallExpr(
                      part.holder,
                      LevelOperand(unit, block, support::TakeoverLevel::kForce),
                      part.first, part.count, machine_int));
              block.AppendStmt(
                  mir::ExprStmt{
                      .expr = block.Add(
                          mir::MakeDriveTakeoverCallExpr(
                              part.holder,
                              LevelOperand(
                                  unit, block, support::TakeoverLevel::kForce),
                              generation, block.ReadLocal(driven, held),
                              unit.builtins.machine_bool))});
            });
      });
}

auto OperationsBuilder::Release() -> mir::CallableCode {
  mir::CompilationUnit& unit = Unit();
  const mir::TypeId machine_int = unit.builtins.machine_int64;
  return Body(
      true,
      {mir::LibraryTypeOf(unit.types, support::LibraryDecl::kSelection),
       mir::LibraryTypeOf(unit.types, support::LibraryDecl::kSelectionSettler),
       machine_int, machine_int},
      support::TakeoverAnswer::kNotCarriedOut,
      [&](const WalkFrame& frame, const std::optional<HeldStorage>& storage,
          std::span<const Handed> given) {
        WhereTaken(
            frame, *storage, given,
            [&](const WalkFrame& at, const TakenPart& part) {
              mir::Builder block = at.Builder();
              block.AppendStmt(
                  mir::ExprStmt{
                      .expr = block.Add(
                          mir::MakeEndTakeoverCallExpr(
                              part.holder,
                              LevelOperand(
                                  unit, block, support::TakeoverLevel::kForce),
                              part.first, part.count,
                              unit.builtins.void_type))});
            });
      });
}

// The trigger a wait for a change of the storage enrols: through what a net
// shows and what a port is bound to, following a force (LRM 9.4.2, 10.6.2).
auto OperationsBuilder::Subscribe() -> mir::CallableCode {
  return Body(
      true,
      {mir::LibraryTypeOf(Unit().types, support::LibraryDecl::kSubscriber)},
      std::nullopt,
      [&](const WalkFrame& frame, const std::optional<HeldStorage>& storage,
          std::span<const Handed> given) {
        mir::CompilationUnit& unit = Unit();
        mir::Builder block = frame.Builder();
        const mir::ExprId trigger = BuildStorageChangeTrigger(
            unit, frame, block, storage->PlaceIn(unit.types, block));
        block.AppendStmt(
            mir::ExprStmt{
                .expr = block.Add(
                    mir::MakeCallExpr(
                        mir::Direct{
                            .target = support::BuiltinFn::kSubscribe,
                            .receiver = given[0].PlaceIn(block)},
                        {trigger}, unit.builtins.void_type))});
      });
}

}  // namespace

auto DataObjectOperationsOf(
    UnitLowerer& owner, hir::TypeId declared, mir::TypeId storage)
    -> mir::DataObjectOperations {
  const hir::TypeId value = CanonicalTypeUpToBounds(owner, declared);
  auto& known = owner.DataObjectOperationsByType();
  if (const auto found = known.find({value, storage}); found != known.end()) {
    return found->second;
  }
  mir::CompilationUnit& unit = owner.Unit();
  const mir::DataObjectOperations ids{
      .settle = unit.TakeNamespaceCallable(),
      .read = DataObjectReadOf(owner, value, storage),
      .write = unit.TakeNamespaceCallable(),
      .force = unit.TakeNamespaceCallable(),
      .release = unit.TakeNamespaceCallable(),
      .subscribe = unit.TakeNamespaceCallable()};
  known.emplace(std::pair{value, storage}, ids);
  OperationsBuilder builder(owner, value, storage);
  unit.StateCallable(ids.settle, builder.Settle());
  unit.StateCallable(ids.write, builder.Write());
  unit.StateCallable(ids.force, builder.Force());
  unit.StateCallable(ids.release, builder.Release());
  unit.StateCallable(ids.subscribe, builder.Subscribe());
  return ids;
}

auto DataObjectReadOf(
    UnitLowerer& owner, hir::TypeId declared, mir::TypeId storage)
    -> mir::CallableId {
  const hir::TypeId value = CanonicalTypeUpToBounds(owner, declared);
  return owner.GetOrCreateCallable(
      owner.DataObjectReadsByType(), std::pair{value, storage},
      [&] { return OperationsBuilder(owner, value, storage).Read(); });
}

}  // namespace lyra::lowering::hir_to_mir
