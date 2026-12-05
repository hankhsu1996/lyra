#include "lyra/mir/storage_part.hpp"

#include <algorithm>
#include <optional>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local_ref.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::mir {

auto SelectionOf(const CallExpr& call)
    -> std::optional<support::PartSelection> {
  const std::optional<support::BuiltinFn> fn = DirectBuiltinFn(call);
  if (!fn.has_value()) {
    return std::nullopt;
  }
  return support::RuntimeEntryOf(*fn).selects;
}

auto SelectedFrom(const Block& block, ExprId target) -> std::optional<ExprId> {
  const auto* part = std::get_if<CallExpr>(&block.exprs.Get(target).data);
  if (part == nullptr || !SelectionOf(*part).has_value()) {
    return std::nullopt;
  }
  return CalleeReceiver(part->callee);
}

auto AnswersReferenceIntoReceiver(const CallExpr& call) -> bool {
  const std::optional<support::BuiltinFn> fn = DirectBuiltinFn(call);
  if (!fn.has_value()) {
    return false;
  }
  switch (support::RuntimeEntryOf(*fn).answer) {
    case support::EntryAnswer::kReadOnlyReferenceIntoTheReceiver:
    case support::EntryAnswer::kMutableReferenceIntoTheReceiver:
      return true;
    case support::EntryAnswer::kNewValue:
    case support::EntryAnswer::kReferenceToContents:
    case support::EntryAnswer::kReferenceToSampledContents:
      return false;
  }
  throw InternalError("mir: unknown entry answer");
}

auto AnswersMutableReferenceIntoReceiver(const CallExpr& call) -> bool {
  const std::optional<support::BuiltinFn> fn = DirectBuiltinFn(call);
  if (!fn.has_value()) {
    return false;
  }
  switch (support::RuntimeEntryOf(*fn).answer) {
    case support::EntryAnswer::kMutableReferenceIntoTheReceiver:
      return true;
    case support::EntryAnswer::kReadOnlyReferenceIntoTheReceiver:
    case support::EntryAnswer::kNewValue:
    case support::EntryAnswer::kReferenceToContents:
    case support::EntryAnswer::kReferenceToSampledContents:
      return false;
  }
  throw InternalError("mir: unknown entry answer");
}

auto BindsReference(const TypePool& types, const CallExpr& call, TypeId type)
    -> bool {
  return std::holds_alternative<Construct>(call.callee) &&
         !call.arguments.empty() &&
         types.Get(type).IsDeclaredBy(support::LibraryDecl::kVariableReference);
}

namespace {

auto Wider(PlaceKind a, PlaceKind b) -> PlaceKind {
  return std::max(a, b);
}

// Whether a value of `type` is a uniquely owning pointer, whose pointee nothing
// reaches but through it.
auto IsBox(const TypePool& types, TypeId type) -> bool {
  const auto* pointer = types.Get(type).As<PointerType>();
  if (pointer == nullptr) {
    return false;
  }
  switch (pointer->ownership) {
    case PointerOwnership::kUnique:
      return true;
    case PointerOwnership::kShared:
    case PointerOwnership::kBorrowed:
      return false;
  }
  throw InternalError("mir: a pointer owns its pointee in no known way");
}

// The kind of a part of a value of `aggregate`: a tagged union's member has no
// address of its own, and any other part -- an untagged union's one part being
// its storage -- is ordinary (LRM 7.3).
auto KindOfAPart(const CompilationUnit& unit, TypeId aggregate) -> PlaceKind {
  const std::optional<RecordKind> kind = RecordKindOf(unit, aggregate);
  if (!kind.has_value()) {
    return PlaceKind::kOrdinary;
  }
  switch (*kind) {
    case RecordKind::kStruct:
    case RecordKind::kUnion:
      return PlaceKind::kOrdinary;
    case RecordKind::kTaggedUnion:
      return PlaceKind::kNoAddress;
  }
  throw InternalError("mir: unknown record kind");
}

// The kind of the part a call answering a place designated within a write
// designates: the kind of the part designated before it, widened by the kind
// of a part of what that designates, as a field step widens its receiver's.
// The whole a write was opened on is ordinary.
auto KindDesignated(
    const CompilationUnit& unit, const Block& block, ExprId designation)
    -> PlaceKind {
  const std::optional<ExprId> within = SelectedFrom(block, designation);
  if (!within.has_value()) {
    return PlaceKind::kOrdinary;
  }
  const Type& designated = unit.types.Get(block.exprs.Get(*within).type);
  if (designated.DereferenceReaches() !=
      support::DereferenceReaches::kLanding) {
    throw InternalError(
        "mir: a step within a write is taken on no designation -- please "
        "report this as a bug");
  }
  return Wider(
      KindDesignated(unit, block, *within),
      KindOfAPart(unit, designated.ValueType()));
}

// What `deref` opens part of: the receiver of the call it dereferences, where
// that call answers a reference into its receiver, and nothing otherwise.
auto WholeAnsweredInto(const Block& block, const DerefExpr& deref)
    -> std::optional<ExprId> {
  const auto* call =
      std::get_if<CallExpr>(&block.exprs.Get(deref.pointer).data);
  if (call == nullptr || !AnswersReferenceIntoReceiver(*call)) {
    return std::nullopt;
  }
  const std::optional<ExprId> whole = CalleeReceiver(call->callee);
  if (!whole.has_value()) {
    throw InternalError(
        "mir: a reference into a receiver is taken on one, and this call "
        "names none -- please report this as a bug");
  }
  return whole;
}

// The node whose value `id` is part of; any other node is its own.
auto CompleteObjectOf(const Block& block, ExprId id) -> ExprId {
  const ExprData& data = block.exprs.Get(id).data;
  if (const auto* field = std::get_if<FieldAccessExpr>(&data)) {
    return CompleteObjectOf(block, field->receiver);
  }
  if (const auto* slice = std::get_if<SliceExpr>(&data)) {
    return CompleteObjectOf(block, slice->receiver);
  }
  if (const auto* element = std::get_if<IndexExpr>(&data)) {
    return CompleteObjectOf(block, element->receiver);
  }
  if (const auto* deref = std::get_if<DerefExpr>(&data)) {
    if (const std::optional<ExprId> whole = WholeAnsweredInto(block, *deref)) {
      return CompleteObjectOf(block, *whole);
    }
  }
  return id;
}

}  // namespace

auto KindOfPlace(const CompilationUnit& unit, const Block& block, ExprId place)
    -> PlaceKind {
  const ExprData& data = block.exprs.Get(place).data;
  // Bits of a value lie at no address of their own: a run of them starts
  // wherever its start says, inside the storage the value lies in.
  if (std::holds_alternative<SliceExpr>(data)) {
    return PlaceKind::kNoAddress;
  }
  if (const auto* element = std::get_if<IndexExpr>(&data)) {
    return KindOfPlace(unit, block, element->receiver);
  }
  if (const auto* field = std::get_if<FieldAccessExpr>(&data)) {
    const PlaceKind receiver = KindOfPlace(unit, block, field->receiver);
    return Wider(
        receiver, KindOfAPart(unit, block.exprs.Get(field->receiver).type));
  }
  if (const auto* deref = std::get_if<DerefExpr>(&data)) {
    const mir::Type& pointer =
        unit.types.Get(block.exprs.Get(deref->pointer).type);
    if (pointer.DereferenceReaches() == support::DereferenceReaches::kLanding) {
      return KindDesignated(unit, block, deref->pointer);
    }
    const std::optional<ExprId> whole = WholeAnsweredInto(block, *deref);
    return whole.has_value() ? KindOfPlace(unit, block, *whole)
                             : PlaceKind::kOrdinary;
  }
  return PlaceKind::kOrdinary;
}

auto HasAnAddressOfItsOwn(
    const CompilationUnit& unit, const Block& block, ExprId place) -> bool {
  switch (KindOfPlace(unit, block, place)) {
    case PlaceKind::kOrdinary:
      return true;
    case PlaceKind::kNoAddress:
      return false;
  }
  throw InternalError("mir: a place of no known kind");
}

auto Borrow(const CompilationUnit& unit, Builder block, ExprId operand)
    -> ExprId {
  ExprId object = operand;
  if (const auto* read = std::get_if<CopyExpr>(&block.Get(operand).data);
      read != nullptr && ValueLiesInStorage(block.Body(), operand)) {
    object = read->place;
  } else if (std::holds_alternative<SliceExpr>(block.Get(operand).data)) {
    object = block.Read(operand);
  }
  return block.Add(
      Expr{
          .data = BorrowExpr{.operand = object},
          .type = unit.types.Intern(
              Type{ReferenceType{
                  .referent = block.Get(object).type,
                  .mutability = support::Mutability::kReadOnly}})});
}

auto BaseOfPlace(const TypePool& types, const Block& block, ExprId place)
    -> std::optional<PlaceBase> {
  const ExprData& data = block.exprs.Get(place).data;
  if (const auto* slice = std::get_if<SliceExpr>(&data)) {
    return BaseOfPlace(types, block, slice->receiver);
  }
  if (const auto* element = std::get_if<IndexExpr>(&data)) {
    return BaseOfPlace(types, block, element->receiver);
  }
  if (const auto* field = std::get_if<FieldAccessExpr>(&data)) {
    if (std::optional<PlaceBase> base =
            BaseOfPlace(types, block, field->receiver)) {
      return base;
    }
    if (const auto* captured = std::get_if<ClosureFieldTarget>(&field->field)) {
      return *captured;
    }
    return std::nullopt;
  }
  if (const auto* deref = std::get_if<DerefExpr>(&data)) {
    const Expr& pointer = block.exprs.Get(deref->pointer);
    if (!IsBox(types, pointer.type)) {
      return std::nullopt;
    }
    // The box opened where it lies, or read out of where it lies.
    const auto* read = std::get_if<CopyExpr>(&pointer.data);
    return BaseOfPlace(
        types, block, read != nullptr ? read->place : deref->pointer);
  }
  if (const auto* named = std::get_if<ReferenceExpr>(&data)) {
    if (const auto* local = std::get_if<LocalRef>(&named->target)) {
      return local->var;
    }
    if (const auto* constant = std::get_if<ConstantRef>(&named->target)) {
      return constant->constant;
    }
  }
  return std::nullopt;
}

auto WholeValueAt(const TypePool& types, const Block& block, ExprId place)
    -> std::optional<WholeValue> {
  const ExprData& data = block.exprs.Get(place).data;
  if (const std::optional<LocalId> local = ReferencedLocal(data)) {
    return WholeValue{.local = *local, .held_in = HeldIn::kTheLocal};
  }
  const auto* deref = std::get_if<DerefExpr>(&data);
  if (deref == nullptr) {
    return std::nullopt;
  }
  const Expr& owner = block.exprs.Get(deref->pointer);
  const std::optional<LocalId> local = ReferencedLocal(owner.data);
  if (!local.has_value() || !IsBox(types, owner.type)) {
    return std::nullopt;
  }
  return WholeValue{.local = *local, .held_in = HeldIn::kItsBox};
}

auto NamesAConstant(const ExprData& data) -> bool {
  const auto* named = std::get_if<ReferenceExpr>(&data);
  return named != nullptr && std::holds_alternative<ConstantRef>(named->target);
}

auto ValueLiesInStorage(const Block& block, ExprId id) -> bool {
  const ExprData& data = block.exprs.Get(id).data;
  if (const auto* read = std::get_if<CopyExpr>(&data)) {
    return !std::holds_alternative<SliceExpr>(
        block.exprs.Get(read->place).data);
  }
  return IsPlace(data) || NamesAConstant(data) ||
         std::holds_alternative<AwaitExpr>(data);
}

auto WholeLiesInStorage(const Block& block, ExprId id) -> bool {
  return ValueLiesInStorage(block, CompleteObjectOf(block, id));
}

}  // namespace lyra::mir
