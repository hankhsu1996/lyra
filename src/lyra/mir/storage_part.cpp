#include "lyra/mir/storage_part.hpp"

#include <algorithm>
#include <functional>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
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

namespace {

// A walk over one value, gathering each thing it depends on staying alive.
class RetainedWalk {
 public:
  RetainedWalk(
      const CompilationUnit& unit,
      const std::function<std::optional<LocalDeclaration>(LocalId)>& declared)
      : unit_(&unit), declared_(&declared) {
  }

  // What `id` of `in` depends on: the storage it names, where it is a place,
  // and what its value refers into otherwise.
  void Retains(const Block& in, ExprId id, bool chosen) {
    if (IsPlace(in.exprs.Get(id).data)) {
      LiesIn(in, id, chosen);
    } else {
      ValueOf(in, id, chosen);
    }
  }

  auto Found() && -> std::vector<Retained> {
    return std::move(found_);
  }

 private:
  // What the storage the place `place` of `in` names lies in: a local, the
  // whole a part is taken on, or what is reached through the pointer it
  // opens. Every other name is of storage that is no value's to end.
  void LiesIn(const Block& in, ExprId place, bool chosen) {
    const ExprData& data = in.exprs.Get(place).data;
    if (const std::optional<LocalId> local = ReferencedLocal(data)) {
      found_.push_back(
          Retained{.root = StorageOfLocal{.local = *local}, .chosen = chosen});
      return;
    }
    if (const auto* field = std::get_if<FieldAccessExpr>(&data)) {
      Within(in, field->receiver, chosen);
    } else if (const auto* slice = std::get_if<SliceExpr>(&data)) {
      Within(in, slice->receiver, chosen);
    } else if (const auto* element = std::get_if<IndexExpr>(&data)) {
      Within(in, element->receiver, chosen);
    } else if (const auto* deref = std::get_if<DerefExpr>(&data)) {
      Reached(in, deref->pointer, chosen);
    }
  }

  // What `whole`, a node of `in` something lies in, is: storage where it is a
  // place, and a value made here otherwise.
  void Within(const Block& in, ExprId whole, bool chosen) {
    if (IsPlace(in.exprs.Get(whole).data)) {
      LiesIn(in, whole, chosen);
    } else {
      Made(in, whole, chosen);
    }
  }

  // What is reached through `through`, a node of `in` that a dereference
  // opens or a call is entered on: what a value referring without owning
  // refers into, and what keeps what any other value holds -- an owning
  // pointer what it points to, a managed reference its object while it is
  // referenced, a value its own contents. An unmanaged reference names an
  // object whose lifetime is its own, and a value naming storage kept
  // elsewhere names what the run keeps, so nothing is reached through either.
  void Reached(const Block& in, ExprId through, bool chosen) {
    const Type& type = unit_->types.Get(in.exprs.Get(through).type);
    if (type.RefersWithoutOwning()) {
      Referent(in, through, chosen);
    } else if (!type.Is<UnmanagedRefType>() && !type.NamesStorageElsewhere()) {
      Keeper(in, through, chosen);
    }
  }

  // What the value of `reference`, a node of `in` of a type referring without
  // owning, refers into.
  void Referent(const Block& in, ExprId reference, bool chosen) {
    if (IsPlace(in.exprs.Get(reference).data)) {
      ReadOut(in, reference, chosen);
    } else {
      ValueOf(in, reference, chosen);
    }
  }

  // What keeps what `owner`, a node of `in`, holds: the storage it is read out
  // of, through any cast it is made by, since a read takes the value as it
  // lies there -- followed into what initialized a local whose declaration is
  // answered -- and otherwise the value made here it is.
  void Keeper(const Block& in, ExprId owner, bool chosen) {
    ExprId under = owner;
    while (const auto* cast =
               std::get_if<CastExpr>(&in.exprs.Get(under).data)) {
      under = cast->operand;
    }
    const ExprData& data = in.exprs.Get(under).data;
    if (IsPlace(data)) {
      LiesIn(in, under, chosen);
      return;
    }
    const auto* read = std::get_if<CopyExpr>(&data);
    if (read == nullptr) {
      Made(in, owner, chosen);
      return;
    }
    if (const std::optional<LocalId> local =
            ReferencedLocal(in.exprs.Get(read->place).data)) {
      if (const std::optional<LocalDeclaration> declaration =
              (*declared_)(*local)) {
        Keeper(*declaration->block, declaration->init, chosen);
        return;
      }
    }
    LiesIn(in, read->place, chosen);
  }

  // What a reference read out of the place `place` of `in` refers to: what
  // initialized the local it is read out of, where that is followed.
  void ReadOut(const Block& in, ExprId place, bool chosen) {
    const std::optional<LocalId> local =
        ReferencedLocal(in.exprs.Get(place).data);
    if (!local.has_value()) {
      return;
    }
    if (const std::optional<LocalDeclaration> declaration =
            (*declared_)(*local)) {
      Retains(*declaration->block, declaration->init, chosen);
    }
  }

  // A value made by the node `node` of `in`. One that lies in storage already
  // -- a read of a place taking the value as it lies, a constant, what an
  // execution completed with -- is that storage's.
  void Made(const Block& in, ExprId node, bool chosen) {
    if (!ValueLiesInStorage(in, node)) {
      found_.push_back(
          Retained{
              .root = ValueMadeAt{.block = &in, .node = node},
              .chosen = chosen});
      return;
    }
    if (const auto* read = std::get_if<CopyExpr>(&in.exprs.Get(node).data)) {
      LiesIn(in, read->place, chosen);
    }
  }

  // What the answer of `call`, a node of `in` answering a value that refers,
  // refers into. One entered on nothing refers into what its arguments do,
  // one answered into what it is entered on lies there, and any other refers
  // into what is reached through what it is entered on, as Rust's elision
  // ties a method's answer to `&self`.
  void Answered(const Block& in, const CallExpr& call, bool chosen) {
    const std::optional<ExprId> receiver = CalleeReceiver(call.callee);
    if (!receiver.has_value()) {
      for (const ExprId argument : call.arguments) {
        Retains(in, argument, chosen);
      }
    } else if (AnswersReferenceIntoReceiver(call)) {
      Within(in, *receiver, chosen);
    } else {
      Reached(in, *receiver, chosen);
    }
  }

  // What the value `id` of `in` refers into. A value owning what it holds
  // refers into nothing, so a read and a call stop there.
  void ValueOf(const Block& in, ExprId id, bool chosen) {
    const Expr& expr = in.exprs.Get(id);
    const bool refers = unit_->types.Get(expr.type).RefersWithoutOwning();
    const auto each = [&](const auto& operands, const auto& of) {
      for (const auto& operand : operands) {
        Retains(in, of(operand), chosen);
      }
    };
    const auto itself = [](ExprId operand) { return operand; };
    std::visit(
        Overloaded{
            [&](const BorrowExpr& borrow) {
              Within(in, borrow.operand, chosen);
            },
            [&](const AddressOfExpr& address) {
              LiesIn(in, address.operand, chosen);
            },
            [&](const CopyExpr& read) {
              if (refers) {
                ReadOut(in, read.place, chosen);
              }
            },
            [&](const MoveExpr& move) {
              if (refers) {
                ReadOut(in, move.operand, chosen);
              }
            },
            [&](const CallExpr& call) {
              if (refers) {
                Answered(in, call, chosen);
              }
            },
            [&](const CastExpr& cast) { Retains(in, cast.operand, chosen); },
            [&](const CompositeExpr& composite) {
              each(composite.parts, itself);
            },
            [&](const TaggedUnionExpr& u) { Retains(in, u.value, chosen); },
            [&](const ClosureExpr& closure) {
              each(closure.field_inits, [](const FieldInit& init) {
                return init.value;
              });
            },
            [&](const ConditionalExpr& choice) {
              Retains(in, choice.then_value, true);
              Retains(in, choice.else_value, true);
            },
            [&](const BlockExpr& steps) {
              Retains(in.child_scopes.Get(steps.scope), steps.value, true);
            },
            // What else a value can be refers into nothing: a literal, an
            // operator's or a new-expression's result, a suspension's
            // completion, a discriminant; a place is reached as storage.
            [](const StringLiteral&) {},
            [](const NullLiteral&) {},
            [](const MachineBoolLiteral&) {},
            [](const MachineIntLiteral&) {},
            [](const FloatingLiteral&) {},
            [](const ReferenceExpr&) {},
            [](const UnaryExpr&) {},
            [](const BinaryExpr&) {},
            [](const AssignExpr&) {},
            [](const NewExpr&) {},
            [](const DerefExpr&) {},
            [](const DiscriminantExpr&) {},
            [](const FieldAccessExpr&) {},
            [](const SliceExpr&) {},
            [](const IndexExpr&) {},
            [](const AwaitExpr&) {},
            [](const WaitExpr&) {},
        },
        expr.data);
  }

  const CompilationUnit* unit_;
  const std::function<std::optional<LocalDeclaration>(LocalId)>* declared_;
  std::vector<Retained> found_;
};

}  // namespace

auto RetainedBy(
    const CompilationUnit& unit, const Block& in, ExprId value,
    const std::function<std::optional<LocalDeclaration>(LocalId)>& declared)
    -> std::vector<Retained> {
  RetainedWalk walk(unit, declared);
  walk.Retains(in, value, false);
  return std::move(walk).Found();
}

}  // namespace lyra::mir
