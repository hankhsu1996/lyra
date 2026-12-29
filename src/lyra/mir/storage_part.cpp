#include "lyra/mir/storage_part.hpp"

#include <algorithm>
#include <format>
#include <functional>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/closure.hpp"
#include "lyra/mir/closure_decl.hpp"
#include "lyra/mir/closure_signature.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/local_ref.hpp"
#include "lyra/mir/object_lifetime.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/movability.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::mir {

auto SelectedFrom(const Block& block, ExprId target) -> std::optional<ExprId> {
  const auto* part = std::get_if<CallExpr>(&block.exprs.Get(target).data);
  if (part == nullptr) {
    return std::nullopt;
  }
  const std::optional<support::BuiltinFn> fn = DirectBuiltinFn(*part);
  if (!fn.has_value() || !support::RuntimeEntryOf(*fn).selects_a_part) {
    return std::nullopt;
  }
  return CalleeReceiver(part->callee);
}

auto RequiredTagOf(const Expr& expr) -> std::optional<TagRequirement> {
  if (const auto* bits = std::get_if<SliceExpr>(&expr.data)) {
    return bits->required_tag;
  }
  const TagCheckedMemberTarget* member = nullptr;
  if (const auto* field = std::get_if<FieldAccessExpr>(&expr.data)) {
    member = std::get_if<TagCheckedMemberTarget>(&field->field);
  } else if (const auto* call = std::get_if<CallExpr>(&expr.data)) {
    const auto* direct = std::get_if<Direct>(&call->callee);
    if (direct != nullptr && direct->part.has_value()) {
      member = std::get_if<TagCheckedMemberTarget>(&*direct->part);
    }
  }
  if (member == nullptr) {
    return std::nullopt;
  }
  return TagInDiscriminant{.member = member->position};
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
  if (!designated.DereferencesToLanding()) {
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
    if (pointer.DereferencesToLanding()) {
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

namespace {

// The box the dereference `deref` of `block` opens, where it opens one: the
// box where it lies, or the place it is read out of.
auto BoxOpenedBy(
    const TypePool& types, const Block& block, const DerefExpr& deref)
    -> std::optional<ExprId> {
  const Expr& pointer = block.exprs.Get(deref.pointer);
  if (!IsBox(types, pointer.type)) {
    return std::nullopt;
  }
  const auto* read = std::get_if<CopyExpr>(&pointer.data);
  return read != nullptr ? read->place : deref.pointer;
}

}  // namespace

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
    const std::optional<ExprId> box = BoxOpenedBy(types, block, *deref);
    return box.has_value() ? BaseOfPlace(types, block, *box) : std::nullopt;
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

auto CaptureOf(const Block& block, ExprId place)
    -> std::optional<ClosureFieldTarget> {
  const ExprData& data = block.exprs.Get(place).data;
  if (const auto* field = std::get_if<FieldAccessExpr>(&data)) {
    if (const auto* captured = std::get_if<ClosureFieldTarget>(&field->field)) {
      return *captured;
    }
    return CaptureOf(block, field->receiver);
  }
  if (const auto* slice = std::get_if<SliceExpr>(&data)) {
    return CaptureOf(block, slice->receiver);
  }
  if (const auto* element = std::get_if<IndexExpr>(&data)) {
    return CaptureOf(block, element->receiver);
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
  const auto lies_at = [&](ExprId place) {
    return !std::holds_alternative<SliceExpr>(block.exprs.Get(place).data);
  };
  if (const auto* read = std::get_if<CopyExpr>(&data)) {
    return lies_at(read->place);
  }
  if (const auto* move = std::get_if<MoveExpr>(&data)) {
    return lies_at(move->operand);
  }
  return IsPlace(data) || NamesAConstant(data) ||
         std::holds_alternative<AwaitExpr>(data);
}

auto WholeLiesInStorage(const Block& block, ExprId id) -> bool {
  return ValueLiesInStorage(block, CompleteObjectOf(block, id));
}

namespace {

// Whether a value of `type` holds, somewhere in it, a value referring without
// owning -- itself, a component of a tuple, an element of a machine array, a
// capture of a closure, what a box holds -- and so depends on what that refers
// into, as a Rust type does that names a lifetime anywhere in it. A closure of
// no known type may capture anything, so it is taken to.
auto CarriesAReference(const CompilationUnit& unit, TypeId type) -> bool {
  const Type& t = unit.types.Get(type);
  if (t.IsReferenceOrPointerLike()) {
    return true;
  }
  const auto carries = [&](TypeId part) {
    return CarriesAReference(unit, part);
  };
  return t.Visit(
      Overloaded{
          [&](const TupleType& tuple) {
            return std::ranges::any_of(tuple.elements, carries);
          },
          [&](const MachineArrayType& run) { return carries(run.element); },
          [&](const PointerType& owner) { return carries(owner.pointee); },
          [&](const ClosureType& closure) {
            const ClosureDecl& declared = unit.GetClosure(closure.closure_id);
            return std::ranges::any_of(declared.field_order, [&](FieldId f) {
              return carries(declared.fields.Get(f).type);
            });
          },
          [](const ErasedCallableType&) { return true; },
          // Any other holds none: a value of the design holds a handle, which
          // holds a share, or an address of what lives for its own reasons;
          // and a reference, a view and a library type that is a pointer are
          // answered above.
          [](const IntegralType&) { return false; },
          [](const EnumType&) { return false; },
          [](const UnpackedArrayType&) { return false; },
          [](const RecordType&) { return false; },
          [](const RealType&) { return false; },
          [](const ManagedRefType&) { return false; },
          [](const UnmanagedRefType&) { return false; },
          [](const ObjectType&) { return false; },
          [](const LibraryType&) { return false; },
          [](const CoroutineType&) { return false; },
          [](const MachineCStringType&) { return false; },
          [](const MachineBoolType&) { return false; },
          [](const MachineIntType&) { return false; },
          [](const MachineFloatType&) { return false; },
          [](const MachineSpanType&) { return false; },
          [](const MachineFunctionType&) { return false; },
          [](const ReferenceType&) { return false; },
          [](const VoidType&) { return false; }});
}

// A walk over one value, gathering each thing it depends on staying alive.
class RetainedWalk {
 public:
  RetainedWalk(
      const CompilationUnit& unit,
      const std::function<std::optional<LocalDeclaration>(LocalId)>& declared)
      : unit_(&unit), declared_(&declared) {
  }

  // What `id` of `in` depends on: the storage it names, where it is a place,
  // and what its value refers into otherwise -- the object a reference to one
  // reaches first.
  void Retains(const Block& in, ExprId id, bool chosen) {
    const Expr& expr = in.exprs.Get(id);
    const diag::FailureContext at(expr.span);
    if (IsPlace(expr.data)) {
      LiesIn(in, id, chosen);
    } else if (!ReachesStaticObject(expr.type, chosen)) {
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
          Retained{.root = Local{.local = *local}, .chosen = chosen});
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

  // Whether a value of `type` refers to an object that lives for the whole
  // run, which is then all it depends on. One referring to an object that
  // lives while it is referenced depends on whatever keeps the reference,
  // which the walk goes on to; and on that object, recorded here, unless the
  // reference is a managed one holding a share of it.
  auto ReachesStaticObject(TypeId type, bool chosen) -> bool {
    const std::optional<support::ObjectLifetime> lifetime =
        ReferentLifetime(*unit_, type);
    if (!lifetime.has_value()) {
      return false;
    }
    switch (*lifetime) {
      case support::ObjectLifetime::kStatic:
        return true;
      case support::ObjectLifetime::kManaged:
        if (!unit_->types.Get(type).Is<ManagedRefType>()) {
          found_.push_back(Retained{.root = ManagedObject{}, .chosen = chosen});
        }
        return false;
    }
    throw InternalError("mir::RetainedBy: unknown ObjectLifetime");
  }

  // What is reached through `through`, a node of `in` that a dereference
  // opens or a call is entered on: the object a reference to one reaches,
  // and then what a value referring without owning refers into, and what
  // keeps what any other value holds -- an owning pointer what it points to, a
  // managed reference its object while it is referenced, a value its own
  // contents. What refers without owning and has no copy, as a write in
  // progress, is itself what keeps what is reached through it: a place
  // designated within the write lasts no longer than the write, as Rust ties
  // what a guard is dereferenced to to the borrow of the guard. An unmanaged
  // reference keeps nothing, and a value naming storage kept elsewhere names
  // what the run keeps, so nothing more is reached through either.
  void Reached(const Block& in, ExprId through, bool chosen) {
    const TypeId reference = in.exprs.Get(through).type;
    if (ReachesStaticObject(reference, chosen)) {
      return;
    }
    const Type& type = unit_->types.Get(reference);
    if (type.IsReferenceOrPointerLike()) {
      if (ValueMovability(unit_->types, reference) !=
          support::Movability::kCopyable) {
        Keeper(in, through, chosen);
      }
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
              Initialized(*local)) {
        Keeper(*declaration->block, *declaration->init, chosen);
        return;
      }
    }
    LiesIn(in, read->place, chosen);
  }

  // What a value holding a reference, read out of the place `place` of `in`,
  // refers to: what initialized the local it is read out of, where that is
  // followed; whatever a caller or the maker of the closure the body runs on
  // bound it to, read out of any other local or a capture; and otherwise what
  // was stored where it is read.
  void ReadOut(const Block& in, ExprId place, bool chosen) {
    if (const std::optional<LocalId> local =
            ReferencedLocal(in.exprs.Get(place).data)) {
      if (const std::optional<LocalDeclaration> declaration =
              Initialized(*local)) {
        Retains(*declaration->block, *declaration->init, chosen);
        return;
      }
    } else if (!CaptureOf(in, place).has_value()) {
      StoredIn(in, place, chosen);
      return;
    }
    found_.push_back(
        Retained{
            .root = Universal{.block = &in, .place = place}, .chosen = chosen});
  }

  // What a reference stored in the part `place` of `in` refers to: what the
  // whole it is part of -- a box included, for what it holds -- was made
  // from, where that is a value made here -- a call's answer referring into
  // what the call does, whatever the answer's type -- or what initialized the
  // local it is part of, where that is followed. A reference stored anywhere
  // else is known only to outlive the storage holding it, as a Rust `&'a &'b T`
  // implies `'b: 'a`, so it depends on what that storage does.
  void StoredIn(const Block& in, ExprId place, bool chosen) {
    const ExprData& data = in.exprs.Get(place).data;
    std::optional<ExprId> whole;
    if (const auto* field = std::get_if<FieldAccessExpr>(&data)) {
      whole = field->receiver;
    } else if (const auto* slice = std::get_if<SliceExpr>(&data)) {
      whole = slice->receiver;
    } else if (const auto* element = std::get_if<IndexExpr>(&data)) {
      whole = element->receiver;
    } else if (const auto* deref = std::get_if<DerefExpr>(&data)) {
      whole = BoxOpenedBy(unit_->types, in, *deref);
    } else if (const std::optional<LocalId> local = ReferencedLocal(data)) {
      if (const std::optional<LocalDeclaration> declaration =
              Initialized(*local)) {
        Retains(*declaration->block, *declaration->init, chosen);
        return;
      }
    }
    if (!whole.has_value()) {
      LiesIn(in, place, chosen);
      return;
    }
    const ExprData& made = in.exprs.Get(*whole).data;
    if (IsPlace(made)) {
      StoredIn(in, *whole, chosen);
    } else if (const auto* call = std::get_if<CallExpr>(&made)) {
      Answered(in, *call, chosen);
      LifetimeBoundArguments(in, *call, chosen);
    } else {
      ValueOf(in, *whole, chosen);
    }
  }

  // A value made by the node `node` of `in`. One that lies in storage already
  // -- a read or a move of a place taking the value as it lies, a constant,
  // what an execution completed with -- is that storage's.
  void Made(const Block& in, ExprId node, bool chosen) {
    if (!ValueLiesInStorage(in, node)) {
      found_.push_back(
          Retained{
              .root = Temporary{.block = &in, .node = node}, .chosen = chosen});
      return;
    }
    if (const auto* read = std::get_if<CopyExpr>(&in.exprs.Get(node).data)) {
      LiesIn(in, read->place, chosen);
    } else if (
        const auto* move = std::get_if<MoveExpr>(&in.exprs.Get(node).data)) {
      LiesIn(in, move->operand, chosen);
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

  // What the answer of `call`, a node of `in`, refers into through the
  // closures and started bodies its entry asks to outlive the answer, as clang
  // reads a parameter marked `[[clang::lifetimebound]]`
  // (`visitFunctionCallArguments`).
  void LifetimeBoundArguments(
      const Block& in, const CallExpr& call, bool chosen) {
    for (const CallableArgument& handed :
         CallableArgumentsOf(unit_->types, in, call)) {
      switch (handed.bounds.outlives) {
        case support::Outlives::kTheAnswer:
          Retains(in, handed.operand, chosen);
          break;
        case support::Outlives::kTheCall:
        case support::Outlives::kTheReceiver:
        case support::Outlives::kStatic:
          break;
      }
    }
  }

  [[noreturn]] static void RefuseUnfollowed(ExprId id) {
    throw InternalError(
        std::format(
            "mir::RetainedBy: a value referring without owning is made by a "
            "node the walk does not follow (expression {} of its block) -- "
            "please report this as a bug",
            id.value));
  }

  // What the value `id` of `in` refers into. A value holding no reference
  // anywhere in it refers into nothing, so a read and a call stop there.
  void ValueOf(const Block& in, ExprId id, bool chosen) {
    const Expr& expr = in.exprs.Get(id);
    const bool refers = unit_->types.Get(expr.type).IsReferenceOrPointerLike();
    const bool carries = CarriesAReference(*unit_, expr.type);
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
              if (carries) {
                ReadOut(in, read.place, chosen);
              }
            },
            [&](const MoveExpr& move) {
              if (carries) {
                ReadOut(in, move.operand, chosen);
              }
            },
            [&](const CallExpr& call) {
              // A closure made one of no known type is the closure it was,
              // as rustc's unsizing coercion leaves `Box<dyn Fn + 'a>`
              // carrying the regions of what it was made from.
              if (DirectBuiltinFn(call) == support::BuiltinFn::kUnsize) {
                each(call.arguments, itself);
                return;
              }
              if (carries) {
                Answered(in, call, chosen);
              }
              LifetimeBoundArguments(in, call, chosen);
            },
            [&](const NewExpr& box) {
              if (box.initializer.has_value()) {
                Retains(in, *box.initializer, chosen);
              }
            },
            // An address made an unmanaged reference is one from there on: what
            // it names lives for its own reasons, as nothing lends a Rust
            // `*const T` a lifetime.
            [&](const CastExpr& cast) {
              if (!unit_->types.Get(expr.type).Is<UnmanagedRefType>()) {
                Retains(in, cast.operand, chosen);
              }
            },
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
            // An operator's result referring without owning, as a pointer
            // moved along by an offset does, refers into what its operands
            // refer into; any other refers into nothing.
            [&](const UnaryExpr& unary) {
              if (refers) {
                Retains(in, unary.operand, chosen);
              }
            },
            [&](const BinaryExpr& binary) {
              if (refers) {
                Retains(in, binary.lhs, chosen);
                Retains(in, binary.rhs, chosen);
              }
            },
            [&](const AssignExpr& assign) {
              if (refers) {
                Retains(in, assign.value, chosen);
              }
            },
            // A suspension completes with a value the execution it waits on
            // made, where no walk of this body reaches what that refers into.
            [&](const AwaitExpr&) {
              if (refers) {
                RefuseUnfollowed(id);
              }
            },
            [&](const WaitExpr&) {
              if (refers) {
                RefuseUnfollowed(id);
              }
            },
            // A literal and a discriminant refer into nothing, and a place is
            // reached as storage.
            [](const StringLiteral&) {},
            [](const NullLiteral&) {},
            [](const MachineBoolLiteral&) {},
            [](const MachineIntLiteral&) {},
            [](const FloatingLiteral&) {},
            [](const ReferenceExpr&) {},
            [](const DerefExpr&) {},
            [](const DiscriminantExpr&) {},
            [](const FieldAccessExpr&) {},
            [](const SliceExpr&) {},
            [](const IndexExpr&) {},
        },
        expr.data);
  }

  // The declaration of `local` where it is followed and gives the local a
  // value. A local declared with no value holds only what is later written
  // into it, so there is no initializer to follow.
  [[nodiscard]] auto Initialized(LocalId local) const
      -> std::optional<LocalDeclaration> {
    std::optional<LocalDeclaration> declaration = (*declared_)(local);
    if (!declaration.has_value() || !declaration->init.has_value()) {
      return std::nullopt;
    }
    return declaration;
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
