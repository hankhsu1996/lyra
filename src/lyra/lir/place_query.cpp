#include "lyra/lir/place_query.hpp"

#include <algorithm>
#include <cstddef>
#include <format>
#include <optional>
#include <span>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/member_ref.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/class_name.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::lir {

namespace {

// The type the member `stated` names. The step says which declaration the
// member belongs to, and the front end settled that the value it runs on
// carries that declaration's members when it resolved the name (LRM 8.14), so
// the only thing left to disagree with itself here is the slot.
auto StatedMemberType(
    const CompilationUnit& unit, const StatedMemberRef& member) -> TypeId {
  const std::optional<MemberList> declared =
      DeclaredMembers(unit, member.declared_by);
  if (!declared) {
    throw InternalError(
        "lir: member projection names a declaration that declares no members");
  }
  if (member.slot.value >= declared->members.size()) {
    throw InternalError(
        std::format(
            "lir: member slot {} out of range on '{}'", member.slot.value,
            declared->owner));
  }
  return declared->members[member.slot.value].type;
}

// Whether what `place` names is bits, which lie at no address of their own.
auto EndsInBits(const Place& place) -> bool {
  return !place.chain.empty() &&
         std::holds_alternative<SliceProjection>(place.chain.back());
}

// The transient `destination` defines, where what it holds lies in storage.
auto HeldInBytes(
    const CompilationUnit& unit, const Function& fn,
    const Destination& destination) -> std::optional<LocalId> {
  const auto* defined = std::get_if<Transient>(&destination);
  if (defined == nullptr || !unit.types.Get(fn.locals.Get(defined->value).type)
                                 .HasAggregateEvaluationKind()) {
    return std::nullopt;
  }
  return defined->value;
}

// Whether the value `operand` names lies in storage before whatever is handed
// it: a local's bytes, or data of the unit. A constant stated where it is used
// lies nowhere yet.
auto LiesInStorage(
    const CompilationUnit& unit, const Function& fn, const Operand& operand)
    -> bool {
  return unit.types.Get(OperandType(fn, operand))
             .HasAggregateEvaluationKind() &&
         !std::holds_alternative<ConstOperand>(operand);
}

}  // namespace

auto DeclaredMembers(const CompilationUnit& unit, TypeId type)
    -> std::optional<MemberList> {
  const std::optional<TypeDeclaration> declaration =
      unit.types.Get(type).Declaration();
  if (!declaration) {
    return std::nullopt;
  }
  return std::visit(
      Overloaded{
          [&](const ObjectType& object) -> std::optional<MemberList> {
            const Class& cls = unit.classes.Get(object.class_id);
            // A class the lowering built for its own use answers to no
            // identifier, so what a reader can be told about a bad step is the
            // kind, as for a closure.
            return MemberList{
                .members = cls.members,
                .owner =
                    support::PathOf(cls.identity) != nullptr
                        ? support::DisplayOf(*support::PathOf(cls.identity))
                        : "a class the lowering built"};
          },
          [&](const ClosureType& closure) -> std::optional<MemberList> {
            const Closure& decl = unit.closures.Get(closure.closure_id);
            // A closure carries no name of its own, so what a reader can be
            // told about a bad step is which kind of declaration it was on.
            return MemberList{.members = decl.captures, .owner = "a closure"};
          }},
      *declaration);
}

auto IsPlaceLocal(const Function& fn, const Operand& operand) -> bool {
  const auto* use = std::get_if<Use>(&operand);
  return use != nullptr && fn.locals.Get(use->value).NamesStorage();
}

auto CallMakesValue(const CallTarget& target) -> bool {
  // Landing a write keeps what the part held, inside the write, and answers
  // with where the part lies; writing a slice lands it where the slice lies.
  // Neither answers with a value of its own.
  if (std::holds_alternative<OpenWriteTarget>(target)) {
    return false;
  }
  const auto* builtin = std::get_if<BuiltinTarget>(&target);
  if (builtin == nullptr) {
    return true;
  }
  switch (support::RuntimeEntryOf(builtin->fn).answer) {
    case support::EntryAnswer::kNewValue:
      return true;
    case support::EntryAnswer::kReadOnlyReferenceIntoTheReceiver:
    case support::EntryAnswer::kMutableReferenceIntoTheReceiver:
    case support::EntryAnswer::kReferenceToContents:
    case support::EntryAnswer::kReferenceToSampledContents:
      return false;
  }
  throw InternalError("lir: unknown entry answer");
}

auto MakesValue(
    const CompilationUnit& unit, const Function& fn, const Rvalue& value,
    TypeId type) -> bool {
  return std::visit(
      Overloaded{
          [](const CallInstr& call) { return CallMakesValue(call.target); },
          // A read answers with the storage it reached, which whoever holds
          // that storage owns; only a value the reader keeps is copied, and
          // keeping it is a step of its own. Bits lie at no address of their
          // own, so a read of them makes the value it answers.
          [](const LoadInstr& load) { return EndsInBits(load.place); },
          [&](const CastInstr& cast) {
            return unit.types.Get(type).HasAggregateEvaluationKind() &&
                   !LiesInStorage(unit, fn, cast.operand);
          },
          [](const AggregateInstr&) { return true; },
          [](const DiscriminantInstr&) { return true; },
          [](const BinaryInstr&) { return true; },
          [](const UnaryInstr&) { return true; },
          [](const AddrOfInstr&) { return true; },
          // A value moved in is one the destination owns from there on, as one
          // made there would be.
          [](const UseInstr&) { return true; }},
      value);
}

auto LocalHolding(
    const CompilationUnit& unit, const Function& fn,
    const Destination& destination, const Rvalue& value)
    -> std::optional<LocalId> {
  const std::optional<LocalId> defined = HeldInBytes(unit, fn, destination);
  if (!defined.has_value()) {
    return std::nullopt;
  }
  // A value lying somewhere already stays there, and any other is put in the
  // transient's own bytes.
  const auto taken_from =
      [&](const Operand& operand) -> std::optional<LocalId> {
    if (!LiesInStorage(unit, fn, operand)) {
      return defined;
    }
    const auto* use = std::get_if<Use>(&operand);
    return use == nullptr ? std::nullopt : std::optional{use->value};
  };
  return std::visit(
      Overloaded{
          [&](const UseInstr& use) { return taken_from(use.operand); },
          [&](const CastInstr& cast) { return taken_from(cast.operand); },
          [&](const LoadInstr& load) -> std::optional<LocalId> {
            if (EndsInBits(load.place)) {
              return defined;
            }
            const bool elsewhere = std::ranges::any_of(
                load.place.chain, [](const Projection& step) {
                  return std::holds_alternative<DerefProjection>(step);
                });
            if (elsewhere) {
              return std::nullopt;
            }
            return std::get<Use>(load.place.base).value;
          },
          [&](const CallInstr& call) {
            return LocalHolding(unit, fn, destination, call.target);
          },
          [&](const AggregateInstr&) { return defined; },
          [&](const DiscriminantInstr&) { return defined; },
          [&](const BinaryInstr&) { return defined; },
          [&](const UnaryInstr&) { return defined; },
          [&](const AddrOfInstr&) { return defined; }},
      value);
}

auto LocalHolding(
    const CompilationUnit& unit, const Function& fn,
    const Destination& destination, const CallTarget& target)
    -> std::optional<LocalId> {
  return CallMakesValue(target) ? HeldInBytes(unit, fn, destination)
                                : std::nullopt;
}

auto PlaceType(
    const CompilationUnit& unit, const Function& fn, const Place& place)
    -> TypeId {
  const bool opens_with_deref =
      !place.chain.empty() &&
      std::holds_alternative<DerefProjection>(place.chain.front());
  if (!IsPlaceLocal(fn, place.base) && !opens_with_deref) {
    throw InternalError(
        "lir: a place over a value base must open with a dereference");
  }

  TypeId current = OperandType(fn, place.base);
  for (const Projection& step : place.chain) {
    std::visit(
        Overloaded{
            [&](const DerefProjection&) {
              const std::optional<TypeId> target =
                  unit.types.Get(current).DerefTarget();
              if (!target) {
                throw InternalError(
                    "lir: dereference of a type that stands for no storage");
              }
              current = *target;
            },
            [&](const MemberProjection& projection) {
              current = StatedMemberType(unit, projection.member);
            },
            [&](const ElementProjection&) {
              const std::optional<TypeId> element =
                  unit.types.Get(current).ContainerElementType();
              if (!element) {
                throw InternalError(
                    "lir: an element step over a type that holds no sequence "
                    "of elements");
              }
              current = *element;
            },
            [&](const ComponentProjection& projection) {
              if (const auto* array = unit.types.Get(current).As<ArrayType>()) {
                if (projection.index.value >= array->size) {
                  throw InternalError("lir: component step out of range");
                }
                current = array->element;
                return;
              }
              const std::optional<std::span<const TypeId>> components =
                  ComponentTypes(unit, current);
              if (!components.has_value()) {
                throw InternalError(
                    "lir: a component step over a type that is neither a "
                    "product, a union nor an array");
              }
              if (projection.index.value >= components->size()) {
                throw InternalError("lir: component step out of range");
              }
              current = (*components)[projection.index.value];
            },
            [&](const SliceProjection& projection) {
              current = projection.part;
            },
            [&](const IndexProjection&) {
              const Type& indexed = unit.types.Get(current);
              if (const auto* view = indexed.As<MachineSpanType>()) {
                current = view->element;
                return;
              }
              const auto* array = indexed.As<ArrayType>();
              if (array == nullptr) {
                throw InternalError(
                    "lir: an index step over a type that is neither an array "
                    "nor a view of one");
              }
              current = array->element;
            }},
        step);
  }
  return current;
}

auto PlaceTypeBefore(
    const CompilationUnit& unit, const Function& fn, const Place& place,
    std::ptrdiff_t index) -> TypeId {
  const Place prefix{
      .base = place.base,
      .chain = {place.chain.begin(), place.chain.begin() + index}};
  return prefix.chain.empty() ? OperandType(fn, prefix.base)
                              : PlaceType(unit, fn, prefix);
}

auto DestinationType(
    const CompilationUnit& unit, const Function& fn,
    const Destination& destination) -> TypeId {
  return std::visit(
      Overloaded{
          [&](const Transient& defined) {
            return fn.locals.Get(defined.value).type;
          },
          [&](const Place& place) { return PlaceType(unit, fn, place); }},
      destination);
}

}  // namespace lyra::lir
