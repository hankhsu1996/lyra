#include "lyra/mir/type_builders.hpp"

#include <cstddef>
#include <cstdint>
#include <format>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_fwd.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::mir {

auto PackedVectorOf(
    const TypePool& types, std::uint64_t width, IntegralStateKind state_kind)
    -> TypeId {
  return types.Intern(
      Type{IntegralType{
          .bit_width = width,
          .signedness = Signedness::kUnsigned,
          .state_kind = state_kind}});
}

namespace {

constexpr auto SignednessOf(value::Signedness signedness) -> Signedness {
  switch (signedness) {
    case value::Signedness::kSigned:
      return Signedness::kSigned;
    case value::Signedness::kUnsigned:
      return Signedness::kUnsigned;
  }
  std::unreachable();
}

constexpr auto StateKindOf(value::StateDomain domain) -> IntegralStateKind {
  switch (domain) {
    case value::StateDomain::kTwoState:
      return IntegralStateKind::kTwoState;
    case value::StateDomain::kFourState:
      return IntegralStateKind::kFourState;
  }
  std::unreachable();
}

// The type the value library reads a position at, which is where it is
// stated.
constexpr IntegralType kPosition{
    .bit_width = value::Position::kWidth,
    .signedness = SignednessOf(value::Position::kSignedness),
    .state_kind = StateKindOf(value::Position::kDomain)};

}  // namespace

auto PositionType(const TypePool& types) -> TypeId {
  return types.Intern(Type{kPosition});
}

auto IsPositionType(const TypePool& types, TypeId id) -> bool {
  const Type& type = types.Get(id);
  return type.IsIntegral() && type.Integral() == kPosition;
}

auto MachineArrayOf(const TypePool& types, TypeId element, std::size_t size)
    -> TypeId {
  return types.Intern(
      Type{MachineArrayType{
          .element = element, .size = static_cast<std::uint32_t>(size)}});
}

auto DynamicArrayOf(const TypePool& types, TypeId element) -> TypeId {
  return types.Intern(
      Type{LibraryType{
          .decl = support::LibraryDecl::kDynamicArray, .args = {element}}});
}

auto QueueOf(const TypePool& types, TypeId element) -> TypeId {
  return types.Intern(
      Type{LibraryType{
          .decl = support::LibraryDecl::kQueue, .args = {element}}});
}

auto AssociativeArrayOf(const TypePool& types, TypeId index, TypeId element)
    -> TypeId {
  return types.Intern(
      Type{LibraryType{
          .decl = support::LibraryDecl::kAssociativeArray,
          .args = {index, element}}});
}

auto WithElementType(const TypePool& types, TypeId container, TypeId element)
    -> TypeId {
  if (const auto* fixed = types.Get(container).As<UnpackedArrayType>()) {
    return types.Intern(
        Type{
            UnpackedArrayType{.element_type = element, .count = fixed->count}});
  }
  LibraryType rewritten = types.Get(container).Get<LibraryType>();
  const std::optional<std::size_t> position =
      support::ParamOf(rewritten.decl, support::LibraryParam::kElement);
  if (!position.has_value()) {
    throw InternalError(
        "mir: the element type of a type that holds no elements was replaced "
        "-- please report this as a bug");
  }
  rewritten.args.at(*position) = element;
  return types.Intern(Type{std::move(rewritten)});
}

auto SequenceOf(const TypePool& types, TypeId element, std::size_t dimensions)
    -> TypeId {
  for (std::size_t i = 0; i < dimensions; ++i) {
    element = types.Intern(
        Type{LibraryType{
            .decl = support::LibraryDecl::kSequence, .args = {element}}});
  }
  return element;
}

auto SequenceElementType(const TypePool& types, TypeId sequence) -> TypeId {
  const auto* library = types.Get(sequence).As<LibraryType>();
  if (library == nullptr || library->decl != support::LibraryDecl::kSequence) {
    throw InternalError(
        "mir: what a sequence holds is asked of what is no sequence -- please "
        "report this as a bug");
  }
  return library->TypeArg(support::LibraryParam::kType);
}

auto LibraryTypeOf(const TypePool& types, support::LibraryDecl decl) -> TypeId {
  return types.Intern(Type{LibraryType{.decl = decl, .args = {}}});
}

auto LibraryTypeOf(
    const TypePool& types, support::LibraryDecl decl, TypeId value) -> TypeId {
  return types.Intern(Type{LibraryType{.decl = decl, .args = {value}}});
}

auto WaitBuiltBy(const TypePool& types, support::BuiltinFn maker) -> TypeId {
  const std::optional<support::LibraryDecl> built =
      support::RuntimeEntryOf(maker).builds_wait;
  if (!built.has_value()) {
    throw InternalError(
        std::format(
            "mir: the wait {} builds is asked for, and it builds none -- "
            "please report this as a bug",
            support::RuntimeEntryOf(maker).name));
  }
  return LibraryTypeOf(types, *built);
}

auto VariableReferenceTo(
    const TypePool& types, support::LibraryDecl decl, TypeId value,
    support::Mutability mutability) -> TypeId {
  return types.Intern(
      Type{LibraryType{.decl = decl, .args = {value, mutability}}});
}

auto WriteSinkOf(const TypePool& types, TypeId storage) -> TypeId {
  const Type& standing = types.Get(storage);
  if (!standing.Defines(support::BuiltinFn::kOpenForWrite)) {
    throw InternalError(
        "mir: what a write reports to is asked of what no write is opened on "
        "-- please report this as a bug");
  }
  if (support::IsStorageOverValues(standing.Get<LibraryType>().decl) ||
      standing.Borrows()) {
    return VariableReferenceTo(
        types, support::LibraryDecl::kVariableReference, standing.ValueType(),
        support::Mutability::kMutable);
  }
  return storage;
}

auto OpenWriteTo(const TypePool& types, TypeId sink) -> TypeId {
  return types.Intern(
      Type{LibraryType{
          .decl = support::LibraryDecl::kOpenWrite, .args = {sink}}});
}

auto DesignationWithin(const TypePool& types, TypeId sink, TypeId part)
    -> TypeId {
  return types.Intern(
      Type{LibraryType{
          .decl = support::LibraryDecl::kDesignation, .args = {sink, part}}});
}

auto ErasedFunction(const TypePool& types) -> TypeId {
  return types.Intern(
      Type{MachineFunctionType{
          .params = {}, .result = types.Intern(Type{VoidType{}})}});
}

// Asked of a finished unit by whatever reads it, so it reads the type rather
// than interning the one it is compared against, which would add to the unit.
auto IsErasedFunction(const TypePool& types, TypeId id) -> bool {
  const auto* function = types.Get(id).As<MachineFunctionType>();
  return function != nullptr && function->params.empty() &&
         types.Get(function->result).Is<VoidType>();
}

auto ErasedPointer(const TypePool& types, support::Mutability mutability)
    -> TypeId {
  return BorrowedPointerTo(types, types.Intern(Type{VoidType{}}), mutability);
}

auto BorrowedPointerTo(
    const TypePool& types, TypeId pointee, support::Mutability mutability)
    -> TypeId {
  return types.Intern(
      Type{PointerType{
          .pointee = pointee,
          .ownership = PointerOwnership::kBorrowed,
          .mutability = mutability}});
}

auto BoxOf(const TypePool& types, TypeId value) -> TypeId {
  return types.Intern(
      Type{PointerType{
          .pointee = value, .ownership = PointerOwnership::kUnique}});
}

auto AllocatedType(const TypePool& types, TypeId owner)
    -> std::optional<TypeId> {
  const Type& type = types.Get(owner);
  if (const auto* handle = type.As<ManagedRefType>()) {
    return handle->pointee;
  }
  const auto* pointer = type.As<PointerType>();
  if (pointer == nullptr || pointer->ownership != PointerOwnership::kUnique) {
    return std::nullopt;
  }
  return pointer->pointee;
}

auto FunctionTypeOf(const TypePool& types, const CallableCode& code) -> TypeId {
  std::vector<TypeId> params;
  params.reserve(code.params.size());
  for (const LocalId param : code.params) {
    params.push_back(code.locals.Get(param).type);
  }
  return types.Intern(
      Type{MachineFunctionType{
          .params = std::move(params), .result = code.result_type}});
}

auto ObjectRootPointer(const TypePool& types) -> TypeId {
  return types.Intern(
      Type{PointerType{
          .pointee = LibraryTypeOf(types, support::LibraryDecl::kObjectRoot),
          .ownership = PointerOwnership::kBorrowed}});
}

auto ObjectRootHandle(const TypePool& types) -> TypeId {
  return types.Intern(
      Type{ManagedRefType{
          .pointee = LibraryTypeOf(types, support::LibraryDecl::kObjectRoot)}});
}

auto ScopePointer(const TypePool& types) -> TypeId {
  return types.Intern(
      Type{PointerType{
          .pointee = LibraryTypeOf(types, support::LibraryDecl::kScope),
          .ownership = PointerOwnership::kBorrowed}});
}

auto ScopeBox(const TypePool& types) -> TypeId {
  return BoxOf(types, LibraryTypeOf(types, support::LibraryDecl::kScope));
}

auto RunTimeClassPointer(const TypePool& types) -> TypeId {
  return types.Intern(
      Type{PointerType{
          .pointee = LibraryTypeOf(types, support::LibraryDecl::kRunTimeClass),
          .ownership = PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kReadOnly}});
}

auto ConstructionTablePointer(const TypePool& types) -> TypeId {
  return types.Intern(
      Type{PointerType{
          .pointee =
              LibraryTypeOf(types, support::LibraryDecl::kConstructionTable),
          .ownership = PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kReadOnly}});
}

auto SuppliedPositionsType(const TypePool& types, std::size_t pieces)
    -> TypeId {
  return types.Intern(
      Type{MachineArrayType{
          .element = types.Intern(
              Type{PointerType{
                  .pointee = LibraryTypeOf(
                      types, support::LibraryDecl::kSourceLocationRecord),
                  .ownership = PointerOwnership::kBorrowed,
                  .mutability = support::Mutability::kReadOnly}}),
          .size = static_cast<std::uint32_t>(pieces)}});
}

auto SuppliedPositionsPointerType(const TypePool& types, std::size_t pieces)
    -> TypeId {
  return types.Intern(
      Type{PointerType{
          .pointee = SuppliedPositionsType(types, pieces),
          .ownership = PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kReadOnly}});
}

auto ObservableCellOf(const TypePool& types, TypeId value_type) -> TypeId {
  if (!IsDataType(types, value_type)) {
    return value_type;
  }
  return LibraryTypeOf(types, support::LibraryDecl::kCell, value_type);
}

}  // namespace lyra::mir
