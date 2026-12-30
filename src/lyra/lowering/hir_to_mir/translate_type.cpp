#include <algorithm>
#include <cstdint>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/packed_layout.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/dpi_abi.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

auto StateKindOf(hir::BitAtom atom) -> mir::IntegralStateKind {
  switch (atom) {
    case hir::BitAtom::kBit:
      return mir::IntegralStateKind::kTwoState;
    case hir::BitAtom::kLogic:
      return mir::IntegralStateKind::kFourState;
  }
  throw InternalError("StateKindOf: unknown BitAtom");
}

auto TranslateSignedness(hir::Signedness s) -> mir::Signedness {
  return s == hir::Signedness::kSigned ? mir::Signedness::kSigned
                                       : mir::Signedness::kUnsigned;
}

// A packed array, structure or union is one vector of bits (LRM 7.4.1, 7.2.1,
// 7.3.1), as wide as its declaration lays it out.
auto IntegralOfPacked(
    const hir::CompilationUnit& hir, const hir::Type& packed,
    hir::Signedness signedness) -> mir::IntegralType {
  return mir::IntegralType{
      .bit_width = hir::BitWidthOf(hir, packed),
      .signedness = TranslateSignedness(signedness),
      .state_kind = hir::IsFourState(hir, packed)
                        ? mir::IntegralStateKind::kFourState
                        : mir::IntegralStateKind::kTwoState,
  };
}

// The types of an unpacked aggregate's members, in declaration order, which is
// the position an access reaches each by. A member's own declaration
// initializer (LRM 7.2.2) is no part of the member's type: a structure states
// it in the default it answers for itself.
template <typename Field>
auto TranslateMemberTypes(
    UnitLowerer& unit_lowerer, const std::vector<Field>& fields)
    -> std::vector<mir::TypeId> {
  std::vector<mir::TypeId> types;
  types.reserve(fields.size());
  for (const Field& field : fields) {
    types.push_back(unit_lowerer.TranslateType(field.type));
  }
  return types;
}

}  // namespace

auto UnitLowerer::DeclareRecord() -> mir::RecordType {
  return mir::RecordType{.declaration = unit_.records.Declare()};
}

auto UnitLowerer::UnionMemberTypes(const hir::UnpackedUnionDefinition& src)
    -> std::vector<mir::TypeId> {
  std::vector<mir::TypeId> members = TranslateMemberTypes(*this, src.fields);
  // A `void` member (LRM 7.3.2) occupies a value slot, so its component is
  // the tuple of no components, whose one value carries no information, rather
  // than the absence of a type the SV keyword otherwise names.
  for (mir::TypeId& member : members) {
    if (unit_.types.Get(member).Is<mir::VoidType>()) {
      member = unit_.types.Intern(mir::Type{mir::TupleType{}});
    }
  }
  return members;
}

void UnitLowerer::DefineRecord(const hir::Type& source, mir::RecordId id) {
  if (unit_.records.IsDefined(id)) {
    return;
  }
  const hir::TypeDeclarationRef& declaration = *source.NamedDeclaration();
  const bool is_own = hir_->Declares(declaration);
  const auto declared =
      [&](std::variant<
          mir::StructRecord, mir::UnionRecord, mir::TaggedUnionRecord>
              shape) {
        return mir::RecordDecl{
            .defining_unit =
                is_own ? std::nullopt : std::optional{declaration.unit_name},
            .specialization = hir::TextOf(declaration.specialization),
            .path = declaration.path,
            .shape = std::move(shape),
            .layout = mir::LanguageLayout{}};
      };
  if (const auto* structure = source.As<hir::UnpackedStructType>()) {
    const hir::UnpackedStructDefinition& product =
        hir_->DefinitionOf(*structure);
    std::vector<mir::RandomMember> random;
    for (std::uint32_t i = 0; i < product.fields.size(); ++i) {
      const hir::UnpackedAggregateField& field = product.fields[i];
      DefineRecordsWithin(field.type);
      if (support::IsRandom(field.random)) {
        random.push_back(
            mir::RandomMember{
                .position = base::ComponentIndex{.value = i},
                .qualifier = field.random});
      }
    }
    unit_.records.Define(
        id, declared(
                mir::StructRecord{
                    .members = TranslateMemberTypes(*this, product.fields),
                    .random = std::move(random)}));
    return;
  }
  const hir::UnpackedUnionDefinition& definition =
      hir_->DefinitionOf(source.Get<hir::UnpackedUnionType>());
  for (const auto& field : definition.fields) {
    DefineRecordsWithin(field.type);
  }
  std::vector<mir::TypeId> members = UnionMemberTypes(definition);
  if (definition.tagged) {
    unit_.records.Define(
        id, declared(mir::TaggedUnionRecord{.members = std::move(members)}));
    return;
  }
  // The storage is as many positions as the widest member has, of a state
  // that can hold every member's bits, as a packed union's is (LRM 7.3.1,
  // 7.2.1).
  const bool four_state = std::ranges::any_of(members, [&](mir::TypeId member) {
    return mir::CarriesUnknowns(unit_, member);
  });
  unit_.records.Define(
      id, declared(
              mir::UnionRecord{
                  .storage = mir::PackedVectorOf(
                      unit_.types, mir::WidestPositionCountOf(unit_, members),
                      four_state ? mir::IntegralStateKind::kFourState
                                 : mir::IntegralStateKind::kTwoState),
                  .members = std::move(members)}));
}

void UnitLowerer::DefineRecordsWithin(hir::TypeId type) {
  const hir::Type& held = hir_->types.Get(type);
  if (held.As<hir::UnpackedStructType>() != nullptr ||
      held.As<hir::UnpackedUnionType>() != nullptr) {
    DefineRecord(held, *mir::RecordOf(unit_.types.Get(TranslateType(type))));
    return;
  }
  if (const auto* array = held.As<hir::UnpackedArrayType>()) {
    DefineRecordsWithin(array->element_type);
  }
}

auto UnitLowerer::CStructureOf(
    const support::DpiStruct& structure, std::vector<mir::TypeId> members)
    -> mir::TypeId {
  for (const auto& [presented, type] : c_structures_) {
    if (presented == structure) return type;
  }
  const auto position = static_cast<std::uint32_t>(c_structures_.size());
  const mir::RecordType record = DeclareRecord();
  unit_.records.Define(
      record.declaration,
      mir::RecordDecl{
          .defining_unit = std::nullopt,
          .specialization = std::nullopt,
          .path =
              support::DefPath{
                  .data = {support::ForeignLayoutStep{.position = position}}},
          .shape =
              mir::StructRecord{.members = std::move(members), .random = {}},
          .layout = mir::CLayout{.declared_name = structure.name}});
  const mir::TypeId type = unit_.types.Intern(mir::Type{record});
  c_structures_.emplace_back(structure, type);
  return type;
}

namespace {

// The declaration of the struct `source` is, and nothing for a union.
auto StructureOf(const hir::CompilationUnit& hir, const hir::Type& source)
    -> const hir::UnpackedStructDefinition* {
  const auto* structure = source.As<hir::UnpackedStructType>();
  return structure != nullptr ? &hir.DefinitionOf(*structure) : nullptr;
}

}  // namespace

void UnitLowerer::DeclareRecordMethods(mir::RecordId id, mir::TypeId type) {
  // A method of a record another unit declares is that unit's to define, so it
  // is declared here by its signature; one of this unit's own takes its
  // identity, and its body is built once every record's methods are declared.
  // Which methods there are is the interface MIR states for the record, which
  // follows from its members alone, so every unit reaching it lists the same.
  const bool is_own = !unit_.GetRecord(id).defining_unit.has_value();
  const std::optional<mir::TypeInterface> interface =
      mir::TypeInterfaceOf(unit_, type);
  if (!interface.has_value()) {
    throw InternalError("hir_to_mir: a record states no interface");
  }
  for (const support::ValueOperation answers : interface->operations) {
    if (is_own) {
      unit_.TakeRecordMethod(id, answers);
      continue;
    }
    std::optional<mir::CallableCode> declared = mir::OperationDeclarationOf(
        unit_, mir::TypeOperationTarget{.type = type, .answers = answers});
    if (!declared.has_value()) {
      throw InternalError(
          "hir_to_mir: a record's interface lists a method it does not "
          "declare");
    }
    unit_.AddRecordMethod(id, answers, *std::move(declared));
  }
}

void UnitLowerer::DefineRecordMethods(
    const hir::Type& source, mir::RecordId id, mir::TypeId type) {
  if (unit_.GetRecord(id).defining_unit.has_value()) {
    return;
  }
  for (RecordMethodBody& body :
       RecordMethodBodies(*this, StructureOf(*hir_, source), id, type)) {
    unit_.StateCallable(
        mir::RecordMethodOf(unit_, id, body.answers), std::move(body.code));
  }
}

auto UnitLowerer::TranslateType(const hir::Type& type) -> mir::Type {
  return type.Visit(
      Overloaded{
          [&](const hir::ScalarBitType& src) -> mir::Type {
            // A bare scalar is a one-bit unsigned vector.
            return mir::Type{mir::IntegralType{
                .bit_width = 1,
                .signedness = mir::Signedness::kUnsigned,
                .state_kind = StateKindOf(src.atom),
            }};
          },
          [&](const hir::PackedArrayType& src) -> mir::Type {
            return mir::Type{IntegralOfPacked(Hir(), type, src.signedness)};
          },
          // A packed aggregate is the vector its members project onto: every
          // value operation runs on that vector, and a member is reached as a
          // part-select of it, placed where the select is lowered.
          [&](const hir::PackedStructType& src) -> mir::Type {
            return mir::Type{IntegralOfPacked(Hir(), type, src.signedness)};
          },
          [&](const hir::PackedUnionType& src) -> mir::Type {
            return mir::Type{IntegralOfPacked(Hir(), type, src.signedness)};
          },
          [&](const hir::EnumType& declared) -> mir::Type {
            // An enumeration keeps a MIR type of its own, carrying its base
            // integral type and its members. A value operation reads the base
            // and so treats the value as that integral; only what an
            // enumeration answers about a value (LRM 6.19.5, 6.24.2) reads the
            // members.
            // The base is read as a type of its own rather than by its
            // translation: a definition another unit published names types
            // minted after the enumeration naming it.
            const hir::EnumDefinition& src = Hir().DefinitionOf(declared);
            const mir::Type base_type =
                TranslateType(Hir().types.Get(src.base_type));
            const auto* base = base_type.As<mir::IntegralType>();
            if (base == nullptr) {
              throw InternalError(
                  "TranslateType: enum base did not lower to an integral "
                  "type");
            }
            std::vector<mir::EnumMember> members;
            members.reserve(src.members.size());
            for (const auto& m : src.members) {
              members.push_back(
                  mir::EnumMember{
                      .name = m.name,
                      .value = mir::CanonicalIntegralConstant(
                          *base, LowerHirIntegralConstant(m.value))});
            }
            return mir::Type{mir::EnumType{
                .base = *base,
                .members = std::move(members),
            }};
          },
          [&](const hir::UnpackedStructType&) -> mir::Type {
            return mir::Type{DeclareRecord()};
          },
          [&](const hir::UnpackedUnionType&) -> mir::Type {
            return mir::Type{DeclareRecord()};
          },
          [&](const hir::UnpackedArrayType& src) -> mir::Type {
            return mir::Type{mir::UnpackedArrayType{
                .element_type = TranslateType(src.element_type),
                .count = src.dim.ElementCount(),
            }};
          },
          [&](const hir::DynamicArrayType& src) -> mir::Type {
            return unit_.types.Get(
                mir::DynamicArrayOf(
                    unit_.types, TranslateType(src.element_type)));
          },
          [&](const hir::QueueType& src) -> mir::Type {
            return unit_.types.Get(
                mir::QueueOf(unit_.types, TranslateType(src.element_type)));
          },
          [&](const hir::AssociativeArrayType& src) -> mir::Type {
            return unit_.types.Get(
                mir::AssociativeArrayOf(
                    unit_.types, TranslateType(src.key_type),
                    TranslateType(src.element_type)));
          },
          [](const hir::WildcardIndexType&) -> mir::Type {
            return mir::Type{mir::LibraryType{
                .decl = support::LibraryDecl::kWildcardIndex, .args = {}}};
          },
          [](const hir::StringType&) -> mir::Type {
            return mir::Type{mir::LibraryType{
                .decl = support::LibraryDecl::kString, .args = {}}};
          },
          [](const hir::DynamicType&) -> mir::Type {
            return mir::Type{mir::LibraryType{
                .decl = support::LibraryDecl::kAny, .args = {}}};
          },
          // LRM 6.17: an event is a handle to a synchronization object, so
          // it is held, copied, compared and nulled as a class handle is.
          [&](const hir::EventType&) -> mir::Type {
            return unit_.types.Get(unit_.builtins.event);
          },
          // LRM 6.12: a `real` is a C double and a `shortreal` a C float,
          // and `realtime` is synonymous with `real`.
          [](const hir::RealType&) -> mir::Type {
            return mir::Type{mir::RealType{.width = support::FloatWidth::k64}};
          },
          [](const hir::ShortRealType&) -> mir::Type {
            return mir::Type{mir::RealType{.width = support::FloatWidth::k32}};
          },
          [](const hir::RealTimeType&) -> mir::Type {
            return mir::Type{mir::RealType{.width = support::FloatWidth::k64}};
          },
          // LRM 6.14: a chandle holds a pointer a foreign call handed back,
          // which the simulation never reaches through.
          [&](const hir::ChandleType&) -> mir::Type {
            return mir::Type{
                mir::UnmanagedRefType{.pointee = unit_.builtins.void_type}};
          },
          // A class handle is a managed reference to the class object, seen as
          // an object of any class where the code states none.
          [&](const hir::ClassHandleType& src) -> mir::Type {
            if (hir_->classes.IsOnlyHeld(src.class_id)) {
              return unit_.types.Get(mir::ObjectRootHandle(unit_.types));
            }
            return mir::Type{
                mir::ManagedRefType{.pointee = ClassPointee(src.class_id)}};
          },
          [&](const hir::ImportedClassHandleType& src) -> mir::Type {
            // A handle to an imported library class is the same managed
            // reference, its pointee the runtime-provided object type.
            return mir::Type{mir::ManagedRefType{
                .pointee = ImportedLibraryObjectType(src.klass)}};
          },
          // A handle held weakly refers to the object the handle names.
          [&](const hir::WeakHandleType& src) -> mir::Type {
            const mir::TypeId handle = TranslateType(src.handle);
            return mir::Type{mir::LibraryType{
                .decl = support::LibraryDecl::kWeakReference,
                .args = {unit_.types.Get(handle)
                             .Get<mir::ManagedRefType>()
                             .pointee}}};
          },
          // A covergroup instance is an object of the class the covergroup is
          // written as (LRM 19.3), reached through a managed reference as an
          // object of any class is.
          [&](const hir::CovergroupHandleType& src) -> mir::Type {
            return mir::Type{mir::ManagedRefType{
                .pointee = CovergroupObjectType(src.covergroup)}};
          },
          // An object of another unit is named by its class whether or not
          // this unit reaches into it, as a pointer to a class whose
          // definition is unseen is still a pointer to that class: what this
          // unit depends on that unit for is decided by what it reads, and the
          // name alone reads nothing.
          [&](const hir::UnitObjectType& src) -> mir::Type {
            return mir::Type{
                mir::ObjectType{.of = ScopeClassIdentity(src.scope_class)}};
          },
          // A set of objects is a sequence per dimension, never a value array:
          // an object is reached by its address and has no value form, and
          // which one a select names is settled where the reference is built,
          // which spends the declared range and leaves the sequence stating
          // only that there are several. Each is held as the scope every
          // object of the design is, and a step reaching into one views it as
          // the class the reader knows it to be.
          [&](const hir::UnitObjectsType& src) -> mir::Type {
            const mir::TypeId held =
                mir::LibraryTypeOf(unit_.types, support::LibraryDecl::kScope);
            return unit_.types.Get(
                mir::SequenceOf(unit_.types, held, src.ranges.size()));
          },
          // What a virtual interface holds is which instance of its interface
          // it names, or none (LRM 25.9), and the instance lives as long as the
          // simulation, so the reference owns nothing. An access reaches
          // through it to the interface's object.
          [&](const hir::VirtualInterfaceType& src) -> mir::Type {
            return mir::Type{mir::UnmanagedRefType{
                .pointee = UnitObjectType(src.scope_class)}};
          },
          // Where nothing says which handle a `null` is, it is held as one that
          // names nothing and is never reached through, as C++ holds a
          // `std::nullptr_t` as a pointer to `void`.
          [&](const hir::NullType&) -> mir::Type {
            return mir::Type{
                mir::UnmanagedRefType{.pointee = unit_.builtins.void_type}};
          },
          [](const hir::VoidType&) -> mir::Type {
            return mir::Type{mir::VoidType{}};
          },
      });
}

}  // namespace lyra::lowering::hir_to_mir
