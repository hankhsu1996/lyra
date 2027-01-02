#include "lyra/hir/type.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Compilation.h>
#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/Type.h>
#include <slang/numeric/ConstantValue.h>
#include <slang/numeric/SVInt.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/field_id.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/randomization_hook.hpp"
#include "lyra/hir/run_time_class_reference.hpp"
#include "lyra/hir/stated_run_time_class.hpp"
#include "lyra/hir/static_property_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/ast_to_hir/accesses.hpp"
#include "lyra/lowering/ast_to_hir/class_methods.hpp"
#include "lyra/lowering/ast_to_hir/constant_value.hpp"
#include "lyra/lowering/ast_to_hir/constraint_block.hpp"
#include "lyra/lowering/ast_to_hir/coverage_library.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_decl.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_answer.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_parameter.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/fixed_name.hpp"
#include "lyra/lowering/ast_to_hir/integral_constant.hpp"
#include "lyra/lowering/ast_to_hir/name_in_a_path.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/random_qualifier.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/std_classes.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/support/range_direction.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

auto LowerScalarAtom(slang::ast::ScalarType::Kind k) -> hir::BitAtom {
  switch (k) {
    case slang::ast::ScalarType::Bit:
      return hir::BitAtom::kBit;
    case slang::ast::ScalarType::Logic:
    case slang::ast::ScalarType::Reg:
      return hir::BitAtom::kLogic;
  }
  throw InternalError("LowerScalarAtom: unknown scalar kind");
}

auto LowerRange(const slang::ConstantRange& r) -> hir::PackedRange {
  return hir::PackedRange{
      .left = static_cast<std::int64_t>(r.left),
      .right = static_cast<std::int64_t>(r.right),
  };
}

// A predefined-width integer is a single-dimension packed array over a scalar
// bit (LRM 7.4.1); `form` records the syntactic origin (`int` vs the equivalent
// `bit signed [31:0]`). Signedness is the declaration's, not the kind's: a
// `signed` or `unsigned` keyword overrides the Table 6-8 default (LRM 6.11.3).
auto LowerPredefinedInteger(
    const UnitLowerer& unit_lowerer,
    const slang::ast::PredefinedIntegerType& type) -> hir::PackedArrayType {
  using SK = slang::ast::PredefinedIntegerType::Kind;
  const auto& builtins = unit_lowerer.Unit().builtins;
  const auto make = [&](hir::TypeId element,
                        std::int64_t msb) -> hir::PackedArrayType {
    return hir::PackedArrayType{
        .dim = hir::PackedRange{.left = msb, .right = 0},
        .element_type = element,
        .signedness = type.isSigned ? hir::Signedness::kSigned
                                    : hir::Signedness::kUnsigned,
    };
  };
  switch (type.integerKind) {
    case SK::Byte:
      return make(builtins.scalar_bit, 7);
    case SK::ShortInt:
      return make(builtins.scalar_bit, 15);
    case SK::Int:
      return make(builtins.scalar_bit, 31);
    case SK::LongInt:
      return make(builtins.scalar_bit, 63);
    case SK::Integer:
      return make(builtins.scalar_logic, 31);
    case SK::Time:
      return make(builtins.scalar_logic, 63);
  }
  throw InternalError("LowerPredefinedInteger: unknown integer kind");
}

// One HIR node per declared dimension (LRM 7.4.1: a packed array is recursively
// other packed arrays / structures). The element is interned and named by its
// `TypeId`, so the nest -- and an aggregate element's identity -- is carried by
// recursion, not flattened here.
auto LowerExplicitPackedArray(
    UnitLowerer& unit_lowerer, const slang::ast::PackedArrayType& array,
    bool outer_signed, source::Span span)
    -> diag::Result<hir::PackedArrayType> {
  auto element = unit_lowerer.InternType(array.elementType, span);
  if (!element) return std::unexpected(std::move(element.error()));
  return hir::PackedArrayType{
      .dim = LowerRange(array.range),
      .element_type = *element,
      .signedness =
          outer_signed ? hir::Signedness::kSigned : hir::Signedness::kUnsigned,
  };
}

auto LowerPackedStruct(
    const slang::ast::PackedStructType& struct_type, source::Span decl_span,
    UnitLowerer& unit_lowerer) -> diag::Result<hir::PackedStructType> {
  std::vector<hir::PackedAggregateField> fields;
  for (const auto& field :
       MembersOfType<slang::ast::FieldSymbol>(struct_type)) {
    auto field_type_or = unit_lowerer.InternType(field.getType(), decl_span);
    if (!field_type_or) {
      return std::unexpected(std::move(field_type_or.error()));
    }
    fields.push_back(
        hir::PackedAggregateField{
            .name = std::string(field.name),
            .type = *field_type_or,
        });
  }
  return hir::PackedStructType{
      .fields = std::move(fields),
      .signedness = struct_type.isSigned ? hir::Signedness::kSigned
                                         : hir::Signedness::kUnsigned,
  };
}

auto LowerPackedUnion(
    const slang::ast::PackedUnionType& union_type, source::Span decl_span,
    UnitLowerer& unit_lowerer) -> diag::Result<hir::PackedUnionType> {
  std::vector<hir::PackedAggregateField> fields;
  for (const auto& field : MembersOfType<slang::ast::FieldSymbol>(union_type)) {
    auto field_type_or = unit_lowerer.InternType(field.getType(), decl_span);
    if (!field_type_or) {
      return std::unexpected(std::move(field_type_or.error()));
    }
    fields.push_back(
        hir::PackedAggregateField{
            .name = std::string(field.name),
            .type = *field_type_or,
        });
  }
  return hir::PackedUnionType{
      .fields = std::move(fields),
      .signedness = union_type.isSigned ? hir::Signedness::kSigned
                                        : hir::Signedness::kUnsigned,
      .tagged = union_type.isTagged,
  };
}

// LRM 7.2.2: a member declaration may carry a default value, a constant
// expression used in place of the member type's Table 7-1 default when the
// enclosing struct is default-constructed. It is held in the member's
// value-form metadata, the shape an enum member carries its value in: the
// default is a value the type holds, not an expression. The front end
// evaluated it when the type was declared, so the value read here is that one.
auto LowerMemberDefault(
    const slang::ast::FieldSymbol& field, source::SpanId span)
    -> diag::Result<std::optional<hir::ConstantValue>> {
  const auto* init = field.getInitializer();
  if (init == nullptr) {
    return std::optional<hir::ConstantValue>{};
  }
  const slang::ConstantValue* constant = init->getConstant();
  if (constant == nullptr) {
    throw InternalError(
        std::format(
            "LowerMemberDefault: the default of member '{}' was evaluated as "
            "a constant where its type was declared, and kept nothing",
            field.name));
  }
  auto value_or = MakeConstantValue(*constant, field.getType(), span);
  if (!value_or) {
    return std::unexpected(std::move(value_or.error()));
  }
  return std::optional<hir::ConstantValue>{*std::move(value_or)};
}

// How `variable`, a property or a structure member, is declared random (LRM
// 18.4). A `randc` one runs through a permutation of its values, held for a
// value of up to 64 bits, which LRM 18.4.2 lets an implementation limit it to;
// an array's elements are each such a value.
auto RandomQualifierOf(
    const slang::ast::ValueSymbol& variable, slang::ast::RandMode mode,
    UnitLowerer& unit_lowerer) -> diag::Result<support::RandomQualifier> {
  const support::RandomQualifier declared = DeclaredRandomQualifier(mode);
  switch (declared) {
    case support::RandomQualifier::kNone:
    case support::RandomQualifier::kRand:
      return declared;
    case support::RandomQualifier::kRandc:
      break;
  }
  const slang::ast::Type* value = &variable.getType().getCanonicalType();
  while (value->isUnpackedArray()) {
    value = &value->getArrayElementType()->getCanonicalType();
  }
  if (value->isIntegral() && value->getBitWidth() > 64) {
    return diag::Fail(
        unit_lowerer.InternSpan(frontend::PointSpanOf(variable.location)),
        diag::DiagCode::kUnsupportedClassFeature,
        "a 'randc' variable wider than 64 bits is not yet supported");
  }
  return declared;
}

auto LowerUnpackedAggregateFields(
    std::span<const slang::ast::FieldSymbol* const> fields,
    source::Span decl_span, UnitLowerer& unit_lowerer)
    -> diag::Result<std::vector<hir::UnpackedAggregateField>> {
  std::vector<hir::UnpackedAggregateField> out;
  out.reserve(fields.size());
  for (const auto* field : fields) {
    auto field_type_or = unit_lowerer.InternType(field->getType(), decl_span);
    if (!field_type_or) {
      return std::unexpected(std::move(field_type_or.error()));
    }
    const source::SpanId span = unit_lowerer.InternSpan(decl_span);
    auto default_or = LowerMemberDefault(*field, span);
    if (!default_or) {
      return std::unexpected(std::move(default_or.error()));
    }
    auto random = RandomQualifierOf(*field, field->randMode, unit_lowerer);
    if (!random) return std::unexpected(std::move(random.error()));
    out.push_back(
        hir::UnpackedAggregateField{
            .name = std::string(field->name),
            .type = *field_type_or,
            .default_init = *std::move(default_or),
            .random = *random,
        });
  }
  return out;
}

auto LowerUnpackedStruct(
    const slang::ast::UnpackedStructType& struct_type, source::Span decl_span,
    UnitLowerer& unit_lowerer) -> diag::Result<hir::UnpackedStructType> {
  hir::TypeDeclarationRef declaration =
      unit_lowerer.TypeDeclarationOf(struct_type);
  auto defined = unit_lowerer.DefineType(
      declaration, [&] -> diag::Result<hir::TypeDefinition> {
        auto fields = LowerUnpackedAggregateFields(
            struct_type.fields, decl_span, unit_lowerer);
        if (!fields) return std::unexpected(std::move(fields.error()));
        return hir::UnpackedStructDefinition{.fields = *std::move(fields)};
      });
  if (!defined) return std::unexpected(std::move(defined.error()));
  return hir::UnpackedStructType{.declaration = std::move(declaration)};
}

// The front end declares a covergroup's, a coverpoint's and a cross's options
// as a structure of each one's own, and a value of one is a value of the
// structure the standard declares for them (LRM 19.10), which the coverage
// library declares too, wherever the two hold the same members in the same
// order.
auto TranslateCoverageOptions(
    UnitLowerer& unit_lowerer, const slang::ast::UnpackedStructType& declared,
    CoverageOptions options, source::Span decl_span)
    -> diag::Result<hir::Type> {
  const CoverageLibrary& library = unit_lowerer.Coverage();
  for (const slang::ast::FieldSymbol* field : declared.fields) {
    if (!OptionMemberOf(library, options, field->name).has_value()) {
      return diag::Fail(
          unit_lowerer.InternSpan(decl_span),
          diag::DiagCode::kUnsupportedTypeKind,
          "the '{}' option is not yet supported", field->name);
    }
  }
  const slang::ast::UnpackedStructType& standard =
      LibraryOptionsStructure(library, options);
  if (!std::ranges::equal(
          declared.fields, standard.fields,
          [](const slang::ast::FieldSymbol* a,
             const slang::ast::FieldSymbol* b) {
            return a->name == b->name && a->getType().isMatching(b->getType());
          })) {
    return diag::Fail(
        unit_lowerer.InternSpan(decl_span),
        diag::DiagCode::kUnsupportedTypeKind,
        "the type of '{}' is not yet supported under the edition of the "
        "standard asked for",
        options.type_option ? "type_option" : "option");
  }
  auto lowered = LowerUnpackedStruct(standard, decl_span, unit_lowerer);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return hir::Type{*std::move(lowered)};
}

// The part of a value of `type` only a tagged union may hold (LRM 7.3) -- a
// string, a handle of any kind, a dynamically sized array -- however deep in
// unpacked arrays, structures and unions it lies, or nothing where no part is
// one.
auto PartOnlyATaggedUnionMayHold(const slang::ast::Type& type)
    -> const slang::ast::Type* {
  const slang::ast::Type& canonical = type.getCanonicalType();
  if (canonical.isString() || canonical.isHandleType() ||
      canonical.isDynamicallySizedArray()) {
    return &canonical;
  }
  if (canonical.isUnpackedArray()) {
    return PartOnlyATaggedUnionMayHold(*canonical.getArrayElementType());
  }
  const auto field_holding_one = [](const auto& aggregate) {
    for (const slang::ast::FieldSymbol* field : aggregate.fields) {
      if (const slang::ast::Type* part =
              PartOnlyATaggedUnionMayHold(field->getType())) {
        return part;
      }
    }
    return static_cast<const slang::ast::Type*>(nullptr);
  };
  if (const auto* structure =
          canonical.as_if<slang::ast::UnpackedStructType>()) {
    return field_holding_one(*structure);
  }
  if (const auto* inner = canonical.as_if<slang::ast::UnpackedUnionType>()) {
    return field_holding_one(*inner);
  }
  return nullptr;
}

auto LowerUnpackedUnion(
    const slang::ast::UnpackedUnionType& union_type, source::Span decl_span,
    UnitLowerer& unit_lowerer) -> diag::Result<hir::UnpackedUnionType> {
  hir::TypeDeclarationRef declaration =
      unit_lowerer.TypeDeclarationOf(union_type);
  auto defined = unit_lowerer.DefineType(
      declaration, [&] -> diag::Result<hir::TypeDefinition> {
        // Both the untagged overlapping-storage form (LRM 7.3) and the tagged
        // type-checked sum form (LRM 7.3.2) come through here.
        //
        // An untagged union's members are views of one storage of bits, so a
        // member owning what it holds, or one whose value is no bits, has no
        // bits to share. The standard admits one only in a tagged union
        // (LRM 7.3, 6.16), and the front end lets a string, a class handle and
        // an event through.
        if (!union_type.isTagged) {
          for (const slang::ast::FieldSymbol* field : union_type.fields) {
            if (const slang::ast::Type* part =
                    PartOnlyATaggedUnionMayHold(field->getType())) {
              return diag::Fail(
                  unit_lowerer.InternSpan(decl_span),
                  diag::DiagCode::kErrorUnionMemberWithoutBits,
                  "an untagged union member cannot hold a '{}'; only a tagged "
                  "union may hold one",
                  part->toString());
            }
          }
        }
        auto fields = LowerUnpackedAggregateFields(
            union_type.fields, decl_span, unit_lowerer);
        if (!fields) return std::unexpected(std::move(fields.error()));
        return hir::UnpackedUnionDefinition{
            .fields = *std::move(fields), .tagged = union_type.isTagged};
      });
  if (!defined) return std::unexpected(std::move(defined.error()));
  return hir::UnpackedUnionType{.declaration = std::move(declaration)};
}

// A member's value varies with the enumeration it belongs to (LRM 6.19), and a
// type is an axis an artifact's identity already has, so settling it here
// cannot cost a second artifact. Where a repeated block declares the
// enumeration itself, the blocks declare different types and are compiled apart
// for that reason rather than for this one.
auto LowerEnum(
    const slang::ast::EnumType& enum_type, source::Span decl_span,
    UnitLowerer& unit_lowerer) -> diag::Result<hir::EnumType> {
  hir::TypeDeclarationRef declaration =
      unit_lowerer.TypeDeclarationOf(enum_type);
  auto defined = unit_lowerer.DefineType(
      declaration, [&] -> diag::Result<hir::TypeDefinition> {
        auto base_type = unit_lowerer.InternType(enum_type.baseType, decl_span);
        if (!base_type) return std::unexpected(std::move(base_type.error()));
        std::vector<hir::EnumMember> members;
        for (const auto& value_sym : enum_type.values()) {
          const auto& cv = value_sym.getValue();
          if (!cv.isInteger()) {
            throw InternalError("LowerEnum: enum value is not integral");
          }
          members.push_back(
              hir::EnumMember{
                  .name = std::string(value_sym.name),
                  .value = LowerSVIntToIntegralConstant(cv.integer()),
              });
        }
        return hir::EnumDefinition{
            .base_type = *base_type, .members = std::move(members)};
      });
  if (!defined) return std::unexpected(std::move(defined.error()));
  return hir::EnumType{.declaration = std::move(declaration)};
}

auto TranslateType(
    UnitLowerer& unit_lowerer, const slang::ast::Type& type,
    source::Span decl_span) -> diag::Result<hir::Type> {
  const auto& canonical = type.getCanonicalType();

  switch (canonical.kind) {
    case slang::ast::SymbolKind::ScalarType: {
      const auto& scalar = canonical.as<slang::ast::ScalarType>();
      return hir::Type{
          hir::ScalarBitType{.atom = LowerScalarAtom(scalar.scalarKind)}};
    }
    case slang::ast::SymbolKind::PredefinedIntegerType: {
      return hir::Type{LowerPredefinedInteger(
          unit_lowerer, canonical.as<slang::ast::PredefinedIntegerType>())};
    }
    case slang::ast::SymbolKind::PackedArrayType: {
      auto pa = LowerExplicitPackedArray(
          unit_lowerer, canonical.as<slang::ast::PackedArrayType>(),
          canonical.isSigned(), decl_span);
      if (!pa.has_value()) {
        return std::unexpected(std::move(pa.error()));
      }
      return hir::Type{*std::move(pa)};
    }
    case slang::ast::SymbolKind::EnumType: {
      auto e = LowerEnum(
          canonical.as<slang::ast::EnumType>(), decl_span, unit_lowerer);
      if (!e.has_value()) {
        return std::unexpected(std::move(e.error()));
      }
      return hir::Type{*std::move(e)};
    }
    case slang::ast::SymbolKind::FloatingType: {
      const auto& f = canonical.as<slang::ast::FloatingType>();
      switch (f.floatKind) {
        case slang::ast::FloatingType::Real:
          return hir::Type{hir::RealType{}};
        case slang::ast::FloatingType::ShortReal:
          return hir::Type{hir::ShortRealType{}};
        case slang::ast::FloatingType::RealTime:
          return hir::Type{hir::RealTimeType{}};
      }
      throw InternalError("TranslateType: unknown FloatingType kind");
    }
    case slang::ast::SymbolKind::StringType:
      return hir::Type{hir::StringType{}};
    case slang::ast::SymbolKind::EventType:
      return hir::Type{hir::EventType{}};
    case slang::ast::SymbolKind::CHandleType:
      return hir::Type{hir::ChandleType{}};
    case slang::ast::SymbolKind::NullType:
      return hir::Type{hir::NullType{}};
    // What the front end gives a mailbox's message type where none was
    // stated, LRM 15.4.9's `dynamic_type`.
    case slang::ast::SymbolKind::UntypedType:
      return hir::Type{hir::DynamicType{}};
    case slang::ast::SymbolKind::ClassType: {
      const auto& class_type = canonical.as<slang::ast::ClassType>();
      if (const auto imported = ImportedLibraryClassOf(class_type)) {
        return hir::Type{hir::ImportedClassHandleType{.klass = *imported}};
      }
      auto class_id = unit_lowerer.ResolveClass(class_type, decl_span);
      if (!class_id) return std::unexpected(std::move(class_id.error()));
      return hir::Type{hir::ClassHandleType{.class_id = *class_id}};
    }
    // A variable of a covergroup's type holds an instance of it (LRM 19.3).
    case slang::ast::SymbolKind::CovergroupType: {
      auto covergroup = unit_lowerer.ResolveCovergroup(
          canonical.as<slang::ast::CovergroupType>(), decl_span);
      if (!covergroup) return std::unexpected(std::move(covergroup.error()));
      return hir::Type{
          hir::CovergroupHandleType{.covergroup = *std::move(covergroup)}};
    }
    case slang::ast::SymbolKind::VoidType:
      return hir::Type{hir::VoidType{}};
    case slang::ast::SymbolKind::PackedStructType: {
      auto s = LowerPackedStruct(
          canonical.as<slang::ast::PackedStructType>(), decl_span,
          unit_lowerer);
      if (!s.has_value()) {
        return std::unexpected(std::move(s.error()));
      }
      return hir::Type{*std::move(s)};
    }
    case slang::ast::SymbolKind::PackedUnionType: {
      auto u = LowerPackedUnion(
          canonical.as<slang::ast::PackedUnionType>(), decl_span, unit_lowerer);
      if (!u.has_value()) {
        return std::unexpected(std::move(u.error()));
      }
      return hir::Type{*std::move(u)};
    }
    case slang::ast::SymbolKind::FixedSizeUnpackedArrayType: {
      const auto& fa = canonical.as<slang::ast::FixedSizeUnpackedArrayType>();
      auto elem_id_or = unit_lowerer.InternType(fa.elementType, decl_span);
      if (!elem_id_or) {
        return std::unexpected(std::move(elem_id_or.error()));
      }
      return hir::Type{hir::UnpackedArrayType{
          .element_type = *elem_id_or,
          .dim =
              hir::UnpackedRange{
                  .left = static_cast<std::int64_t>(fa.range.left),
                  .right = static_cast<std::int64_t>(fa.range.right)},
      }};
    }
    case slang::ast::SymbolKind::DynamicArrayType: {
      const auto& da = canonical.as<slang::ast::DynamicArrayType>();
      auto elem_id_or = unit_lowerer.InternType(da.elementType, decl_span);
      if (!elem_id_or) {
        return std::unexpected(std::move(elem_id_or.error()));
      }
      return hir::Type{hir::DynamicArrayType{.element_type = *elem_id_or}};
    }
    case slang::ast::SymbolKind::QueueType: {
      const auto& q = canonical.as<slang::ast::QueueType>();
      auto elem_id_or = unit_lowerer.InternType(q.elementType, decl_span);
      if (!elem_id_or) {
        return std::unexpected(std::move(elem_id_or.error()));
      }
      // slang encodes the unbounded queue (`[$]`) as maxBound == 0; a bounded
      // queue (`[$:N]`) carries the bound (LRM 7.10.5).
      return hir::Type{hir::QueueType{
          .element_type = *elem_id_or,
          .max_bound = q.maxBound == 0
                           ? std::nullopt
                           : std::optional<std::uint64_t>{q.maxBound},
      }};
    }
    case slang::ast::SymbolKind::AssociativeArrayType: {
      const auto& aa = canonical.as<slang::ast::AssociativeArrayType>();
      auto elem_id_or = unit_lowerer.InternType(aa.elementType, decl_span);
      if (!elem_id_or) {
        return std::unexpected(std::move(elem_id_or.error()));
      }
      // LRM 7.8.1 wildcard index (`[*]`) declares no index type: the key is any
      // integral value identified by its magnitude, carried by the dedicated
      // wildcard-index key type.
      if (aa.indexType == nullptr) {
        return hir::Type{hir::AssociativeArrayType{
            .element_type = *elem_id_or,
            .key_type = unit_lowerer.Unit().builtins.wildcard_index,
        }};
      }
      // A declared index is of any type equality is defined for (LRM 7.8.2 --
      // 7.8.5), which the front end holds a declaration to.
      auto key_id_or = unit_lowerer.InternType(*aa.indexType, decl_span);
      if (!key_id_or) {
        return std::unexpected(std::move(key_id_or.error()));
      }
      return hir::Type{hir::AssociativeArrayType{
          .element_type = *elem_id_or,
          .key_type = *key_id_or,
      }};
    }
    case slang::ast::SymbolKind::UnpackedStructType: {
      const auto& structure = canonical.as<slang::ast::UnpackedStructType>();
      if (const std::optional<CoverageOptions> options =
              OptionsDeclaredAs(structure)) {
        return TranslateCoverageOptions(
            unit_lowerer, structure, *options, decl_span);
      }
      auto s = LowerUnpackedStruct(structure, decl_span, unit_lowerer);
      if (!s) return std::unexpected(std::move(s.error()));
      return hir::Type{*std::move(s)};
    }
    case slang::ast::SymbolKind::UnpackedUnionType: {
      auto u = LowerUnpackedUnion(
          canonical.as<slang::ast::UnpackedUnionType>(), decl_span,
          unit_lowerer);
      if (!u) return std::unexpected(std::move(u.error()));
      return hir::Type{*std::move(u)};
    }
    // LRM 25.9: the type names the interface together with the parameters it
    // was given, and code holding one compiles against what that interface
    // publishes, so it names the interface's unit.
    case slang::ast::SymbolKind::VirtualInterfaceType:
      return hir::Type{hir::VirtualInterfaceType{
          .scope_class = unit_lowerer.InterfaceClassOf(
              canonical.as<slang::ast::VirtualInterfaceType>().iface)}};
    // What is left is no type a value has: a type the front end gives a formal
    // whose argument stands in its place, and one it reported an error on.
    default:
      throw InternalError(
          std::format(
              "TranslateType: '{}' is the type of no value a design holds -- "
              "please report this as a bug",
              canonical.toString()));
  }
}

// Looks up the given method name in `derived_cls`'s base chain for a pure
// virtual prototype (LRM 8.21) an implementation on `derived_cls` should
// override. Slang's `checkForOverride` establishes a
// `SubroutineSymbol::getOverride()` link only when the base method is itself
// a `SubroutineSymbol`; when the base declares the method as `pure virtual`
// (a `MethodPrototypeSymbol`), slang leaves the derived method's
// `overrides` unset, so this lookup re-establishes the link. Slang's own
// `Scope::find` already flattens the ancestor chain by unwrapping the
// `TransparentMember` wrappers each inheriting scope inserts, so one query
// on the immediate base scope reaches the actual declaration wherever it
// sits in the chain.
auto FindOverriddenPureInBaseChain(
    const slang::ast::ClassType& derived_cls, std::string_view method_name)
    -> const slang::ast::MethodPrototypeSymbol* {
  const auto* base_type = derived_cls.getBaseClass();
  if (base_type == nullptr) return nullptr;
  const auto& base_cls =
      base_type->getCanonicalType().as<slang::ast::ClassType>();
  const auto* found = base_cls.find(method_name);
  if (found == nullptr ||
      found->kind != slang::ast::SymbolKind::MethodPrototype) {
    return nullptr;
  }
  const auto& proto = found->as<slang::ast::MethodPrototypeSymbol>();
  if (!proto.flags.has(slang::ast::MethodFlags::Pure)) return nullptr;
  return &proto;
}

// Locates the pure virtual method prototype (LRM 8.26) an interface class
// the interface class `cls` extends declares, matched by name: an interface
// class restating a method of one it extends states the same behavior.
// Interfaces are consulted in declaration order, and the first match wins
// (LRM 8.26.6.1 name conflict resolution).
//
// A class of the source language implementing an interface class is not
// asked this. Its method answers the interface's behavior, and it is also a
// behavior of the class's own lineage, which a class extending it may take
// over; which lineage behavior answers each interface behavior is the class's
// conformance, stated beside its methods.
auto FindOverriddenPureInExtendedInterfaces(
    const slang::ast::ClassType& cls, std::string_view method_name)
    -> const slang::ast::MethodPrototypeSymbol* {
  for (const auto* iface : cls.getDeclaredInterfaces()) {
    const auto& iface_cls =
        iface->getCanonicalType().as<slang::ast::ClassType>();
    const auto* found = iface_cls.find(method_name);
    if (found == nullptr ||
        found->kind != slang::ast::SymbolKind::MethodPrototype) {
      continue;
    }
    const auto& proto = found->as<slang::ast::MethodPrototypeSymbol>();
    if (!proto.flags.has(slang::ast::MethodFlags::Pure)) continue;
    return &proto;
  }
  return nullptr;
}

// LRM 8.7: a class the source declares without a `function new` still has a
// constructor -- the implicit `new`, whose only effect is the property
// initialization every class performs. One extending `B(default)` is the
// exception: its implicit `new` takes its base's arguments (LRM 8.17), and the
// front end states it as a constructor of the class. This one is modeled as a
// constructor with no formals and an empty body; what construction does is
// composed onto that body afterwards, the same way it is for a user-written
// constructor -- the property initializers, and the arguments the base's
// construction is entered with.
auto SynthesizeDefaultConstructor(
    hir::TypeId void_type, source::SpanId class_at,
    const WalkFrame& class_frame, bool track_caller) -> hir::SubroutineDecl {
  hir::ProceduralBody body;
  // A default constructor runs nothing of its own; the class's field
  // initializers are composed into it afterwards.
  const hir::StmtId root_stmt =
      body.stmts.Add(hir::Stmt{.data = hir::EmptyStmt{}, .span = class_at});
  body.root_scope = class_frame.SealScope(
      OpenProceduralScope{
          class_frame.ProceduralScopes().Declare(),
          hir::ProceduralScopeKind::kFunction, std::string{"new"}});
  return hir::SubroutineDecl{
      .name = "new",
      .kind = hir::SubroutineKind::kFunction,
      .result_type = void_type,
      .params = {},
      .result_var = std::nullopt,
      .body = std::move(body),
      .root_stmt = root_stmt,
      .summary = {},
      .track_caller = track_caller,
      .span = class_at};
}

// The class declaring `member`, a method or a constraint block. A method
// defined out of block (LRM 8.24) and the stub standing for a pure virtual one
// (LRM 8.21) sit in that class as well.
auto OwningClassOf(const slang::ast::Symbol& member)
    -> const slang::ast::ClassType& {
  return member.getParentScope()->asSymbol().as<slang::ast::ClassType>();
}

// Whether `overridden` belongs to the lineage of `cls`: always for an interface
// class, whose lineage is what it extends, and otherwise unless it is declared
// by an interface class.
auto InLineageOf(
    const slang::ast::ClassType& cls,
    const slang::ast::SubroutineSymbol& overridden) -> bool {
  return cls.isInterface || !OwningClassOf(overridden).isInterface;
}

// The method of `cls`'s lineage the name `name` finds, as the front end finds
// the implementation of an interface class's behavior; nothing where the
// lineage declares none, which only an abstract class leaves so.
auto ImplementationOf(const slang::ast::ClassType& cls, std::string_view name)
    -> const slang::ast::SubroutineSymbol* {
  const slang::ast::Symbol* found = cls.find(name);
  if (found == nullptr) {
    return nullptr;
  }
  const slang::ast::SubroutineSymbol* method = SubroutineOf(*found);
  return method != nullptr && InLineageOf(cls, *method) ? method : nullptr;
}

// The method this one overrides in its own lineage, or nothing where it
// introduces its own behaviour. The frontend resolves the ordinary case, having
// already matched signature, direction, return type and every other LRM 8.20
// compatibility rule, so that answer is consumed rather than recomputed. It
// leaves the link unset in the two cases where the overridden declaration
// carries no body -- a pure virtual method in the base chain (LRM 8.21) and,
// for an interface class, the contract of one it extends (LRM 8.26) -- so those
// are re-established against the chains that can hold one, and each answers
// through the stub carrying its signature. An interface class a class of the
// source implements is not in its lineage, so a method answering one of its
// behaviors overrides nothing by doing so.
auto OverriddenMethod(
    const slang::ast::ClassType& cls,
    const slang::ast::SubroutineSymbol& method)
    -> const slang::ast::SubroutineSymbol* {
  if (const auto* resolved = method.getOverride(); resolved != nullptr) {
    return InLineageOf(cls, *resolved) ? resolved : nullptr;
  }
  // A method declared as an `extern` prototype and defined out of block (LRM
  // 8.24) is two symbols, and the override link sits on the prototype -- the
  // declaration standing in the class body, which is where the base chain was
  // in scope. The definition is the same method and answers the same, so a
  // consumer that asked only the definition would read every out-of-block
  // override as introducing behaviour of its own.
  if (const auto* prototype = method.getPrototype(); prototype != nullptr) {
    if (const auto* target = prototype->getOverride(); target != nullptr) {
      if (const auto* resolved = SubroutineOf(*target);
          resolved != nullptr && InLineageOf(cls, *resolved)) {
        return resolved;
      }
    }
  }
  const slang::ast::MethodPrototypeSymbol* contract =
      FindOverriddenPureInBaseChain(cls, method.name);
  if (contract == nullptr && cls.isInterface) {
    contract = FindOverriddenPureInExtendedInterfaces(cls, method.name);
  }
  if (contract == nullptr) {
    return nullptr;
  }
  const auto* stub = contract->getSubroutine();
  if (stub == nullptr) {
    throw InternalError(
        "OverriddenMethod: pure virtual prototype has no stub subroutine "
        "slang normally materializes");
  }
  return stub;
}

// The method whose introduction the behavior `method` of `cls` overrides
// (LRM 8.20): the root of its override chain, or nothing where `method`
// introduces its own behavior.
auto IntroducingMethod(
    const slang::ast::ClassType& cls,
    const slang::ast::SubroutineSymbol& method)
    -> const slang::ast::SubroutineSymbol* {
  const slang::ast::SubroutineSymbol* introducing = nullptr;
  const slang::ast::ClassType* in = &cls;
  const slang::ast::SubroutineSymbol* at = &method;
  while (const slang::ast::SubroutineSymbol* overridden =
             OverriddenMethod(*in, *at)) {
    introducing = overridden;
    in = &OwningClassOf(*overridden);
    at = overridden;
  }
  return introducing;
}

// The member that introduced the behavior `member` is part of -- a method, or a
// constraint block, which is overridden as one (LRM 18.5.2): itself where it
// introduces one.
auto IntroducingOf(const slang::ast::Symbol& member)
    -> const slang::ast::Symbol& {
  if (const auto* block = member.as_if<slang::ast::ConstraintBlockSymbol>()) {
    return IntroducingConstraintBlock(*block);
  }
  const auto& method = member.as<slang::ast::SubroutineSymbol>();
  const slang::ast::SubroutineSymbol* introducing =
      IntroducingMethod(OwningClassOf(method), method);
  return introducing == nullptr ? method : *introducing;
}

// A constraint block (LRM 18.5) as the method of its class it is: called with
// the problem of the call of `randomize()` that reaches it, its body the one
// constraint tree it states. Every block is virtual, and one of a name a class
// it extends declares overrides that one (LRM 18.5.2); a static block's mode is
// its class's rather than the object's, and it still constrains the object it
// is called on (LRM 18.5.10). A `pure` block states only that every class
// extending it defines one (LRM 18.5.1).
auto LowerConstraintBlockDecl(
    UnitLowerer& unit_lowerer, const slang::ast::ConstraintBlockSymbol& block,
    const WalkFrame& class_frame) -> diag::Result<hir::SubroutineDecl> {
  const auto [body_owner, declared_at] = unit_lowerer.EnterOwner(block);
  const diag::FailureContext at(declared_at);
  hir::ProceduralBody body;
  ProcessLowerer lowerer(unit_lowerer, block);
  OpenProceduralScope root{
      unit_lowerer.LookupProceduralScope(block),
      hir::ProceduralScopeKind::kConstraintBlock, NameInAPath(block)};
  const WalkFrame frame =
      class_frame.WithProceduralBody(&body, body_owner).WithOpenScope(&root);
  const bool is_pure = block.flags.has(slang::ast::ConstraintBlockFlags::Pure);
  const bool is_static =
      block.flags.has(slang::ast::ConstraintBlockFlags::Static);
  // Whether a static block is on is kept for its class (LRM 18.5.10), which the
  // code asking names.
  if (is_static) unit_lowerer.StateSpecialization();
  std::optional<hir::StmtId> root_stmt;
  if (!is_pure) {
    auto constraints = lowerer.LowerConstraint(block.getConstraints(), frame);
    if (!constraints) return std::unexpected(std::move(constraints.error()));
    root_stmt = body.stmts.Add(
        hir::Stmt{
            .data =
                hir::ConstraintStmt{
                    .constraints =
                        body.code.constraints.Add(*std::move(constraints))},
            .span = declared_at});
  }
  body.root_scope = frame.SealScope(std::move(root));

  return hir::SubroutineDecl{
      .name = std::string{block.name},
      .kind = is_static ? hir::SubroutineKind::kStaticConstraintBlock
                        : hir::SubroutineKind::kConstraintBlock,
      .result_type = unit_lowerer.Unit().builtins.void_type,
      .params = {},
      .result_var = std::nullopt,
      .body = std::move(body),
      .root_stmt = root_stmt,
      .summary = {},
      .span = declared_at};
}

// The bodies of a class whose static variables the class keeps (LRM 6.21): its
// methods that have a body, in the order the class places them, then its
// constructor.
auto StaticBodiesOf(
    std::span<const slang::ast::SubroutineSymbol* const> defined_methods,
    const slang::ast::SubroutineSymbol* constructor)
    -> std::vector<const slang::ast::SubroutineSymbol*> {
  std::vector<const slang::ast::SubroutineSymbol*> bodies{
      defined_methods.begin(), defined_methods.end()};
  if (constructor != nullptr) bodies.push_back(constructor);
  return bodies;
}

// The properties `cls` declares, instance and static alike, as the class
// places them: the ones another unit may name first, in declaration order, then
// the `local` ones (LRM 8.18), so the class and every unit reading its
// declaration count one position for each, and adding a `local` property moves
// none a referrer counted. The front end lists inherited members among a
// class's own, which are left out.
auto PropertiesAsPlacedIn(const slang::ast::ClassType& cls)
    -> std::vector<const slang::ast::ClassPropertySymbol*> {
  std::vector<const slang::ast::ClassPropertySymbol*> properties;
  for (const bool published : {true, false}) {
    for (const auto& prop :
         MembersOfType<slang::ast::ClassPropertySymbol>(cls)) {
      if (prop.getParentScope() == &cls &&
          (prop.visibility != slang::ast::Visibility::Local) == published) {
        properties.push_back(&prop);
      }
    }
  }
  return properties;
}

// Every interface class a value of `cls`, itself no interface class, is also a
// value of (LRM 8.26.5), each once. The front end lists, of each class, what it
// names and what those extend; what the classes it extends implement is theirs,
// so the lineage is walked from its root.
auto InterfacesOfLineage(const slang::ast::ClassType& cls)
    -> std::vector<const slang::ast::ClassType*> {
  std::vector<const slang::ast::ClassType*> lineage;
  for (const slang::ast::ClassType* at = &cls; at != nullptr;) {
    lineage.push_back(at);
    const slang::ast::Type* base = at->getBaseClass();
    at = base == nullptr
             ? nullptr
             : &base->getCanonicalType().as<slang::ast::ClassType>();
  }
  std::vector<const slang::ast::ClassType*> interfaces;
  for (const slang::ast::ClassType* of : std::views::reverse(lineage)) {
    for (const slang::ast::Type* iface_type : of->getImplementedInterfaces()) {
      const auto* iface =
          &iface_type->getCanonicalType().as<slang::ast::ClassType>();
      if (!std::ranges::contains(interfaces, iface)) {
        interfaces.push_back(iface);
      }
    }
  }
  return interfaces;
}

// What `randomize()` calls in place of the hook `method` is named for, on an
// object of the class declaring `method` (LRM 18.6.2).
auto HookReplacedBy(const slang::ast::SubroutineSymbol& method)
    -> std::optional<hir::RandomizationHook> {
  if (!method.flags.has(slang::ast::MethodFlags::PrePostRandomize)) {
    return std::nullopt;
  }
  return LowerRandomizationHookName(method.name);
}

}  // namespace

auto UnitLowerer::MethodPositionIn(
    const slang::ast::ClassType& owner, const slang::ast::Symbol& member)
    -> hir::MethodId {
  // A class `std` declares is Lyra's definition of it (LRM 15.3, 15.4, 9.7),
  // whose member of the front end's builtin one's name is the one a call of it
  // reaches; the name is the only thing the two declarations share.
  const slang::ast::ClassType* definition = facts_.StdDefinitionOf(owner);
  const slang::ast::ClassType& declaring =
      definition != nullptr ? *definition : owner;
  const slang::ast::Symbol* declared = &member;
  if (definition != nullptr) {
    declared = definition->find(member.name);
    if (const auto* proto =
            declared == nullptr
                ? nullptr
                : declared->as_if<slang::ast::MethodPrototypeSymbol>()) {
      declared = proto->getSubroutine();
    }
    if (declared == nullptr) {
      throw InternalError(
          std::format(
              "UnitLowerer::MethodPositionIn: Lyra's definition of '{}' "
              "declares no '{}' -- please report this as a bug",
              owner.name, member.name));
    }
  }
  const ClassMethods& methods = MethodsOf(declaring);
  if (const auto* block =
          declared->as_if<slang::ast::ConstraintBlockSymbol>()) {
    return methods.PositionOf(*block);
  }
  return methods.PositionOf(declared->as<slang::ast::SubroutineSymbol>());
}

auto UnitLowerer::MethodsOf(const slang::ast::ClassType& cls)
    -> const ClassMethods& {
  const auto known = class_methods_.find(&cls);
  if (known != class_methods_.end()) return known->second;
  return class_methods_.emplace(&cls, ClassMethodsOf(cls)).first->second;
}

auto UnitLowerer::ConstructorDefaultsOf(
    const slang::ast::ClassType& cls, source::Span span)
    -> diag::Result<std::vector<std::optional<hir::ClassMethodTarget>>> {
  auto id = ResolveClass(cls, span);
  if (!id) return std::unexpected(std::move(id.error()));
  const ClassMethods& members = MethodsOf(*Defining(cls));
  // A class with no constructor among its members has the implicit `new`,
  // which takes nothing (LRM 8.7); the one a class extending `B(default)` has
  // is among them (LRM 8.17).
  if (members.constructor == nullptr) return {};
  const slang::ast::SubroutineSymbol& constructor = *members.constructor;
  const std::optional<DefaultExpansion> expansion =
      DefaultExpansionOf(constructor);
  std::vector<std::optional<hir::ClassMethodTarget>> taken;
  if (expansion.has_value()) {
    auto base_defaults = ConstructorDefaultsOf(
        cls.getBaseClass()->getCanonicalType().as<slang::ast::ClassType>(),
        span);
    if (!base_defaults)
      return std::unexpected(std::move(base_defaults.error()));
    taken = *std::move(base_defaults);
  }
  std::vector<std::optional<hir::ClassMethodTarget>> defaults;
  const std::vector<std::optional<hir::MethodId>> own =
      members.DefaultsOf(constructor);
  for (std::size_t i = 0; i < own.size(); ++i) {
    if (expansion.has_value() && expansion->Takes(i)) {
      defaults.push_back(taken[i - expansion->first]);
      continue;
    }
    defaults.push_back(own[i].transform([&](hir::MethodId method) {
      return hir::ClassMethodTarget{.owner = *id, .method = method};
    }));
  }
  return defaults;
}

// A member of a class is at the position its declaration gives it, found by
// its name, whichever unit declares the class: a class declares at most one
// member under a name.
auto UnitLowerer::PropertyPositionOf(hir::ClassId cls, std::string_view name)
    -> hir::FieldId {
  return Positioned(
      cls, name, DeclarationOf(cls).properties.IdOf(std::string{name}));
}

auto UnitLowerer::StaticPropertyPositionOf(
    hir::ClassId cls, const support::QualifiedName& name)
    -> hir::StaticPropertyId {
  return Positioned(
      cls, support::DisplayOf(name),
      DeclarationOf(cls).static_properties.IdOf(name));
}

auto UnitLowerer::MakeClassMethodTarget(
    const slang::ast::ClassType& owner, const slang::ast::Symbol& member,
    source::Span span) -> diag::Result<hir::ClassMethodTarget> {
  auto owner_id = ResolveClass(owner, span);
  if (!owner_id) return std::unexpected(std::move(owner_id.error()));
  return hir::ClassMethodTarget{
      .owner = *owner_id, .method = MethodPositionIn(owner, member)};
}

auto UnitLowerer::BehaviorNamedBy(
    const slang::ast::SubroutineSymbol& method, source::Span span)
    -> diag::Result<hir::ClassMethodTarget> {
  const slang::ast::Symbol& introducing = IntroducingOf(method);
  return MakeClassMethodTarget(OwningClassOf(introducing), introducing, span);
}

auto UnitLowerer::ResolveClassType(
    const slang::ast::Type& type, source::Span span)
    -> diag::Result<hir::ClassId> {
  return ResolveClass(
      type.getCanonicalType().as<slang::ast::ClassType>(), span);
}

auto UnitLowerer::MakeCalleeInterface(
    const slang::ast::SubroutineSymbol& sym, source::Span span)
    -> diag::Result<hir::CalleeInterface> {
  std::vector<hir::CalleeParam> params;
  params.reserve(sym.getArguments().size());
  for (const auto* formal : sym.getArguments()) {
    auto formal_type = InternType(formal->getType(), span);
    if (!formal_type) return std::unexpected(std::move(formal_type.error()));
    params.push_back(
        hir::CalleeParam{
            .direction = ParamDirectionOf(*formal), .type = *formal_type});
  }
  return hir::CalleeInterface{
      .kind = ToHirSubroutineKind(sym.subroutineKind),
      .params = std::move(params),
      .track_caller = TracksCaller(sym)};
}

auto UnitLowerer::InternDefaultType(
    const slang::ast::FormalArgumentSymbol& formal, source::Span span)
    -> diag::Result<hir::TypeId> {
  switch (ParamDirectionOf(formal)) {
    case hir::ParamDirection::kInput:
      // An open array crosses at its actual's type, a default's included
      // (LRM 35.6.1.1).
      return HoldsOpenArray(formal.getType())
                 ? InternExpressionType(DefaultExpressionOf(formal), span)
                 : InternType(formal.getType(), span);
    case hir::ParamDirection::kOutput:
    case hir::ParamDirection::kInOut:
    case hir::ParamDirection::kRef:
    case hir::ParamDirection::kConstRef:
      return InternExpressionType(DefaultExpressionOf(formal), span);
  }
  throw InternalError("InternDefaultType: unknown direction");
}

auto UnitLowerer::MakeEvaluatorInterface(
    std::span<const EvaluatorParameter> parameters, source::Span span)
    -> diag::Result<hir::CalleeInterface> {
  std::vector<hir::CalleeParam> params;
  params.reserve(parameters.size());
  for (const EvaluatorParameter& parameter : parameters) {
    auto type = InternType(parameter.variable->getType(), span);
    if (!type) return std::unexpected(std::move(type.error()));
    params.push_back(
        hir::CalleeParam{.direction = parameter.direction, .type = *type});
  }
  return hir::CalleeInterface{
      .kind = hir::SubroutineKind::kFunction, .params = std::move(params)};
}

auto UnitLowerer::MakeClassPropertyTarget(
    const slang::ast::ClassType& owner,
    const slang::ast::ClassPropertySymbol& prop, source::Span span)
    -> diag::Result<hir::ClassPropertyTarget> {
  if (const auto* held = InheritedCovergroupProperty(prop)) {
    return MakeClassPropertyTarget(
        held->getParentScope()->asSymbol().as<slang::ast::ClassType>(), *held,
        span);
  }
  auto owner_id = ResolveClass(owner, span);
  if (!owner_id) return std::unexpected(std::move(owner_id.error()));
  // `owner` is the class that declares the property, which the front end
  // settled when it resolved the name -- so the declaration to read is that
  // class's and no lineage is climbed. Which storage the access reaches follows
  // from the class the access names rather than from what the value turns out
  // to be (LRM 8.14), and an ancestor answering to the same identifier is a
  // different property that an access naming this class must not reach.
  return hir::ClassPropertyTarget{
      .owner = *owner_id, .field = PropertyPositionOf(*owner_id, prop.name)};
}

auto UnitLowerer::ObjectHavingMembersOf(
    hir::ClassId cls, hir::ExprId object, const WalkFrame& frame,
    source::Span span) const -> hir::ExprId {
  const hir::Expr& handle = frame.Exprs().Get(object);
  const hir::TypeId declaring =
      unit_.types.Intern(hir::Type{hir::ClassHandleType{.class_id = cls}});
  if (handle.type == declaring || hir::IsThisHandle(handle)) return object;
  return frame.Exprs().Add(
      hir::MakeImplicitConversionExpr(
          object, declaring, frame.InternSpan(span)));
}

auto UnitLowerer::ResolveClass(
    const slang::ast::ClassType& cls, source::Span span)
    -> diag::Result<hir::ClassId> {
  // A class `std` declares is the class Lyra's definition of it is, wherever
  // it is named.
  if (const slang::ast::ClassType* definition = facts_.StdDefinitionOf(cls)) {
    return ResolveClass(*definition, span);
  }
  // A class this unit has already classified reads its identity straight from
  // the cache. Only the first reference to a class runs the boundary walk that
  // answers "which CU declares it?" and stores the result.
  if (const auto it = class_cache_.find(&cls); it != class_cache_.end()) {
    return it->second;
  }
  if (!Owns(cls)) {
    DeclarationName name = DeclarationNameOf(cls, Names());
    const hir::ClassId id = unit_.classes.Import(
        hir::ClassKey{
            .unit_name = std::move(name.unit_name),
            .class_path = std::move(name.path),
            .specialization = std::move(name.specialization)});
    class_cache_.emplace(&cls, id);
    return id;
  }
  // A class of this unit the declaration walk has not reached yet, which a
  // declaration minted before it can name: mint it now, so a reference and the
  // walk converge on the same identity whichever reaches the class first.
  return InternOwnClass(cls, span);
}

auto UnitLowerer::Defining(const slang::ast::ClassType& cls) const
    -> const slang::ast::ClassType* {
  const slang::ast::ClassType* definition = facts_.StdDefinitionOf(cls);
  return definition == nullptr ? &cls : definition;
}

auto UnitLowerer::Defining(const slang::ast::SubroutineSymbol& method) const
    -> const slang::ast::SubroutineSymbol* {
  const auto& declaring = OwningClassOf(method);
  const slang::ast::ClassType* definition = facts_.StdDefinitionOf(declaring);
  return definition == nullptr ? &method : &DefiningMethod(*definition, method);
}

auto UnitLowerer::DeclareStorage(
    const slang::ast::ClassType& cls, source::Span span)
    -> diag::Result<ClassStorage> {
  ClassStorage storage;
  for (const slang::ast::ClassPropertySymbol* property :
       PropertiesAsPlacedIn(cls)) {
    const slang::ast::ClassPropertySymbol& prop = *property;
    // The variable of a covergroup extending a base's names the base's
    // instance, which it replaces (LRM 19.4.1), and so is no storage here.
    if (InheritedCovergroupProperty(prop) != nullptr) {
      continue;
    }
    auto prop_type = InternPropertyType(prop, span);
    if (!prop_type) return std::unexpected(std::move(prop_type.error()));
    auto random = RandomQualifierOf(prop, prop.randMode, *this);
    if (!random) return std::unexpected(std::move(random.error()));
    // LRM 8.9 / 8.10 keyword position: `static <T> x` marks a type-associated
    // property, whose storage the type owns rather than each object of it.
    // How many such cells exist is a separate question, answered by how many
    // times the class declaration is replicated, and not one HIR settles.
    // Instance properties and static properties live in disjoint arenas because
    // their identity spaces do not overlap and each downstream reference form
    // names one or the other.
    if (prop.lifetime == slang::ast::VariableLifetime::Static) {
      support::QualifiedName name =
          support::UnqualifiedName(std::string{prop.name});
      storage.statics.Add(
          hir::DeclaredStatic{
              .name = std::move(name), .type = *prop_type, .random = *random});
      continue;
    }
    storage.properties.Add(
        hir::DeclaredProperty{
            .name = std::string(prop.name),
            .type = *prop_type,
            .random = *random,
            .copied =
                !NamesEmbeddedCovergroup(prop) && !IsLeftOutOfACopy(prop)});
  }
  const ClassMethods& members = MethodsOf(cls);
  // A static variable a method or the constructor declares is storage the
  // class keeps, as a static property is (LRM 6.21): one for the class whatever
  // object a call runs on. So the class declares it, after its properties,
  // under the name it knows it by, and every body naming it -- the subroutine's
  // own included -- names this entry.
  for (const slang::ast::SubroutineSymbol* body :
       StaticBodiesOf(members.defined, members.constructor)) {
    for (QualifiedStatic& local : QualifiedStaticsOf(*body)) {
      auto var_type = InternType(
          local.var->getType(), frontend::PointSpanOf(local.var->location));
      if (!var_type) return std::unexpected(std::move(var_type.error()));
      storage.statics.Add(
          hir::DeclaredStatic{
              .name = std::move(local.name),
              .type = *var_type,
              .random = support::RandomQualifier::kNone});
    }
  }
  return storage;
}

auto UnitLowerer::DeclareConstructor(
    const slang::ast::ClassType& cls, source::Span span)
    -> diag::Result<std::optional<hir::DeclaredConstructor>> {
  if (cls.isInterface) return std::nullopt;
  // A class with no constructor among its members has the implicit `new`,
  // which takes nothing (LRM 8.7); the one a class extending `B(default)` has
  // is among them (LRM 8.17).
  const slang::ast::SubroutineSymbol* constructor = MethodsOf(cls).constructor;
  if (constructor == nullptr) {
    return hir::DeclaredConstructor{
        .interface =
            hir::CalleeInterface{
                .kind = hir::SubroutineKind::kFunction,
                .params = {},
                .track_caller = DeclaredInLibraryText(cls)},
        .defaults = {}};
  }
  auto interface = MakeCalleeInterface(*constructor, span);
  if (!interface) return std::unexpected(std::move(interface.error()));
  auto defaults = ConstructorDefaultsOf(cls, span);
  if (!defaults) return std::unexpected(std::move(defaults.error()));
  return hir::DeclaredConstructor{
      .interface = *std::move(interface), .defaults = *std::move(defaults)};
}

// What answers a behavior is what the front end resolves the behavior's name to
// in the class. Each is named as an override names what it overrides, and a
// behavior an interface class restates from one it extends is stated where it
// was introduced.
auto UnitLowerer::DeclareConformance(
    const slang::ast::ClassType& cls, source::Span span)
    -> diag::Result<std::vector<hir::ConformingBehavior>> {
  std::vector<hir::ConformingBehavior> conforming;
  if (cls.isInterface) return conforming;
  const auto named = [&](const slang::ast::Symbol& introducing) {
    return MakeClassMethodTarget(OwningClassOf(introducing), introducing, span);
  };
  for (const slang::ast::ClassType* iface : InterfacesOfLineage(cls)) {
    for (const auto& proto :
         MembersOfType<slang::ast::MethodPrototypeSymbol>(*iface)) {
      const slang::ast::SubroutineSymbol* behavior = proto.getSubroutine();
      if (behavior == nullptr ||
          IntroducingMethod(*iface, *behavior) != nullptr) {
        continue;
      }
      auto stated = named(*behavior);
      if (!stated) return std::unexpected(std::move(stated.error()));
      std::optional<hir::ClassMethodTarget> answered_by;
      if (const slang::ast::SubroutineSymbol* answer =
              ImplementationOf(cls, behavior->name)) {
        auto answering = named(IntroducingOf(*answer));
        if (!answering) {
          return std::unexpected(std::move(answering.error()));
        }
        answered_by = *std::move(answering);
      }
      conforming.push_back(
          hir::ConformingBehavior{
              .interface_behavior = *std::move(stated),
              .answered_by = std::move(answered_by)});
    }
  }
  return conforming;
}

auto UnitLowerer::OverrideOf(
    const slang::ast::Symbol& introducing, bool is_pure, source::Span span)
    -> diag::Result<hir::MethodDispatch> {
  auto overridden =
      MakeClassMethodTarget(OwningClassOf(introducing), introducing, span);
  if (!overridden) return std::unexpected(std::move(overridden.error()));
  return hir::OverridesVirtual{
      .is_pure = is_pure, .overridden = *std::move(overridden)};
}

auto UnitLowerer::DeclareMethod(
    const slang::ast::ClassType& cls,
    const slang::ast::SubroutineSymbol& method, bool is_pure, source::Span span)
    -> diag::Result<hir::DeclaredMethod> {
  const auto dispatch_of = [&] -> diag::Result<hir::MethodDispatch> {
    if (method.flags.has(slang::ast::MethodFlags::Static)) {
      return hir::TypeAssociated{};
    }
    // A method overriding another is virtual whether or not it repeats the
    // keyword (LRM 8.20), so the override is asked first.
    if (const slang::ast::SubroutineSymbol* introducing =
            IntroducingMethod(cls, method)) {
      return OverrideOf(*introducing, is_pure, span);
    }
    if (method.isVirtual()) {
      return hir::IntroducesVirtual{.is_pure = is_pure};
    }
    return hir::NotVirtual{};
  };
  auto interface = MakeCalleeInterface(method, span);
  if (!interface) return std::unexpected(std::move(interface.error()));
  auto result_type = InternType(method.getReturnType(), span);
  if (!result_type) return std::unexpected(std::move(result_type.error()));
  auto dispatch = dispatch_of();
  if (!dispatch) return std::unexpected(std::move(dispatch.error()));
  return hir::DeclaredMethod{
      .prototype =
          hir::SubroutinePrototype{
              .name = std::string{method.name},
              .interface = *std::move(interface),
              .result_type = *result_type},
      .defaults = MethodsOf(cls).DefaultsOf(method),
      .dispatch = *dispatch,
      .replaces = is_pure ? std::nullopt : HookReplacedBy(method),
      .makes = std::nullopt};
}

// A formal's default is evaluated in the class each time a call omits it, so
// each is a method of the class a caller asks for. It runs where the method it
// belongs to does, with no say for the object in which default a call takes
// (LRM 8.20): on the object for a method's, the object being built for a
// constructor's (LRM 8.7), and on no object for a static method and for an
// interface class's, a constant that is the same for every class implementing
// it (LRM 8.26.8).
auto UnitLowerer::DeclareDefaultEvaluator(
    const slang::ast::ClassType& cls,
    const slang::ast::SubroutineSymbol& method,
    const slang::ast::FormalArgumentSymbol& formal, source::Span span)
    -> diag::Result<hir::DeclaredMethod> {
  auto result_type = InternDefaultType(formal, span);
  if (!result_type) return std::unexpected(std::move(result_type.error()));
  auto interface =
      MakeEvaluatorInterface(EvaluatorParametersOf(method, formal), span);
  if (!interface) return std::unexpected(std::move(interface.error()));
  // An evaluator is handed the formals before its own, which the call has
  // already bound.
  std::vector<std::optional<hir::MethodId>> defaults(interface->params.size());
  const bool on_no_object =
      method.flags.has(slang::ast::MethodFlags::Static) || cls.isInterface;
  return hir::DeclaredMethod{
      .prototype =
          hir::SubroutinePrototype{
              .name = ArgumentDefaultName(method.name, formal.name),
              .interface = *std::move(interface),
              .result_type = *result_type,
              .result_direction = ParamDirectionOf(formal)},
      .defaults = std::move(defaults),
      .dispatch = on_no_object ? hir::MethodDispatch{hir::TypeAssociated{}}
                               : hir::MethodDispatch{hir::NotVirtual{}},
      .replaces = std::nullopt,
      .makes = std::nullopt};
}

// A constraint block is a member of the class as a method is, overridden by a
// block of its name in a class extending this one (LRM 18.5.2).
auto UnitLowerer::DeclareConstraintBlock(
    const slang::ast::ClassType& cls,
    const slang::ast::ConstraintBlockSymbol& block, source::Span span)
    -> diag::Result<hir::DeclaredMethod> {
  const bool is_pure = block.flags.has(slang::ast::ConstraintBlockFlags::Pure);
  const bool is_static =
      block.flags.has(slang::ast::ConstraintBlockFlags::Static);
  hir::MethodDispatch dispatch = hir::IntroducesVirtual{.is_pure = is_pure};
  if (OverriddenConstraintBlock(cls, block.name) != nullptr) {
    auto overrides =
        OverrideOf(IntroducingConstraintBlock(block), is_pure, span);
    if (!overrides) return std::unexpected(std::move(overrides.error()));
    dispatch = *overrides;
  }
  return hir::DeclaredMethod{
      .prototype =
          hir::SubroutinePrototype{
              .name = std::string{block.name},
              .interface =
                  hir::CalleeInterface{
                      .kind = is_static
                                  ? hir::SubroutineKind::kStaticConstraintBlock
                                  : hir::SubroutineKind::kConstraintBlock,
                      .params = {}},
              .result_type = unit_.builtins.void_type},
      .defaults = {},
      .dispatch = dispatch,
      .replaces = std::nullopt,
      .makes = std::nullopt};
}

auto UnitLowerer::DeclareMethods(
    const slang::ast::ClassType& cls, source::Span span)
    -> diag::Result<hir::DeclaredMethods> {
  const ClassMethods& members = MethodsOf(cls);
  // Each method is placed where the class's one ordering of its methods puts
  // it, which is the position every unit counts for it.
  std::vector<std::optional<hir::DeclaredMethod>> placed(members.size());
  const auto place = [&](hir::MethodId position, hir::DeclaredMethod method) {
    placed.at(position.value) = std::move(method);
  };
  for (const auto* method : members.defined) {
    auto declared = DeclareMethod(cls, *method, false, span);
    if (!declared) return std::unexpected(std::move(declared.error()));
    place(members.PositionOf(*method), *std::move(declared));
  }
  for (const auto* proto : members.pure_prototypes) {
    const slang::ast::SubroutineSymbol& method = *proto->getSubroutine();
    auto declared = DeclareMethod(cls, method, true, span);
    if (!declared) return std::unexpected(std::move(declared.error()));
    place(members.PositionOf(method), *std::move(declared));
  }
  for (const auto& [method, formal] : members.defaulted_formals) {
    auto declared = DeclareDefaultEvaluator(cls, *method, *formal, span);
    if (!declared) return std::unexpected(std::move(declared.error()));
    place(members.PositionOf(*formal), *std::move(declared));
  }
  for (const auto* block : members.constraint_blocks) {
    auto declared = DeclareConstraintBlock(cls, *block, span);
    if (!declared) return std::unexpected(std::move(declared.error()));
    place(members.PositionOf(*block), *std::move(declared));
  }
  // Each covergroup the class embeds is made by a method of the class that a
  // class extending it overrides where its covergroup extends this one (LRM
  // 19.4.1), after the methods the source declares.
  for (const slang::ast::CovergroupType* covergroup : members.covergroups) {
    auto factory = PublishedFactoryOf(*covergroup, span);
    if (!factory) return std::unexpected(std::move(factory.error()));
    place(members.PositionOf(*covergroup), *std::move(factory));
  }
  hir::DeclaredMethods methods;
  for (std::optional<hir::DeclaredMethod>& method : placed) {
    if (!method.has_value()) {
      throw InternalError(
          "UnitLowerer::DeclareMethods: a position the class's methods count "
          "out was given no method -- please report this as a bug");
    }
    methods.Add(*std::move(method));
  }
  return methods;
}

auto UnitLowerer::InternOwnClass(
    const slang::ast::ClassType& cls, source::Span span)
    -> diag::Result<hir::ClassId> {
  // Idempotent: a repeat call for the same class returns the id the first
  // mint installed. The cache entry is populated before body population, so a
  // cyclic reference during that population -- a class that names itself in
  // one of its member types, or a mutually-referential pair -- resolves
  // against a stable id already visible to peer lookups.
  if (const auto it = class_cache_.find(&cls); it != class_cache_.end()) {
    return it->second;
  }
  // A class is one declaration of its unit wherever its text was elaborated: a
  // class an instance declares is a type of that instance's own (LRM 8.25),
  // and each block of a loop builds its own copy, yet every such copy at one
  // path declares the same thing. So a copy at a path already declared is that
  // class, built again here so what it names is named alike; its code is the
  // replicating scope's, lowered with that scope.
  const hir::ClassId id = unit_.classes.DeclareOwn(DefPathOf(cls, Names()));
  class_cache_.emplace(&cls, id);

  const source::SpanId declared_at = EnterOwner(cls).declared_at;
  const diag::FailureContext at(declared_at);

  // A class is the declaration scope that owns the lexical scopes of every
  // body it declares, each method, prototype and property initializer among
  // them.
  const slang::ast::Scope& replicating = ReplicatingScope(cls);
  auto procedural_scopes = std::make_unique<
      base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>>();
  DeclareProceduralScopes(cls, cls, *this, *procedural_scopes);

  // The class this one extends (LRM 8.13), which may live in another unit. An
  // interface class extends none and reaches its parents through `implements`
  // instead.
  std::optional<hir::ClassId> base;
  if (const auto* base_type = cls.getBaseClass()) {
    const auto& base_class =
        base_type->getCanonicalType().as<slang::ast::ClassType>();
    auto base_id = ResolveClass(base_class, span);
    if (!base_id) return std::unexpected(std::move(base_id.error()));
    ReadDeclarationLater(*base_id);
    base = *base_id;
  }

  // Interface class contracts (LRM 8.26.2). Slang's `getDeclaredInterfaces`
  // returns the source-declared list: for a regular class it is the
  // `implements` clause; for an interface class it is the `extends` clause
  // parents. Both source keywords land in the same field because at the
  // object model layer they name the same relation -- aggregate these
  // interface classes' pure virtual method contracts. What the base implements
  // is not repeated here: it is read off the base.
  std::vector<hir::ClassId> implements;
  for (const auto* iface_type : cls.getDeclaredInterfaces()) {
    const auto& iface_class =
        iface_type->getCanonicalType().as<slang::ast::ClassType>();
    auto iface_id = ResolveClass(iface_class, span);
    if (!iface_id) return std::unexpected(std::move(iface_id.error()));
    ReadDeclarationLater(*iface_id);
    implements.push_back(*iface_id);
  }

  auto storage = DeclareStorage(cls, span);
  if (!storage) return std::unexpected(std::move(storage.error()));
  auto constructor = DeclareConstructor(cls, span);
  if (!constructor) return std::unexpected(std::move(constructor.error()));
  auto conforming = DeclareConformance(cls, span);
  if (!conforming) return std::unexpected(std::move(conforming.error()));
  auto declared_methods = DeclareMethods(cls, span);
  if (!declared_methods) {
    return std::unexpected(std::move(declared_methods.error()));
  }

  // What this class declares, as every unit reads it, each method at the
  // position the class's one ordering of its methods gives it, the one its
  // code is held at too, so the signature and the class cannot describe
  // different positions. It names classes and types as this unit
  // does; publishing it renames both to the signature's own. Which classes a
  // unit publishes is a separate question, settled where the signature is
  // derived.
  hir::ClassDeclaration declaration{
      .class_path = unit_.classes.PathOf(id),
      .base = base,
      .is_interface_class = cls.isInterface,
      .implements = std::move(implements),
      .properties = std::move(storage->properties),
      .static_properties = std::move(storage->statics),
      .constructor = *std::move(constructor),
      .methods = *std::move(declared_methods),
      .run_time_classes = RunTimeClassMakerOf(cls),
      .instance_scope = DeclaredInAnInstance(cls)
                            ? std::optional{ClassPathOf(replicating)}
                            : std::nullopt,
      .conforming = *std::move(conforming)};
  // A copy at a path already declared declares the same class, which its first
  // copy has already stated.
  if (!unit_.classes.HasDeclaration(id)) {
    unit_.classes.SetDeclaration(id, std::move(declaration));
  } else if (!(unit_.classes.Declaration(id) == declaration)) {
    throw InternalError(
        std::format(
            "UnitLowerer::InternOwnClass: two copies of class '{}' of unit "
            "'{}' declare it differently -- please report this as a bug",
            support::DisplayOf(unit_.classes.PathOf(id)), unit_.name));
  }

  // Take an identity for every method the source declares before any body
  // lowers, so a body may name a peer whatever order the source declared them
  // in (LRM 13.7) and so a method whose definition sits outside the class body
  // is still nameable from inside it (LRM 8.24).
  const ClassMethods& members = MethodsOf(cls);
  base::Registry<hir::SubroutineDecl, hir::MethodId> methods;
  for (std::size_t i = 0;
       i < members.defined.size() + members.pure_prototypes.size() +
               members.defaulted_formals.size() +
               members.constraint_blocks.size();
       ++i) {
    methods.Declare();
  }
  pending_class_bodies_[&replicating].push_back(
      UnitLowerer::PendingClassBody{
          .cls = &cls,
          .id = id,
          .replicating_scope = &replicating,
          .declared_at = declared_at,
          .fixed_name = FixedNameOf(cls),
          .methods = std::move(methods),
          .procedural_scopes = std::move(procedural_scopes),
          .members = &members});
  return id;
}

auto UnitLowerer::PopulateClassBodiesReplicatedBy(
    const slang::ast::Scope& scope) -> hir::ReplicatedClasses {
  // A class body reaches the declarations of the scope that replicates it and
  // records its routes against that scope's frame, so it lowers while that
  // scope is being lowered -- with the same reach a process of the scope has,
  // and before the scope takes the routes recorded against it.
  const auto pending = pending_class_bodies_.find(&scope);
  if (pending == pending_class_bodies_.end()) return {};
  std::vector<PendingClassBody> batch = std::move(pending->second);
  pending_class_bodies_.erase(pending);
  hir::ReplicatedClasses replicated;
  for (PendingClassBody& body : batch) {
    hir::ClassDecl code = PopulateClassBody(body);
    classes_with_code_.insert(body.id);
    replicated.Add(
        hir::ReplicatedClass{.id = body.id, .code = std::move(code)});
  }
  return replicated;
}

void UnitLowerer::RequireEveryClassBodyLowered() const {
  std::string left;
  for (const auto& [scope, bodies] : pending_class_bodies_) {
    for (const PendingClassBody& body : bodies) {
      if (classes_with_code_.contains(body.id)) continue;
      left += std::format(
          "{}'{}' in '{}'", left.empty() ? "" : ", ",
          UnitName(*body.cls, Names()), scope->asSymbol().name);
    }
  }
  if (left.empty()) return;
  throw InternalError(
      std::format(
          "UnitLowerer::RequireEveryClassBodyLowered: every class this "
          "specialization elaborated is replicated by a structural scope of "
          "it, and every scope lowered lowers the classes it replicates; "
          "left: {}",
          left));
}

void UnitLowerer::ReadDeclarationLater(hir::ClassId cls) {
  if (!unit_.classes.IsOwn(cls)) {
    pending_declaration_reads_.push_back(cls);
  }
}

void UnitLowerer::ReadPendingDeclarations() {
  for (const hir::ClassId cls : pending_declaration_reads_) {
    DeclarationOf(cls);
  }
}

namespace {

// What a specialization states of the run-time classes of its class `cls`,
// named `name`, whose bodies name `references` and whose declaration names what
// `linkage` holds, before what it settles of the members its code names.
auto StatedFrom(
    std::string name, hir::ClassKey cls,
    const hir::RunTimeClassLinkage& linkage,
    const hir::RunTimeClassReferences& references) -> hir::StatedRunTimeClass {
  hir::StatedRunTimeClass stated{
      .name = std::move(name),
      .cls = std::move(cls),
      .base = std::nullopt,
      .local_interfaces = {},
      .declared = {},
      .references = {references.begin(), references.end()},
      .definitions = {},
      .methods = {},
      .statics = {},
      .values = {}};
  const auto reached = [&](const hir::RunTimeClassReach& reach) {
    return std::visit(
        Overloaded{
            [](const hir::ProgramRunTimeClass& named)
                -> hir::RunTimeClassReference { return named; },
            [&](const hir::ClassRunTimeClass& named)
                -> hir::RunTimeClassReference {
              return stated.references[named.reference.value];
            },
            [](const hir::ScopeRunTimeClass&) -> hir::RunTimeClassReference {
              throw InternalError(
                  "AST->HIR: a class a namespace holds names a run-time class "
                  "of a scope -- please report this as a bug");
            }},
        reach);
  };
  stated.base = linkage.base.transform(reached);
  for (const hir::RunTimeClassReach& iface : linkage.local_interfaces) {
    stated.local_interfaces.push_back(reached(iface));
  }
  return stated;
}

}  // namespace

auto UnitLowerer::PopulateClassBody(PendingClassBody& pending)
    -> hir::ClassDecl {
  const slang::ast::ClassType& cls = *pending.cls;
  const diag::FailureContext at(pending.declared_at);
  // What lowering the class's body states or refuses without a span of its
  // own stands at the class.
  const source::Span span = frontend::PointSpanOf(cls.location);
  const source::OwnerId class_owner = EnterOwner(cls).owner;
  const ClassMethods& members = *pending.members;
  const auto& defined_methods = members.defined;
  const auto& pure_prototypes = members.pure_prototypes;
  const slang::ast::SubroutineSymbol* constructor_sym = members.constructor;
  // A class a namespace holds stands in no scope of the design hierarchy, so
  // the run-time classes its bodies name are its own run-time class's to
  // resolve.
  hir::RunTimeClassReferences run_time_class_references;
  hir::RunTimeClassLinkage run_time_class_linkage;
  ResolvedBySpecialization resolved{
      .of = &cls,
      .definitions = {},
      .methods = {},
      .statics = {},
      .values = {},
      .relied_on = {}};
  const WalkFrame class_frame =
      OutermostFrame()
          .WithDeclaringScope(
              DeclaringScopeChain(*pending.replicating_scope),
              pending.replicating_scope)
          .WithSourceOwner(class_owner)
          .WithProceduralScopeOwner(&cls, pending.procedural_scopes.get())
          .WithRunTimeClassReferences(
              IsInstanceScope(*pending.replicating_scope)
                  ? nullptr
                  : &run_time_class_references)
          .WithResolvedBySpecialization(
              RunTimeClassMakerOf(cls) == hir::RunTimeClassMaker::kProgram &&
                      UnitHomeOf(cls).as_if<slang::ast::ClassType>() != nullptr
                  ? &resolved
                  : nullptr);

  for (const auto* method : defined_methods) {
    auto method_decl = LowerSubroutineDecl(*this, *method, class_frame);
    if (!method_decl) {
      Report(std::move(method_decl.error()));
      continue;
    }
    pending.methods.Define(
        members.PositionOf(*method), *std::move(method_decl));
  }

  // A pure virtual method (LRM 8.21) is a member of the class like any other,
  // so it enters the same arena, with no statement to enter, so a backend
  // renders a declaration rather than a body.
  for (const auto* proto : pure_prototypes) {
    auto proto_decl = LowerMethodPrototypeDecl(*this, *proto, class_frame);
    if (!proto_decl) {
      Report(std::move(proto_decl.error()));
      continue;
    }
    pending.methods.Define(
        members.PositionOf(*proto->getSubroutine()), *std::move(proto_decl));
  }

  for (const auto& [method, formal] : members.defaulted_formals) {
    std::string name = ArgumentDefaultName(method->name, formal->name);
    const hir::MethodId position = members.PositionOf(*formal);
    auto result_type = InternDefaultType(*formal, span);
    if (!result_type) {
      Report(std::move(result_type.error()));
      continue;
    }
    auto evaluator = LowerEvaluatorDecl(
        *this, *formal, std::move(name), *formal->getDefaultValue(),
        EvaluatorAnswer::kValue, *result_type, ParamDirectionOf(*formal),
        EvaluatorParametersOf(*method, *formal), class_frame);
    if (!evaluator) {
      Report(std::move(evaluator.error()));
      continue;
    }
    pending.methods.Define(position, *std::move(evaluator));
  }

  for (const auto* block : members.constraint_blocks) {
    auto block_decl = LowerConstraintBlockDecl(*this, *block, class_frame);
    if (!block_decl) {
      Report(std::move(block_decl.error()));
      continue;
    }
    pending.methods.Define(members.PositionOf(*block), *std::move(block_decl));
  }

  // The class's `new` (LRM 8.7), lowered once every method identity exists so
  // its body reaches them the same way any other body does.
  std::optional<hir::SubroutineDecl> user_constructor;
  // The arguments the base's construction is entered with, while they are
  // still being worked out: the constructor lowering answers them where the
  // source wrote the call or the constructor's `default` hands on what it took
  // (LRM 8.17), and the block below settles every other way they arrive.
  std::optional<std::vector<hir::ExprId>> base_arguments;
  // A constructor that was refused is where the base's arguments are written,
  // so they are not worked out a second time.
  bool constructor_refused = false;
  if (constructor_sym != nullptr) {
    if (auto taken = RefuseValuePassedBack(
            *constructor_sym, class_frame.InternSpan(span));
        !taken) {
      Report(std::move(taken.error()));
      constructor_refused = true;
    } else if (auto ctor_or = LowerConstructorDecl(
                   *this, *constructor_sym, class_frame,
                   cls.getBaseConstructorCall());
               !ctor_or) {
      Report(std::move(ctor_or.error()));
      constructor_refused = true;
    } else {
      user_constructor = std::move(ctor_or->constructor);
      base_arguments = std::move(ctor_or->base_arguments);
    }
  }

  hir::SubroutineDecl constructor =
      user_constructor.has_value()
          ? *std::move(user_constructor)
          : SynthesizeDefaultConstructor(
                unit_.builtins.void_type, pending.declared_at, class_frame,
                DeclaredInLibraryText(cls));

  // A property initializer (LRM 8.7) runs during construction and may read
  // another property through the receiver, so it lowers on the procedural path
  // -- the one that resolves a property name to a receiver-relative reference
  // -- into the constructor body's expression arena that holds it. The class is
  // the containing symbol so any structural name in the initializer routes from
  // the class's position, and its pieces of source are the class's.
  ProcessLowerer init_lowerer(*this, cls);
  const WalkFrame init_frame =
      class_frame.WithProceduralBody(&constructor.body, class_owner);

  // A class that extends another always enters its base's construction, so the
  // arguments that construction carries are settled here whether or not the
  // source wrote them: an explicit `super.new(...)`, the arguments on an
  // extends specifier, what a constructor's `default` took, or the base
  // constructor's own default values (LRM 8.7, 8.17). The front end resolves
  // the first two into one fully bound call, the constructor lowering answers
  // the third, and the front end answers nothing for the last, having first
  // established that every formal of the base constructor has a default -- so
  // an answer of nothing is the last case.
  const slang::ast::Expression* base_clause = nullptr;
  hir::BaseCall base_call;
  const auto enter_base =
      [&](const slang::ast::Type* base_type) -> diag::Result<void> {
    const slang::ast::Expression* written = cls.getBaseConstructorCall();
    if (!base_arguments.has_value()) {
      if (written != nullptr) {
        base_clause = written;
        auto lowered = AddConstructionActuals(
            init_lowerer, init_frame, ConstructorEnteredBy(*written),
            BaseCallArguments(*written), span);
        if (!lowered) return std::unexpected(std::move(lowered.error()));
        base_arguments = *std::move(lowered);
      } else {
        // Each formal takes its default, as an argument a call leaves out
        // does (LRM 13.5.3).
        std::vector<const slang::ast::Expression*> defaults;
        const slang::ast::SubroutineSymbol* base_constructor =
            Defining(base_type->getCanonicalType().as<slang::ast::ClassType>())
                ->getConstructor();
        if (base_constructor != nullptr) {
          for (const auto* formal : base_constructor->getArguments()) {
            defaults.push_back(formal->getDefaultValue());
          }
        }
        auto lowered = AddConstructionActuals(
            init_lowerer, init_frame, base_constructor, defaults, span);
        if (!lowered) return std::unexpected(std::move(lowered.error()));
        base_arguments = *std::move(lowered);
      }
    }
    // The base's run-time class is found from where this class is declared,
    // the way a `new` of the base written there would find it.
    auto base_class = RunTimeClassOf(
        base_type->getCanonicalType().as<slang::ast::ClassType>(), class_frame,
        span);
    if (!base_class) return std::unexpected(std::move(base_class.error()));
    run_time_class_linkage.base = *std::move(base_class);
    base_call = hir::BaseCall{
        .arguments = *std::move(base_arguments),
        .span = init_frame.InternSpan(
            written != nullptr ? frontend::SpanOf(written->sourceRange)
                               : span)};
    return {};
  };
  if (const auto* base_type = cls.getBaseClass();
      base_type != nullptr && !constructor_refused) {
    if (auto entered = enter_base(base_type); !entered) {
      Report(std::move(entered.error()));
    }
  }
  // So is the run-time class of each interface class the declaration names that
  // has one, one per such name in the order the declaration's own list takes
  // them.
  for (const slang::ast::Type* iface_type : cls.getDeclaredInterfaces()) {
    auto reached = RunTimeClassOf(
        iface_type->getCanonicalType().as<slang::ast::ClassType>(), class_frame,
        span);
    if (!reached) {
      Report(std::move(reached.error()));
      continue;
    }
    if (reached->has_value()) {
      run_time_class_linkage.local_interfaces.push_back(**std::move(reached));
    }
  }
  // A static property initializer (LRM 8.9 / 10.5) runs once for the cell
  // rather than once per instance constructed, so its expression lands in the
  // arena the class keeps for that rather than the constructor body's. It
  // cannot read a per-instance formal or `self`, and the lowering routes that
  // no such receiver is in scope; a downstream initializer that names another
  // static property of the same class reads it as `Cls::other_prop` (a
  // `StaticPropertyRef`), never through the constructor's receiver.
  hir::ProceduralBody static_init;
  const WalkFrame static_init_frame =
      class_frame.WithProceduralBody(&static_init, class_owner);
  std::vector<hir::StaticPropertyInit> static_property_inits;
  std::vector<hir::FieldInit> field_inits;
  for (const auto& prop : MembersOfType<slang::ast::ClassPropertySymbol>(cls)) {
    if (prop.getParentScope() != &cls) continue;
    const auto* init = prop.getInitializer();
    if (init == nullptr) continue;
    if (prop.lifetime == slang::ast::VariableLifetime::Static) {
      auto init_expr = init_lowerer.LowerExpr(*init, static_init_frame);
      if (!init_expr) {
        Report(std::move(init_expr.error()));
        continue;
      }
      static_property_inits.push_back(
          hir::StaticPropertyInit{
              .target = StaticPropertyPositionOf(
                  pending.id, support::UnqualifiedName(std::string{prop.name})),
              .value = static_init.code.exprs.Add(*std::move(init_expr)),
              .lexical_scope = std::nullopt});
      continue;
    }
    auto init_expr = init_lowerer.LowerExpr(*init, init_frame);
    if (!init_expr) {
      Report(std::move(init_expr.error()));
      continue;
    }
    field_inits.push_back(
        hir::FieldInit{
            .target = PropertyPositionOf(pending.id, prop.name),
            .value = constructor.body.code.exprs.Add(*std::move(init_expr))});
  }
  // A static variable of a method is set once before any process starts, as a
  // static property is (LRM 6.21, 10.5), so its initializer joins theirs; it is
  // written in the method's scope, whose name it reports (LRM 21.2.1.5).
  for (const slang::ast::SubroutineSymbol* body :
       StaticBodiesOf(defined_methods, constructor_sym)) {
    for (const QualifiedStatic& local : QualifiedStaticsOf(*body)) {
      const slang::ast::Expression* init = local.var->getInitializer();
      if (init == nullptr) continue;
      auto init_expr = init_lowerer.LowerExpr(*init, static_init_frame);
      if (!init_expr) {
        Report(std::move(init_expr.error()));
        continue;
      }
      static_property_inits.push_back(
          hir::StaticPropertyInit{
              .target = StaticPropertyPositionOf(pending.id, local.name),
              .value = static_init.code.exprs.Add(*std::move(init_expr)),
              .lexical_scope = LookupProceduralScope(
                  local.var->getParentScope()->asSymbol())});
    }
  }
  // The cells constructing an object of the class reads are what a `new` of it
  // reads (LRM 9.4.2), stated for whichever waited evaluation constructs one.
  // They are read off the code above, which a refused member leaves incomplete.
  if (!Reported()) {
    constructor.summary = AccessesOfConstruction(
        init_lowerer, init_frame, cls, constructor_sym, base_clause);
  }
  if (!IsInstanceScope(*pending.replicating_scope)) {
    PopulateCovergroupsEmbeddedIn(cls, class_frame);
  }
  if (auto loaded = LoadSpecializationsNamedIn(cls, class_frame, span);
      !loaded) {
    Report(std::move(loaded.error()));
  }
  // What a class a namespace holds names of other run-time classes is its
  // specialization's and not its code's.
  if (std::optional<hir::StatedRunTimeClassName> name =
          StatedRunTimeClassNameOf(cls)) {
    hir::StatedRunTimeClass stated = StatedFrom(
        cls.getHierarchicalPath(),
        hir::ClassKey{
            .unit_name = unit_.name,
            .class_path = unit_.classes.PathOf(pending.id)},
        std::exchange(run_time_class_linkage, {}), run_time_class_references);
    for (const slang::ast::ClassType& nested :
         MembersOfType<slang::ast::ClassType>(cls)) {
      auto declared = RunTimeClassNamedBy(cls, nested, span);
      if (!declared) {
        Report(std::move(declared.error()));
        continue;
      }
      if (declared->has_value()) {
        stated.declared.push_back(**std::move(declared));
      }
    }
    StateResolved(resolved, stated);
    for (const slang::ast::ValueSymbol* param : resolved.values) {
      stated.values.push_back(StatedValueOf(*param));
    }
    run_time_classes_.emplace(*std::move(name), std::move(stated));
  }
  return hir::ClassDecl{
      .span = pending.declared_at,
      .methods = std::move(pending.methods),
      .constructor = std::move(constructor),
      .base_call = std::move(base_call),
      .run_time_class_linkage = std::move(run_time_class_linkage),
      .resolved = std::move(resolved.relied_on),
      .field_inits = std::move(field_inits),
      .static_init = std::move(static_init),
      .static_property_inits = std::move(static_property_inits),
      .procedural_scopes = std::move(*pending.procedural_scopes),
      .fixed_name = std::move(pending.fixed_name)};
}

auto UnitLowerer::AddComposedType(hir::Type type) const -> hir::TypeId {
  return unit_.types.Intern(std::move(type));
}

auto UnitLowerer::InternPropertyType(
    const slang::ast::ClassPropertySymbol& prop, source::Span span)
    -> diag::Result<hir::TypeId> {
  auto declared = InternType(prop.getType(), span);
  if (!declared || !IsHeldWeakly(prop)) return declared;
  return AddComposedType(hir::Type{hir::WeakHandleType{.handle = *declared}});
}

auto UnitLowerer::InternType(const slang::ast::Type& type, source::Span span)
    -> diag::Result<hir::TypeId> {
  const auto* canonical = &type.getCanonicalType();
  if (const auto it = type_cache_.find(canonical); it != type_cache_.end()) {
    return it->second;
  }
  auto type_or = TranslateType(*this, type, span);
  if (!type_or) return std::unexpected(std::move(type_or.error()));
  const hir::TypeId id = unit_.types.Intern(*std::move(type_or));
  type_cache_.emplace(canonical, id);
  return id;
}

auto UnitLowerer::InternExpressionType(
    const slang::ast::Expression& expr, source::Span span)
    -> diag::Result<hir::TypeId> {
  return IsNumberedFromZero(expr) ? InternResultType(*expr.type, span)
                                  : InternType(*expr.type, span);
}

auto UnitLowerer::InternResultType(
    const slang::ast::Type& type, source::Span span)
    -> diag::Result<hir::TypeId> {
  // The type the operand handed up is translated and not interned: its
  // outermost range is one a value outside the name may have placed, and a type
  // interned with it would make what the unit holds follow the instance it was
  // lowered from. Only that range is renumbered.
  if (!IsFixedRangeArray(type)) {
    return InternType(type, span);
  }
  auto handed = TranslateType(*this, type, span);
  if (!handed) return std::unexpected(std::move(handed.error()));
  const auto from_zero = [](const auto& range) {
    const auto last = static_cast<std::int64_t>(range.ElementCount()) - 1;
    return support::IsDescending(range.Direction())
               ? std::pair{last, std::int64_t{0}}
               : std::pair{std::int64_t{0}, last};
  };
  if (const auto* packed = handed->As<hir::PackedArrayType>()) {
    const auto [left, right] = from_zero(packed->dim);
    hir::PackedArrayType numbered = *packed;
    numbered.dim = hir::PackedRange{.left = left, .right = right};
    return unit_.types.Intern(hir::Type{std::move(numbered)});
  }
  if (const auto* unpacked = handed->As<hir::UnpackedArrayType>()) {
    const auto [left, right] = from_zero(unpacked->dim);
    hir::UnpackedArrayType numbered = *unpacked;
    numbered.dim = hir::UnpackedRange{.left = left, .right = right};
    return unit_.types.Intern(hir::Type{std::move(numbered)});
  }
  throw InternalError(
      "UnitLowerer::InternResultType: an array type translated to something "
      "other than an array -- please report this as a bug");
}

}  // namespace lyra::lowering::ast_to_hir
