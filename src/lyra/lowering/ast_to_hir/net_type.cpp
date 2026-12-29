#include "lyra/lowering/ast_to_hir/net_type.hpp"

#include <algorithm>
#include <expected>
#include <optional>
#include <span>
#include <utility>

#include <slang/ast/SemanticFacts.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/NetType.h>
#include <slang/ast/types/Type.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/lowering/ast_to_hir/strength.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/strength_level.hpp"

namespace lyra::lowering::ast_to_hir {

auto TranslateNetType(const slang::ast::NetType& net_type, source::SpanId span)
    -> diag::Result<support::NetType> {
  switch (net_type.netKind) {
    case slang::ast::NetType::Wire:
      return support::NetType::kWire;
    case slang::ast::NetType::Tri:
      return support::NetType::kTri;
    case slang::ast::NetType::WAnd:
      return support::NetType::kWand;
    case slang::ast::NetType::TriAnd:
      return support::NetType::kTriand;
    case slang::ast::NetType::WOr:
      return support::NetType::kWor;
    case slang::ast::NetType::TriOr:
      return support::NetType::kTrior;
    case slang::ast::NetType::Tri0:
      return support::NetType::kTri0;
    case slang::ast::NetType::Tri1:
      return support::NetType::kTri1;
    case slang::ast::NetType::Supply0:
      return support::NetType::kSupply0;
    case slang::ast::NetType::Supply1:
      return support::NetType::kSupply1;
    case slang::ast::NetType::UWire:
      return support::NetType::kUwire;
    case slang::ast::NetType::TriReg:
      return support::NetType::kTrireg;
    case slang::ast::NetType::Interconnect:
      // LRM 6.6.8.
      return diag::Fail(
          span, diag::DiagCode::kUnsupportedTypeKind,
          "an 'interconnect' net is not yet supported");
    case slang::ast::NetType::UserDefined:
      // LRM 6.6.7.
      return diag::Fail(
          span, diag::DiagCode::kUnsupportedTypeKind,
          "a user-defined 'nettype' is not yet supported");
    case slang::ast::NetType::Unknown:
      break;
  }
  // Every net type the language has is above, so an unknown one is a
  // declaration the front end rejected and lowering should never have reached.
  throw InternalError("TranslateNetType: the net has no net type");
}

namespace {

// The strength a net of `net_type` stores its value at, where it stores one: a
// `trireg` at the charge its declaration names, `named`, and at medium where it
// names none (LRM 6.6.4). No other net type stores a value.
auto StoredCharge(
    support::NetType net_type, std::optional<slang::ast::ChargeStrength> named)
    -> std::optional<support::StrengthLevel> {
  switch (net_type) {
    case support::NetType::kTrireg:
      return TranslateChargeStrength(named).value_or(
          support::StrengthLevel::kMedium);
    case support::NetType::kWire:
    case support::NetType::kTri:
    case support::NetType::kWand:
    case support::NetType::kTriand:
    case support::NetType::kWor:
    case support::NetType::kTrior:
    case support::NetType::kTri0:
    case support::NetType::kTri1:
    case support::NetType::kSupply0:
    case support::NetType::kSupply1:
    case support::NetType::kUwire:
      return std::nullopt;
  }
  throw InternalError("StoredCharge: unknown net type");
}

// Whether a net type resolves the drivers of a value of `type`, as LRM 6.7.1
// admits for one: every value it holds is integral, within unpacked arrays,
// structures and untagged unions.
auto Resolves(const slang::ast::Type& type) -> bool {
  const slang::ast::Type& canonical = type.getCanonicalType();
  if (canonical.isIntegral()) {
    return true;
  }
  const auto every_field =
      [](std::span<const slang::ast::FieldSymbol* const> fields) {
        return std::ranges::all_of(
            fields, [](const slang::ast::FieldSymbol* field) {
              return Resolves(field->getType());
            });
      };
  if (const auto* overlay = canonical.as_if<slang::ast::UnpackedUnionType>()) {
    return !overlay->isTagged && every_field(overlay->fields);
  }
  if (const auto* product = canonical.as_if<slang::ast::UnpackedStructType>()) {
    return every_field(product->fields);
  }
  if (const auto* array =
          canonical.as_if<slang::ast::FixedSizeUnpackedArrayType>()) {
    return Resolves(array->elementType);
  }
  return false;
}

}  // namespace

auto NetDeclOf(const slang::ast::NetSymbol& net, source::SpanId span)
    -> diag::Result<hir::StructuralNetDecl> {
  auto net_type = TranslateNetType(net.netType, span);
  if (!net_type) return std::unexpected(std::move(net_type.error()));
  return hir::StructuralNetDecl{
      .net_type = *net_type,
      .charge_strength = StoredCharge(*net_type, net.getChargeStrength()),
      .resolved = Resolves(net.getType())};
}

}  // namespace lyra::lowering::ast_to_hir
