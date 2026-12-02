#include "lyra/lowering/ast_to_hir/unconnected_input.hpp"

#include <functional>
#include <span>
#include <variant>

#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/Type.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/support/port_direction.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

auto PartWithoutBits(const slang::ast::Type& type) -> const slang::ast::Type*;

auto FieldWithoutBits(std::span<const slang::ast::FieldSymbol* const> fields)
    -> const slang::ast::Type* {
  for (const slang::ast::FieldSymbol* field : fields) {
    if (const slang::ast::Type* missed = PartWithoutBits(field->getType())) {
      return missed;
    }
  }
  return nullptr;
}

// The first part of a value of `type` that is no bit, or null where every
// position is one: of an integral value, or of a fixed-size unpacked array,
// structure or untagged union made of them. A real, a string, a handle, an
// event, a container that grows, and an unpacked tagged union, whose tag is no
// bit of a member, are each such a part whole.
auto PartWithoutBits(const slang::ast::Type& type) -> const slang::ast::Type* {
  const slang::ast::Type& canonical = type.getCanonicalType();
  if (canonical.isIntegral()) return nullptr;
  if (canonical.isUnpackedArray() && canonical.hasFixedRange()) {
    return PartWithoutBits(*canonical.getArrayElementType());
  }
  if (const auto* structure =
          canonical.as_if<slang::ast::UnpackedStructType>()) {
    return FieldWithoutBits(structure->fields);
  }
  if (const auto* overlaid = canonical.as_if<slang::ast::UnpackedUnionType>();
      overlaid != nullptr && !overlaid->isTagged) {
    return FieldWithoutBits(overlaid->fields);
  }
  return &type;
}

}  // namespace

auto PartThePullMisses(
    support::UnconnectedDrive pull, const slang::ast::Type& type)
    -> const slang::ast::Type* {
  switch (pull) {
    case support::UnconnectedDrive::kNone:
      return nullptr;
    case support::UnconnectedDrive::kPull0:
    case support::UnconnectedDrive::kPull1:
      return PartWithoutBits(type);
  }
  throw InternalError("PartThePullMisses: an unconnected drive of no kind");
}

auto PullOfAValueWithoutBits(
    diag::SourceSpan span, const slang::ast::PortSymbol& port,
    const slang::ast::Type& missed) -> diag::Diagnostic {
  const slang::ast::Type& type = port.getType();
  if (&missed == &type) {
    return diag::Make(
        span, diag::DiagCode::kErrorPullOfAValueWithoutBits,
        "unconnected input '{}' of type '{}' cannot be pulled", port.name,
        type.toString());
  }
  return diag::Make(
      span, diag::DiagCode::kErrorPullOfAValueWithoutBits,
      "unconnected input '{}' cannot be pulled, since its type '{}' holds a "
      "value of type '{}'",
      port.name, type.toString(), missed.toString());
}

auto InputPortEndpoint(
    const hir::ValueRoute& port, const std::function<hir::ExprId()>& part)
    -> hir::PortEndpoint {
  const auto cell = [&]() -> hir::PortEndpoint {
    return hir::PortCellEndpoint{.cell = part()};
  };
  return std::visit(
      Overloaded{
          [&](const hir::ReferenceStorage&) -> hir::PortEndpoint {
            return port;
          },
          [&](const hir::VariableStorage&) { return cell(); },
          [&](const hir::NetStorage&) { return cell(); },
          [](const hir::BorrowedObjectStorage&) -> hir::PortEndpoint {
            throw InternalError(
                "InputPortEndpoint: an input port's member holds a value, "
                "never an instance of another unit");
          }},
      hir::CellOf(port.leaf).storage);
}

auto UnconnectedInputConnection(
    support::UnconnectedDrive pull, const hir::ValueRoute& port,
    const std::function<hir::ExprId()>& part) -> hir::DataPortConnection {
  return hir::DataPortConnection{
      .direction = support::PortDirection::kInput,
      .endpoint = InputPortEndpoint(port, part),
      .peer = hir::LeftUnconnected{.pull = pull},
      .sensitivity = {}};
}

auto PortDefault(
    const hir::ScopeClassSignature& published, hir::ScopeClassId scope_class,
    hir::PublishedCallableId evaluate, hir::RoutedObjectRef child,
    diag::SourceSpan span) -> hir::Expr {
  return hir::Expr{
      .type = published.callables.Get(evaluate).prototype.result_type,
      .data =
          hir::CallExpr{
              .callee =
                  hir::PublishedScopeMethodRef{
                      .receiver = child,
                      .scope_class = scope_class,
                      .callable = evaluate},
              .arguments = {}},
      .span = span};
}

}  // namespace lyra::lowering::ast_to_hir
