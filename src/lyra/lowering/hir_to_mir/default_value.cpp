#include "lyra/lowering/hir_to_mir/default_value.hpp"

#include <expected>
#include <format>
#include <optional>
#include <span>
#include <string_view>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/lowering/hir_to_mir/constant_value.hpp"
#include "lyra/lowering/hir_to_mir/container_construction.hpp"
#include "lyra/lowering/hir_to_mir/queue_bounds.hpp"
#include "lyra/lowering/hir_to_mir/real_literal.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/value_operation.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::lowering::hir_to_mir {

auto FilledIntegralConstant(
    const mir::IntegralType& integral, value::FourStateBit bit)
    -> mir::IntegralConstant {
  mir::IntegralConstant held = mir::BlankIntegralConstant(integral);
  value::FillScalar(
      value::IntegralView{
          .value = held.value_words,
          .unknown = held.state_words,
          .width = integral.bit_width},
      bit);
  return held;
}

// LRM Table 6-7: a 4-state integral type defaults to all `x`, a 2-state one to
// all zero.
auto DefaultIntegralConstant(const mir::IntegralType& integral)
    -> mir::IntegralConstant {
  return FilledIntegralConstant(integral, value::FourStateBit::kUnknown);
}

auto BuildFilledValue(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    value::FourStateBit bit) -> mir::ExprId {
  const mir::Type& ty = unit.types.Get(type);
  if (const auto* integral = ty.As<mir::IntegralType>()) {
    return mir::BuildIntegralLiteral(
        unit, block, type, FilledIntegralConstant(*integral, bit));
  }
  if (const auto* enumeration = ty.As<mir::EnumType>()) {
    return mir::BuildIntegralLiteral(
        unit, block, type, FilledIntegralConstant(enumeration->base, bit));
  }
  const mir::TypeId positions = mir::PositionsTypeOf(unit, type);
  const mir::ExprId filled = mir::BuildIntegralLiteral(
      unit, block, positions,
      FilledIntegralConstant(
          unit.types.Get(positions).Get<mir::IntegralType>(), bit));
  return block.Add(BuildFromPositions(unit, block, filled, type));
}

namespace {

// The default of `type`, every array of it held to `bounds`.
auto DefaultValueWithBounds(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    mir::ExprId bounds) -> std::expected<mir::Expr, std::string_view> {
  using Answer = std::expected<mir::Expr, std::string_view>;
  const auto& ty = unit.types.Get(type);
  const auto component_wise =
      [&](std::span<const mir::TypeId> components) -> Answer {
    std::vector<mir::ExprId> parts;
    parts.reserve(components.size());
    for (const mir::TypeId component : components) {
      Answer part = DefaultValueOf(unit, block, component);
      if (!part) {
        return part;
      }
      parts.push_back(block.Add(*std::move(part)));
    }
    return mir::Expr{
        .data = mir::CompositeExpr{.parts = std::move(parts)}, .type = type};
  };
  // LRM Table 6-7 and Table 7-1 answer for the types a variable, a member, or
  // an element is declared to hold, and that is the whole of what is ever asked
  // here. The rest of the vocabulary is what a lowering builds to carry one of
  // those or to reach it, so a value of it starts out wherever the step that
  // built it put it, and being asked what one starts out as means a producer
  // handed over a type no declaration names.
  const auto holds_no_declared_value = [](std::string_view what) -> Answer {
    return std::unexpected(what);
  };
  return ty.Visit(
      Overloaded{
          [&](const mir::IntegralType& integral) -> Answer {
            return block.Get(
                mir::BuildIntegralLiteral(
                    unit, block, type, DefaultIntegralConstant(integral)));
          },
          // An enumeration defaults as the vector it is: LRM Table 6-7 reads
          // the default off the state domain, which the base carries and the
          // names do not affect.
          [&](const mir::EnumType& e) -> Answer {
            return block.Get(
                mir::BuildIntegralLiteral(
                    unit, block, type, DefaultIntegralConstant(e.base)));
          },
          [&](const mir::RealType&) -> Answer {
            return block.Get(BuildRealLiteral(unit, block, type, 0.0));
          },
          // LRM Table 7-1: a fixed unpacked array defaults to every element at
          // the element type's default. One element default fills the array,
          // so stating it stays O(1) in the array's element count.
          [&](const mir::UnpackedArrayType& ua) -> Answer {
            Answer element = DefaultValueWithBounds(
                unit, block, ua.element_type,
                BuildElementBounds(unit, block, bounds, type));
            if (!element) {
              return element;
            }
            return BuildFixedArrayConstructionCall(
                unit, block, type, {block.Add(*std::move(element))});
          },
          // LRM Table 7-1: a product no declaration names defaults
          // component-wise -- each takes its own type's default, recursively.
          [&](const mir::TupleType& t) -> Answer {
            return component_wise(t.elements);
          },
          // A structure or a union states its own default: a structure's
          // members at their declared initial values (LRM 7.2.2), a union's
          // first member at its default (LRM Table 7-1).
          [&](const mir::RecordType& s) -> Answer {
            return mir::Expr{
                .data =
                    mir::CallExpr{
                        .callee =
                            mir::Direct{
                                .target =
                                    mir::CallableTarget{
                                        .callable = mir::RecordMethodOf(
                                            unit, s.declaration,
                                            support::DefaultItem::
                                                kDeclaredDefault)}},
                        .arguments = {}},
                .type = type};
          },
          // What a declaration holds for an object whose class this unit does
          // not declare is a handle to it, and a handle starts out null; the
          // object type itself is what that handle points at, which a
          // construction brings into existence.
          [&](const mir::ObjectType& o) -> Answer {
            if (mir::IsDefinedElsewhere(unit, o.of)) {
              return holds_no_declared_value(
                  "an object of another unit's class");
            }
            return mir::Expr{
                .data =
                    mir::CallExpr{.callee = mir::Construct{}, .arguments = {}},
                .type = type};
          },
          [&](const mir::PointerType&) -> Answer {
            return mir::Expr{.data = mir::NullLiteral{}, .type = type};
          },
          // A reference is bound where it is declared and is never null.
          [&](const mir::ReferenceType&) -> Answer {
            return holds_no_declared_value("a reference");
          },
          // LRM 8.4 / Table 7-1: an uninitialized class handle defaults to
          // null, and so does an event read where an array has no entry. A
          // declared event names a new object of its own (Table 6-7), which a
          // declaration states on top of this.
          [&](const mir::ManagedRefType&) -> Answer {
            return mir::Expr{.data = mir::NullLiteral{}, .type = type};
          },
          // A type the library declares starts as what the entry its
          // declaration names builds out of nothing, and a type it names none
          // for holds nothing a declaration could ask for.
          [&](const mir::LibraryType& t) -> Answer {
            const support::LibraryDeclData& declaration =
                support::DeclarationOf(t.decl);
            if (!declaration.default_value.has_value()) {
              return holds_no_declared_value(declaration.name);
            }
            // A container's default is its type's own body for the default
            // trait, told the bounds it is held to.
            if (support::IsLaidOutByItsType(t.decl)) {
              return mir::Expr{
                  .data =
                      mir::CallExpr{
                          .callee =
                              mir::Direct{
                                  .target =
                                      mir::TypeOperationTarget{
                                          .type = type,
                                          .answers = support::DefaultItem::
                                              kDeclaredDefault}},
                          .arguments = {bounds}},
                  .type = type};
            }
            return mir::Expr{
                .data =
                    mir::CallExpr{
                        .callee = mir::BuiltinCalleeAnswering(
                            *declaration.default_value, std::nullopt, type),
                        .arguments = {}},
                .type = type};
          },
          // LRM 6.14: a chandle is always initialized to null, and so is a
          // virtual interface (LRM 25.9).
          [&](const mir::UnmanagedRefType&) -> Answer {
            return mir::Expr{.data = mir::NullLiteral{}, .type = type};
          },

          // The machine vocabulary a lowering builds to carry a value: a count,
          // a flag, a host string, a sequence of operands, the address of a
          // body. Each is built where it is used, out of what it is built from.
          [&](const mir::MachineIntType&) -> Answer {
            return holds_no_declared_value("a machine integer");
          },
          [&](const mir::MachineFloatType&) -> Answer {
            return holds_no_declared_value("a machine floating-point number");
          },
          [&](const mir::MachineBoolType&) -> Answer {
            return holds_no_declared_value("a machine boolean");
          },
          [&](const mir::MachineCStringType&) -> Answer {
            return holds_no_declared_value("a machine string");
          },
          [&](const mir::MachineArrayType&) -> Answer {
            return holds_no_declared_value("a machine array of operands");
          },
          [&](const mir::MachineSpanType&) -> Answer {
            return holds_no_declared_value("a machine span of entries");
          },
          [&](const mir::MachineFunctionType&) -> Answer {
            return holds_no_declared_value("a machine function address");
          },

          // Code, and the storage a body reaches through rather than holds: a
          // suspending body's frame and a closure's.
          [&](const mir::CoroutineType&) -> Answer {
            return holds_no_declared_value("a suspending body");
          },
          [&](const mir::ClosureType&) -> Answer {
            return holds_no_declared_value("a closure");
          },
          [&](const mir::ErasedCallableType&) -> Answer {
            return holds_no_declared_value("a closure of no known type");
          },

          // LRM 7.3.2's `void` member occupies a value slot and is carried as
          // the tuple of no components, which answers above. Everywhere else
          // `void` is the absence of a result, and an absence is not declared.
          [&](const mir::VoidType&) -> Answer {
            return holds_no_declared_value("the absence of a result");
          },
      });
}

}  // namespace

auto DefaultValueOf(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type)
    -> std::expected<mir::Expr, std::string_view> {
  return DefaultValueWithBounds(
      unit, block, type, BuildUnbounded(unit, block, type));
}

auto BuildDefaultValueExpr(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type)
    -> mir::Expr {
  return BuildDefaultValueExpr(
      unit, block, type, BuildUnbounded(unit, block, type));
}

auto BuildDefaultValueExpr(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    mir::ExprId bounds) -> mir::Expr {
  std::expected<mir::Expr, std::string_view> built =
      DefaultValueWithBounds(unit, block, type, bounds);
  if (!built) {
    throw InternalError(
        std::format(
            "BuildDefaultValueExpr: {} is not what a declaration holds, so "
            "there is no initial value to state for it",
            built.error()));
  }
  return *std::move(built);
}

auto BuildBoundedValue(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value,
    mir::ExprId bounds) -> mir::ExprId {
  const mir::Expr& copied = block.Get(value);
  if (!HasQueueDimension(unit.types, copied.type)) {
    return value;
  }
  // The source writes no copy, so what it drops is reported at the value.
  mir::Builder at_value = block.At(copied.span);
  return at_value.Add(BuildCopyWithBounds(unit, at_value, value, bounds));
}

auto BuildDeclaredValue(
    const UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId hir_type,
    mir::ExprId value) -> mir::ExprId {
  return BuildBoundedValue(
      unit_lowerer.Unit(), block, value,
      BuildDeclaredBounds(unit_lowerer, block, hir_type));
}

auto BuildDeclaredStructValue(
    const UnitLowerer& unit_lowerer, mir::Builder block,
    const hir::UnpackedStructDefinition& source, mir::TypeId structure)
    -> mir::Expr {
  std::vector<mir::ExprId> components;
  components.reserve(source.fields.size());
  for (const auto& field : source.fields) {
    // A settled value holds no queue, so there is nothing of it to bound.
    components.push_back(block.Add(
        field.default_init.has_value()
            ? LowerHirConstantValue(
                  unit_lowerer.Unit(), block, *field.default_init,
                  unit_lowerer.TranslateType(field.type))
            : BuildDefaultValueFromHir(unit_lowerer, block, field.type)));
  }
  return mir::Expr{
      .data = mir::CompositeExpr{.parts = std::move(components)},
      .type = structure};
}

auto BuildDefaultValueFromHir(
    const UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId hir_type)
    -> mir::Expr {
  return BuildDefaultValueExpr(
      unit_lowerer.Unit(), block, unit_lowerer.TranslateType(hir_type),
      BuildDeclaredBounds(unit_lowerer, block, hir_type));
}

}  // namespace lyra::lowering::hir_to_mir
