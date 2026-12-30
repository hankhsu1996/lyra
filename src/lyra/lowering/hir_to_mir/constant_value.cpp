#include "lyra/lowering/hir_to_mir/constant_value.hpp"

#include <cstddef>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/real_bits.hpp"
#include "lyra/hir/resolved_value_id.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/real_literal.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The type of each of `parts` a settled value of `type` holds, by position, as
// the unit's constant of that type reads them: an array's element at every
// one, or a structure's members. A settled value of any other type made of
// parts was refused where it entered the HIR.
auto PartTypesOf(
    const mir::CompilationUnit& unit, mir::TypeId type,
    std::span<const hir::ConstantValue> parts) -> std::vector<mir::TypeId> {
  std::vector<mir::TypeId> types;
  if (const std::optional<mir::ArrayShape> array =
          mir::ArrayShapeOf(unit.types, type)) {
    types.assign(array->count, array->element);
  } else if (
      const std::optional<std::span<const mir::TypeId>> members =
          mir::StructurePartTypes(unit, type)) {
    types.assign(members->begin(), members->end());
  } else {
    throw InternalError(
        "LowerHirConstantValue: a settled value made of parts is of a type "
        "that places none -- please report this as a bug");
  }
  if (types.size() != parts.size()) {
    throw InternalError(
        "LowerHirConstantValue: a settled value states another count of parts "
        "than its type places -- please report this as a bug");
  }
  return types;
}

auto AsData(
    const mir::CompilationUnit& unit, const hir::ConstantValue& value,
    mir::TypeId type) -> std::optional<mir::ConstantValue>;

// A structure's or a fixed-size unpacked array's value as data, a part per
// member or element; nothing where a part is no data.
auto AggregateAsData(
    const mir::CompilationUnit& unit, std::span<const hir::ConstantValue> parts,
    mir::TypeId type) -> std::optional<mir::ConstantValue> {
  const std::vector<mir::TypeId> part_types = PartTypesOf(unit, type, parts);
  std::vector<mir::ConstantValue> data;
  data.reserve(parts.size());
  for (std::size_t i = 0; i < parts.size(); ++i) {
    std::optional<mir::ConstantValue> part =
        AsData(unit, parts[i], part_types[i]);
    if (!part.has_value()) {
      return std::nullopt;
    }
    data.push_back(*std::move(part));
  }
  if (mir::ArrayShapeOf(unit.types, type).has_value()) {
    return mir::ConstantValue{mir::ArrayValue{.elements = std::move(data)}};
  }
  return mir::ConstantValue{mir::RecordValue{.parts = std::move(data)}};
}

// `value` at `type` as data: an integral value, a real as its bits, or a
// structure or an array of such. Nothing where some part is a string, which
// owns storage and so is no data.
auto AsData(
    const mir::CompilationUnit& unit, const hir::ConstantValue& value,
    mir::TypeId type) -> std::optional<mir::ConstantValue> {
  using Data = std::optional<mir::ConstantValue>;
  const mir::Type& held = unit.types.Get(type);
  return std::visit(
      Overloaded{
          [&](const hir::IntegralConstant& c) -> Data {
            if (!held.IsIntegral()) {
              return std::nullopt;
            }
            return mir::ConstantValue{mir::IntegralValue{
                .planes = mir::CanonicalIntegralConstant(
                    held.Integral(), LowerHirIntegralConstant(c))}};
          },
          [&](hir::RealBits real) -> Data {
            if (!held.Is<mir::RealType>()) {
              return std::nullopt;
            }
            return mir::ConstantValue{
                mir::FloatingValue{.value = real.Value()}};
          },
          [](const std::string&) -> Data { return std::nullopt; },
          [&](const std::vector<hir::ConstantValue>& parts) -> Data {
            return AggregateAsData(unit, parts, type);
          }},
      value.data);
}

auto LowerAggregate(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::span<const hir::ConstantValue> parts, mir::TypeId type) -> mir::Expr {
  if (std::optional<mir::ConstantValue> data =
          AggregateAsData(unit, parts, type)) {
    return mir::MakeConstantRef(unit, type, *std::move(data));
  }
  const std::vector<mir::TypeId> part_types = PartTypesOf(unit, type, parts);
  std::vector<mir::ExprId> built;
  built.reserve(parts.size());
  for (std::size_t i = 0; i < parts.size(); ++i) {
    built.push_back(
        block.Add(LowerHirConstantValue(unit, block, parts[i], part_types[i])));
  }
  return mir::Expr{
      .data = mir::CompositeExpr{.parts = std::move(built)}, .type = type};
}

}  // namespace

auto LowerHirConstantValue(
    const mir::CompilationUnit& unit, mir::Builder block,
    const hir::ConstantValue& value, mir::TypeId type) -> mir::Expr {
  return std::visit(
      Overloaded{
          [&](const hir::IntegralConstant& c) -> mir::Expr {
            return block.Get(
                mir::BuildIntegralLiteral(
                    unit, block, type, LowerHirIntegralConstant(c)));
          },
          [&](hir::RealBits real) -> mir::Expr {
            return block.Get(BuildRealLiteral(unit, block, type, real.Value()));
          },
          [&](const std::string& text) -> mir::Expr {
            return BuildStringLiteral(unit, block, text, type);
          },
          [&](const std::vector<hir::ConstantValue>& parts) -> mir::Expr {
            return LowerAggregate(unit, block, parts, type);
          }},
      value.data);
}

auto BuildResolvedValue(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    hir::ResolvedValueId position, mir::TypeId type) -> mir::Expr {
  mir::Builder block = frame.Builder();
  const mir::ExprId erased = block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kRunTimeClassResolvedValue,
          std::nullopt,
          {BuildOwnRunTimeClass(frame, unit),
           mir::BuildMachineCount(unit, block, position.value)},
          mir::ErasedPointer(unit.types, support::Mutability::kReadOnly)));
  const auto stated_as = [&](mir::TypeId held) {
    return mir::MakeDerefExpr(
        block.Add(
            mir::Expr{
                .data = mir::CastExpr{.operand = erased},
                .type = mir::BorrowedPointerTo(
                    unit.types, held, support::Mutability::kReadOnly)}),
        held);
  };
  if (type != unit.builtins.string) {
    return stated_as(type);
  }
  const mir::ExprId text = block.Read(block.Add(
      stated_as(unit.types.Intern(mir::Type{mir::MachineCStringType{}}))));
  return mir::MakeCallExpr(mir::Construct{}, {text}, type);
}

}  // namespace lyra::lowering::hir_to_mir
