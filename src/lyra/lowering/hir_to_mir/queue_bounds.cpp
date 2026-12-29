#include "lyra/lowering/hir_to_mir/queue_bounds.hpp"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <ranges>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/value/container_core.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

auto NullBounds(const mir::CompilationUnit& unit, mir::Builder block)
    -> mir::ExprId {
  return block.Add(
      mir::Expr{
          .data = mir::NullLiteral{},
          .type = mir::BorrowedPointerTo(
              unit.types,
              mir::LibraryTypeOf(
                  unit.types, support::LibraryDecl::kQueueBounds),
              support::Mutability::kReadOnly)});
}

// The address of the constant stating `max_sizes`, how many elements an array
// may hold at each of its dimensions from the outermost down to its last queue,
// and no address where there is none to state.
auto BoundsConstant(
    const mir::CompilationUnit& unit, mir::Builder block,
    const std::vector<std::int64_t>& max_sizes) -> mir::ExprId {
  std::optional<mir::ConstantId> bounds;
  for (const std::int64_t max_size : std::views::reverse(max_sizes)) {
    mir::LibraryRecordBuilder<value::QueueBounds> dimension(unit);
    dimension.Set(&value::QueueBounds::max_size, mir::NumberConstant(max_size));
    dimension.Set(
        &value::QueueBounds::element,
        bounds.has_value() ? mir::AddressConstant(
                                 mir::ConstantRef{.constant = *bounds},
                                 unit.constants.Get(*bounds).type)
                           : mir::NullConstant());
    bounds = std::move(dimension).Intern();
  }
  return bounds.has_value() ? mir::BuildConstantAddress(unit, *bounds, block)
                            : NullBounds(unit, block);
}

// How many elements a variable declared at `type` may hold at the outermost
// dimension: one past the last index a bounded queue has (LRM 7.10).
auto MaxSizeOf(const hir::Type& type) -> std::int64_t {
  const auto* queue = type.As<hir::QueueType>();
  return queue != nullptr && queue->max_bound.has_value()
             ? static_cast<std::int64_t>(*queue->max_bound) + 1
             : value::QueueBounds::kUnboundedSize;
}

}  // namespace

auto HoldsBoundedQueue(const UnitLowerer& unit_lowerer, hir::TypeId type)
    -> bool {
  const hir::Type& stated = unit_lowerer.Hir().types.Get(type);
  if (MaxSizeOf(stated) != value::QueueBounds::kUnboundedSize) {
    return true;
  }
  if (stated.Is<hir::UnpackedStructType>()) {
    return std::ranges::any_of(
        MemberTypesOf(unit_lowerer, stated), [&](hir::TypeId member) {
          return HoldsBoundedQueue(unit_lowerer, member);
        });
  }
  const std::optional<hir::TypeId> element = stated.ContainerElementType();
  return element.has_value() && HoldsBoundedQueue(unit_lowerer, *element);
}

auto CanonicalTypeUpToBounds(UnitLowerer& unit_lowerer, hir::TypeId type)
    -> hir::TypeId {
  const hir::Type& stated = unit_lowerer.Hir().types.Get(type);
  const std::optional<hir::TypeId> dimension = stated.ContainerElementType();
  if (!dimension.has_value()) {
    return type;
  }
  const hir::TypeId element = CanonicalTypeUpToBounds(unit_lowerer, *dimension);
  const auto without_bounds = [&]() -> hir::Type {
    if (stated.Is<hir::QueueType>()) {
      return hir::Type{
          hir::QueueType{.element_type = element, .max_bound = std::nullopt}};
    }
    if (stated.Is<hir::DynamicArrayType>()) {
      return hir::Type{hir::DynamicArrayType{.element_type = element}};
    }
    if (const auto* fixed = stated.As<hir::UnpackedArrayType>()) {
      return hir::Type{
          hir::UnpackedArrayType{.element_type = element, .dim = fixed->dim}};
    }
    if (const auto* keyed = stated.As<hir::AssociativeArrayType>()) {
      return hir::Type{hir::AssociativeArrayType{
          .element_type = element, .key_type = keyed->key_type}};
    }
    throw InternalError("CanonicalTypeUpToBounds: unknown kind of array");
  };
  return unit_lowerer.CanonicalTypesUpToBounds()
      .try_emplace(without_bounds(), type)
      .first->second;
}

auto BuildDeclaredBounds(
    const UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId type)
    -> mir::ExprId {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::CompilationUnit& hir = unit_lowerer.Hir();
  std::vector<std::int64_t> max_sizes;
  for (std::optional<hir::TypeId> dimension = type;
       dimension.has_value() &&
       HasQueueDimension(unit.types, unit_lowerer.TranslateType(*dimension));
       dimension = hir.types.Get(*dimension).ContainerElementType()) {
    max_sizes.push_back(MaxSizeOf(hir.types.Get(*dimension)));
  }
  return BoundsConstant(unit, block, max_sizes);
}

auto BuildUnbounded(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type)
    -> mir::ExprId {
  std::vector<std::int64_t> max_sizes;
  for (std::optional<mir::TypeId> dimension = type;
       dimension.has_value() && HasQueueDimension(unit.types, *dimension);
       dimension = unit.types.Get(*dimension).ContainerElementType()) {
    max_sizes.push_back(value::QueueBounds::kUnboundedSize);
  }
  return BoundsConstant(unit, block, max_sizes);
}

auto BuildElementBounds(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId bounds,
    mir::TypeId array_type) -> mir::ExprId {
  const std::optional<mir::TypeId> element =
      unit.types.Get(array_type).ContainerElementType();
  if (!element.has_value() || !HasQueueDimension(unit.types, *element)) {
    return NullBounds(unit, block);
  }
  return block.Read(
      mir::LibraryRecordMemberPlace(
          unit, block,
          block.Deref(
              unit.types, bounds,
              mir::LibraryTypeOf(
                  unit.types, support::LibraryDecl::kQueueBounds)),
          &value::QueueBounds::element));
}

}  // namespace lyra::lowering::hir_to_mir
