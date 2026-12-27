#include "lyra/mir/whole_select.hpp"

#include <algorithm>
#include <cstdint>

#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::mir {

auto IsFirstPosition(const CompilationUnit& unit, const Block& block, ExprId id)
    -> bool {
  const IntegralConstant* position =
      IntegralPlanesNamedBy(unit.constants, block.exprs.Get(id).data);
  if (position == nullptr) {
    return false;
  }
  const auto is_zero = [](std::uint64_t word) { return word == 0; };
  return std::ranges::all_of(position->value_words, is_zero) &&
         std::ranges::all_of(position->state_words, is_zero);
}

auto BitsSpanTheWhole(const CompilationUnit& unit, TypeId part, TypeId whole)
    -> bool {
  const Type& part_ty = unit.types.Get(part);
  const Type& whole_ty = unit.types.Get(whole);
  return part_ty.IsIntegral() && whole_ty.IsIntegral() &&
         part_ty.Integral().bit_width == whole_ty.Integral().bit_width &&
         part_ty.Integral().state_kind == whole_ty.Integral().state_kind;
}

}  // namespace lyra::mir
