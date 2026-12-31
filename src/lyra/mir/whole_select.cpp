#include "lyra/mir/whole_select.hpp"

#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::mir {

auto IsFirstPosition(const CompilationUnit& unit, const Block& block, ExprId id)
    -> bool {
  return KnownWordNamedBy(unit.constants, block.exprs.Get(id).data) == 0;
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
