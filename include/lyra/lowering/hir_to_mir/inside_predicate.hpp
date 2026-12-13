#pragma once

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// Whether `left`, already evaluated where `frame` stands, matches any single
// value the set member `member` stands for (LRM 11.4.13), read as
// `result_type`: a value stands for itself, a range for what lies within it,
// and an unpacked array for every single value it holds at any depth. The set
// operator and a `case ... inside` item (LRM 12.5.4) ask it of each member and
// combine the answers. The comparisons are the domain's to carry out; what the
// pass class decides is how a range's bounds are evaluated and how an array's
// elements are reached. One template over the pass class serves every
// context, a constraint's among them; explicit instantiations live in the
// implementation file.
template <ValueLowerer Lowerer>
auto SetMemberTest(
    Lowerer& lowerer, WalkFrame frame, OperandOf<Lowerer> left,
    hir::ExprId member, mir::TypeId result_type)
    -> diag::Result<OperandOf<Lowerer>>;

// Whether `left` matches the single value `value`, both evaluated where
// `domain` stands (LRM 11.4.13): by wildcard equality where the comparison is
// of integral values, so an x or z bit of `value` is a do-not-care and one of
// `left` is not, and by equality where it is not. The front end brings the
// left operand and every member that is no array to the type the comparison is
// made at; an element of an array is reached only as it is evaluated, so it is
// brought there here, by whichever pass walks the array.
template <typename Domain>
auto MatchesSingleValue(
    const mir::CompilationUnit& unit, const Domain& domain,
    typename Domain::Operand left, typename Domain::Operand value)
    -> diag::Result<typename Domain::Operand>;

}  // namespace lyra::lowering::hir_to_mir
