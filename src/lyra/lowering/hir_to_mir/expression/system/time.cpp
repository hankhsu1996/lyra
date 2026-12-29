#include "lyra/lowering/hir_to_mir/expression/system/time.hpp"

#include <cstdint>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

template <ExprLowerer Lowerer>
auto LowerTimeSystemSubroutineCall(
    const Lowerer& lowerer, const WalkFrame& frame,
    const support::TimeSystemSubroutineInfo& info) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const auto& builtins = unit.builtins;
  mir::Builder body = frame.Builder();
  const mir::ExprId unit_power_id = mir::BuildMachineIntLiteral(
      unit, body, static_cast<std::int64_t>(lowerer.Resolution().unit_power));
  const auto call = [&](support::BuiltinFn entry, mir::TypeId result) {
    return mir::MakeRuntimeCall(
        unit, body, mir::Direct{.target = entry}, {unit_power_id}, result);
  };
  switch (info.kind) {
    case support::TimeKind::kTime:
      return call(support::BuiltinFn::kSimTime, builtins.time);
    case support::TimeKind::kStime:
      return call(support::BuiltinFn::kSTime, builtins.int_unsigned);
    case support::TimeKind::kRealtime:
      return call(support::BuiltinFn::kRealTime, builtins.real);
  }
  throw InternalError("LowerTimeSystemSubroutineCall: unknown TimeKind");
}

template auto LowerTimeSystemSubroutineCall(
    const ProcessLowerer&, const WalkFrame&,
    const support::TimeSystemSubroutineInfo&) -> diag::Result<mir::Expr>;
template auto LowerTimeSystemSubroutineCall(
    const StructuralScopeLowerer&, const WalkFrame&,
    const support::TimeSystemSubroutineInfo&) -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
