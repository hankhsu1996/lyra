#include "lyra/lowering/hir_to_mir/declared_variable.hpp"

#include <optional>
#include <string>

#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

auto DeclareVariable(
    mir::CompilationUnit& unit, CallableBindings& bindings, mir::Builder block,
    BindingOriginId origin, const std::optional<std::string>& name,
    mir::TypeId value_type, bool runs_as_function_call) -> DeclaredVariable {
  const mir::TypeId held_as =
      runs_as_function_call ? value_type
                            : mir::ObservableCellOf(unit.types, value_type);
  const mir::LocalId local = bindings.DeclareProcedural(origin, name, held_as);
  if (!unit.types.Get(held_as).Defines(support::BuiltinFn::kInitialize)) {
    return DeclaredVariable{.local = local, .type = held_as};
  }
  block.AppendStmt(
      mir::LocalDeclStmt{
          .target = local,
          .init = block.Add(mir::MakeCallExpr(mir::Construct{}, {}, held_as))});
  return DeclaredVariable{.local = local, .type = held_as};
}

auto InitializeVariable(
    mir::CompilationUnit& unit, mir::Builder block,
    const DeclaredVariable& variable, mir::ExprId value) -> mir::Stmt {
  if (!unit.types.Get(variable.type).Defines(support::BuiltinFn::kInitialize)) {
    return mir::Stmt{
        .data = mir::LocalDeclStmt{.target = variable.local, .init = value}};
  }
  return mir::Stmt{
      .data = mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCapabilityInstallCallExpr(
                  block.LocalPlace(variable.local, variable.type), value,
                  support::BuiltinFn::kInitialize, unit.builtins.void_type))}};
}

}  // namespace lyra::lowering::hir_to_mir
