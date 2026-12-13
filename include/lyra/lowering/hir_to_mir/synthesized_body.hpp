#pragma once

#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"

namespace lyra::lowering::hir_to_mir {

// `for (;;) { each }`, appended to `frame`'s block.
template <typename Each>
auto AppendForever(const WalkFrame& frame, Each each) -> diag::Result<void> {
  mir::Block body;
  const WalkFrame body_frame = frame.WithBlock(&body);
  if (auto r = each(body_frame); !r) return r;
  mir::Builder block = frame.Builder();
  block.AppendStmt(
      mir::ForStmt{
          .init = {},
          .condition = std::nullopt,
          .step = {},
          .scope = block.AddScope(std::move(body))});
  return {};
}

// A body of the scope the source wrote none of, on its own object: a coroutine
// taking the object first and then `params`, completing with `payload`, whose
// body `write` appends, its return included.
template <typename Write>
auto ScopeCoroutine(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    diag::SourceSpan span, std::span<const mir::TypeId> params,
    mir::TypeId payload, Write write) -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::CallableCode code = mir::CallableCode::Defined(span);
  CallableBindings bindings(unit, code);
  const mir::LocalId self_id = bindings.Declare(
      ReceiverOrigin{}, ctor_frame.current_class.cls->self_pointer_type);
  std::vector<mir::LocalId> locals{self_id};
  for (const mir::TypeId param : params) {
    locals.push_back(bindings.Declare(
        SynthesizedOrigin{
            .owner_site = lowerer.Owner().NextSynthesizedSite(), .ordinal = 0},
        param));
  }
  const WalkFrame frame =
      ctor_frame.WithSpan(span).WithBindings(&bindings).WithBlock(&code.Body());
  if (auto written = write(frame, std::span{locals}.subspan(1)); !written) {
    return std::unexpected(std::move(written.error()));
  }
  code.params = std::move(locals);
  code.result_type =
      unit.types.Intern(mir::Type{mir::CoroutineType{.payload = payload}});
  return code;
}

// The hints a static process states to the run before it runs
// (`abi::StateProcessHints`): one signature serves the processes of every
// class, so the function is handed the process's object erased, then the
// report the hints are said into. It restores the object to the type `frame`'s
// class gives it, and `state` says into the report, appending to the block of
// the frame it is handed.
template <typename State>
auto ProcessHintsCode(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    diag::SourceSpan span, State state) -> diag::Result<mir::CallableCode> {
  mir::CallableCode code = mir::CallableCode::Defined(span);
  CallableBindings bindings(unit, code);
  const mir::TypeId erased = mir::ErasedPointer(unit.types);
  const mir::LocalId object = bindings.DeclareAnonymous(erased);
  const mir::LocalId report =
      bindings.DeclareAnonymous(unit.builtins.access_report_ptr);
  const mir::TypeId self_type = frame.current_class.cls->self_pointer_type;
  const mir::LocalId self = bindings.DeclareRestoredObject(self_type);
  const WalkFrame body =
      frame.WithSpan(span).WithBindings(&bindings).WithBlock(&code.Body());
  mir::Builder block = body.Builder();
  block.AppendStmt(
      mir::LocalDeclStmt{
          .target = self,
          .init = block.Add(
              mir::Expr{
                  .data =
                      mir::CastExpr{.operand = block.ReadLocal(object, erased)},
                  .type = self_type})});
  if (auto said = state(body, report); !said) {
    return std::unexpected(std::move(said.error()));
  }
  block.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  code.params = {object, report};
  code.result_type = unit.builtins.void_type;
  return code;
}

// An execution of the scope the source wrote none of, which runs `each` for
// ever from its start.
template <typename Each>
auto ScopeExecution(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    diag::SourceSpan span, Each each) -> diag::Result<mir::CallableCode> {
  return ScopeCoroutine(
      lowerer, ctor_frame, span, {}, lowerer.Owner().Unit().builtins.void_type,
      [&](const WalkFrame& frame,
          std::span<const mir::LocalId>) -> diag::Result<void> {
        if (auto r = AppendForever(frame, each); !r) return r;
        frame.Builder().AppendStmt(mir::ReturnStmt{.value = std::nullopt});
        return {};
      });
}

}  // namespace lyra::lowering::hir_to_mir
