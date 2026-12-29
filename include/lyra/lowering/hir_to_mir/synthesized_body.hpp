#pragma once

#include <cstddef>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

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

// A body the source wrote none of, on the object `ctor_frame` stands on, or on
// none where it stands in a namespace, which has no object (LRM 26.2): a
// coroutine taking that object first and then `params`, completing with
// `payload`, whose body `write` appends, its return included.
template <typename Write>
auto ScopeCoroutine(
    UnitLowerer& owner, const WalkFrame& ctor_frame, source::SpanId span,
    std::span<const mir::TypeId> params, mir::TypeId payload, Write write)
    -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = owner.Unit();
  mir::CallableCode code = mir::CallableCode::Defined(span);
  CallableBindings bindings(unit, code);
  std::vector<mir::LocalId> locals;
  if (ctor_frame.current_class.cls != nullptr) {
    locals.push_back(bindings.Declare(
        ReceiverOrigin{}, ctor_frame.current_class.cls->self_pointer_type));
  }
  const std::size_t receivers = locals.size();
  for (const mir::TypeId param : params) {
    locals.push_back(bindings.Declare(
        SynthesizedOrigin{
            .owner_site = owner.NextSynthesizedSite(), .ordinal = 0},
        param));
  }
  const WalkFrame frame =
      ctor_frame.WithSpan(span).WithBindings(&bindings).WithBlock(&code.Body());
  if (auto written = write(frame, std::span{locals}.subspan(receivers));
      !written) {
    return std::unexpected(std::move(written.error()));
  }
  code.params = std::move(locals);
  code.result_type =
      unit.types.Intern(mir::Type{mir::CoroutineType{.payload = payload}});
  return code;
}

// An execution the source wrote none of, on what `ctor_frame` stands on, which
// runs `each` for ever from its start.
template <typename Each>
auto ScopeExecution(
    UnitLowerer& owner, const WalkFrame& ctor_frame, source::SpanId span,
    Each each) -> diag::Result<mir::CallableCode> {
  return ScopeCoroutine(
      owner, ctor_frame, span, {}, owner.Unit().builtins.void_type,
      [&](const WalkFrame& frame,
          std::span<const mir::LocalId>) -> diag::Result<void> {
        if (auto r = AppendForever(frame, each); !r) return r;
        frame.Builder().AppendStmt(mir::ReturnStmt{.value = std::nullopt});
        return {};
      });
}

}  // namespace lyra::lowering::hir_to_mir
