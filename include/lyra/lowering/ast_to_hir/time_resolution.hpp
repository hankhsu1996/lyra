#pragma once

#include <optional>

#include <slang/ast/Scope.h>
#include <slang/numeric/Time.h>

#include "lyra/base/time.hpp"
#include "lyra/hir/structural_scope.hpp"

namespace lyra::lowering::ast_to_hir {

auto ResolveTimeResolution(std::optional<slang::TimeScale> ts)
    -> TimeResolution;

// States on `scope` the time unit and precision in force where `declared_in`
// stands, and whether its source states them (LRM 3.14).
void StateTimeResolution(
    const slang::ast::Scope& declared_in, hir::StructuralScope& scope);

}  // namespace lyra::lowering::ast_to_hir
