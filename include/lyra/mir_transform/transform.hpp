#pragma once

#include <string>
#include <vector>

#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir_transform/pass.hpp"

namespace lyra::mir_transform {

// The names of the rewrites a build may skip, in the order they run: every one
// that changes what a correct program costs and nothing a later stage reads.
[[nodiscard]] auto OptionalPasses() -> std::vector<std::string>;

// Whether a build asks for every check, on each step rather than on what
// leaves the last: a run asking to find a defect.
[[nodiscard]] auto VerifiesEachStep(VerifierKind verifier) -> bool;

// MIR rewritten into MIR, one unit at a time, from the phase HIR-to-MIR builds
// it in to the one every backend reads. Each rewrite keeps what the program
// does and says it only in MIR's own vocabulary, so both backends translate the
// result as they translate anything else and neither knows a rewrite ran. A
// conversion between two phases always runs; an optional rewrite runs unless
// `options` skips it. The unit is checked as it leaves the last rewrite, since
// that is the form every consumer reads -- and as lowered, after each optional
// rewrite and on reaching each phase as well where `options` asks.
auto Transform(mir::CompilationUnit unit, const PassOptions& options)
    -> mir::CompilationUnit;

// `code`, a body at `at` built after `unit` left its rewrites, taken through
// the same pipeline alone, as rustc runs its passes over a shim it builds on
// demand: what leaves here is a body of the phase `unit` is in, checked at each
// point `options` asks of a unit.
auto TransformBody(
    const mir::CompilationUnit& unit, const mir::CodeSource& at,
    mir::CallableCode code, const PassOptions& options) -> mir::CallableCode;

}  // namespace lyra::mir_transform
