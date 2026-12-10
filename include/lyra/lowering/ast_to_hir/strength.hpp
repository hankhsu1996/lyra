#pragma once

#include <optional>
#include <utility>

#include <slang/ast/SemanticFacts.h>

#include "lyra/support/strength_level.hpp"

namespace lyra::lowering::ast_to_hir {

// The drive strength a driver's source states, the level of its 0 and the level
// of its 1 (LRM 28.11, Table 28-7); a value the source states no strength for
// is driven at strong (LRM 10.3.4).
auto TranslateDriveStrength(
    const std::pair<
        std::optional<slang::ast::DriveStrength>,
        std::optional<slang::ast::DriveStrength>>& strength)
    -> support::DriveStrength;

// The drive strength of a pull source, given the strength stated for the one
// value it drives (LRM 28.10): pull where none is stated. It drives no other
// value, so both levels are that one.
auto TranslatePullStrength(std::optional<slang::ast::DriveStrength> stated)
    -> support::DriveStrength;

// The strength a declaration states a stored value is held at (LRM 6.6.4),
// absent where the declaration states none.
auto TranslateChargeStrength(std::optional<slang::ast::ChargeStrength> charge)
    -> std::optional<support::StrengthLevel>;

}  // namespace lyra::lowering::ast_to_hir
