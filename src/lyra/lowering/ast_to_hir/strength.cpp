#include "lyra/lowering/ast_to_hir/strength.hpp"

#include <optional>
#include <utility>

#include <slang/ast/SemanticFacts.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/support/strength_level.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

auto LevelOf(slang::ast::DriveStrength strength) -> support::StrengthLevel {
  switch (strength) {
    case slang::ast::DriveStrength::Supply:
      return support::StrengthLevel::kSupply;
    case slang::ast::DriveStrength::Strong:
      return support::StrengthLevel::kStrong;
    case slang::ast::DriveStrength::Pull:
      return support::StrengthLevel::kPull;
    case slang::ast::DriveStrength::Weak:
      return support::StrengthLevel::kWeak;
    case slang::ast::DriveStrength::HighZ:
      return support::StrengthLevel::kHighImpedance;
  }
  throw InternalError("LevelOf: unknown drive strength");
}

}  // namespace

auto TranslateDriveStrength(
    const std::pair<
        std::optional<slang::ast::DriveStrength>,
        std::optional<slang::ast::DriveStrength>>& strength)
    -> support::DriveStrength {
  const auto& [zero, one] = strength;
  return support::DriveStrength{
      .strength0 = LevelOf(zero.value_or(slang::ast::DriveStrength::Strong)),
      .strength1 = LevelOf(one.value_or(slang::ast::DriveStrength::Strong))};
}

auto TranslatePullStrength(std::optional<slang::ast::DriveStrength> stated)
    -> support::DriveStrength {
  return support::DriveBothAt(
      LevelOf(stated.value_or(slang::ast::DriveStrength::Pull)));
}

auto TranslateChargeStrength(std::optional<slang::ast::ChargeStrength> charge)
    -> std::optional<support::StrengthLevel> {
  if (!charge.has_value()) {
    return std::nullopt;
  }
  switch (*charge) {
    case slang::ast::ChargeStrength::Small:
      return support::StrengthLevel::kSmall;
    case slang::ast::ChargeStrength::Medium:
      return support::StrengthLevel::kMedium;
    case slang::ast::ChargeStrength::Large:
      return support::StrengthLevel::kLarge;
  }
  throw InternalError("TranslateChargeStrength: unknown charge strength");
}

}  // namespace lyra::lowering::ast_to_hir
