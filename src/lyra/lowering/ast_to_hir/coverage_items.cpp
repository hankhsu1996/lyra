#include "lyra/lowering/ast_to_hir/coverage_items.hpp"

#include <cstddef>
#include <cstdint>
#include <format>
#include <string>
#include <string_view>

#include <slang/ast/symbols/CoverSymbols.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

auto PlaceIn(const CoverageItems& items, const slang::ast::Symbol& item)
    -> std::uint32_t {
  const auto at = items.places.find(&item);
  if (at == items.places.end()) {
    throw InternalError(
        std::format(
            "CoverageItems::PositionOf: '{}' is no item of the covergroup "
            "declaring it -- please report this as a bug",
            item.name));
  }
  return at->second;
}

}  // namespace

auto CoverageItems::PositionOf(const slang::ast::CoverpointSymbol& point) const
    -> hir::CoverpointId {
  return hir::CoverpointId{PlaceIn(*this, point)};
}

auto CoverageItems::PositionOf(const slang::ast::CoverCrossSymbol& cross) const
    -> hir::CrossId {
  return hir::CrossId{PlaceIn(*this, cross)};
}

auto CoverageItems::PositionOf(const slang::ast::CoverageBinSymbol& bin) const
    -> hir::BinConstructId {
  return hir::BinConstructId{PlaceIn(*this, bin)};
}

auto CoverageItemsOf(const slang::ast::CovergroupBodySymbol& body)
    -> CoverageItems {
  CoverageItems items;
  for (const auto& point : MembersOfType<slang::ast::CoverpointSymbol>(body)) {
    items.places.emplace(
        &point, static_cast<std::uint32_t>(items.coverpoints.size()));
    items.coverpoints.push_back(&point);
    std::uint32_t bins = 0;
    for (const auto& bin :
         MembersOfType<slang::ast::CoverageBinSymbol>(point)) {
      items.places.emplace(&bin, bins++);
    }
  }
  for (const auto& cross : MembersOfType<slang::ast::CoverCrossSymbol>(body)) {
    items.places.emplace(
        &cross, static_cast<std::uint32_t>(items.crosses.size()));
    items.crosses.push_back(&cross);
  }
  return items;
}

auto ReportNamesOf(const CoverageItems& items, std::size_t unnamed_above)
    -> ReportNames {
  ReportNames names{.coverpoints = {}, .crosses = {}, .unnamed = unnamed_above};
  const auto name_of = [&](const slang::ast::Symbol& item,
                           std::string_view kind) -> std::string {
    if (!item.name.empty()) return std::string{item.name};
    return std::format("{} {}", kind, names.unnamed++);
  };
  for (const slang::ast::CoverpointSymbol* point : items.coverpoints) {
    names.coverpoints.push_back(name_of(*point, "coverpoint"));
  }
  for (const slang::ast::CoverCrossSymbol* cross : items.crosses) {
    names.crosses.push_back(name_of(*cross, "cross"));
  }
  return names;
}

auto CovergroupDeclaring(const slang::ast::Symbol& item)
    -> const slang::ast::CovergroupType& {
  return item.getParentScope()
      ->asSymbol()
      .getParentScope()
      ->asSymbol()
      .as<slang::ast::CovergroupType>();
}

}  // namespace lyra::lowering::ast_to_hir
