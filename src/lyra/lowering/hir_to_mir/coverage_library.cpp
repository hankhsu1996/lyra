#include "lyra/lowering/hir_to_mir/coverage_library.hpp"

#include <cstdint>
#include <format>
#include <optional>
#include <string>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/coverage_library.hpp"
#include "lyra/hir/covergroup.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The position of the property `at` of a run of `count` like ones the class
// places from `first` on.
auto PositionOf(std::uint32_t first, std::uint32_t count, std::uint32_t at)
    -> std::uint32_t {
  if (at >= count) {
    throw InternalError(
        "CovergroupLayout: a covergroup's class is asked for an argument or an "
        "item it does not hold -- please report this as a bug");
  }
  return first + at;
}

}  // namespace

CoverageLibrary::CoverageLibrary(const hir::CompilationUnit& unit)
    : unit_(&unit), members_(&*unit.coverage_library) {
}

auto CoverageLibrary::CoverpointClass(hir::ClassId counted_by) const
    -> const hir::CoverpointClassMembers& {
  const auto found = members_->coverpoint_classes.find(counted_by);
  if (found == members_->coverpoint_classes.end()) {
    throw InternalError(
        "the unit resolved no members of a class counting one of its "
        "coverpoints -- please report this as a bug");
  }
  return found->second;
}

auto CoverageLibrary::IntegralCoverpointClass(hir::ClassId counted_by) const
    -> const hir::IntegralCoverpointClassMembers& {
  const std::optional<hir::IntegralCoverpointClassMembers>& integral =
      CoverpointClass(counted_by).integral;
  if (!integral.has_value()) {
    throw InternalError(
        "a real coverpoint was given what only an integral one takes, which "
        "the front end refuses -- please report this as a bug");
  }
  return *integral;
}

auto CoverageLibrary::MethodOf(const hir::ClassMethodTarget& target) const
    -> Method {
  return Method{
      .callee = target,
      .prototype = unit_->classes.Declaration(target.owner)
                       .methods.Get(target.method)
                       .prototype};
}

auto CoverageLibrary::PropertyOf(const hir::ClassPropertyTarget& target) const
    -> Property {
  return Property{
      .target = target,
      .type = unit_->classes.Declaration(target.owner)
                  .properties.Get(target.field)
                  .type};
}

auto CoverageLibrary::ConstructorParamTypes(hir::ClassId cls) const
    -> std::vector<hir::TypeId> {
  std::vector<hir::TypeId> types;
  const hir::ClassDeclaration& record = unit_->classes.Declaration(cls);
  if (!record.constructor.has_value()) {
    throw InternalError(
        "the coverage library published no constructor, which every "
        "covergroup's class is written over -- please report this as a bug");
  }
  for (const hir::CalleeParam& param : record.constructor->interface.params) {
    types.push_back(param.type);
  }
  return types;
}

CovergroupLayout::CovergroupLayout(const hir::PublishedCovergroup& published)
    : embeddings_(published.factory.has_value() ? 1 : 0),
      formals_(
          published.base.has_value()
              ? 0
              : static_cast<std::uint32_t>(published.formals.size())),
      records_(published.base.has_value() ? 0 : 1),
      coverpoints_(static_cast<std::uint32_t>(published.coverpoints.size())),
      crosses_(published.cross_count) {
}

auto CovergroupLayout::Embedding() const -> std::optional<std::uint32_t> {
  return embeddings_ == 0 ? std::nullopt : std::optional{0U};
}

auto CovergroupLayout::Formal(std::uint32_t formal) const -> std::uint32_t {
  return PositionOf(embeddings_, formals_, formal);
}

auto CovergroupLayout::Record() const -> std::optional<std::uint32_t> {
  return records_ == 0 ? std::nullopt : std::optional{embeddings_ + formals_};
}

auto CovergroupLayout::Coverpoint(std::uint32_t coverpoint) const
    -> std::uint32_t {
  return PositionOf(
      embeddings_ + formals_ + records_, coverpoints_, coverpoint);
}

auto CovergroupLayout::Cross(std::uint32_t cross) const -> std::uint32_t {
  return PositionOf(
      embeddings_ + formals_ + records_ + coverpoints_, crosses_, cross);
}

auto CovergroupLayout::Size() const -> std::uint32_t {
  return embeddings_ + formals_ + records_ + coverpoints_ + crosses_;
}

auto CovergroupLayout::RoleAt(std::uint32_t index) const
    -> CovergroupPropertyRole {
  std::uint32_t at = index;
  if (at < embeddings_) return EmbeddingProperty{};
  at -= embeddings_;
  if (at < formals_) return FormalProperty{.formal = at};
  at -= formals_;
  if (at < records_) return RecordProperty{};
  at -= records_;
  if (at < coverpoints_) return CoverpointProperty{.coverpoint = at};
  at -= coverpoints_;
  if (at < crosses_) return CrossProperty{.cross = at};
  throw InternalError(
      "CovergroupLayout::RoleAt: a covergroup's class is asked for a property "
      "past its last -- please report this as a bug");
}

auto CovergroupPropertyName(const CovergroupPropertyRole& role) -> std::string {
  return std::visit(
      Overloaded{
          [](const EmbeddingProperty&) -> std::string { return "__embedding"; },
          [](const FormalProperty& formal) {
            return std::format("__formal_{}", formal.formal);
          },
          [](const RecordProperty&) -> std::string { return "__record"; },
          [](const CoverpointProperty& point) {
            return std::format("__coverpoint_{}", point.coverpoint);
          },
          [](const CrossProperty& cross) {
            return std::format("__cross_{}", cross.cross);
          }},
      role);
}

auto LibraryKindOf(
    const hir::CoverageEnumerators& enumerators, hir::BinKind kind)
    -> const hir::LibraryEnumerator& {
  switch (kind) {
    case hir::BinKind::kBins:
      return enumerators.bins;
    case hir::BinKind::kIgnoreBins:
      return enumerators.ignore_bins;
    case hir::BinKind::kIllegalBins:
      return enumerators.illegal_bins;
  }
  throw InternalError("LibraryKindOf: unknown kind of bins");
}

auto LibraryArrayOf(
    const hir::CoverageEnumerators& enumerators, const hir::BinArray& array)
    -> const hir::LibraryEnumerator& {
  return std::visit(
      Overloaded{
          [&](const hir::OneBin&) -> const hir::LibraryEnumerator& {
            return enumerators.one_bin;
          },
          [&](const hir::BinPerValue&) -> const hir::LibraryEnumerator& {
            return enumerators.bin_per_value;
          },
          [&](const hir::FixedBins&) -> const hir::LibraryEnumerator& {
            return enumerators.fixed_bins;
          }},
      array);
}

auto LibraryRepetitionOf(
    const hir::CoverageEnumerators& enumerators, hir::StepRepetition repetition)
    -> const hir::LibraryEnumerator& {
  switch (repetition) {
    case hir::StepRepetition::kOnce:
      return enumerators.once;
    case hir::StepRepetition::kConsecutive:
      return enumerators.consecutive;
    case hir::StepRepetition::kGoTo:
      return enumerators.go_to;
    case hir::StepRepetition::kNonconsecutive:
      return enumerators.nonconsecutive;
  }
  throw InternalError("LibraryRepetitionOf: unknown kind of repetition");
}

}  // namespace lyra::lowering::hir_to_mir
