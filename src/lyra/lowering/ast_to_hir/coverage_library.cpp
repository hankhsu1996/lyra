#include "lyra/lowering/ast_to_hir/coverage_library.hpp"

#include <array>
#include <cstddef>
#include <cstdint>
#include <format>
#include <optional>
#include <span>
#include <string>
#include <string_view>

#include <slang/ast/ASTContext.h>
#include <slang/ast/Compilation.h>
#include <slang/ast/Scope.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/ast/symbols/CoverSymbols.h>
#include <slang/ast/types/AllTypes.h>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/frontend/library_texts.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

auto LibraryUnit(slang::ast::Compilation& compilation)
    -> const slang::ast::CompilationUnitSymbol* {
  for (const auto* unit : compilation.getRoot().compilationUnits) {
    if (frontend::LibraryTextOf(*unit) == &frontend::kCoverageLibrary) {
      return unit;
    }
  }
  return nullptr;
}

auto DefinedClass(
    const slang::ast::CompilationUnitSymbol& library, std::string_view name)
    -> const slang::ast::ClassType& {
  const slang::ast::Symbol* found = library.find(name);
  if (found == nullptr || found->kind != slang::ast::SymbolKind::ClassType) {
    throw InternalError(
        std::format("Lyra's coverage library defines no class '{}'", name));
  }
  return found->as<slang::ast::ClassType>();
}

// The integral coverpoint at the type a coverpoint's values have (LRM 19.5):
// the type it declares, its expression's own, or for a coverpoint a cross
// declares for a variable (LRM 19.6), the variable's.
auto SpecializeCoverpoint(
    const slang::ast::GenericClassDefSymbol& definition,
    const slang::ast::CoverpointSymbol& point) -> const slang::ast::ClassType& {
  const std::array<slang::ast::ParameterAssignment, 1> assignments{
      &point.getType()};
  const auto* specialized =
      definition
          .getSpecialization(
              slang::ast::ASTContext(point, slang::ast::LookupLocation::max),
              point.location, assignments)
          .as_if<slang::ast::ClassType>();
  if (specialized == nullptr) {
    throw InternalError(
        std::format(
            "DefineCoverageClasses: Lyra's coverage library does not define "
            "'{}' for '{}'",
            definition.name, point.getType().toString()));
  }
  return *specialized;
}

}  // namespace

auto DefineCoverageClasses(
    slang::ast::Compilation& compilation,
    std::span<const slang::ast::CovergroupType* const> covergroups)
    -> std::optional<CoverageLibrary> {
  const slang::ast::CompilationUnitSymbol* unit = LibraryUnit(compilation);
  if (unit == nullptr) {
    return std::nullopt;
  }
  CoverageLibrary library;
  library.unit = unit;
  library.registry = &DefinedClass(*unit, "coverage_registry");
  library.item = &DefinedClass(*unit, "coverage_item");
  library.coverpoint = &DefinedClass(*unit, "coverage_coverpoint");
  library.group_type = &DefinedClass(*unit, "covergroup_type");
  library.group_instance = &DefinedClass(*unit, "covergroup_instance");
  library.cross = &DefinedClass(*unit, "coverage_cross");
  library.selection = &DefinedClass(*unit, "coverage_selection");
  library.real_coverpoint = &DefinedClass(*unit, "real_coverpoint");
  const auto& integral = unit->find("integral_coverpoint")
                             ->as<slang::ast::GenericClassDefSymbol>();
  for (const slang::ast::CovergroupType* covergroup : covergroups) {
    for (const auto& point :
         MembersOfType<slang::ast::CoverpointSymbol>(covergroup->getBody())) {
      if (point.getType().isFloating()) continue;
      library.integral_coverpoints.emplace(
          &point, &SpecializeCoverpoint(integral, point));
    }
  }
  return library;
}

auto CoverpointClassOf(
    const CoverageLibrary& library, const slang::ast::CoverpointSymbol& point)
    -> const slang::ast::ClassType& {
  if (point.getType().isFloating()) return *library.real_coverpoint;
  const auto it = library.integral_coverpoints.find(&point);
  if (it == library.integral_coverpoints.end()) {
    throw InternalError(
        std::format(
            "CoverpointClassOf: coverpoint '{}' was given no class before the "
            "design's units were collected",
            point.name));
  }
  return *it->second;
}

auto FindLibraryMember(const slang::ast::ClassType& cls, std::string_view name)
    -> std::optional<LibraryMember> {
  for (const slang::ast::ClassType* at = &cls; at != nullptr;) {
    // A class's scope finds what it inherits too, so the class owning the
    // member is the one whose scope declares it.
    if (const slang::ast::Symbol* found = at->find(name);
        found != nullptr &&
        (found->kind == slang::ast::SymbolKind::Subroutine ||
         found->kind == slang::ast::SymbolKind::ClassProperty)) {
      return LibraryMember{
          .owner =
              &found->getParentScope()->asSymbol().as<slang::ast::ClassType>(),
          .member = found};
    }
    const slang::ast::Type* base = at->getBaseClass();
    at = base == nullptr
             ? nullptr
             : base->getCanonicalType().as_if<slang::ast::ClassType>();
  }
  return std::nullopt;
}

namespace {

// The type the library declares under `name`, where it is a `T`.
template <typename T>
auto LibraryTypeNamed(const CoverageLibrary& library, std::string_view name)
    -> const T* {
  const slang::ast::Symbol* declared = library.unit->find(name);
  const auto* alias = declared == nullptr
                          ? nullptr
                          : declared->as_if<slang::ast::TypeAliasType>();
  return alias == nullptr ? nullptr : alias->getCanonicalType().as_if<T>();
}

}  // namespace

auto LibraryEnumeratorOf(
    const CoverageLibrary& library, std::string_view enumeration,
    std::string_view value) -> const slang::ast::EnumValueSymbol& {
  if (const auto* type =
          LibraryTypeNamed<slang::ast::EnumType>(library, enumeration)) {
    for (const auto& member : type->values()) {
      if (member.name == value) return member;
    }
  }
  throw InternalError(
      std::format(
          "Lyra's coverage library declares no enumerator '{}' of '{}'", value,
          enumeration));
}

auto OptionsDeclaredAs(const slang::ast::UnpackedStructType& structure)
    -> std::optional<CoverageOptions> {
  // The front end declares each holder's two structures in the holder's own
  // scope, as the types of the two properties it names `option` and
  // `type_option` there.
  const slang::ast::Scope* scope = structure.getParentScope();
  if (scope == nullptr) return std::nullopt;
  const slang::ast::Symbol& declaring = scope->asSymbol();
  std::optional<OptionsHolder> holder;
  if (declaring.as_if<slang::ast::CovergroupBodySymbol>() != nullptr) {
    holder = OptionsHolder::kCovergroup;
  } else if (declaring.as_if<slang::ast::CoverpointSymbol>() != nullptr) {
    holder = OptionsHolder::kCoverpoint;
  } else if (declaring.as_if<slang::ast::CoverCrossSymbol>() != nullptr) {
    holder = OptionsHolder::kCross;
  } else {
    return std::nullopt;
  }
  for (const bool type_option : {false, true}) {
    const slang::ast::Symbol* property =
        scope->find(type_option ? "type_option" : "option");
    if (property != nullptr && &property->as<slang::ast::ClassPropertySymbol>()
                                       .getType()
                                       .getCanonicalType() == &structure) {
      return CoverageOptions{.holder = *holder, .type_option = type_option};
    }
  }
  return std::nullopt;
}

auto LibraryOptionsStructure(
    const CoverageLibrary& library, CoverageOptions options)
    -> const slang::ast::UnpackedStructType& {
  const std::string_view name = [&] {
    switch (options.holder) {
      case OptionsHolder::kCovergroup:
        return options.type_option ? "covergroup_type_option"
                                   : "covergroup_option";
      case OptionsHolder::kCoverpoint:
        return options.type_option ? "coverpoint_type_option"
                                   : "coverpoint_option";
      case OptionsHolder::kCross:
        return options.type_option ? "cross_type_option" : "cross_option";
    }
    throw InternalError("LibraryOptionsStructure: options of no holder");
  }();
  const auto* structure =
      LibraryTypeNamed<slang::ast::UnpackedStructType>(library, name);
  if (structure == nullptr) {
    throw InternalError(
        std::format(
            "Lyra's coverage library declares no structure '{}'", name));
  }
  return *structure;
}

auto OptionMemberOf(
    const CoverageLibrary& library, CoverageOptions options,
    std::string_view name) -> std::optional<base::ComponentIndex> {
  const slang::ast::UnpackedStructType& structure =
      LibraryOptionsStructure(library, options);
  for (std::size_t i = 0; i < structure.fields.size(); ++i) {
    if (structure.fields[i]->name == name) {
      return base::ComponentIndex{static_cast<std::uint32_t>(i)};
    }
  }
  return std::nullopt;
}

}  // namespace lyra::lowering::ast_to_hir
