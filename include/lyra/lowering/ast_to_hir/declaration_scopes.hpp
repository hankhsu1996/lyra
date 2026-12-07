#pragma once

#include <algorithm>
#include <string>
#include <tuple>
#include <type_traits>
#include <utility>
#include <vector>

#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/types/AllTypes.h>

#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/statistics/statistics.hpp"

namespace lyra::lowering::ast_to_hir {

// Counts one member of a scope that lowering looked at, whichever unit holds
// it, since what lowering looks at has to follow what the units hold.
inline void CountMemberRead() {
  statistics::RecordWork("members read");
}

// Hands `visit` every member of `scope`, and of each scope within it that a
// declaration outside a body may stand in: a class (LRM 8.3 admits a class
// declaration as a class item), each live specialization of a parameterized
// one (LRM 8.25) that `enters` answers for, each generate block this
// elaboration built (LRM 27), and each anonymous program, whose items are the
// enclosing scope's (LRM 24.6). A specialization is visited as the class it
// is, in place of the generic declaration, since only a specialization is a
// type. A member is visited before anything inside it. A visitor that can fail
// answers with a `diag::Result<void>` and the walk stops at its first failure;
// one that cannot answers with nothing, and so does the walk. Each member is
// counted as read.
//
// A specialization is often a unit of its own, so a walk over what one unit
// holds leaves out every specialization another holds, whole: reading one only
// to pass it over would cost each unit every specialization its scope's
// generics have.
//
// The front end lists a generic's specializations in no order a second
// compilation repeats, so they are visited in the order of what `name_of`
// answers for each, which tells the specializations of one generic apart. Two
// it names alike are one code for two types, which differ only in the
// instances their parts belong to (LRM 6.22), so one stands for both: the one
// whose instances' hierarchical names come first, which every compilation of
// the design answers alike.
template <typename Visit, typename NameOf, typename Enters>
auto WalkDeclarationScopes(
    const slang::ast::Scope& scope, Visit& visit, const NameOf& name_of,
    const Enters& enters)
    -> std::invoke_result_t<Visit&, const slang::ast::Symbol&> {
  constexpr bool kCanFail =
      !std::is_void_v<std::invoke_result_t<Visit&, const slang::ast::Symbol&>>;
  struct Specialization {
    std::string name;
    std::vector<std::string> instances;
    const slang::ast::ClassType* cls = nullptr;
  };
  for (const auto& member : scope.members()) {
    CountMemberRead();
    std::vector<const slang::ast::Scope*> inner;
    if (member.kind == slang::ast::SymbolKind::GenericClassDef) {
      std::vector<Specialization> specializations;
      for (const auto& spec :
           member.as<slang::ast::GenericClassDefSymbol>().specializations()) {
        const auto& cls = spec.getCanonicalType().as<slang::ast::ClassType>();
        if (!enters(cls)) continue;
        std::vector<std::string> instances;
        for (const slang::ast::Scope* instance : InstancesOf(cls)) {
          instances.push_back(instance->asSymbol().getHierarchicalPath());
        }
        specializations.push_back(
            Specialization{
                .name = name_of(cls),
                .instances = std::move(instances),
                .cls = &cls});
      }
      std::ranges::sort(specializations, {}, [](const Specialization& spec) {
        return std::tie(spec.name, spec.instances);
      });
      const auto duplicates =
          std::ranges::unique(specializations, {}, &Specialization::name);
      specializations.erase(duplicates.begin(), duplicates.end());
      for (const Specialization& specialization : specializations) {
        const slang::ast::ClassType* cls = specialization.cls;
        if constexpr (kCanFail) {
          if (auto r = visit(*cls); !r) return r;
        } else {
          visit(*cls);
        }
        inner.push_back(cls);
      }
    } else if constexpr (kCanFail) {
      if (auto r = visit(member); !r) return r;
    } else {
      visit(member);
    }
    if (member.kind == slang::ast::SymbolKind::ClassType) {
      inner.push_back(&member.as<slang::ast::ClassType>());
    } else if (member.kind == slang::ast::SymbolKind::GenerateBlock) {
      const auto& block = member.as<slang::ast::GenerateBlockSymbol>();
      if (!block.isUninstantiated) {
        inner.push_back(&block);
      }
    } else if (member.kind == slang::ast::SymbolKind::GenerateBlockArray) {
      for (const auto* entry :
           member.as<slang::ast::GenerateBlockArraySymbol>().entries) {
        inner.push_back(entry);
      }
    } else if (member.kind == slang::ast::SymbolKind::AnonymousProgram) {
      inner.push_back(&member.as<slang::ast::AnonymousProgramSymbol>());
    }
    for (const slang::ast::Scope* scope_within : inner) {
      if constexpr (kCanFail) {
        if (auto r =
                WalkDeclarationScopes(*scope_within, visit, name_of, enters);
            !r) {
          return r;
        }
      } else {
        WalkDeclarationScopes(*scope_within, visit, name_of, enters);
      }
    }
  }
  if constexpr (kCanFail) return {};
}

}  // namespace lyra::lowering::ast_to_hir
