#include "lyra/lowering/ast_to_hir/class_methods.hpp"

#include <cstddef>
#include <cstdint>
#include <format>
#include <optional>
#include <string_view>
#include <vector>

#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/CoverSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/types/AllTypes.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

[[noreturn]] void NotAMethodOf(std::string_view what) {
  throw InternalError(
      std::format(
          "ClassMethods::PositionOf: the {} is no method of the class -- "
          "please report this as a bug",
          what));
}

auto PositionIn(
    const ClassMethods& methods, const slang::ast::Symbol& member,
    std::string_view what) -> hir::MethodId {
  const auto at = methods.positions.find(&member);
  if (at == methods.positions.end()) NotAMethodOf(what);
  return at->second;
}

}  // namespace

auto ClassMethods::PositionOf(const slang::ast::SubroutineSymbol& method) const
    -> hir::MethodId {
  return PositionIn(*this, method, "subroutine");
}

auto ClassMethods::PositionOf(
    const slang::ast::FormalArgumentSymbol& formal) const -> hir::MethodId {
  return PositionIn(*this, formal, "formal's default");
}

auto ClassMethods::DefaultsOf(const slang::ast::SubroutineSymbol& method) const
    -> std::vector<std::optional<hir::MethodId>> {
  std::vector<std::optional<hir::MethodId>> defaults;
  for (const slang::ast::FormalArgumentSymbol* formal : method.getArguments()) {
    const auto at = positions.find(formal);
    defaults.push_back(
        at != positions.end() ? std::optional{at->second} : std::nullopt);
  }
  return defaults;
}

auto ClassMethods::PositionOf(
    const slang::ast::ConstraintBlockSymbol& block) const -> hir::MethodId {
  return PositionIn(*this, block, "constraint block");
}

auto ClassMethods::PositionOf(
    const slang::ast::CovergroupType& covergroup) const -> hir::MethodId {
  return PositionIn(*this, covergroup, "covergroup");
}

auto ClassMethodsOf(const slang::ast::ClassType& cls) -> ClassMethods {
  ClassMethods methods;
  // SystemVerilog spells a definition two ways and they differ only in where
  // the body sits: written inline, the class scope holds the subroutine;
  // declared `extern`, the class scope holds a prototype and the definition
  // sits outside the class body (LRM 8.24). A pure virtual prototype (LRM
  // 8.21) is the one form with no definition behind it.
  for (const auto& method : MembersOfType<slang::ast::SubroutineSymbol>(cls)) {
    if (method.getParentScope() != &cls) continue;
    // Every class carries methods the front end supplies itself, for its
    // generator and its constraints (LRM 18.6, 18.8, 18.9, 18.13.3 --
    // 18.13.5); none has a body to lower. The implicit `new` it makes for a
    // class extending `B(default)` (LRM 8.17) is the class's constructor, and
    // its elaboration, which runs before any lowering, has already placed it
    // among the class's members.
    if (IsBuiltInMethod(method)) continue;
    if (method.flags.has(slang::ast::MethodFlags::Constructor)) {
      methods.constructor = &method;
      continue;
    }
    methods.defined.push_back(&method);
  }
  for (const auto& proto :
       MembersOfType<slang::ast::MethodPrototypeSymbol>(cls)) {
    if (proto.getParentScope() != &cls) continue;
    const auto* subroutine = proto.getSubroutine();
    if (subroutine == nullptr) {
      throw InternalError(
          "ClassMethodsOf: a class method prototype has no subroutine slang "
          "normally materializes");
    }
    if (proto.flags.has(slang::ast::MethodFlags::Constructor)) {
      methods.constructor = subroutine;
      continue;
    }
    if (proto.flags.has(slang::ast::MethodFlags::Pure)) {
      methods.pure_prototypes.push_back(&proto);
      continue;
    }
    methods.defined.push_back(subroutine);
  }

  // A formal's default is evaluated in the class each time a call omits it
  // (LRM 13.5.3), whatever object or scope the call is made from, so each is a
  // method of the class a caller asks for. A formal a constructor's `default`
  // took comes with the default of the constructor it was taken from, which
  // that class evaluates (LRM 8.17).
  const auto take_defaults = [&](const slang::ast::SubroutineSymbol& method) {
    if (!EvaluatesItsOwnDefaults(method)) return;
    const std::optional<DefaultExpansion> expansion =
        DefaultExpansionOf(method);
    const auto formals = method.getArguments();
    for (std::size_t i = 0; i < formals.size(); ++i) {
      if (expansion.has_value() && expansion->Takes(i)) continue;
      if (formals[i]->getDefaultValue() != nullptr) {
        methods.defaulted_formals.emplace_back(&method, formals[i]);
      }
    }
  };
  for (const auto* method : methods.defined) take_defaults(*method);
  for (const auto* proto : methods.pure_prototypes) {
    take_defaults(*proto->getSubroutine());
  }
  if (methods.constructor != nullptr) take_defaults(*methods.constructor);

  for (const auto& block :
       MembersOfType<slang::ast::ConstraintBlockSymbol>(cls)) {
    if (block.getParentScope() != &cls) continue;
    methods.constraint_blocks.push_back(&block);
  }
  for (const auto& covergroup :
       MembersOfType<slang::ast::CovergroupType>(cls)) {
    methods.covergroups.push_back(&covergroup);
  }

  const auto place = [&](const slang::ast::Symbol& member) {
    const hir::MethodId position{
        static_cast<std::uint32_t>(methods.positions.size())};
    methods.positions.emplace(&member, position);
  };
  for (const auto* method : methods.defined) place(*method);
  for (const auto* proto : methods.pure_prototypes) {
    place(*proto->getSubroutine());
  }
  for (const auto& defaulted : methods.defaulted_formals) {
    place(*defaulted.second);
  }
  for (const auto* block : methods.constraint_blocks) place(*block);
  for (const auto* covergroup : methods.covergroups) place(*covergroup);
  return methods;
}

}  // namespace lyra::lowering::ast_to_hir
