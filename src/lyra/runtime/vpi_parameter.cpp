#include "lyra/runtime/vpi_parameter.hpp"

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/runtime/hierarchical_name.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/runtime/vpi_object.hpp"
#include "lyra/runtime/vpi_variable.hpp"
#include "sv_vpi_user.h"
#include "vpi_user.h"

namespace lyra::runtime {

namespace {

auto RecordOf(const TypeParameterObject& object)
    -> const abi::TypeParameterRecord& {
  return *ScopeDeclarationsOf(object.holder)
              .type_parameters.Entries()[object.row];
}

auto RecordOf(const DefParamObject& object) -> const abi::DefParamRecord& {
  return *object.holder->Declarations().def_params.Entries()[object.row];
}

auto RecordOf(const ParamAssignObject& object)
    -> const abi::ParamAssignRecord& {
  return *object.holder->Declarations().param_assigns.Entries()[object.row];
}

auto TypespecObjectOf(const abi::Typespec* typespec)
    -> std::optional<VpiObject> {
  if (typespec == nullptr) return std::nullopt;
  return VpiObject{TypespecObject{.typespec = typespec}};
}

// The parameter `identifier` names among those `holder` declares in no block:
// a value parameter or a type parameter.
auto ParameterNamed(const ScopeHolder& holder, std::string_view identifier)
    -> VpiAnswer<std::optional<VpiObject>> {
  VpiAnswer<std::optional<VpiObject>> value = VariableNamed(
      holder, nullptr, NamePart{.identifier = identifier, .indices = {}});
  if (!value.has_value() || value->has_value()) return value;
  return TypeParameterNamed(holder, nullptr, identifier);
}

// The parameter a param assign overrides (LRM 37.28 detail 4): the one of its
// name in the instance its instantiation builds, the first element of an array
// of them, each of which the one instantiation gives the same value.
auto OverriddenBy(const ParamAssignObject& assign)
    -> VpiAnswer<std::optional<VpiObject>> {
  const abi::ParamAssignRecord& record = RecordOf(assign);
  Scope* built = nullptr;
  assign.holder->ForEachChild([&](Scope& child) {
    if (built == nullptr && &child.Segment().Declaration() == record.instance) {
      built = &child;
    }
  });
  if (built == nullptr) return std::optional<VpiObject>{};
  return ParameterNamed(built, record.parameter);
}

}  // namespace

auto IsParameterPart(const VpiObject& object) -> bool {
  return std::holds_alternative<TypeParameterObject>(object) ||
         std::holds_alternative<DefParamObject>(object) ||
         std::holds_alternative<ParamAssignObject>(object);
}

auto TypeParametersDeclaredIn(
    const ScopeHolder& holder, const abi::LexicalScopeRecord* enclosing)
    -> std::vector<VpiObject> {
  std::vector<VpiObject> found;
  const std::span<const abi::TypeParameterRecord* const> rows =
      ScopeDeclarationsOf(holder).type_parameters.Entries();
  for (std::size_t row = 0; row < rows.size(); ++row) {
    if (rows[row]->enclosing != enclosing) continue;
    found.emplace_back(
        TypeParameterObject{
            .holder = holder, .row = static_cast<std::uint32_t>(row)});
  }
  return found;
}

auto TypeParameterNamed(
    const ScopeHolder& holder, const abi::LexicalScopeRecord* enclosing,
    std::string_view identifier) -> std::optional<VpiObject> {
  const std::span<const abi::TypeParameterRecord* const> rows =
      ScopeDeclarationsOf(holder).type_parameters.Entries();
  for (std::size_t row = 0; row < rows.size(); ++row) {
    if (rows[row]->enclosing == enclosing &&
        std::string_view(rows[row]->identifier) == identifier) {
      return TypeParameterObject{
          .holder = holder, .row = static_cast<std::uint32_t>(row)};
    }
  }
  return std::nullopt;
}

auto DefParamsOf(Scope& scope) -> std::vector<VpiObject> {
  std::vector<VpiObject> found;
  const std::size_t count = scope.Declarations().def_params.Entries().size();
  for (std::size_t row = 0; row < count; ++row) {
    found.emplace_back(
        DefParamObject{
            .holder = &scope, .row = static_cast<std::uint32_t>(row)});
  }
  return found;
}

auto ParamAssignsOf(Scope& scope, const abi::ElaboratedScopeRecord& instance)
    -> std::vector<VpiObject> {
  std::vector<VpiObject> found;
  const std::span<const abi::ParamAssignRecord* const> rows =
      scope.Declarations().param_assigns.Entries();
  for (std::size_t row = 0; row < rows.size(); ++row) {
    if (rows[row]->instance != &instance) continue;
    found.emplace_back(
        ParamAssignObject{
            .holder = &scope, .row = static_cast<std::uint32_t>(row)});
  }
  return found;
}

auto TypeOfParameterPart(const VpiObject& object) -> PLI_INT32 {
  if (std::holds_alternative<TypeParameterObject>(object)) {
    return vpiTypeParameter;
  }
  if (std::holds_alternative<DefParamObject>(object)) return vpiDefParam;
  return vpiParamAssign;
}

auto OneRelatedToParameterPart(
    RuntimeEffects& run, PLI_INT32 relation, const VpiObject& from)
    -> VpiAnswer<std::optional<VpiObject>> {
  using Answer = VpiAnswer<std::optional<VpiObject>>;
  if (const auto* type = std::get_if<TypeParameterObject>(&from)) {
    const abi::TypeParameterRecord& record = RecordOf(*type);
    switch (relation) {
      case vpiScope:
        return Answer{ScopeAround(type->holder, record.enclosing)};
      // The type it settled to, and the one its declaration defaults to
      // (details 2, 3).
      case vpiTypespec:
        return TypespecObjectOf(record.typespec);
      case vpiExpr:
        return TypespecObjectOf(record.default_typespec);
      default:
        return std::unexpected<std::string>(
            "a type parameter is related only to its scope and its typespecs");
    }
  }
  if (const auto* defparam = std::get_if<DefParamObject>(&from)) {
    const abi::DefParamRecord& record = RecordOf(*defparam);
    switch (relation) {
      case vpiScope:
        return Answer{VpiObject{defparam->holder}};
      case vpiLhs:
        return ObjectNamed(
            run, record.target,
            record.FromDeclaring() ? Referent{VpiObject{defparam->holder}}
                                   : Referent{Simulation{}});
      case vpiRhs:
        return VpiNotYet("the expression a defparam assigns");
      default:
        return std::unexpected<std::string>(
            "a defparam is related only to its scope and its two sides");
    }
  }
  const auto& assign = std::get<ParamAssignObject>(from);
  switch (relation) {
    case vpiScope:
      return Answer{VpiObject{assign.holder}};
    case vpiLhs:
      return OverriddenBy(assign);
    case vpiRhs: {
      const abi::ParamAssignRecord& record = RecordOf(assign);
      if (!record.AssignsType()) {
        return VpiNotYet("the expression a param assign assigns");
      }
      return Answer{TypespecObjectOf(record.type)};
    }
    default:
      return std::unexpected<std::string>(
          "a param assign is related only to its scope and its two sides");
  }
}

auto ParameterPartIntegerProperty(PLI_INT32 property, const VpiObject& of)
    -> VpiAnswer<PLI_INT64> {
  if (const auto* type = std::get_if<TypeParameterObject>(&of)) {
    if (property != vpiLocalParam) return VpiNotAProperty();
    return RecordOf(*type).Local() ? 1 : 0;
  }
  if (const auto* assign = std::get_if<ParamAssignObject>(&of)) {
    if (property != vpiConnByName) return VpiNotAProperty();
    return RecordOf(*assign).ByName() ? 1 : 0;
  }
  return VpiNotAProperty();
}

auto ParameterPartStringProperty(PLI_INT32 property, const VpiObject& of)
    -> VpiAnswer<std::optional<std::string>> {
  const auto* type = std::get_if<TypeParameterObject>(&of);
  if (type == nullptr) return VpiNotAProperty();
  const abi::TypeParameterRecord& record = RecordOf(*type);
  switch (property) {
    case vpiName:
      return std::string(record.identifier);
    case vpiFullName:
      return DeclarationPrefix(type->holder, record.enclosing) +
             record.identifier;
    default:
      return VpiNotAProperty();
  }
}

}  // namespace lyra::runtime
