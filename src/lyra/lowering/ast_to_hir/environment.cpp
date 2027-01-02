#include "lyra/lowering/ast_to_hir/environment.hpp"

#include <format>
#include <optional>
#include <utility>
#include <vector>

#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/numeric/ConstantValue.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/connected_interface.hpp"
#include "lyra/lowering/ast_to_hir/constant_value.hpp"
#include "lyra/lowering/ast_to_hir/named_specializations.hpp"
#include "lyra/lowering/ast_to_hir/outside_reach.hpp"
#include "lyra/lowering/ast_to_hir/parameter_value_source.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"

namespace lyra::lowering::ast_to_hir {

auto EnvironmentOf(
    const slang::ast::InstanceSymbol& inst, const NamedSpecializations& named)
    -> Environment {
  const slang::ast::InstanceBodySymbol& body = CanonicalBodyOf(inst);
  const OutsideReach context = OutsideReachOf(inst);
  ReaderPaths paths(body, CarriedLandingsOf(context.landings));

  TypeReaches reaches;
  const auto reach = [&](const slang::ast::Scope& scope) {
    if (&InstanceHolding(scope).body == &body || reaches.contains(&scope)) {
      return;
    }
    reaches.emplace(&scope, paths.To(scope));
  };
  for (const slang::ast::Scope* scope : context.type_scopes) {
    reach(*scope);
  }
  for (const slang::ast::ClassType* cls : named.InBodyOf(body)) {
    for (const slang::ast::Scope* scope : InstancesOf(*cls)) reach(*scope);
  }
  for (const slang::ast::InstanceSymbol* child : InstancesHeldIn(body)) {
    for (const HandedScope& handed : ScopesHandedTo(*child)) {
      reach(*handed.scope);
    }
  }

  PortBindings ports;
  for (const slang::ast::PortConnection* connection :
       inst.getPortConnections()) {
    if (connection->port.kind != slang::ast::SymbolKind::InterfacePort) {
      continue;
    }
    ports.try_emplace(
        &connection->port, ConnectedInterfaceOf(connection->getIfaceConn()));
  }

  return {
      body, ParametersOf(inst), std::move(reaches), context.foreign_parameters,
      std::move(ports)};
}

Environment::Environment(
    const slang::ast::InstanceBodySymbol& reader,
    ParametersOfInstance parameters, TypeReaches type_reaches,
    const std::vector<const slang::ast::ValueSymbol*>& foreign_parameters,
    PortBindings ports)
    : reader_(&reader),
      parameters_(std::move(parameters)),
      type_reaches_(std::move(type_reaches)),
      foreign_parameters_(foreign_parameters.begin(), foreign_parameters.end()),
      ports_(std::move(ports)) {
}

auto Environment::LandingOf(
    const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written) const
    -> const slang::ast::Scope* {
  // A unit no instance is an application of reaches nothing through one.
  if (reader_ == nullptr) return nullptr;
  return LandingScope(found, written, *reader_);
}

auto Environment::ReachOf(const slang::ast::Scope& scope) const
    -> const std::optional<ReachPath>& {
  if (const auto it = type_reaches_.find(&scope); it != type_reaches_.end()) {
    return it->second;
  }
  throw InternalError(
      std::format(
          "Environment: a class of '{}' was lowered but never recorded as one "
          "the body reaches, so filling its environment missed it -- "
          "please report this as a bug",
          scope.asSymbol().name));
}

auto Environment::ForeignValueOf(const slang::ast::ValueSymbol& parameter) const
    -> const slang::ConstantValue& {
  // Another instance's parameter is to this body what a template argument of
  // another class is to a C++ template reading it, so the body is compiled with
  // the constant elaboration settled it to wherever it reads it -- its object's
  // construction included, which runs before any route to another object
  // exists -- whatever that instance's objects store.
  if (foreign_parameters_.contains(&parameter)) {
    return SettledValueOf(parameter);
  }
  throw InternalError(
      std::format(
          "Environment: the parameter '{}' of another instance was lowered but "
          "never recorded as read, so the walk filling its environment missed "
          "it -- please report this as a bug",
          parameter.name));
}

auto Environment::BindingOf(const slang::ast::Symbol& port) const
    -> const ConnectedInterface& {
  if (const auto it = ports_.find(&port); it != ports_.end()) {
    return it->second;
  }
  throw InternalError(
      std::format(
          "Environment: the interface port '{}' was lowered with no binding "
          "recorded -- please report this as a bug",
          port.name));
}

}  // namespace lyra::lowering::ast_to_hir
