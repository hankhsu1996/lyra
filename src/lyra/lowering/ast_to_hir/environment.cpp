#include "lyra/lowering/ast_to_hir/environment.hpp"

#include <algorithm>
#include <cstddef>
#include <format>
#include <optional>
#include <utility>
#include <vector>

#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/numeric/ConstantValue.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/elaborated_instances.hpp"

namespace lyra::lowering::ast_to_hir {

auto EnvironmentOf(
    const slang::ast::InstanceSymbol& inst,
    const ElaboratedInstances& instances) -> Environment {
  const slang::ast::InstanceBodySymbol& body = CanonicalBodyOf(inst);
  const OutsideReach& context = instances.OutsideReachOf(inst);
  const std::vector<ClimbAnchor> climbs = context.Climbs();

  std::vector<ClassHome> homes;
  homes.reserve(context.class_scopes.size());
  for (const slang::ast::Scope* scope : context.class_scopes) {
    homes.push_back(
        ClassHome{.scope = scope, .start = StartOfReach(*scope, body, climbs)});
  }

  std::vector<PortBinding> ports;
  for (const slang::ast::PortConnection* connection :
       inst.getPortConnections()) {
    if (connection->port.kind != slang::ast::SymbolKind::InterfacePort) {
      continue;
    }
    ports.push_back(
        PortBinding{
            .port = &connection->port,
            .connected = ConnectedInterfaceOf(connection->getIfaceConn())});
  }

  return {
      context.uses, instances.ParametersOf(inst), std::move(homes),
      context.foreign_parameters, std::move(ports)};
}

auto Environment::LandingOf(
    const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written) const
    -> const std::optional<ClimbAnchor>& {
  const auto same_path = [&](const NameUse& use) {
    if (use.path.size() != written.path.size()) return false;
    for (std::size_t at = 0; at < use.path.size(); ++at) {
      if (use.path[at] != written.path[at].symbol) return false;
    }
    return true;
  };
  for (const NameUse& use : names_) {
    if (use.found == &found && same_path(use)) return use.landing;
  }
  throw InternalError(
      std::format(
          "Environment: the name '{}' was lowered but never recorded where it "
          "lands, so the walk filling its environment missed it -- please "
          "report this as a bug",
          found.name));
}

auto Environment::ReachOf(const slang::ast::Scope& scope) const
    -> const std::optional<ReachStart>& {
  for (const ClassHome& home : class_homes_) {
    if (home.scope == &scope) return home.start;
  }
  throw InternalError(
      std::format(
          "Environment: a class of '{}' was lowered but never recorded as one "
          "the body reaches, so the walk filling its environment missed it -- "
          "please report this as a bug",
          scope.asSymbol().name));
}

auto Environment::SettledValueOf(const slang::ast::ParameterSymbol& parameter)
    const -> const slang::ConstantValue& {
  // Another instance's parameter is to this body what a template argument of
  // another class is to a C++ template reading it, so the body is compiled with
  // the constant elaboration settled it to wherever it reads it -- its object's
  // construction included, which runs before any route to another object
  // exists -- whatever that instance's objects store.
  if (std::ranges::contains(foreign_parameters_, &parameter)) {
    return parameter.getValue();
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
  for (const PortBinding& binding : ports_) {
    if (binding.port == &port) return binding.connected;
  }
  throw InternalError(
      std::format(
          "Environment: the interface port '{}' was lowered with no binding "
          "recorded -- please report this as a bug",
          port.name));
}

}  // namespace lyra::lowering::ast_to_hir
