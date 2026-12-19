#pragma once

// What follows for an instance from where it stands in the hierarchy, as
// opposed to what its instantiation hands it.
//
// A body's meaning is not settled by its definition and parameters alone,
// since a name resolves per instance (LRM 23.8), and what a scope publishes
// names the instances its names and its children's names reach. So a name
// concerns each instance it leaves on its way to where it lands, and an
// instance states, for the one holding it, every name below it that leaves
// that one too.

#include <cstddef>
#include <unordered_map>
#include <vector>

#include "lyra/lowering/ast_to_hir/climb.hpp"

namespace slang::ast {
class InstanceSymbol;
class ParameterSymbol;
class Scope;
class Symbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// A name as a body writes it: the declaration the front end found, and the
// symbol each step of the path written to it names.
struct WrittenName {
  const slang::ast::Symbol* found = nullptr;
  std::vector<const slang::ast::Symbol*> path;

  auto operator==(const WrittenName&) const -> bool = default;

  struct Hash {
    auto operator()(const WrittenName& name) const -> std::size_t;
  };
};

// One name the instance's own body writes that leaves the instance, and where
// it lands.
struct LeavingName {
  WrittenName name;
  ClimbAnchor landing;
};

// What one walk of the instance's own body finds it reaching outside itself:
// `leaving`, every name it writes that leaves it, in the order it writes them,
// as a closure's captures are the names it reaches outside itself and not its
// locals; `class_scopes`, the scope of each class and covergroup another
// instance declares that a type it states holds; and `foreign_parameters`,
// each parameter of another instance it reads.
struct OutsideReach {
  std::vector<LeavingName> leaving;
  std::vector<const slang::ast::Scope*> class_scopes;
  std::vector<const slang::ast::ParameterSymbol*> foreign_parameters;

  // Where each name of `leaving` lands, in the order the body writes them.
  [[nodiscard]] auto OwnLandings() const -> std::vector<ClimbAnchor>;
};

// Where each name leaving an instance lands, by instance: those its own body
// writes, then those an instance below it writes that leave it too.
using LandingsByInstance = std::unordered_map<
    const slang::ast::InstanceSymbol*, std::vector<ClimbAnchor>>;

// The instances standing in `scope`, an instance's body or a generate block,
// wherever its generate blocks and instance arrays place them, in the order
// the source writes them. A held instance's body is not entered.
[[nodiscard]] auto InstancesHeldIn(const slang::ast::Scope& scope)
    -> std::vector<const slang::ast::InstanceSymbol*>;

// What one walk of the body `inst` is read through finds it reaching outside
// itself; it never reads the body of an instance it holds. Only the lowering
// of `inst` reads it, for as long as it reads it. An instance the front end
// left pointing at another's body has that instance's reach, and no body is
// read for it.
[[nodiscard]] auto OutsideReachOf(const slang::ast::InstanceSymbol& inst)
    -> OutsideReach;

// Where each name leaving `inst` lands, its own body's first and then each
// held instance's that leave it too, as a closure captures what a closure
// inside it captures from outside both; worked out once and kept in `known`.
// So what an instance passes upward is something it states about itself, and
// one compiled alone asks for exactly the answers it needs.
[[nodiscard]] auto LandingsOf(
    const slang::ast::InstanceSymbol& inst, LandingsByInstance& known)
    -> const std::vector<ClimbAnchor>&;

}  // namespace lyra::lowering::ast_to_hir
