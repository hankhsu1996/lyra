#pragma once

// What one instance's body reaches outside itself. A body is a definition's
// text, and the same text means different things in different instances only
// through what its names resolve to outside it -- a name searched upward (LRM
// 23.8), a class an enclosing module declares and hands down as a type (LRM
// 6.20.3), a parameter another instance declares, the instances an interface
// port is bound to (LRM 25.3) -- and through which of its parameters its parent
// hands it. So an instance is its body's text and this record, as a closure is
// its code and its captures.
//
// The record is worked out from the instance when its lowering starts, and
// the lowering of the body takes every such fact from it and from nowhere
// else. Where a name lands is read off where the instance stands each time it
// is asked, so it is answered for every name alike. Every other fact is
// gathered by a walk of the body, and one the lowering asks for that the record
// does not hold is one that walk missed, which is this compiler's defect and is
// reported as one.

#include <optional>
#include <unordered_map>
#include <unordered_set>
#include <vector>

#include <slang/numeric/ConstantValue.h>

#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/connected_interface.hpp"
#include "lyra/lowering/ast_to_hir/parameter_value_source.hpp"

namespace slang::ast {
class HierarchicalReference;
class InstanceBodySymbol;
class InstanceSymbol;
class Scope;
class Symbol;
class ValueSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// Where the body starts reaching each scope declaring a class or covergroup it
// uses that stands in another instance, nothing where it cannot.
using ClassHomes =
    std::unordered_map<const slang::ast::Scope*, std::optional<ReachStart>>;

// What the instance's parent bound to each interface port of the body.
using PortBindings =
    std::unordered_map<const slang::ast::Symbol*, ConnectedInterface>;

class Environment {
 public:
  // The environment of a unit no instance is an application of: a namespace,
  // or a specialization of a generic class that is a unit of its own. Its body
  // reaches nothing outside itself through an instance.
  Environment() = default;

  // The environment of the instance whose body is `reader`.
  Environment(
      const slang::ast::InstanceBodySymbol& reader,
      ParametersOfInstance parameters, ClassHomes class_homes,
      const std::vector<const slang::ast::ValueSymbol*>& foreign_parameters,
      PortBindings ports);

  // The scope the name `found`, reached by the path `written`, lands in once
  // it leaves the instance, or nothing where it stays inside.
  [[nodiscard]] auto LandingOf(
      const slang::ast::Symbol& found,
      const slang::ast::HierarchicalReference& written) const
      -> const slang::ast::Scope*;

  // Where the body starts reaching `scope`, the scope of another instance
  // declaring a class or covergroup it uses, or nothing where it cannot.
  [[nodiscard]] auto ReachOf(const slang::ast::Scope& scope) const
      -> const std::optional<ReachStart>&;

  // The constant `parameter`, a value parameter or specparam of another
  // instance, settled to.
  [[nodiscard]] auto ForeignValueOf(const slang::ast::ValueSymbol& parameter)
      const -> const slang::ConstantValue&;

  // What the parent bound to the interface port `port`.
  [[nodiscard]] auto BindingOf(const slang::ast::Symbol& port) const
      -> const ConnectedInterface&;

  [[nodiscard]] auto Parameters() const -> const ParametersOfInstance& {
    return parameters_;
  }

 private:
  const slang::ast::InstanceBodySymbol* reader_ = nullptr;
  ParametersOfInstance parameters_;
  ClassHomes class_homes_;
  std::unordered_set<const slang::ast::ValueSymbol*> foreign_parameters_;
  PortBindings ports_;
};

// What the body `inst` is read through reaches outside itself, resolved for
// `inst`: where each name it writes lands, where it starts reaching each class
// another instance declares, what each parameter of another instance it reads
// settled to, and what each of its interface ports is bound to.
[[nodiscard]] auto EnvironmentOf(const slang::ast::InstanceSymbol& inst)
    -> Environment;

}  // namespace lyra::lowering::ast_to_hir
