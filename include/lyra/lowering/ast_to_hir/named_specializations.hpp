#pragma once

#include <span>
#include <unordered_map>
#include <vector>

namespace slang::ast {
class ClassType;
class Compilation;
class InstanceBodySymbol;
class Scope;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// The specializations of generic classes the design's text names that are types
// of instances, each once in the class or scope naming it, in the order the
// front end resolved the names. A specialization named anywhere is a type of
// the program, its static properties initialized before any procedure starts
// (LRM 8.25, 10.5), and which instances one is a type of is known only where it
// is named. The front end answers for every name it resolved, so one that
// leaves no expression behind -- in a dimension, or as another specialization's
// argument -- is here as any other is.
class NamedSpecializations {
 public:
  NamedSpecializations() = default;

  // Those `front_end` has resolved a name to, once every body of the design is
  // bound.
  explicit NamedSpecializations(const slang::ast::Compilation& front_end);

  // Those the text of `holder` names, a class, an instance's body or a
  // generate block, outside every class and generate block inside it.
  [[nodiscard]] auto In(const slang::ast::Scope& holder) const
      -> std::span<const slang::ast::ClassType* const>;

  // Those the text of the instance's body `body` names, its classes and
  // generate blocks included.
  [[nodiscard]] auto InBodyOf(const slang::ast::InstanceBodySymbol& body) const
      -> std::span<const slang::ast::ClassType* const>;

 private:
  using ByScope = std::unordered_map<
      const slang::ast::Scope*, std::vector<const slang::ast::ClassType*>>;

  ByScope by_holder_;
  ByScope by_body_;
};

}  // namespace lyra::lowering::ast_to_hir
