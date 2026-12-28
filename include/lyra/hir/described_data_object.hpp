#pragma once

#include <optional>
#include <string>
#include <variant>
#include <vector>

#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/typespec.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/support/data_object.hpp"

namespace lyra::hir {

// What a parameter given `$` holds, which represents no value (LRM 6.20.2.1).
struct UnboundedValue {
  auto operator==(const UnboundedValue&) const -> bool = default;
};

// What elaboration settled a parameter to.
using SettledValue = std::variant<ConstantValue, UnboundedValue>;

// A parameter whose value elaboration fixed for every object built from the
// scope's body (LRM 37.28 detail 1), so nothing of an object holds it: the
// identifier it is declared under, its type as the source declared it, the
// block, task or function it is written in, none for one written in the scope
// itself, and what it holds, none for one of a type no constant is yet formed
// of.
struct DescribedConstant {
  std::string identifier;
  TypespecId typespec;
  std::optional<ProceduralScopeId> lexical_scope;
  std::optional<SettledValue> value;

  auto operator==(const DescribedConstant&) const -> bool = default;
};

// A data object each object built from the scope's body holds storage for:
// its cell, as the scope's own code reaches it, which names the declaration --
// and so the block it is written in -- and is what is read for its value and
// watched for a change of it; the type a value of it has; each port of the
// scope connecting it (LRM 21.7.4.2); and whether it is a variable declared
// `const` (LRM 6.20.6, 37.17).
struct DescribedStorage {
  ValueTarget cell;
  TypeId type;
  std::vector<support::DescribedPort> ports;
  bool constant = false;

  auto operator==(const DescribedStorage&) const -> bool = default;
};

// One data object a scope declares that a reader reaching the design by name
// finds (LRM 21.7.1.2, 37.28): a variable, a net, a named event or a
// parameter, a static variable a block, a task or a function of the scope
// writes among them (LRM 6.21). It is the storage each object holds for it,
// or, for a parameter every object of the body holds alike, the constant it
// is; and how a parameter is declared, none for what is not one.
struct DescribedDataObject {
  std::variant<DescribedStorage, DescribedConstant> object;
  std::optional<support::DeclaredParameter> parameter;

  auto operator==(const DescribedDataObject&) const -> bool = default;
};

// A type parameter a scope declares (LRM 6.20.3, 37.28): the identifier it is
// declared under, the block, task or function it is written in, none for one
// written in the scope itself, the type it settled to as the source wrote that
// type, typedef aliases kept (detail 2), none for a covergroup's, which no
// typespec describes, the type its declaration defaults to, none where it
// states none (detail 3), and whether it is local.
struct DescribedTypeParameter {
  std::string identifier;
  std::optional<ProceduralScopeId> lexical_scope;
  std::optional<TypespecId> typespec;
  std::optional<TypespecId> default_typespec;
  bool local = false;

  auto operator==(const DescribedTypeParameter&) const -> bool = default;
};

// A defparam a scope declares (LRM 23.10.1, 37.28): the hierarchical name of
// the parameter it sets, from the declaring scope where the parameter lies
// inside it and from a top-level scope otherwise.
struct DescribedDefParam {
  std::string target;
  bool from_declaring = false;

  auto operator==(const DescribedDefParam&) const -> bool = default;
};

// What a parameter value assignment gives the parameter it overrides (LRM
// 37.28 `vpiRhs`): an expression for a value parameter, which no field carries
// yet, or for a type parameter the type as the source wrote it, none for a
// covergroup's, which no typespec describes.
struct AssignedExpression {
  auto operator==(const AssignedExpression&) const -> bool = default;
};
struct AssignedType {
  std::optional<TypespecId> typespec;

  auto operator==(const AssignedType&) const -> bool = default;
};

// One parameter value assignment that gave a parameter of an instance a scope
// declares its value (LRM 23.10.2, 37.28), the instantiation's own or the
// configuration's that takes its place (LRM 33.4.3): the instance or the array
// of them it declares, the name of the parameter it overrides, whether it
// named it rather than taking its position (LRM 23.10.2.2), and what it
// assigns.
struct DescribedParamAssign {
  InstanceMemberId instance;
  std::string parameter;
  bool by_name = false;
  std::variant<AssignedExpression, AssignedType> assigned;

  auto operator==(const DescribedParamAssign&) const -> bool = default;
};

}  // namespace lyra::hir
