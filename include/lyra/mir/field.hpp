#pragma once

#include <optional>
#include <span>
#include <string>
#include <string_view>

#include "lyra/base/id.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::mir {

struct FieldIdTag {};
using FieldId = base::Id<FieldIdTag>;

// A field carries no name. Its identity is the position its declaration sits
// at, which is already what every access to it names; being reachable by an
// identifier is a separate relation, held by whatever answers that identifier
// (`NamedField` below). A field the source never wrote simply does not take
// part in it, rather than taking part with a spelling of the compiler's own --
// which it could not have, since a SystemVerilog identifier admits every
// printable character but white space (LRM 5.6.1) and so leaves no word
// reserved to mint one from.
//
// A field begins, as the object holding it is created and before any code
// reaches the object, holding what `initializer` answers: a callable of the
// class that takes nothing and answers a value of `type`, as a C++ default
// member initializer states one and rustc's `FieldDef` names the body of one. A
// field with none begins as its type does. What the source assigns a property
// or a variable (LRM 8.7, 10.5) is assigned later, by a statement of the
// constructor.
struct FieldDecl {
  TypeId type;
  std::optional<CallableId> initializer = std::nullopt;
};

// One entry of the relation between a name space and the storage it answers:
// the identifier written in the source, and the field it reaches. A class's
// declared variables, its instances and the signals a scope offers are each
// such a relation, held by the class rather than by the fields, so the fields
// nothing names carry nothing.
struct NamedField {
  std::string name;
  FieldId slot;
};

// The identifier `slot` answers to among `named`, or nothing where nothing
// names it. Answering nothing is the answer, not a case to work around.
[[nodiscard]] inline auto NameOf(
    std::span<const NamedField> named, FieldId slot)
    -> std::optional<std::string_view> {
  for (const NamedField& entry : named) {
    if (entry.slot == slot) {
      return std::string_view{entry.name};
    }
  }
  return std::nullopt;
}

// One field of a construction: which field (`target`, a stable `FieldId`)
// receives which value (`value`). The vocabulary every field-bearing
// construction states its initializers in. The value is a pure read of an
// already-materialized source, so the order of these entries is the
// source-semantic evaluation order, independent of a declaration's field order.
struct FieldInit {
  FieldId target;
  ExprId value;
};

}  // namespace lyra::mir
