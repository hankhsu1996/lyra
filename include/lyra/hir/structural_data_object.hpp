#pragma once

#include <cstdint>
#include <optional>
#include <string>
#include <variant>

#include "lyra/base/id.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/typespec.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/strength_level.hpp"

namespace lyra::hir {

struct StructuralDataObjectIdTag {
  static constexpr bool kStableWithinBody = true;
};
using StructuralDataObjectId = base::Id<StructuralDataObjectIdTag>;

// Whether the variable a port's internal name stands for may be written through
// that name: a `ref` port's may, and a `const ref` port's may not (LRM
// 23.3.3.2).
enum class ReferenceBinding : std::uint8_t { kRef, kConstRef };

// A variable (LRM 6.5): it owns mutable storage written by procedural
// assignments or a single continuous driver, with an optional LRM 10.5
// initializer.
struct StructuralVariableDecl {
  std::optional<ExprId> initializer;

  auto operator==(const StructuralVariableDecl&) const -> bool = default;
};

// A variable one continuous assignment gives the whole of its value and nothing
// else may assign (LRM 10.3.2): an input port declared as a variable, whose
// connection is that assignment (LRM 23.3.3), or a variable the declaring
// unit's text assigns the whole of another object of its type, unchanged. It
// holds a value of its own, which may be kept in one place with that of the
// object it is given, since the two are the same value (LRM 4.8).
struct StructuralDrivenVariableDecl {
  auto operator==(const StructuralDrivenVariableDecl&) const -> bool = default;
};

// A net (LRM 6.5): its value is the resolution of its contributions, not a
// direct write. A net-declaration assignment (`wire w = expr`) is normalized to
// a continuous-driver fact at AST-to-HIR, so a net holds no initializer here.
// `charge_strength` is the strength a `trireg` stores its value at, medium
// where the declaration names none, and is present for that net type alone
// (LRM 6.6.4). `resolved` says whether its net type resolves its drivers,
// which LRM 6.7.1 admits where every value its data type holds is integral; a
// net of any other data type -- an input port with no port kind holding a
// `real`, say (LRM 23.2.2.3) -- has one driver, whose value it holds whole
// (LRM 6.6.7).
struct StructuralNetDecl {
  support::NetType net_type;
  std::optional<support::StrengthLevel> charge_strength;
  bool resolved = false;

  auto operator==(const StructuralNetDecl&) const -> bool = default;
};

// Whether nets declared as `one` and as `other` are of one net type as Table
// 23-1 tells net types apart, a `trireg` storing at the same charge, which is
// when a port merging them makes one net of that type (LRM 23.3.3.7).
[[nodiscard]] inline auto SameNetType(
    const StructuralNetDecl& one, const StructuralNetDecl& other) -> bool {
  return support::CanonicalNetType(one.net_type) ==
             support::CanonicalNetType(other.net_type) &&
         one.charge_strength == other.charge_strength;
}

// A `ref` port's internal name, which holds no value and stands for the
// variable the instantiating scope binds it to during elaboration
// (LRM 23.3.3.2). An assignment to it is an assignment to that variable, a
// continuous one included, so nothing the module does to the name changes what
// the name is.
struct StructuralReferenceDecl {
  ReferenceBinding binding;

  auto operator==(const StructuralReferenceDecl&) const -> bool = default;
};

// The index a loop generate counts with (LRM 27.4). It is an integer during
// elaboration and does not exist at simulation time, so it owns no storage the
// design can reach: what advances it is the loop, and what reads it are the
// loop's own expressions and the blocks it builds.
struct StructuralGenvarDecl {
  auto operator==(const StructuralGenvarDecl&) const -> bool = default;
};

// A value the scope is given when it is constructed, holding it for the rest
// of the run: the implicit localparam a loop generate's index name denotes
// inside a block (LRM 27.4), an integer parameter usable anywhere a normal one
// is, whose value in each block is the index that block elaborated at. No
// expression of the scope settles it, because whoever constructs the scope
// supplies it -- which is what lets one block serve every index. A scope
// receives its values in the order it declares them, which is the order a
// construction states its arguments in.
struct StructuralConstructionValueDecl {
  auto operator==(const StructuralConstructionValueDecl&) const
      -> bool = default;
};

// A parameter of the unit (LRM 6.20.2) whose value the unit only reads, held
// for the rest of the run. An instantiation may assign it a value (LRM
// 23.10.2), or leave it to the default value its declaration states, which may
// read the parameters declared before it (LRM 6.20.1); a parameter declared
// with none has to be assigned one. Which of the two an instance takes is the
// instantiation's to say, so whoever constructs the scope says it, and the
// default is evaluated here, in the scope that wrote it -- which is what lets
// one unit serve every instance whether or not its instantiation wrote the
// value. Received in declaration order among the scope's construction values.
struct StructuralParameterDecl {
  std::optional<ExprId> default_value;

  auto operator==(const StructuralParameterDecl&) const -> bool = default;
};

// A local parameter of the scope (LRM 6.20.4), one no instantiation assigns,
// holding the expression the source assigned it. The scope settles it once,
// when it is built, and nothing writes it afterwards; a name from outside
// reaches it, including a hierarchical one inside a loop generate's block (LRM
// 27.4).
struct StructuralLocalparamDecl {
  ExprId initializer;

  auto operator==(const StructuralLocalparamDecl&) const -> bool = default;
};

// A module-scope data object (LRM 6.5: "two main groups of data objects:
// variables and nets"), plus the name a port introduces for storage the
// object does not own, the index a loop counts with, the index value a loop's
// block is constructed with, a parameter, and a local parameter. Peer kinds
// sharing only identity and value type; each kind carries its own payload.
using StructuralDataObjectKind = std::variant<
    StructuralVariableDecl, StructuralDrivenVariableDecl, StructuralNetDecl,
    StructuralReferenceDecl, StructuralGenvarDecl,
    StructuralConstructionValueDecl, StructuralParameterDecl,
    StructuralLocalparamDecl>;

struct StructuralDataObjectDecl {
  // The identifier alone, as a message names the declaration.
  std::string name;
  TypeId type;
  StructuralDataObjectKind kind;
  // Where the source writes the declaration, apart from the scope it belongs
  // to: a block, a task or a function of one of the scope's bodies, whose
  // static variables are the scope's own as much as one written beside them
  // (LRM 6.21), and absent for one written in the scope itself.
  std::optional<ProceduralScopeId> lexical_scope;
  // What a reader reaching the design by name finds the declaration as; none
  // for one no such reader finds, and for one the lowering introduced.
  std::optional<TypedName> typed_name = std::nullopt;

  auto operator==(const StructuralDataObjectDecl&) const -> bool = default;
};

// Whether anything answers this declaration by the name it was written under,
// as the scope's own. Every kind does except the index a loop counts with: it
// does not exist at simulation time (LRM 27.4), so the loop's own expressions
// reach it by identity and nothing else reaches it at all. Nor does a static a
// body writes, which answers, if to anything, to the path of the blocks it is
// written in. The name stays on the
// declaration because a reader of the lowered form wants it; what this says is
// that no consumer may treat it as an identifier something answers to. Two
// loops of one scope counting with the same genvar name are two declarations,
// not one name written twice, and only this tells them apart.
[[nodiscard]] inline auto AnsweredByName(const StructuralDataObjectDecl& decl)
    -> bool {
  return !std::holds_alternative<StructuralGenvarDecl>(decl.kind) &&
         !decl.lexical_scope.has_value();
}

}  // namespace lyra::hir
