#pragma once

#include <cstdint>
#include <optional>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>

namespace lyra::lowering::ast_to_hir {

// Whether a declaration holds a cell (LRM 6.5) -- what an expression over a
// unit's declarations can be waited on through.
[[nodiscard]] auto HoldsCell(const slang::ast::Symbol& symbol) -> bool;

// The coordinate a select of a port or modport expression is written at. LRM
// 23.2.2.1 holds a port reference to a `constant_select`, whose index the front
// end evaluated, and a modport's `input` may select by a variable. It is a
// number because an expression names declarations of the unit that wrote it and
// would mean nothing where the signature is read. Nothing where the index is no
// constant, holds an unknown bit or lies past every coordinate.
[[nodiscard]] auto SelectCoordinate(const slang::ast::Expression& bound)
    -> std::optional<std::int32_t>;

// The declaration a port expression bottoms out at, and the selects standing
// between the two (LRM 23.2.2.1, 23.2.2.2). Selects peel from the outside in,
// so `steps` is leaf-first and a reader walks it in reverse to descend.
struct PeeledPortExpression {
  const slang::ast::ValueSymbol* base;
  std::vector<const slang::ast::Expression*> steps;
};

// Nothing where the expression is neither a name nor a chain of selects of one:
// of an element, of a range, or of a member of a structure or a union.
[[nodiscard]] auto PeelPortExpression(const slang::ast::Expression& expr)
    -> std::optional<PeeledPortExpression>;

// The operands of `expr` that are no concatenation, in the order written,
// which is most significant first. A concatenation nested in another
// contributes its own operands, so nesting needs nothing of its own.
[[nodiscard]] auto LeafOperands(const slang::ast::Expression& expr)
    -> std::vector<const slang::ast::Expression*>;

// The parts of declarations `expr` joins, most significant first: each of its
// leaf operands peeled, a part of one declaration being the only one. Nothing
// where an operand is no name and no chain of selects of one.
[[nodiscard]] auto PeelJoinedParts(const slang::ast::Expression& expr)
    -> std::optional<std::vector<PeeledPortExpression>>;

// The parts of declarations `port` stands for (LRM 23.2.2.1, 23.2.2.2): those
// its port expression joins, or the whole of the declaration where it is
// written as a plain name, which is the same descent with no steps. None where
// it connects to nothing inside its unit, and nothing where its expression is
// no join of names and selects of them.
[[nodiscard]] auto PeelPort(const slang::ast::PortSymbol& port)
    -> std::optional<std::vector<PeeledPortExpression>>;

// Whether `expr` names storage: a variable or a net, a part of one its constant
// selects fix, or a vector of such parts. Any other expression is a value
// computed from what it reads.
[[nodiscard]] auto NamesStorage(const slang::ast::Expression& expr) -> bool;

}  // namespace lyra::lowering::ast_to_hir
