#pragma once

#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// A sequence of steps under construction: a child scope of the enclosing block,
// lowered through the enclosing callable's own binding context. A construct
// reaches for one when its evaluation takes several steps -- an SV subroutine
// call that writes back to its actuals, a system function that both yields a
// value and has an effect -- and finishes it as the expression those steps
// yield, or as the statement they amount to when they yield nothing. What a
// step declares ends when the steps complete, so an evaluation whose staged
// values must not outlive it is lowered through one even where it may stage
// nothing.
//
// Nothing crosses a callable boundary, so a local declared inside is an
// ordinary local of the enclosing body and a reference out of it resolves with
// no capture. The steps do not return, either: a run sequences and yields, with
// no control-flow effect, so a construct whose answer depends on a test states
// that answer as a value the steps settle, never as an exit from the middle.
//
// Non-movable: `Frame()` and `Body()` hand out references into the block being
// built.
class BlockBuilder {
 public:
  explicit BlockBuilder(const WalkFrame& enclosing);

  BlockBuilder(const BlockBuilder&) = delete;
  auto operator=(const BlockBuilder&) -> BlockBuilder& = delete;
  BlockBuilder(BlockBuilder&&) = delete;
  auto operator=(BlockBuilder&&) -> BlockBuilder& = delete;
  ~BlockBuilder() = default;

  // The frame to lower the steps through: the block is current, and bindings
  // are the enclosing callable's.
  [[nodiscard]] auto Frame() const -> const WalkFrame& {
    return frame_;
  }
  [[nodiscard]] auto Body() -> mir::Builder {
    return frame_.Builder();
  }
  // The enclosing callable's binding context, for a caller that declares a
  // local of its own.
  [[nodiscard]] auto Bindings() const -> CallableBindings& {
    return *frame_.bindings;
  }
  // A local of the steps, declared holding `init`: what a step computes once
  // and the steps after it read more than once.
  [[nodiscard]] auto DeclareLocal(mir::TypeId type, mir::ExprId init)
      -> mir::LocalId;

  // Attaches the block to the enclosing one and yields the expression, typed as
  // the value it ends with. Single-use.
  [[nodiscard]] auto Build(mir::ExprId value) -> mir::Expr;
  // The same for steps that end with a place, yielding that place rather than
  // its value: its address is what the block yields, dereferenced where the
  // block stands, as C++'s comma operator is an lvalue when its right operand
  // is one. Single-use.
  [[nodiscard]] auto BuildPlace(const mir::TypePool& types, mir::ExprId place)
      -> mir::Expr;
  // The same for steps that settle no value, which are a statement rather than
  // an expression: only a value standing where the grammar admits one needs the
  // expression form. Single-use.
  [[nodiscard]] auto BuildStatement() -> mir::Stmt;

 private:
  [[nodiscard]] auto Attach() -> mir::BlockId;

  mir::Block* outer_;
  mir::Block body_;
  WalkFrame frame_;
};

}  // namespace lyra::lowering::hir_to_mir
