#pragma once

#include <optional>

#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir_transform/alias_analysis.hpp"
#include "lyra/mir_transform/expand_code.hpp"
#include "lyra/mir_transform/node_ref.hpp"

// What a rewrite of a loop asks of the values the loop's passes compute, in
// the terms LLVM's loop analyses answer it: which values are the same on every
// pass (`Loop::isLoopInvariant`), and which move with the loop's induction
// variable (`ScalarEvolution`'s add recurrences).
namespace lyra::mir_transform {

// The object the read `node` reads, as a loop's induction variable would be
// read. What a cell holds is none: whatever waits on the cell is told of each
// value a pass gives it (LRM 4.3), so no rewrite may take it past them.
[[nodiscard]] auto InductionVariableReadBy(
    const mir::CompilationUnit& unit, NodeRef node)
    -> std::optional<UnderlyingObject>;

// A value moving with the induction variable, as ScalarEvolution's add
// recurrence `{start,+,1}` does: the variable plus what every pass computes
// alike, and the integral type that sum was last taken at before it became a
// position, where it may wrap (`SCEVWrapPredicate`).
struct AddRecurrence {
  std::optional<mir::IntegralType> wraps_at;
};

// What a loop's nodes compute as its passes go, as LLVM's ScalarEvolution
// answers of a loop's values: whether a value is the same on every pass, and
// how one moves with the induction variable. Nothing the loop reads is written
// in it but the induction variable, which a rewrite establishes first.
class LoopEvolution {
 public:
  // `inits` is what each local the loop declares is initialized with.
  LoopEvolution(
      const mir::CompilationUnit& unit, std::optional<mir::LocalId> receiver,
      const LocalInits& inits, UnderlyingObject induction);

  [[nodiscard]] auto ReadsInductionVariable(NodeRef node) const -> bool;
  // Whether the value `node` computes is the same on every pass: it reads
  // nothing that may be the induction variable's.
  [[nodiscard]] auto IsLoopInvariant(NodeRef node) const -> bool;
  // How `node`, a position, moves with the induction variable, or nothing
  // where it is no add recurrence of it.
  [[nodiscard]] auto AddRecurrenceOf(NodeRef node) const
      -> std::optional<AddRecurrence>;

 private:
  [[nodiscard]] auto ReadsBesideInductionVariable(NodeRef place) const -> bool;
  [[nodiscard]] auto IsInvariantIn(const mir::Block& block) const -> bool;

  const mir::CompilationUnit* unit_;
  std::optional<mir::LocalId> receiver_;
  const LocalInits* inits_;
  UnderlyingObject induction_;
};

}  // namespace lyra::mir_transform
