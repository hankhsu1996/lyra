#pragma once

#include <span>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/support/property_program.hpp"

namespace lyra::lowering::hir_to_mir {

// A Boolean the property reads at a tick, as of the Preponed region of its
// time step (LRM 16.5.1).
struct BooleanCondition {
  hir::ExprId expr;
};

// Whether a `case` property's subject matches one of an item's labels as a
// case statement compares them (LRM 16.12.16, 12.5). The items before it in
// the property have not matched where this is asked.
struct CaseItemCondition {
  hir::ExprId subject;
  std::vector<hir::ExprId> labels;
};

using PropertyCondition = std::variant<BooleanCondition, CaseItemCondition>;

// A condition, and the local variables it reads, which are all of a thread's
// context its answer depends on.
struct CompiledCondition {
  PropertyCondition test;
  std::vector<hir::ProceduralVarId> reads;
};

// The formals of an instance that are local variables set on a thread's
// context to their actuals, every actual read, as of the tick the thread is
// at, before any formal is set (LRM 16.10).
struct BindsArguments {
  std::vector<hir::LocalArgument> arguments;
};

// Match items, run in order on a thread's context and read as of the tick it
// is at (LRM 16.10, 16.11), a declaration assignment of a local variable
// among them as the match item it is rewritten to (LRM F.4.3). An assignment
// never stops; a match item calling a task can.
struct RunsItems {
  std::vector<hir::MatchItem> items;
};

// Where an `intersect` or an `and` pairs a match of each operand, the thread
// going on is the left one's, taking the value of each local variable the
// right one assigns (LRM 16.10 d).
struct JoinsLocals {
  std::vector<hir::ProceduralVarId> locals;
};

using PropertyAction = std::variant<BindsArguments, RunsItems, JoinsLocals>;

// An action, the local variables it reads -- one it writes part of included --
// and those it sets whole, which a read after it sees only as it set them.
// What it reads and sets is all of a thread's context it acts on.
struct CompiledAction {
  PropertyAction run;
  std::vector<hir::ProceduralVarId> reads;
  std::vector<hir::ProceduralVarId> sets;
};

// A property's program, and what each condition and action it names by
// number does, which the attempt's closure answers.
struct CompiledProperty {
  support::PropertyProgram program;
  // The clock of the assertion each clock the program names is, the leading
  // one first. A clock the assertion names that no part of the property reads
  // or counts at is none of them.
  std::vector<hir::AssertionClockId> clocks;
  base::Arena<CompiledCondition, support::ConditionId> conditions;
  base::Arena<CompiledAction, support::ActionId> actions;
  // The local variables of every instance in the property, each held once in
  // every context (LRM 16.10).
  std::vector<hir::ProceduralVarId> locals;
  // The sets of local variables the program numbers for its sequence nodes,
  // two contexts at a node being compared on its set alone.
  base::Arena<std::vector<hir::ProceduralVarId>, support::LiveLocalsId>
      live_sets;
  // What the asynchronous aborts read, every change of which is a time step
  // their conditions are tested at (LRM 16.12.14).
  std::vector<hir::StaticPrefix> abort_sensitivity;
};

// Compiles the property `spec` states, whose ids index the arenas of `body`,
// to the program the library's engine runs (Annex F). `saved` is what each
// attempt saved where it began (LRM 16.14.6.1); a condition reading none of it
// and no local variable is one every attempt reads alike.
[[nodiscard]] auto CompileProperty(
    const hir::ProceduralBody& body, const hir::PropertySpec& spec,
    std::span<const hir::ExprId> saved) -> CompiledProperty;

}  // namespace lyra::lowering::hir_to_mir
