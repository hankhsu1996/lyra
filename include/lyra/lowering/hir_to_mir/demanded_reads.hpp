#pragma once

// Which of the reads a process waits on a value rests on as things stand: the
// ones a change of which could change the value, every other left as it is. An
// operator can settle its answer by one operand, as `a & b` is 0 for whatever
// `b` where `a` is, and LLVM calls the bits of an operand a result needs its
// demanded bits. There the question is asked of every run of the code at once.
// Here it is asked of the values the variables hold, so what answers it is
// code, run by the process that would otherwise be woken for nothing.

#include <cstdint>
#include <functional>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/support/read_set.hpp"
#include "lyra/support/waits_on_every_input.hpp"

namespace lyra::lowering::hir_to_mir {

// One read a process waits for a change of: the storage it is of, the set
// holding it alone as the run numbers it, and whether it is of the whole of
// that storage, since a process can only stop waiting for a whole.
struct ListedRead {
  hir::PrefixCell cell;
  support::ReadSet read;
  bool whole = false;
};

// The reads `cells` list, each numbered by its place among them, as a list the
// process builds its wait from numbers them.
[[nodiscard]] auto NumberedInOrder(std::span<const hir::StaticPrefix> cells)
    -> std::vector<ListedRead>;

// The same, numbered as the record of what a body accesses numbers its reads:
// those a change of which is told, in order. One the run finds a change of by
// comparing is waited for whatever is demanded, so it is a read of no number.
[[nodiscard]] auto NumberedAsRecorded(std::span<const hir::StaticPrefix> cells)
    -> std::vector<ListedRead>;

// The function a process is asked by, run on the object it runs on, in
// `root`'s class: what `body` leaves in the local it is handed, a machine
// integer holding a set of reads, none at first. A body that finds the process
// has something left to do returns every read itself.
[[nodiscard]] auto BuildDemandedCode(
    UnitLowerer& unit_lowerer, const WalkFrame& root,
    const std::function<diag::Result<void>(const WalkFrame&, mir::LocalId)>&
        body) -> diag::Result<mir::CallableCode>;

// Returns every read from the function `frame` is in unless each place of
// `lvalue` holds its share of `value` already. A process that would store
// something else has not settled, and nothing can be said of what it rests on.
[[nodiscard]] auto ReturnUnlessHeld(
    ExprLowerer& lowerer, const WalkFrame& frame, const Lvalue& lvalue,
    mir::ExprId value) -> diag::Result<void>;

// The same of one place and what a store gives it.
void ReturnUnlessHeld(
    const mir::CompilationUnit& unit, mir::Builder block, const Share& share);

// Writes code that adds to a set the reads the value of an expression rests
// on. The code is as long as the expression, however its operators nest.
class DemandedReads {
 public:
  // `listed` is what the process waits on, and `written` the storage its text
  // writes. `lowerer` lowers the expressions, whose trees are `trees`, and
  // outlives this.
  DemandedReads(
      ExprLowerer& lowerer, const hir::TreeArenas& trees,
      std::vector<ListedRead> listed, std::vector<hir::PrefixCell> written);

  // Why not every read of `expr` that a change may be of is known, none where
  // each is: every variable it names is one the process waits on, one it writes
  // itself, or one its body declares, and it calls no function of the source,
  // whose reads its own text states.
  [[nodiscard]] auto WhyUnread(hir::ExprId expr) const
      -> std::optional<support::WaitsOnEveryInput>;

  // Whether the value of `expr` may rest on less than all it reads.
  [[nodiscard]] auto MayLeaveAnyOut(hir::ExprId expr) -> bool;

  // Whether there is a read the process could stop waiting on.
  [[nodiscard]] auto ListsAWhole() const -> bool;

  // Adds to the set `into` holds the reads the value of `expr` rests on, as
  // steps of `frame`'s block.
  [[nodiscard]] auto AddDemandedBy(
      const WalkFrame& frame, hir::ExprId expr, mir::LocalId into)
      -> diag::Result<void>;

  // Adds everything `expr` reads, evaluating nothing.
  [[nodiscard]] auto AddReadBy(
      const WalkFrame& frame, hir::ExprId expr, mir::LocalId into)
      -> diag::Result<void>;

  // A set of no reads, in a local of `frame`'s block.
  [[nodiscard]] auto DeclareSet(const WalkFrame& frame) const -> mir::LocalId;

  // Keeps, beside the variable `var` the body declares, the set of what its
  // value rests on, and answers where.
  auto DeclareVariable(const WalkFrame& frame, hir::ProceduralVarId var)
      -> mir::LocalId;
  [[nodiscard]] auto SetOf(hir::ProceduralVarId var) const -> mir::LocalId;

 private:
  // Where an expression's value is asked for, which says what of it may be
  // evaluated ahead of the operators around it.
  enum class Position : std::uint8_t {
    // Steps of its own, so what the body evaluates only on some runs goes in a
    // block run only on those.
    kSteps,
    // Inside a value held before the steps begin, which evaluates only what
    // the body always does.
    kHeld,
    // Taken whole: it rests on all it reads.
    kWhole,
  };

  // What was found of one expression.
  struct Reading {
    // The listed reads anywhere in it.
    support::ReadSet reads = support::ReadSet::None();
    // Whether it reads a variable the body declares, whose own set says what
    // that rests on.
    bool names_a_variable = false;
    // Whether it reads a constant settled as the design is elaborated, which no
    // change is of. A design is configured by such constants, so one may well
    // settle an answer.
    bool reads_a_constant = false;
    // Whether the operator at its top may leave an operand out, and whether
    // one anywhere in it may.
    bool leaves_out = false;
    bool leaves_out_within = false;

    [[nodiscard]] auto ReadsAnything() const -> bool {
      return names_a_variable || !reads.IsEmpty();
    }
    [[nodiscard]] auto IsMadeOfLiterals() const -> bool {
      return !reads_a_constant && !ReadsAnything();
    }
    // Takes in what was found of an operand.
    void Include(const Reading& operand) {
      reads |= operand.reads;
      names_a_variable = names_a_variable || operand.names_a_variable;
      reads_a_constant = reads_a_constant || operand.reads_a_constant;
      leaves_out_within = leaves_out_within || operand.leaves_out_within;
    }
  };

  void ForEachOperand(hir::ExprId expr, const auto& visit) const;

  [[nodiscard]] auto ReadsOf(const hir::PrefixCell& cell) const
      -> support::ReadSet;

  // Finds what `expr` reads, asked for at `position`.
  auto Read(hir::ExprId expr, Position position) -> Reading;
  auto ReadOperands(hir::ExprId expr, Position position) -> Reading;

  // Evaluates `expr` where `frame` stands unless it is held already, and binds
  // it, so that whatever names it from here on names the value held.
  [[nodiscard]] auto Hold(const WalkFrame& frame, hir::ExprId expr)
      -> diag::Result<void>;
  // Holds each value within `expr` an operator decides by, innermost first.
  [[nodiscard]] auto HoldWithin(const WalkFrame& frame, hir::ExprId expr)
      -> diag::Result<void>;
  [[nodiscard]] auto ValueOf(const WalkFrame& frame, hir::ExprId expr)
      -> diag::Result<mir::ExprId>;

  // Appends the steps adding what `expr` rests on, and answers the reads it
  // rests on whatever the variables hold, for the caller to add at once.
  [[nodiscard]] auto Demand(
      const WalkFrame& frame, hir::ExprId expr, mir::LocalId into)
      -> diag::Result<support::ReadSet>;
  [[nodiscard]] auto DemandOperands(
      const WalkFrame& frame, hir::ExprId expr, mir::LocalId into)
      -> diag::Result<support::ReadSet>;
  [[nodiscard]] auto DemandBinary(
      const WalkFrame& frame, const hir::BinaryExpr& binary, mir::LocalId into)
      -> diag::Result<void>;
  [[nodiscard]] auto DemandConditional(
      const WalkFrame& frame, const hir::ConditionalExpr& conditional,
      mir::LocalId into) -> diag::Result<void>;

  // Adds what `expr` rests on where `condition` holds, in a block run only
  // there.
  [[nodiscard]] auto DemandWhere(
      const WalkFrame& frame, mir::ExprId condition, hir::ExprId expr,
      mir::LocalId into) -> diag::Result<void>;

  void Add(mir::Builder block, mir::LocalId into, mir::ExprId reads) const;
  void Add(mir::Builder block, mir::LocalId into, support::ReadSet reads) const;

  ExprLowerer* lowerer_;
  hir::TreeArenas trees_;
  std::vector<ListedRead> listed_;
  std::vector<hir::PrefixCell> written_;
  std::map<hir::ProceduralVarId, mir::LocalId> variables_;
  // Of the one expression being asked about.
  std::map<hir::ExprId, Reading> found_;
  std::vector<BoundExpr> held_;
  std::set<hir::ExprId> held_within_;
};

}  // namespace lyra::lowering::hir_to_mir
