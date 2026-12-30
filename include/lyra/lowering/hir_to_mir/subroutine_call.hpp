#pragma once

#include <cstddef>
#include <functional>
#include <optional>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/resolved_method.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/passing.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::hir {
struct CallExpr;
}  // namespace lyra::hir

namespace lyra::lowering::hir_to_mir {

class ProcessLowerer;
class UnitLowerer;

// What a call holds of its formals, position by position, for the functions
// evaluating the defaults it leaves to the callee: the place of what it binds
// each formal, for as long as the call runs, which each of those functions
// takes by reference, so a default answering a place may answer one of these.
// A formal handed a value holds it in a local of the call, read for the
// callee; a formal bound by reference is held as that reference; and a formal
// the call hands nothing holds what a variable declared at its type starts as,
// an `output`'s starting value (LRM 13.3.2). A call that leaves nothing to a
// default holds nothing.
class HeldActuals {
 public:
  HeldActuals(
      const UnitLowerer& unit_lowerer, std::size_t positions, bool omits_any)
      : unit_lowerer_(&unit_lowerer), omits_any_(omits_any) {
    if (omits_any) earlier_.resize(positions);
  }

  auto HoldValue(
      const WalkFrame& frame, std::size_t position, mir::ExprId value)
      -> mir::ExprId;
  auto HoldReference(
      const WalkFrame& frame, std::size_t position, mir::ExprId reference)
      -> mir::ExprId;
  void HoldStartValue(
      const WalkFrame& frame, std::size_t position, hir::TypeId formal);

  // What the positions before `position` hold.
  [[nodiscard]] auto Before(std::size_t position) const
      -> std::span<const mir::ExprId> {
    return std::span{earlier_}.first(position);
  }

 private:
  const UnitLowerer* unit_lowerer_;
  bool omits_any_;
  std::vector<mir::ExprId> earlier_;
};

// Whether a call of `operands` leaves any of them to a default.
[[nodiscard]] auto OmitsAny(
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    std::span<const hir::ExprId> operands) -> bool;

// Visits the positions of a call in the order it evaluates them: what the
// source wrote, left to right, then what it left to a default, left to right,
// so a default reads every formal before it whichever of them were written, and
// an object a default is evaluated on need not exist for what the source wrote
// (LRM 13.5 leaves the order of a call's arguments open).
template <typename Visit>
auto ForEachInCallOrder(
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    std::span<const hir::ExprId> operands, Visit visit) -> diag::Result<void> {
  for (const bool omitted : {false, true}) {
    for (std::size_t i = 0; i < operands.size(); ++i) {
      if (std::holds_alternative<hir::CalleeDefaultExpr>(
              exprs.Get(operands[i]).data) != omitted) {
        continue;
      }
      if (auto visited = visit(i); !visited) return visited;
    }
  }
  return {};
}

// The place an omitted `output` or `inout` formal binds: what `reference`, the
// answer of its default, refers to, a place of `type`.
auto PlaceAnswered(
    const WalkFrame& frame, mir::ExprId reference, mir::TypeId type,
    const hir::Expr& omitted) -> Lvalue;

// What the function evaluating a default answers, and the type of the value or
// the place that answer is.
struct EvaluatedDefault {
  mir::ExprId answer;
  mir::TypeId type;
};

// What the function evaluating the default of the formal at `position` of the
// import `ref` names answers, called on the scope declaring the import (LRM
// 13.5.3, 35.5.4), with what `held` holds of each formal before it but an open
// array, whose shape only the call has (LRM 35.6.1.1).
auto EvaluateImportDefault(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::ForeignImportRef& ref, std::size_t position,
    const HeldActuals& held) -> diag::Result<EvaluatedDefault>;

// A call of the method `callee` names where no source expression stands for
// it: on the object the handle `receiver` holds, or on none for a
// type-associated method, with `arguments` in the frame's block -- an input's
// value, brought here to its formal's type, and a `ref` one's reference. It
// answers the method's result, or the call where the method answers none.
auto BuildMethodCall(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::ClassMethodTarget& callee, std::optional<mir::ExprId> receiver,
    std::span<const mir::ExprId> arguments, hir::TypeId result_type)
    -> mir::ExprId;

// Lowers a call to a user subroutine -- a structural one of this unit, a
// package / `$unit` one (LRM 26.3), or a class method whether it
// carries a receiver or not (LRM 8.6, 8.10) -- to the expression it yields
// (LRM 13.4, 13.5). The four differ in how the callee is named and in nothing
// after that. A call is an expression wherever it is written: statement
// position is that expression under an expression statement, and
// `lhs = f(...)` is an assignment over it, so neither is a shape of its own.
//
// The expression binds the actuals and calls the callee, typed with the
// protocol the callee states: a task's completion is a coroutine its caller
// awaits, a function's is its payload outright. A function call that takes
// steps of its own -- one writing values back once the callee completes, or
// one holding the object it is made on through a class handle while the
// defaults it leaves are evaluated -- is one block expression of the call,
// those steps and the yield; what it holds ends with that scope. A task call
// that takes steps is lowered only as a statement (LRM 13.3). Any other call
// has nothing to sequence and is the call itself.
//
// Returns nullopt for a callee that is not a user subroutine -- a system,
// builtin, imported, or foreign one -- each of which has its own boundary.
// `result_type` is the call's own result type (the enclosing expression's
// type); it is the completion payload's result component unless it is void, in
// which case the callee is a task or void function that contributes none.
auto LowerSubroutineCall(
    ExprLowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    mir::TypeId result_type) -> std::optional<diag::Result<mir::Expr>>;

// The call above written as a statement, where it takes steps of its own and
// settles no value -- a task enable, awaited where it stands (LRM 13.3), or a
// void function: the steps and the call are the whole of what it does, so
// what the source wrote lowers to a sequence of statements. Returns nullopt
// for every other call, which the expression form lowers.
auto LowerSubroutineCallStmtForm(
    ProcessLowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    mir::TypeId result_type) -> std::optional<diag::Result<mir::Stmt>>;

// How a call names the body it enters, and what leads the arguments the source
// wrote: the object a static method is called through, or the run-time class a
// body run on no object is handed (LRM 8.10, 8.25).
struct ResolvedCallee {
  mir::Callee callee;
  std::optional<mir::ExprId> leading;
};

// Each body the call `call` enters as what the body accesses is followed
// without running it (LRM 9.2.2.2.1): the function the call names, and the
// function evaluating each default it leaves (LRM 13.5.3), each resolved as a
// call of it is, on the handle it is made on, in the block `frame` is writing.
// What a body accesses is fixed by its text and what it runs on, so nothing a
// call hands it is evaluated. A DPI-C import's foreign body reads nothing a
// list can hold, so only its defaults are entered.
auto ResolveBodiesEntered(
    ExprLowerer& lowerer, const WalkFrame& frame, hir::ExprId call)
    -> diag::Result<std::vector<ResolvedCallee>>;

// Emits into `frame` the argument an `input` or a `ref` formal declared at
// `formal` is handed for `actual`: its value, or what it designates (LRM
// 13.5.2), which is the whole of a variable or a class property or a part of
// one, so a write through the formal is a write of what holds that storage,
// told to whoever waits on it when it lands. A value is what the formal holds
// once it is assigned, so the call makes it and the callee takes it as it is,
// as C++ initializes a parameter in the calling function ([expr.call]). A
// formal generic over a type takes the actual seen as any. A return binds its
// value to the result the same way.
auto EmitBoundActual(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::Expr& actual,
    Passing passing, hir::TypeId formal) -> diag::Result<mir::ExprId>;

// The constructor a construction enters (LRM 8.7): its formals, and, at the
// position of each that has a default, what evaluates it (LRM 13.5.3).
struct EnteredConstructor {
  struct Default {
    const hir::SubroutinePrototype* prototype;
    std::variant<hir::ClassMethodTarget, hir::ResolvedMethodId> evaluator;
  };
  std::vector<CalleeFormal> formals;
  std::vector<std::optional<Default>> defaults;
};

// The constructor of the class `cls`, as its declaration states it, and the one
// at `constructor` among the methods the specialization the body runs as
// settles (LRM 8.25), as the class of the body states it.
auto ConstructorOf(UnitLowerer& unit_lowerer, hir::ClassId cls)
    -> EnteredConstructor;
auto ResolvedConstructorOf(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    hir::ResolvedMethodId constructor) -> EnteredConstructor;

// How a body enters that second constructor: with the object, as the root every
// object is, then what the construction hands it and where it reports what it
// reads.
auto CodeOfResolvedConstructor(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    hir::ResolvedMethodId constructor) -> mir::Callee;

// Emits into `frame` the arguments a construction enters `constructor` with
// (LRM 8.7) for `actuals`, each bound by its formal's direction as a call
// binds it: an input as its value, a `ref` as what it names (LRM 13.5.2). The
// same for `new` and for a constructor's call of its base's. Those the source
// wrote come first, then each it left to a default, evaluated in order on the
// object `object` answers a pointer to, which is asked only where there is one.
auto EmitConstructionActuals(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const EnteredConstructor& constructor, std::span<const hir::ExprId> actuals,
    const std::function<mir::ExprId()>& object)
    -> diag::Result<std::vector<mir::ExprId>>;

}  // namespace lyra::lowering::hir_to_mir
