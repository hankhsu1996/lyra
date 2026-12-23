#pragma once

#include <map>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/static_property_id.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

class UnitLowerer;
struct WalkFrame;
struct ClassShape;

// Where a cell outliving every activation of a body lives -- what the compiler
// keeps for the body, such as the control of a statement the assertion control
// tasks select, and a class's static variable (LRM 6.21). What decides it is
// what the declaration belongs to, never what reaches it. A body in the
// design hierarchy is replicated with its instance, so its cell is a field of
// that instance's class and every instance has its own. A class method's
// declaration belongs to the class: the standard makes such a variable "roughly
// equivalent to C static variables declared within a function", so one cell
// serves every call however many objects exist, and a method being automatic
// (LRM 8.6) governs its ordinary locals rather than this one. A package
// subroutine's belongs to the unit's namespace, which owns one program-global
// cell (LRM 26.2).
//
// "One cell for the class" is one cell per class declaration, which is not the
// same as one for the program: a class declared inside a structural scope is a
// type of that scope's instance (LRM 6.22), so each instance carries what the
// class's bodies keep as fields of its own, and each run-time class of the
// class keeps its static properties (LRM 8.25).
//
// The field is named with the class declaring it, because a cell a name can
// reach is a field of the class the scope publishes, where its signature put
// it, rather than of the class extending that one.
struct InstanceFieldHome {
  mir::ClassFieldTarget field;
};

// A cell its class owns is named by that class and the cell's position in its
// pool. Both are on the home because a statement reaching the cell may stand
// anywhere -- a namespace unit brings its classes' cells up in a body that is
// in no class at all -- so nothing about where the statement sits can answer
// which class owns what it reaches.
struct ClassCellHome {
  mir::ClassId owner;
  mir::StaticPropertyId property;
};

// A cell the unit's namespace owns for one of its bodies -- what a `disable`
// or an assertion control of a package subroutine acts on. Only bodies of that
// same unit reach one of these, so its position is what a reference needs.
struct UnitCellHome {
  mir::StaticVariableId variable;
};

// A static property of a class that is a type of instances (LRM 6.22, 8.25):
// one cell for each run-time class of it, since "each specialization of a
// class has a separate set of static member variables" and each instance its
// parts belong to makes the class another type. What the bodies of such a
// class a namespace declares keep for themselves is one per run-time class as
// well. The cells are the fields of an object the run-time class holds, of the
// class the field names, so the home is reached through a run-time class --
// the one a body of the class runs as, or the one a reference names.
struct RunTimeClassStaticsHome {
  mir::ClassFieldTarget field;
};

using StaticStorageHome = std::variant<
    InstanceFieldHome, ClassCellHome, UnitCellHome, RunTimeClassStaticsHome>;

// The pool a declaration scope declares its bodies' static-lifetime cells in,
// one per home above. Whoever lowers a declaration scope states its own, so
// nothing here works out where a body sits from the body.
struct InstanceStorage {
  mir::ClassId owner;
  ClassShape* shape = nullptr;
};

struct ClassStorage {
  mir::ClassId owner;
  ClassShape* shape = nullptr;
};

struct UnitStorage {
  base::Arena<mir::StaticVariableDecl, mir::StaticVariableId>* variables;
};

// The pool of a class of instances a namespace declares: what its bodies keep
// is kept by each of its run-time classes, as its static properties are (LRM
// 8.25), in the object holding those. `owner` is the class that object is made
// as in the unit compiling the bodies, which extends the one every unit lays
// the static properties out in by the cells only those bodies know of, and
// `fields` is where its fields are declared.
struct RunTimeClassStorage {
  mir::ClassId owner;
  base::Arena<mir::FieldDecl, mir::FieldId>* fields = nullptr;
};

using StaticStorageOwner = std::variant<
    InstanceStorage, ClassStorage, UnitStorage, RunTimeClassStorage>;

// The control the assertion control tasks set for one statement a body holds
// (LRM 20.11), which lives as long as the statement's other static storage:
// one per instance of the declaring scope, or one for the class or the
// program. `within` is every scope it stands in, since a task naming a block or
// a task it stands in selects it.
struct AssertionControlCell {
  hir::ControlledAssertionId assertion;
  std::vector<hir::ProceduralScopeId> within;
};

// The attempts one concurrent assertion statement has in flight (LRM 16.14.1),
// which live as long as its control: whatever replicates the statement holds
// them, whether the statement is a declaration of the scope or stands in a
// procedure (LRM 16.14.6).
struct ConcurrentAttemptsCell {
  hir::ControlledAssertionId assertion;
};

// The evaluations one expect statement keeps between the reaches that wait at
// it (LRM 16.17), one for each process waiting there at once, which live as
// long as its control.
struct ExpectEvaluationsCell {
  hir::ControlledAssertionId assertion;
};

// The numbers of the local variable contexts live in the evaluations of the
// body's properties (LRM 16.10), which every concurrent assertion and expect
// statement of the body numbers its attempts' contexts in, so that each value a
// local variable's cell keeps is one context's whichever attempt holds it.
struct LocalContextsCell {};

// The value the local variable `var` of a property the body holds takes in
// each context, indexed by the context's number in the body's own numbering
// (LRM 16.10). It lives as the body's other static storage does, so its
// capacity outlasts every attempt and grows only as far as the contexts live
// at once reach.
struct PropertyLocalCell {
  hir::ProceduralVarId var;
};

// What the sampled value function `call` of the body keeps of one piece of its
// operand, a value per tick of its clock (LRM 16.9.3). It has to have been
// kept at every tick whether or not the body reached the call then, so it
// lives as the body's other static storage does.
struct SampledHistoryCell {
  hir::ExprId call;
  KeptPiece kept;
};

// The cell one statement's assertion control, one concurrent assertion's
// attempts, one expect statement's evaluations, the numbering of the body's
// property contexts, one property local variable's values by context, or one
// kept piece of a sampled value function's operand became -- what a body keeps
// past an activation that the source declared no variable for. `cell_type` is
// the type the home was declared with, settled once here so no reader
// recomputes it. `scope` is the scope holding what it is for.
struct StaticCellBinding {
  std::variant<
      AssertionControlCell, ConcurrentAttemptsCell, ExpectEvaluationsCell,
      LocalContextsCell, PropertyLocalCell, SampledHistoryCell>
      of;
  hir::ProceduralScopeId scope;
  StaticStorageHome home;
  mir::TypeId cell_type;
};

// One entry per cell a body keeps past an activation. A body that declares
// none has an empty one; nothing about the shape tells that apart from a body
// that declares one or many, and no reader has to.
using StaticCellBindings = std::vector<StaticCellBinding>;

// Declares one static-lifetime cell in `owner` and answers with the home a body
// reaches it through. Every cell a body keeps past an activation is declared
// here, whichever construct asked for one. The cell answers to no identifier:
// the source declared no variable for it.
[[nodiscard]] auto DeclareStaticCell(
    const StaticStorageOwner& owner, mir::TypeId cell_type)
    -> StaticStorageHome;

// Gives every statement of one body the assertion control tasks select, every
// local variable of the properties it holds, and every piece its sampled value
// functions keep, its cell in `owner`, and the body evaluating any property
// the cell numbering its contexts. The walk descends the body's scope tree
// because that is where the statements are -- a scope lists what it holds.
auto BindBodyCells(
    const UnitLowerer& unit_lowerer,
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    const StaticStorageOwner& owner, const hir::ProceduralBody& body)
    -> StaticCellBindings;

// The same for the body of a concurrent assertion the scope declares, where
// the assertion has storage for its attempts and their contexts only if an
// attempt can outlive the tick it begins at.
auto BindAssertionCells(
    const UnitLowerer& unit_lowerer,
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    const StaticStorageOwner& owner,
    const hir::ConcurrentAssertionDecl& assertion) -> StaticCellBindings;

// The type of what keeps the past values of a piece of type `value`, per tick
// of a clock, as deep as its reads reach (LRM 16.9.3), keeping what `kept_as`
// says: one value of the piece's type, or the member a virtual interface
// reaches in every scope of its class.
[[nodiscard]] auto SampledHistoryTypeOf(
    const UnitLowerer& unit_lowerer, hir::TypeId value, const KeptAs& kept_as)
    -> mir::TypeId;

// The expression a body reaches one of these cells through. Each home is one
// access from where the body stands: a field off the instance `hops` out from
// the one this body counts from, the cell its class owns, the cell the unit's
// namespace owns, or a field of what the run-time class the body runs as holds.
// A body reaching its own declaration scope's cell passes no hops; a body
// naming another scope's class passes the distance to that scope, which is what
// the reference states.
[[nodiscard]] auto BuildStaticStorageAccess(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const StaticStorageHome& home, mir::TypeId cell_type,
    mir::EnclosingHops hops) -> mir::Expr;

// The cell `field`, of type `cell_type`, of the object the run-time class
// `run_time_class` holds its static properties in, as a place added to `block`.
[[nodiscard]] auto BuildRunTimeClassStaticAccess(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId run_time_class, mir::ClassFieldTarget field,
    mir::TypeId cell_type) -> mir::Expr;

// A borrowed pointer to the cell of type `cell_type` at `home`, reached from
// where `frame`'s body stands, for what holds the cell past the statement that
// reaches it. The access is added to `block`, and the pointer is answered
// unadded, for the caller to place where it is consumed.
[[nodiscard]] auto BuildStaticStorageAddress(
    mir::CompilationUnit& unit, mir::Builder block, const WalkFrame& frame,
    const StaticStorageHome& home, mir::TypeId cell_type) -> mir::Expr;

// The same pointer to the cell `cell` binds.
[[nodiscard]] auto BuildStaticStorageAddress(
    mir::CompilationUnit& unit, mir::Builder block, const WalkFrame& frame,
    const StaticCellBinding& cell) -> mir::Expr;

// Where the sampled value functions of one body, or among one scope's own
// expressions, keep each piece of their operands (LRM 16.9.3), by call: a cell
// of the body's static storage, or a field of the scope's instance, each a
// home a body reaches as it reaches any other static cell.
class KeptHistories {
 public:
  void Add(
      hir::ExprId call, KeptPiece kept, StaticStorageHome home,
      mir::TypeId cell_type);

  // The pieces `call` keeps, none where its operand keeps none.
  [[nodiscard]] auto PiecesOf(hir::ExprId call) const -> std::vector<KeptPiece>;

  // The cell keeping `kept` for `call`, as the place a call on it acts
  // through, reached from where `frame`'s body stands.
  [[nodiscard]] auto CellOf(
      const mir::CompilationUnit& unit, const WalkFrame& frame,
      hir::ExprId call, const KeptPiece& kept) const -> mir::Expr;

 private:
  struct Cell {
    KeptPiece kept;
    StaticStorageHome home;
    mir::TypeId cell_type;
  };

  std::map<hir::ExprId, std::vector<Cell>> by_call_;
};

// The field a cell of a body in the design hierarchy took. Such a body is
// replicated with its instance, so its cells are that instance's fields and no
// other home arises there. Asked by a route that already holds the object.
[[nodiscard]] auto InstanceFieldOf(const StaticCellBinding& binding)
    -> mir::ClassFieldTarget;

}  // namespace lyra::lowering::hir_to_mir
