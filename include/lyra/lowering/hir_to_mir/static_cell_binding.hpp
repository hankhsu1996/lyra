#pragma once

#include <cstdint>
#include <functional>
#include <map>
#include <memory>
#include <optional>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/named_scope.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/static_property_id.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/type.hpp"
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

// A static property of a class with run-time classes (LRM 6.22, 8.25): one
// cell for each, since "each specialization of a class has a separate set of
// static member variables" and each instance its parts belong to makes the
// class another type. What the bodies of such a class a namespace declares keep
// for themselves is one per run-time class as well. The cells are the fields of
// an object the run-time class holds, of the class the field names, so the home
// is reached through a run-time class -- the one a body of the class runs as,
// or the one a reference names.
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

// The pool of a class with run-time classes a namespace declares: what its
// bodies keep is kept by each of its run-time classes, as its static properties
// are (LRM 8.25), in the object holding those. `owner` is the class that object
// is made as in the unit compiling the bodies, which extends the one every unit
// lays the static properties out in by the cells only those bodies know of, and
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
//
// `attempts` is how the attempts of a concurrent assertion are laid out, which
// everything written for the statement follows. It is null where nothing is
// owed for one, and of a statement that has no attempts.
struct AssertionControlCell {
  hir::ControlledAssertionId assertion;
  std::vector<hir::ProceduralScopeId> within;
  std::shared_ptr<const AttemptsLayout> attempts;
};

// The table a concurrent assertion keeps its attempts in flight in, whose
// blocks are each `words` machine words and `queues` queues, with the tables
// that stand inside it.
struct EvaluationTableCell {
  std::uint32_t words = 0;
  std::uint32_t queues = 0;
  // Whether its evaluations have values in cells of their own.
  bool keeps_values = false;
  std::vector<EvaluationTableCell> inner;
};

// The value `value` of every evaluation of the table it is of, indexed by the
// number of the evaluation's row: as it stands, or, where `as_before`, as it
// was before the tick that set it anew.
struct KeptValueCell {
  KeptValueId value;
  bool as_before = false;
};

// The generation of the assertion's control the attempts in that table are of,
// a machine word, which a Kill since leaves behind (LRM 20.11).
struct AttemptsGenerationCell {};

// A machine word that has whether `clock` ticks at the step the attempts in
// that table are to be taken through, where steps come at which it does not,
// and whether it did in a pass of the same time step they were taken through
// already.
struct AttemptsTickedCell {
  hir::AssertionClockId clock;
};

// A machine word that has whether the attempts in that table are to be taken
// through a step once the pass of the running region is over. Clocks ticking in
// one pass tick at one step, whichever order they are told in (LRM 16.13.1).
struct AttemptsStepDueCell {};

// The time the attempts in that table were last taken through a step at, a
// machine word.
struct AttemptsSteppedAtCell {};

// An event triggered by each step that leaves an attempt in that table in
// flight, which what evaluates the conditions tested between ticks waits for
// while there is none to evaluate one for.
struct AttemptsInFlightCell {};

// One of the cells the attempts of the concurrent assertion `assertion` are
// kept in (LRM 16.14.1), which live as long as its control: whatever replicates
// the statement holds them, whether it is a declaration of the scope or stands
// in a procedure (LRM 16.14.6).
struct AttemptsTableCell {
  hir::ControlledAssertionId assertion;
  std::variant<
      EvaluationTableCell, KeptValueCell, AttemptsGenerationCell,
      AttemptsTickedCell, AttemptsStepDueCell, AttemptsSteppedAtCell,
      AttemptsInFlightCell>
      of;
};

// What the sampled value function `call` of the body keeps of one piece of its
// operand, a value per tick of its clock (LRM 16.9.3). It has to have been
// kept at every tick whether or not the body reached the call then, so it
// lives as the body's other static storage does.
struct SampledHistoryCell {
  hir::ExprId call;
  KeptPiece kept;
};

// Where a `disable` of one of `scopes`, the named scopes of the body, finds the
// activations that may stand inside it (LRM 9.6.2). A body with no named scope
// keeps none.
struct CancellableBodyCell {
  std::vector<NamedScope> scopes;
};

// Which named scope of its body a static process stands inside, the innermost,
// null outside every one. Each instance runs the process once at a time, so
// each keeps one.
struct ProcessPositionCell {};

// The type of the variable saying which named scope an execution of a body
// stands inside: the address of that scope's target.
[[nodiscard]] auto ActivationPositionType(const mir::TypePool& types)
    -> mir::TypeId;

// What a `disable` finds that process by, which stands as long as its instance.
struct ProcessActivationCell {};

// The cell one statement's assertion control, part of one concurrent
// assertion's attempts, one kept piece of a sampled value function's operand,
// or part of what a `disable` finds an execution of the body by became -- what
// a body keeps past an activation that the source declared no variable for.
// `cell_type` is the type the home was declared with, settled once here so no
// reader recomputes it. `scope` is the scope holding what it is for.
struct StaticCellBinding {
  std::variant<
      AssertionControlCell, AttemptsTableCell, SampledHistoryCell,
      CancellableBodyCell, ProcessPositionCell, ProcessActivationCell>
      of;
  hir::ProceduralScopeId scope;
  StaticStorageHome home;
  mir::TypeId cell_type;
};

// One entry per cell a body keeps past an activation. A body that declares
// none has an empty one; nothing about the shape tells that apart from a body
// that declares one or many, and no reader has to.
using StaticCellBindings = std::vector<StaticCellBinding>;

// Where the code of a property keeps one thing, of type `type`, between the
// steps it runs at: the static storage of the body a statement stands in, or,
// for a process waiting on the property, whatever a local of its frame points
// at, which a closure of the frame carries as it does any value.
struct AttemptsCell {
  std::variant<StaticStorageHome, BindingOriginId> at;
  mir::TypeId type;
};

// The cell as a place in `frame`'s block.
[[nodiscard]] auto AttemptsCellPlace(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AttemptsCell& cell) -> mir::ExprId;

// The cells the code of one property keeps, each by what it is for, with those
// of each value by the value. The ones a step no clock ticks at asks for are
// absent where every step is a tick, and the event of there being attempts in
// flight where no condition tested between ticks has to be evaluated to know
// what it reads. The generation, whether a step is due and that event are an
// assertion statement's to keep, so they are absent where a process waits on
// the property, which no Kill reaches (LRM 20.11).
struct AttemptsCells {
  std::optional<AttemptsCell> table;
  std::map<KeptValueId, AttemptsCell> values;
  std::map<KeptValueId, AttemptsCell> values_before;
  std::optional<AttemptsCell> generation;
  std::map<hir::AssertionClockId, AttemptsCell> ticked;
  std::optional<AttemptsCell> step_due;
  std::optional<AttemptsCell> stepped_at;
  std::optional<AttemptsCell> in_flight;

  // What `of` names is kept in `cell`.
  void Add(const AttemptsTableCell& of, AttemptsCell cell);
};

// Those of `assertion` among `statics`.
[[nodiscard]] auto AttemptsCellsOf(
    const StaticCellBindings& statics, hir::ControlledAssertionId assertion)
    -> AttemptsCells;

// The type of `value`, one of those an evaluation of a property in `body` laid
// out as `layout` has.
[[nodiscard]] auto KeptValueType(
    const UnitLowerer& unit_lowerer, const hir::ProceduralBody& body,
    const AttemptsLayout& layout, KeptValueId value) -> mir::TypeId;

// Has `keep` keep each cell the evaluation of `control`'s property in `body`,
// laid out as `layout`, asks for whoever steps it, given its type.
void KeepAttemptsCells(
    const UnitLowerer& unit_lowerer, const hir::ProceduralBody& body,
    hir::ControlledAssertionId control, const AttemptsLayout& layout,
    const std::function<void(AttemptsTableCell, mir::TypeId)>& keep);

// Declares one static-lifetime cell in `owner` and answers with the home a body
// reaches it through. Every cell a body keeps past an activation is declared
// here, whichever construct asked for one. The cell answers to no identifier:
// the source declared no variable for it.
[[nodiscard]] auto DeclareStaticCell(
    const StaticStorageOwner& owner, mir::TypeId cell_type)
    -> StaticStorageHome;

// Gives every statement of one body the assertion control tasks select, what
// the check of each keeps of its attempts, every piece its sampled value
// functions keep, and what a `disable` of its named scopes looks through, its
// cell in `owner`. The walk descends the body's scope tree because that is
// where the statements are -- a scope lists what it holds.
auto BindBodyCells(
    const UnitLowerer& unit_lowerer,
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    const StaticStorageOwner& owner, const hir::ProceduralBody& body)
    -> StaticCellBindings;

// The same for the body of `process`, with where the process stands among its
// named scopes, where it enters any. A final procedure is a function the run
// calls (LRM 9.2.3), so it keeps that for itself, as any call does.
auto BindProcessCells(
    const UnitLowerer& unit_lowerer,
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    const StaticStorageOwner& owner, const hir::Process& process)
    -> StaticCellBindings;

// The same for the body of a concurrent assertion the scope declares.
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

// The object the run-time class `run_time_class` holds its static properties
// in, as the root every object is.
[[nodiscard]] auto BuildRunTimeClassStatics(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId run_time_class) -> mir::ExprId;

// The cell `field`, of type `cell_type`, of the object the run-time class
// `run_time_class` holds its static properties in, as a place added to `block`.
[[nodiscard]] auto BuildRunTimeClassStaticAccess(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId run_time_class, mir::ClassFieldTarget field,
    mir::TypeId cell_type) -> mir::Expr;

// The cell, of type `cell_type`, of the static property at `position` among
// those the run-time class the body runs as resolves (LRM 8.9, 8.25), as a
// place added to the frame's block.
[[nodiscard]] auto BuildResolvedStaticAccess(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    hir::ResolvedStaticId position, mir::TypeId cell_type) -> mir::Expr;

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

// Declares in `owner` what the sampled value functions of `code` keep, the
// expressions a scope is written with outside its bodies: the initializers of
// its variables, and in a module what its assignments and connections read.
[[nodiscard]] auto DeclareScopeHistories(
    const UnitLowerer& unit_lowerer, const StaticStorageOwner& owner,
    const hir::ExpressionArenas& code) -> KeptHistories;

// The field a cell of a body in the design hierarchy took. Such a body is
// replicated with its instance, so its cells are that instance's fields and no
// other home arises there. Asked by a route that already holds the object.
[[nodiscard]] auto InstanceFieldOf(const StaticCellBinding& binding)
    -> mir::ClassFieldTarget;

}  // namespace lyra::lowering::hir_to_mir
