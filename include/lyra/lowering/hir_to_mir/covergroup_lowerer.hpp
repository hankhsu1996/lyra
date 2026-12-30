#pragma once

#include <array>
#include <cstdint>
#include <optional>
#include <span>
#include <string_view>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/covergroup.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"
#include "lyra/lowering/hir_to_mir/coverage_library.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/callable_ordinal.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

class ProcessLowerer;
class StructuralScopeLowerer;
class UnitLowerer;

// The class a covergroup is written as (LRM 19.3), as a lowering reaches it
// wherever the covergroup is declared: what the covergroup's unit published of
// it, and where each property of the class sits.
struct CovergroupClass {
  CovergroupClass(
      hir::CovergroupId covergroup, const hir::PublishedCovergroup& published)
      : covergroup(covergroup), published(&published), layout(published) {
  }

  hir::CovergroupId covergroup;
  const hir::PublishedCovergroup* published;
  CovergroupLayout layout;
};

[[nodiscard]] auto CovergroupClassOf(
    const UnitLowerer& unit_lowerer, hir::CovergroupId covergroup)
    -> CovergroupClass;

// The property at `index` of the class, as a member access names it, and the
// type it holds.
[[nodiscard]] auto CovergroupPropertyTarget(
    UnitLowerer& unit_lowerer, const CovergroupClass& cls, std::uint32_t index)
    -> mir::ClassFieldTarget;
[[nodiscard]] auto CovergroupPropertyType(
    UnitLowerer& unit_lowerer, const CovergroupClass& cls, std::uint32_t index)
    -> mir::TypeId;

// The declaration here of the class another unit writes for its covergroup,
// laid out from what that unit published.
[[nodiscard]] auto PublishedCovergroupClass(
    UnitLowerer& unit_lowerer, hir::CovergroupId published) -> mir::Class;

// What holds the code of a class apart from the class: `body`, the class of the
// object that code is reached through, which answers with it the methods
// `introducer`, a class it extends, introduced for it.
struct CodeHolder {
  mir::ClassId body;
  mir::ClassId introducer;
};

// Writes the class one covergroup this unit declares is: its properties, its
// construction over the coverage library, `sample`, the record of its type,
// and the execution sampling it at its event (LRM 19.3, 19.8).
//
// A covergroup a structural scope declares is a type of that scope's instance
// (LRM 6.22), so the object records the instance and the covergroup's own
// expressions reach that scope's declarations as a body of the scope does;
// one a class embeds reaches the object embedding it (LRM 19.4), and is a type
// of each run-time class of that class (LRM 8.25), which the object then
// records. The lowering runs in the two stages a class's does: the shape,
// which a peer reads while its own bodies lower, and then the bodies.
class CovergroupLowerer {
 public:
  CovergroupLowerer(
      UnitLowerer& unit_lowerer, hir::CovergroupId covergroup,
      const hir::CovergroupDecl& code,
      const StructuralScopeLowerer* declaring_scope);

  // Settles the class's shape. `declarer_storage` is where what declares the
  // covergroup keeps what is one per type, none where the covergroup is one
  // type for the whole program and its class keeps that itself. `type_event`
  // is where a scope declaring it keeps the event its blocks trigger for the
  // type, for one sampled at the blocks of an instance.
  void DeclareShape(
      const std::optional<StaticStorageOwner>& declarer_storage,
      std::optional<StaticStorageHome> type_event);

  // Adds to `triggers` what each block the covergroup is sampled at owes the
  // event kept for its type, for one sampled at blocks no object embedding it
  // owns (LRM 19.3).
  void AddTypeBlockEvents(BlockEventTriggers& triggers) const;

  // Writes every body of the class and commits it to the unit, bringing up
  // what the class keeps for its type where `bring_up` brings up the rest of
  // what replicates the covergroup's declaration. Each body holding what is not
  // yet supported is reported into the unit and the others are still written;
  // then the class is not committed. `holder` is where the class's code goes
  // where it is reached through what declares the covergroup, none where the
  // class holds it.
  void PopulateBodies(
      const WalkFrame& declaring_frame, const StorageBringUp& bring_up,
      const std::optional<CodeHolder>& holder);

  // Keeps what every sampled value function in the covergroup's expressions
  // keeps (LRM 16.9.3), as `KeepSampledHistories` keeps a body's, in the
  // processes of whatever keeps what is one per type of it: the instance of the
  // scope declaring it, each run-time class of the class embedding it, or the
  // namespace declaring it.
  [[nodiscard]] auto KeepSampledHistories(
      const WalkFrame& ctor_frame, ClockingEventProcesses& processes,
      const WalkFrame& activate_frame) const
      -> std::vector<diag::Result<mir::Stmt>>;

 private:
  UnitLowerer* unit_lowerer_;
  hir::CovergroupId covergroup_;
  const hir::CovergroupDecl* decl_;
  const StructuralScopeLowerer* declaring_scope_;
  mir::ClassId class_id_;
  std::optional<StaticStorageHome> type_event_;
  // Where the record of the covergroup's type is kept (LRM 19.11.3).
  StaticStorageHome type_record_;
  DeclaredScopes scopes_;
  // The cells the covergroup's expressions keep past an evaluation: what each
  // sampled value function in them keeps of its operand.
  StaticCellBindings statics_;
};

// An operation of the class a covergroup is written as, besides its
// constructor: where it stands among the callables the class took, the name
// the class gives it, and whether it runs on an object or on the type.
struct CovergroupOperation {
  mir::CallableOrdinal position;
  std::string_view name;
  CallableForm form;
};

// Those operations, in the order the class takes them.
[[nodiscard]] auto CovergroupOperations() -> std::array<CovergroupOperation, 4>;

// Whether a class embeds `covergroup` (LRM 19.4), so it is lowered with that
// class rather than as a declaration of the scope the class stands in.
[[nodiscard]] auto IsEmbeddedInAClass(
    const UnitLowerer& unit_lowerer, hir::CovergroupId covergroup) -> bool;

// What declares `covergroup`, where that tells its type from others (LRM 6.22,
// 8.25), as the covergroup's declaration and that of the class embedding it
// state to every unit naming it: an object of the class it is written as
// records the declarer, and each type-associated body of that class is handed
// it. None where the covergroup is one type for the whole program.
[[nodiscard]] auto DeclarerKindOf(
    const UnitLowerer& unit_lowerer, hir::CovergroupId covergroup)
    -> std::optional<DeclarerKind>;

// The type that declarer is recorded and handed as.
[[nodiscard]] auto DeclarerTypeOf(
    const UnitLowerer& unit_lowerer, hir::CovergroupId covergroup)
    -> std::optional<mir::TypeId>;

// What the code of `operation`, a callable of the class the covergroup
// `covergroup` is written as, takes and answers, read off what the unit
// published of the covergroup alone: the code is compiled only by a body whose
// construction built the scope declaring the covergroup, and what it takes is
// the same to every body naming the covergroup.
[[nodiscard]] auto CovergroupOperationPrototype(
    UnitLowerer& unit_lowerer, hir::CovergroupId covergroup,
    mir::CallableId operation) -> mir::CallableCode;

// The class the covergroup `covergroup`, one whose declarer holds its code, is
// written as, as every body naming it states it: its layout and an entry for
// each of its operations, read off what the unit published of it, so a body
// whose construction did not build the scope declaring it (LRM 27.5) states it
// alike.
[[nodiscard]] auto StateCovergroupClassFromDeclaration(
    UnitLowerer& unit_lowerer, hir::CovergroupId covergroup) -> mir::Class;

// The behavior the class embedding `first`, the first covergroup of a lineage,
// makes it by, as a call through an object of that class and an override name
// it.
[[nodiscard]] auto FactorySlot(
    const UnitLowerer& unit_lowerer, hir::CovergroupId first)
    -> mir::VirtualSlot;

// The body of that method, of the class whose shape is `shape`: it makes the
// covergroup's instance with the object as the embedding one and the arguments
// it is handed, and answers it as the first covergroup of the lineage, whose
// variable every class of the lineage names (LRM 19.4.1).
[[nodiscard]] auto LowerCovergroupFactory(
    UnitLowerer& unit_lowerer, const WalkFrame& owner, const ClassShape& shape,
    hir::CovergroupId covergroup, const hir::CovergroupDecl& decl)
    -> diag::Result<mir::CallableCode>;

// The triggers each block of a class's methods owes the covergroups the class
// embeds that are sampled at it (LRM 19.3), added to `triggers`: the event of
// the record of each instance a property of the object holds. `replicating`
// is the scope replicating the class, whose code the covergroups' is.
void AddEmbeddedBlockEvents(
    UnitLowerer& unit_lowerer, hir::ClassId embedding,
    const hir::StructuralScope& replicating, BlockEventTriggers& triggers);

// LRM 19.3 `new` of a covergroup: the first covergroup of a lineage a class
// embeds made by the embedding object's method, which a class extending the
// embedding one overrides (LRM 19.4.1), and any other by its class's
// construction.
auto LowerCovergroupNewExpr(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::CovergroupNewExpr& created, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;

// A covergroup's built-in method (LRM 19.8): `sample` of the instance, and the
// rest the coverage library's, of the instance's record, of an item's library
// object, or of the type's record.
auto LowerCovergroupMethodCallExpr(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::CovergroupMethodCallExpr& call) -> diag::Result<mir::Expr>;

// The options an `option` or a `type_option` names (LRM 19.7, 19.10): the
// structure the coverage library keeps for the instance, the item or the type,
// read and written in place.
auto CovergroupOptionsPath(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::CovergroupOptionsExpr& options) -> diag::Result<AccessPath>;

// A coverage database function (LRM 19.9): the coverage library's function of
// the same name.
auto LowerCoverageDatabaseCall(
    ExprLowerer& lowerer, const WalkFrame& frame,
    support::CoverageDatabaseCall database, const hir::CallExpr& call)
    -> diag::Result<mir::Expr>;

// Triggers `triggers`, appending to the block `frame` is writing.
void AppendBlockEventTriggers(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    std::span<const BlockEventTrigger> triggers);

}  // namespace lyra::lowering::hir_to_mir
