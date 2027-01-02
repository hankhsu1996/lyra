#pragma once

#include <cstdint>
#include <deque>
#include <map>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/base/time.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/clocking_block_id.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/hir/elaboration_constant_id.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_hops.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/class_decl_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/declared_callable.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/design_root_inputs.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/scope_table.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::hir_to_mir {

class ClockingEventProcesses;
class SampledPlaces;
class StructuralScopeLowerer;

// Where the object an entry makes takes its construction table from: supplied
// by whoever asks for the object, or a constant the unit states of itself.
struct ConstructionTableSupplied {};
using ConstructionTableSource =
    std::variant<ConstructionTableSupplied, mir::ConstantRef>;

// A value whoever builds a scope hands it: the declaration it fills, and the
// type the constructor takes it as.
struct ConstructionValue {
  hir::StructuralDataObjectId declared;
  mir::TypeId type;
};

// A value construction handed the scope, and the constructor's parameter
// holding it.
struct SuppliedLocal {
  ConstructionValue value;
  mir::LocalId local;
};

// Where the lowering of a scope writes into each of the four bodies the run
// drives the scope's object through, in the order they run, each for the whole
// tree before the next: its constructor, its Resolve and Initialize steps, and
// the activation of its executions.
struct ScopeBodyFrames {
  WalkFrame ctor;
  WalkFrame resolve;
  WalkFrame init;
  WalkFrame activate;

  // The same bodies, where what is written comes of the source at `span`.
  [[nodiscard]] auto WithSpan(source::SpanId span) const -> ScopeBodyFrames {
    return ScopeBodyFrames{
        .ctor = ctor.WithSpan(span),
        .resolve = resolve.WithSpan(span),
        .init = init.WithSpan(span),
        .activate = activate.WithSpan(span)};
  }

  // Where storage the scope keeps is brought up.
  [[nodiscard]] auto Storage() const -> StorageBringUp {
    return StorageBringUp{.construct = ctor, .resolve = resolve, .value = init};
  }
};

// A route made only of parent edges within this unit, `hops` of them. Every
// scope it passes encloses the reader and so exists whenever the reader does,
// which leaves nothing about it to settle: it is walked where it is used.
struct ClimbedRoute {
  hir::StructuralHops hops;
};

// A route that descends into a scope or crosses into another unit, which may
// reach something not built yet, not selected, or answered only by the
// runtime. It is walked once the tree is whole, and what it reached is kept in
// `slot`, a member of the reader's own class.
struct StoredRoute {
  mir::FieldId slot;
};

// How a route is reached from its reader.
using RouteReach = std::variant<ClimbedRoute, StoredRoute>;

// What the outputs onto one variable share, of any block of the scope, to put
// onto it, once each Re-NBA pass driving it has run, the one value the pass's
// drives left (LRM 14.16.2): whether the end of the running pass already does
// so, and the event the pass's drives wait for to write the driving variable,
// which that end triggers once the variable holds what the signal does.
struct PassCommitFields {
  mir::ClassFieldTarget kept;
  mir::ClassFieldTarget applying;
};

// What one clockvar of a clocking block keeps that the scope publishes nothing
// of. An input skewed by a delay reads `copy`, its signal kept that far behind
// (LRM 14.13); an output is landed by the method `landing` (LRM 14.16), and one
// whose signal is a variable keeps `commit`.
struct ClockvarFields {
  std::optional<mir::ClassFieldTarget> copy;
  std::optional<mir::CallableId> landing;
  std::optional<PassCommitFields> commit;
};

// What a clocking block keeps that nothing outside the scope names (LRM 14.13,
// 14.16): an event triggered at each occurrence of its clocking event, which a
// drive matures by, and each clockvar's own.
struct ClockingFields {
  mir::ClassFieldTarget occurrence;
  base::Translation<hir::ClockvarId, ClockvarFields> clockvars;
};

// The member an interface port of a scope became: which of the members the
// scope published it is, by which the scope around it knows the port, and the
// field.
struct InterfacePortMember {
  hir::PublishedMemberId published;
  mir::ClassFieldTarget field;
};

// An input of one of a scope's clocking blocks.
struct ClockingInputRef {
  hir::ClockingBlockId block;
  hir::ClockvarId clockvar;
};

// For each signal of `scope` an input of one of its clocking blocks samples
// (LRM 14.13), that input, the first the scope declares where several do. A
// clockvar names the signal it samples and a signal names no clockvar, so a
// read of a signal finds its input here.
[[nodiscard]] auto ClockingInputsBySignal(const hir::StructuralScope& scope)
    -> std::map<hir::StructuralDataObjectId, ClockingInputRef>;

// `frame` where a data object's initializer is written: the scope's own, or
// the block or subroutine of `scopes` a body writes it in, whose name a
// construct in the initializer reports (LRM 21.2.1.5).
[[nodiscard]] inline auto LexicalScopeFrame(
    const WalkFrame& frame, const DeclaredScopes& scopes,
    const hir::StructuralDataObjectDecl& decl) -> WalkFrame {
  if (!decl.lexical_scope.has_value()) return frame;
  return frame.WithScopeName(scopes.Get(*decl.lexical_scope).name);
}

// Lowers one HIR structural scope into one MIR class, in two passes over the
// unit's scopes: the first settles what every scope declares, the second lowers
// every body against those. Two, because a body may name any peer's
// declaration while no declaration names a body. A block body is lowered once
// whichever objects build it, and reaches the scopes around it only through
// what each published, so its lowering stands on those published classes. The
// class being built is not held here -- a body
// reaches it down the walk, like everything else that changes as the walk
// moves.
class StructuralScopeLowerer {
 public:
  StructuralScopeLowerer(
      UnitLowerer& unit_lowerer, const hir::StructuralScope& hir_scope,
      std::optional<DesignRootInputs> design_root = std::nullopt)
      : owner_(&unit_lowerer),
        hir_scope_(&hir_scope),
        clocking_inputs_by_signal_(ClockingInputsBySignal(hir_scope)),
        design_root_(std::move(design_root)) {
  }

  // The lowering of a unit's scopes: the root scope's, and each block body's,
  // by the body's id.
  struct Tree {
    std::unique_ptr<StructuralScopeLowerer> root;
    std::vector<std::unique_ptr<StructuralScopeLowerer>> blocks;
  };

  // The lowering of the unit's root scope and of every block body the unit
  // holds, each taking the identity of the class its unit published of it as
  // it is built -- which is before any type translates, since a type may name
  // one.
  [[nodiscard]] static auto ForRoot(
      UnitLowerer& unit_lowerer, const hir::StructuralScope& root_scope,
      std::optional<DesignRootInputs> design_root) -> Tree;

  // Mints this class's identity, builds its structural shape, and publishes
  // the shape so peer body lowering can query it.
  auto DeclareShape() -> diag::Result<mir::ClassId>;

  // The class the unit published of the object this scope is.
  [[nodiscard]] auto PublishedClassId() const -> mir::ClassId {
    return published_class_id_;
  }

  // Settles every class `unit_lowerer`'s unit published of its scopes: its
  // published members, and a virtual method per published subroutine, which
  // each class realizing it overrides.
  static void DefinePublishedClasses(UnitLowerer& unit_lowerer);

  // The member the generate `generate` holds what it built in.
  [[nodiscard]] auto GenerateHandle(hir::GenerateId generate) const
      -> const mir::ClassFieldTarget& {
    return generate_handles_.Get(generate);
  }

  // Publishes the body that makes a block of the block body this scope is: it
  // takes where the block hangs, what the block adds to a hierarchical name,
  // the construction table it is built with and the index it is handed, if a
  // loop's, at the type every block entry of the generate has, and builds the
  // block with them (LRM 23.6, 27.4).
  [[nodiscard]] auto PublishBlockEntry() const -> mir::CallableId;

  // The values whoever builds this scope hands it, in the order they are
  // handed.
  [[nodiscard]] auto ConstructionValues() const
      -> std::span<const ConstructionValue> {
    return construction_values_;
  }

  // Lowers every body and every install statement against the already-
  // published shape, and commits the composed class to the compilation unit.
  // A body holding what is not yet supported is reported and left out, and
  // the rest are still lowered; the class is then not committed.
  void PopulateBodies();

  // The lowering of the expressions this scope is written with outside its
  // bodies: a declaration's initializer, a connection, the value of a
  // continuous assignment. Each piece of such code takes one of its own, since
  // a variable an expression declares for itself is bound in the piece that
  // holds it.
  [[nodiscard]] auto Expressions() const -> ExprLowerer;

  [[nodiscard]] auto Owner() const -> UnitLowerer& {
    return *owner_;
  }

  // Reports what a body of this scope, or a connection or a route it installs,
  // holds that is not yet supported.
  void Refuse(diag::Diagnostic refused);

  [[nodiscard]] auto HirScope() const -> const hir::StructuralScope& {
    return *hir_scope_;
  }

  // Where the object the unit's object entry makes takes its construction
  // table from: handed in by whoever asks for the object, or, for the design
  // root, which nothing instantiates (LRM 23.3.1), the table the root states
  // of itself. Settled once the bodies are populated.
  [[nodiscard]] auto ConstructionTable() const
      -> const ConstructionTableSource& {
    return construction_table_;
  }

  // The record of each scope this scope declares, stated with its class.
  [[nodiscard]] auto DeclaredScopeRecords() const -> const ScopeTable& {
    return declared_scope_records_;
  }

  // The scope's time unit (LRM 3.14.2), which a time query scales its result
  // to.
  [[nodiscard]] auto Resolution() const -> TimeResolution {
    return hir_scope_->time_resolution;
  }

  // The HIR declaration of a subroutine this scope declares. It is complete
  // before any body is lowered, so a call can read a peer's formals even when
  // the peer's MIR declaration is not yet built (forward / mutual reference,
  // LRM 13.7). The desugar reads the formals' directions and types from here.
  [[nodiscard]] auto LookupHirSubroutine(hir::StructuralSubroutineId id) const
      -> const hir::SubroutineDecl& {
    return hir_scope_->structural_subroutines.Get(id);
  }

  // How each of this scope's routes, of every use, is reached from it.
  [[nodiscard]] auto ReachOf(hir::RoutedValueRefId hir_id) const
      -> const RouteReach& {
    return value_reaches_.Get(hir_id);
  }
  [[nodiscard]] auto ReachOf(hir::RoutedObjectRefId hir_id) const
      -> const RouteReach& {
    return object_reaches_.Get(hir_id);
  }
  [[nodiscard]] auto ReachOf(hir::RoutedDisableTargetRefId hir_id) const
      -> const RouteReach& {
    return disable_target_reaches_.Get(hir_id);
  }

  // What a route ends at, as the reader at `frame` reaches it -- a borrowed
  // pointer to it: the route walked there, or the slot it was kept in. Appends
  // to `frame.current_block`. A value is read through an endpoint instead,
  // which also knows what kind of member the route ends at.
  [[nodiscard]] auto RouteEnd(
      const WalkFrame& frame, hir::RoutedObjectRefId id) const -> mir::ExprId;
  [[nodiscard]] auto RouteEnd(
      const WalkFrame& frame, hir::RoutedDisableTargetRefId id) const
      -> mir::ExprId;

  // The run-time class at `slot`, one this scope's instance loaded as the
  // design resolved (LRM 6.22, 8.25), read where the reader at `frame` stands
  // on the instance. Appends to `frame.current_block`.
  [[nodiscard]] auto ScopeRunTimeClass(
      const WalkFrame& frame, hir::RunTimeClassSlotId slot) const
      -> mir::ExprId;

  // The value elaboration settled for `constant` in the object the reader at
  // `frame` stands on, read from the member its constructor put it in.
  // Appends to `frame.current_block`.
  [[nodiscard]] auto ElaborationConstant(
      const WalkFrame& frame, hir::ElaborationConstantId constant) const
      -> mir::Expr;

  // The member the object the reader at `frame` stands on keeps the number
  // `derived` in, a machine integer its constructor computed, as a place, and
  // the number read from it. Each appends to `frame.current_block`.
  [[nodiscard]] auto DerivedPositionPlace(
      const WalkFrame& frame, hir::DerivedPositionId derived) const
      -> mir::ExprId;
  [[nodiscard]] auto DerivedPosition(
      const WalkFrame& frame, hir::DerivedPositionId derived) const
      -> mir::ExprId;

  // What a clocking block this scope declares keeps that the scope publishes
  // nothing of.
  [[nodiscard]] auto ClockingFieldsOf(hir::ClockingBlockId id) const
      -> const ClockingFields& {
    return clocking_fields_.Get(id);
  }

  // The input of a clocking block this scope declares that samples `signal`,
  // where one does.
  [[nodiscard]] auto ClockingInputSampling(hir::StructuralDataObjectId signal)
      const -> std::optional<ClockingInputRef> {
    const auto found = clocking_inputs_by_signal_.find(signal);
    if (found == clocking_inputs_by_signal_.end()) return std::nullopt;
    return found->second;
  }

  // The method landing the drives of one clocking output this scope declares
  // (LRM 14.16), and the call naming it on this scope's own object.
  [[nodiscard]] auto ClockingLandingCallable(
      hir::ClockingOutputLanding landing) const -> mir::CallableId {
    const std::optional<mir::CallableId>& callable =
        clocking_fields_.Get(landing.block)
            .clockvars.Get(landing.clockvar)
            .landing;
    if (!callable.has_value()) {
      throw InternalError(
          "ClockingLandingCallable: every clocking output a scope declares is "
          "landed by a method of it");
    }
    return *callable;
  }
  [[nodiscard]] auto TranslateClockingLanding(
      hir::ClockingOutputLanding landing) const -> mir::Direct {
    return mir::Direct{
        .target =
            mir::CallableTarget{.callable = ClockingLandingCallable(landing)}};
  }

  // The MIR field a structural data object of this scope became: a field of
  // the published class where the unit published it, and of this scope's own
  // class otherwise.
  [[nodiscard]] auto TranslateStructuralDataObject(
      hir::StructuralDataObjectId hir_id) const -> mir::ClassFieldTarget {
    return data_object_fields_.Get(hir_id);
  }

  // The member an interface port of this scope became.
  [[nodiscard]] auto TranslateInterfacePort(hir::InterfacePortId hir_id) const
      -> const InterfacePortMember& {
    return interface_port_members_.Get(hir_id);
  }

  // Registry identity of the class this scope lowers to.
  [[nodiscard]] auto ClassId() const -> mir::ClassId {
    return class_id_;
  }

  // What each of this scope's procedural scopes owns at run time.
  [[nodiscard]] auto Scopes() const -> const DeclaredScopes& {
    return scopes_;
  }

  // The field carrying what a `disable` naming one of this scope's procedural
  // scopes terminates (LRM 9.6.2). A scope of the design hierarchy is
  // replicated with its instance, so the cell is a field of this scope's
  // object and a referrer standing on this object is already standing on it.
  [[nodiscard]] auto DisableTargetField(hir::ProceduralScopeId scope) const
      -> mir::ClassFieldTarget {
    const std::optional<StaticStorageHome>& home =
        scopes_.Get(scope).disable_target;
    if (!home.has_value()) {
      throw InternalError(
          "StructuralScopeLowerer::DisableTargetField: the scope owns no "
          "disable target, so the source named it nothing and no name could "
          "have reached it -- please report this as a bug");
    }
    return std::get<InstanceFieldHome>(*home).field;
  }

  // The call target a subroutine this scope declares resolves to: the callable
  // this scope's class took for it.
  [[nodiscard]] auto TranslateStructuralSubroutine(
      hir::StructuralSubroutineId hir_id) const -> mir::Direct {
    return mir::Direct{
        .target = mir::CallableTarget{
            .callable = declared_subroutines_.Get(hir_id).callable}};
  }

  // The MIR field one instance member became. A declaration is one field
  // whatever its multiplicity: what it holds is a handle for a single instance
  // and a sequence of them for an array, which is what the field's type states.
  [[nodiscard]] auto InstanceMemberField(hir::InstanceMemberId hir_id) const
      -> mir::ClassFieldTarget {
    return instance_member_fields_.Get(hir_id);
  }

 private:
  // The lowering of `hir_scope`, taking the identity of the class its unit
  // published of it.
  [[nodiscard]] static auto LoweringOf(
      UnitLowerer& unit_lowerer, const hir::StructuralScope& hir_scope,
      std::optional<DesignRootInputs> design_root)
      -> std::unique_ptr<StructuralScopeLowerer>;

  // Gives the cell the data object `id` declares its declared representation
  // and its type's value, in the constructor. What elaboration settles is read
  // that early -- a block's own declarations and connections are written in
  // terms of the index it stands at, and the loop advances that index as it
  // builds (LRM 27.4) -- and whatever names a variable from elsewhere is bound
  // before any value is assigned.
  void InstallDataObject(
      const WalkFrame& ctor_frame, hir::StructuralDataObjectId id) const;
  // Stores `value` into the cell the data object `id` declares, where `frame`
  // writes.
  void StoreInto(
      const WalkFrame& frame, hir::StructuralDataObjectId id,
      mir::Expr value) const;

  // The steps of lowering the scope's bodies, each writing into the bodies it
  // is handed. A step holding what is not yet supported reports it and goes on.
  //
  // What elaboration settled for the object, put in its members out of the
  // table its constructor is handed.
  void FillElaboratedSlots(const WalkFrame& ctor_frame) const;
  // The values the object holds before any other is settled: each genvar's, and
  // that of each variable a continuous assignment drives.
  void InstallOwnValues(const WalkFrame& ctor_frame) const;
  // What construction supplied, and every constant the scope settles from it.
  void SettleConstants(
      const WalkFrame& ctor_frame, std::span<const SuppliedLocal> supplied);
  // Each number of a part the scope's code names that differs between its
  // objects.
  void DerivePositions(const WalkFrame& ctor_frame);
  // The variables and nets the scope declares.
  void BringUpDataObjects(const ScopeBodyFrames& frames);
  // What every namespace of the design owns, for the design root.
  void BringUpNamespaces(const ScopeBodyFrames& frames) const;
  // The scope's subroutines, each named in `mir_class`.
  void LowerSubroutines(const ScopeBodyFrames& frames, mir::Class& mir_class);
  // Where the object keeps what a definer of each subroutine the scope leaves
  // to a connected module hands it, and the method taking it.
  void BringUpExterns(const WalkFrame& ctor_frame) const;
  // The scope's procedures.
  void LowerProcesses(
      const ScopeBodyFrames& frames, ClockingEventProcesses& clocked);
  // Each run-time class a body of the instance names.
  void LoadRunTimeClasses(const WalkFrame& resolve_frame) const;
  // The continuous assignments and the gate instances.
  void LowerDrivers(const ScopeBodyFrames& frames);
  // The concurrent assertions the scope declares.
  void LowerConcurrentAssertions(
      const ScopeBodyFrames& frames, ClockingEventProcesses& clocked);
  // What the sampled value functions of the scope and of its bodies read, once
  // every body is lowered.
  void KeepSampledValues(
      const ScopeBodyFrames& frames, ClockingEventProcesses& clocked,
      const SampledPlaces& sampled_places);
  // The entry of each subroutine the scope exports to foreign code, under the
  // name it is exported by.
  [[nodiscard]] auto ExportSubroutines(const WalkFrame& ctor_frame) const
      -> std::vector<mir::NamedCallable>;

  UnitLowerer* owner_;
  const hir::StructuralScope* hir_scope_;
  // Whether a body of this scope was refused, which leaves the class it makes
  // up short of that body.
  bool refused_ = false;
  std::map<hir::StructuralDataObjectId, ClockingInputRef>
      clocking_inputs_by_signal_;
  // The classes the unit published of the scopes standing around this one,
  // outermost first: none for the unit's own scope.
  std::vector<mir::ClassId> published_around_;
  // Present only on the design root's own scope, the sole scope whose
  // elaboration spans the whole design: it brings up every namespace and
  // states every specialization's construction table as constants of its
  // class.
  std::optional<DesignRootInputs> design_root_;
  ConstructionTableSource construction_table_ = ConstructionTableSupplied{};
  base::Translation<hir::StructuralDataObjectId, mir::ClassFieldTarget>
      data_object_fields_;
  // The value each variable a continuous assignment drives holds of its own
  // (LRM 10.3.2, 23.3.3): a variable of its type nothing outside the scope
  // names, which its member names until the assignment's turn, and which an
  // assignment computing its value writes.
  std::map<hir::StructuralDataObjectId, mir::FieldId> own_values_;
  // Where the sampled value functions among this scope's own expressions keep
  // the pieces of their operands (LRM 16.9.3): fields of the instance, which
  // the reads and the scope's own activation reach with no hop, since the call
  // and its storage are the same scope's.
  KeptHistories kept_histories_;
  base::Translation<hir::ClockingBlockId, ClockingFields> clocking_fields_;
  base::Translation<hir::InterfacePortId, InterfacePortMember>
      interface_port_members_;
  base::Translation<hir::RoutedValueRefId, RouteReach> value_reaches_;
  base::Translation<hir::RoutedObjectRefId, RouteReach> object_reaches_;
  base::Translation<hir::RoutedDisableTargetRefId, RouteReach>
      disable_target_reaches_;
  // The member of the instance keeping each run-time class it loads as the
  // design resolves, which every body naming that class reads.
  base::Translation<hir::RunTimeClassSlotId, mir::FieldId> run_time_classes_;
  // The member of the instance each elaboration constant of its code is kept
  // in, which its constructor fills from the table it is handed.
  base::Translation<hir::ElaborationConstantId, mir::FieldId>
      elaboration_constants_;
  // The member of the instance each number of a part its code names that the
  // scope derives is kept in, which its constructor computes.
  base::Translation<hir::DerivedPositionId, mir::FieldId> derived_positions_;
  // The member each generate construct holds what it built in: the block it
  // built, or for a loop its blocks by the value each one's index stood at.
  // Either holds the base every scope extends, because which body a block was
  // built as is the object's, and a step reaching one views it as the class
  // its scope published.
  base::Translation<hir::GenerateId, mir::ClassFieldTarget> generate_handles_;
  base::Translation<hir::InstanceMemberId, mir::ClassFieldTarget>
      instance_member_fields_;
  DeclaredScopes scopes_;
  base::Translation<hir::StructuralSubroutineId, DeclaredCallable>
      declared_subroutines_;
  // A process is anonymous (LRM 9.2), so nothing can name it early and it takes
  // no callable identity: its answer is storage alone, where a subroutine's is
  // a whole declared callable.
  base::Translation<hir::ProcessId, StaticCellBindings>
      process_static_bindings_;
  // The same for a concurrent assertion's action block, whose block-local
  // variables are static by default as any procedure's are (LRM 6.21).
  base::Translation<hir::ConcurrentAssertionId, StaticCellBindings>
      assertion_static_bindings_;
  mir::ClassId class_id_{};
  // The member this scope's object keeps the object of the scope around it in,
  // for a block of a generate construct: the scope around it builds it and
  // hands it itself, which never changes after, as an inner class keeps its
  // enclosing instance. So a name declared out there is reached by reading this
  // member, once per scope climbed. Absent for a unit's own scope, which no
  // scope of its unit encloses.
  std::optional<mir::ClassFieldTarget> enclosing_;
  // Each is a constructor parameter after the prefix every scope takes, and is
  // filled from it before anything the construction does can read it.
  std::vector<ConstructionValue> construction_values_;
  ScopeTable declared_scope_records_;
  // What the unit published of the object this scope is -- an instance of the
  // unit, or a generate block inside one: what it published as its first
  // fields, in the order the signature states them, and a virtual method per
  // published subroutine, which the class above overrides. The class above
  // extends it with everything the lowering adds. A referrer compiles against
  // this one and holds nothing else, so what the unit adds while lowering its
  // bodies moves no field a referrer reads.
  mir::ClassId published_class_id_{};
  // For each subroutine the scope leaves to a connected module, where the
  // object keeps what a definer hands it, and the method taking it.
  struct ExternRealization {
    mir::FieldId field;
    mir::CallableId bind;
  };
  std::vector<ExternRealization> extern_realizations_;
  // The classes this scope replicates: those it declares (LRM 23.9), and the
  // specializations of a generic on one (LRM 8.25), each a type of this scope's
  // instance (LRM 6.22). So the scope both settles its shape and lowers its
  // bodies -- which is what gives a class body the reach a process of the scope
  // has, and the instance to record.
  std::vector<ClassDeclLowerer> class_lowerers_;
  std::deque<CovergroupLowerer> covergroup_lowerers_;
};

// The storage one class property access reaches, over `receiver` (LRM 8.4).
// Where the walk reads sampled values, it is what the property held in the
// Preponed region (LRM 16.5.1), which the object keeps apart from the property
// once the time slot writes it, so the read goes through a reference to it and
// states the property to the class whose body reads it, whose objects keep it.
// Such a read names a property of the object the body runs on, since the front
// end refuses one through any other handle (LRM 16.6). No read reaches a
// property at an earlier tick: the front end refuses a past or value change
// sampled value of one (LRM 16.6, 16.9.3).
auto BuildClassPropertyAccess(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ExprId receiver,
    const hir::ClassPropertyTarget& target, mir::TypeId reached) -> mir::Expr;

// The type `field` was declared with: read off its class's shape, which is
// settled before any body lowers, for a class this unit defines, and off the
// declaration of one another unit defines.
[[nodiscard]] inline auto FieldTypeOf(
    const UnitLowerer& unit_lowerer, const mir::ClassFieldTarget& field)
    -> mir::TypeId {
  if (mir::IsDefinedElsewhere(unit_lowerer.Unit(), field.owner)) {
    return unit_lowerer.Unit()
        .GetClass(field.owner)
        .fields.Get(field.slot)
        .type;
  }
  return unit_lowerer.GetClassShape(field.owner).fields.Get(field.slot).type;
}

// A value the walk has reached, and the type it has there.
struct ReachedObject {
  mir::ExprId expr;
  mir::TypeId type;
};

// Picks one object out of a value standing for several: one index per instance
// select (LRM 23.6), each taking a dimension off what the value holds. A select
// is resolved where the name is, so an index crosses as a constant rather than
// as a value the design computes, and a value standing for one object takes no
// select and comes back as it went in.
auto ApplyInstanceSelects(
    UnitLowerer& unit_lowerer, mir::Builder block, ReachedObject reached,
    std::span<const std::uint32_t> selects) -> ReachedObject;

// States, on each lexical scope of `declarations` that `declared` gives a
// target a disable of it ends (LRM 9.6.2), where that target lies: a field of
// each instance of the scope's class, or a variable of the program a namespace
// keeps. `scopes` holds each one's position among the lexical scopes.
void LocateDisableTargets(
    const ScopeTable& scopes, mir::ScopeDeclarations& declarations,
    const DeclaredScopes& declared);

// What the scope `lowerer` lowers describes of its declarations, stated in
// `declarations`. Each data object (LRM 21.7.1.2, 37.17, 37.28) is stated as
// its declaration states it, with where its value is found: where its storage
// lies and the bodies of its storage's type that a reader by name reaches that
// storage through, so a reader reads no storage itself and the unit compiles
// nothing for one data object alone, or, for a parameter every object holds
// alike, the value. Its type parameters, defparams and the parameters its
// instantiations assign are stated beside them. `scopes` holds the position
// among the lexical scopes of each procedural scope a declaration lies in, and
// the record of each instance the scope declares.
void DescribeScope(
    const StructuralScopeLowerer& lowerer, const ScopeTable& scopes,
    mir::ScopeDeclarations& declarations);

// What the source writes a procedure as, which a report on a counted run names
// it by: the construct, in the standard's words, the name the source gives it,
// empty where it gives none, and whether it runs to evaluate assertions. The
// unit states it as a constant every object running the procedure shares.
struct ProcedureDescription {
  std::string construct;
  std::string name;
  bool for_assertions = false;
};

// What the source writes `assertion` as, one that runs as executions of its
// own: a statement evaluating a property, with the statements it selects (LRM
// 16.14, 16.17), or a deferred immediate assertion outside procedural code (LRM
// 16.4.3). It is the statement, by its directive, and the name its label gives
// it (LRM 16.14, 39.3.2).
[[nodiscard]] auto DescriptionOf(const hir::ControlledAssertionDecl& assertion)
    -> ProcedureDescription;

// The call starting `started`, the coroutine a call of a closure answered,
// whose captures are the values it runs with, written into `frame`'s block:
// the statement a concurrent assertion's answer selects (LRM 16.14.1). The call
// names the scope; the instance whose text creates the execution, which holds
// the seeds LRM 18.14.1 splits its generator from and whose code it evaluates;
// and where and as what the source writes the assertion, which a counted run
// charges the statement's execution to.
[[nodiscard]] auto BuildAssertionActionStart(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ExprId started,
    source::SpanId written_at, const ProcedureDescription& described)
    -> mir::ExprId;
// The same for a statement that cannot stop: `lent`, a synchronous closure of
// it borrowed for the call, which calls it to its end.
[[nodiscard]] auto BuildAssertionActionCall(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ExprId lent,
    source::SpanId written_at, const ProcedureDescription& described)
    -> mir::ExprId;

// Hands `body`, called with `handed`, to the run in `activate_frame`'s block:
// a body keeping the histories that code of a namespace, or of one run-time
// class of a class a namespace holds, reads by one clocking event (LRM 16.9.3).
// It runs as a static process of the design root, which creates it and whose
// code it evaluates, since neither has an instance to run it (LRM 26.2).
// `written_at` is where the source writes the event.
void AppendDesignRootProcessRegistration(
    UnitLowerer& unit_lowerer, const WalkFrame& activate_frame,
    mir::CallableId body, std::vector<mir::ExprId> handed,
    source::SpanId written_at);

// The time unit and precision of the time scope a declaration in `declaring`
// lies in (LRM 3.14.2.2), or in the unit's own scope where `declaring` is
// none. A class or a covergroup is no time scope, so what its bodies wait for
// and report is read in the scope declaring it.
[[nodiscard]] auto TimeScopeOf(
    const UnitLowerer& unit_lowerer, const StructuralScopeLowerer* declaring)
    -> TimeResolution;

}  // namespace lyra::lowering::hir_to_mir
