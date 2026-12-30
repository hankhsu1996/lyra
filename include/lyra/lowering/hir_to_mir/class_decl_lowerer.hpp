#pragma once

#include <deque>
#include <optional>
#include <vector>

#include "lyra/base/translation.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/sampled_places.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

class StructuralScopeLowerer;

// Lowers one HIR class declaration to its MIR object. A class is the same
// generic nominal object as a module or generate scope, differing in that it
// does not occupy the runtime object tree, is reached through a managed
// reference, and is built by `new`. Its properties become plain value-typed
// members -- not observable cells -- and their construction-time defaults are
// the body of its constructor. Its instance methods (LRM 8.6) are lowered as
// callables receiving the object handle as `self`. `object_type` is the
// interned object type that names the class, minted with its registry identity
// before type translation.
//
// A class declared in a structural scope is a type of that scope's instance
// (LRM 6.22), so the object records the run-time class it was made of, whose
// first instance is that scope's, and its bodies name that scope's
// declarations the way a process of the scope does: the lowering runs against
// `declaring_scope`. A class a namespace unit declares has no such scope,
// because nothing replicates it; where it is a specialization on a type of an
// instance (LRM 8.25) its objects still record a run-time class.
//
// The lowering runs in two stages. `DeclareShape` publishes the class's
// structural facts -- fields, method signatures, canonical dispatch role --
// so peers can query them by id while their own bodies lower. `PopulateBodies`
// then composes the executable `mir::Class`. The stages run independently
// per class; every class's shape is published before any body lowers, so a
// body's cross-class reference always resolves against a settled shape.
class ClassDeclLowerer {
 public:
  // `replicating` is the HIR scope holding the class's code, and the code of
  // every covergroup the class embeds.
  ClassDeclLowerer(
      UnitLowerer& unit_lowerer, const hir::ReplicatedClass& replicated,
      mir::ClassId class_id, mir::TypeId object_type,
      const hir::StructuralScope& replicating,
      const StructuralScopeLowerer* declaring_scope)
      : owner_(&unit_lowerer),
        hir_class_id_(replicated.id),
        class_id_(class_id),
        object_type_(object_type),
        hir_class_(&replicated.code),
        replicating_(&replicating),
        declaring_scope_(declaring_scope) {
  }

  // Settles this class's structural declaration so peer body lowering can read
  // every fact it might need -- the base reference, the field arena, each
  // method's dispatch role -- without waiting for any sibling class's body to
  // lower.
  // `declaring_shape` is the not-yet-published shape of the scope that declares
  // the class, which takes what the class's bodies keep for themselves once
  // that scope replicates it. Null where no scope declares the class, which is
  // a namespace unit's, since nothing replicates it and it keeps its own cells.
  auto DeclareShape(ClassShape* declaring_shape) -> diag::Result<void>;

  // Composes the class from the already-published shape plus every body,
  // and commits it to the compilation unit. Any cross-class query the
  // bodies make resolves against the unit's declarations, never against
  // another class's still-in-progress state.
  // `owner_bring_up` is where whatever replicates this class's declaration
  // brings its own storage up, which is where what the class's bodies keep for
  // the whole class comes up too, unless a run-time class keeps it: a
  // structural scope's instance, once per instance, or the namespace unit's two
  // design-wide bodies -- either way each cell in place before any initializer
  // of the design runs (LRM 8.9, 10.5). Each body holding what is not yet
  // supported is reported into the unit and the others are still lowered; then
  // the class is not committed.
  void PopulateBodies(WalkFrame declaring_frame, StorageBringUp owner_bring_up);

  // Keeps what every sampled value function in the class's methods, its
  // constructor and the initializers of its static properties keeps (LRM
  // 16.9.3), as `KeepSampledHistories` keeps a body's, in the processes of
  // whatever replicates the class's declaration: the instance of the scope
  // declaring it, whose names the class's bodies resolve in, or the namespace
  // declaring it. None where each run-time class keeps them.
  [[nodiscard]] auto KeepSampledHistories(
      const WalkFrame& ctor_frame, ClockingEventProcesses& processes,
      const WalkFrame& activate_frame) const
      -> std::vector<diag::Result<mir::Stmt>>;

 private:
  // What the class declares, which states what its bodies here compile against.
  [[nodiscard]] auto Declared() const -> const hir::ClassDeclaration&;

  // The frame a body of this class lowers under: the class as the write target,
  // standing where the scope that declares it stands, and, for a class of
  // instances, the member of the object recording the run-time class it was
  // made of and the class's depth in that one's lineage. At that depth the body
  // finds the run-time class it runs as, and through it the instance its
  // outward references count from. A body the run-time class is handed to
  // instead holds that parameter, which binding its implicit parameters
  // settles.
  [[nodiscard]] auto BodyFrame(
      const WalkFrame& declaring_frame, mir::Class& mir_class,
      ScopeChainNode& link) const -> WalkFrame;

  // Compiles into `compiled` what `randomize()` asks of the class (LRM 18.6),
  // each for the callable the class took for it.
  void DefineRandomizationHooks(
      const WalkFrame& declaring_frame, mir::Class& mir_class,
      const ClassObjectHooks& hooks, CompiledClassCode& compiled) const;

  // Compiles into `compiled` what a shallow copy of an object of the class asks
  // of it (LRM 8.12), each for the callable the class took for it: a new object
  // of the class, made with no constructor and no initializer run, written into
  // the handle the copy is handed; and the class's copy assignment, which
  // assigns each property the class declares what it holds in another object
  // of the class, after the class it extends assigns its own.
  void DefineCopy(
      const WalkFrame& declaring_frame, mir::Class& mir_class,
      const ClassObjectHooks& hooks, CompiledClassCode& compiled) const;

  // The body keeping, before a time slot first writes an object of the class,
  // what each property in `sampled` holds: those the class's own bodies read
  // the sampled value of (LRM 16.5.1).
  [[nodiscard]] auto SampledKeeping(
      const WalkFrame& declaring_frame, mir::Class& mir_class,
      const SampledProperties& sampled) const -> mir::CallableCode;

  // Compiles into `compiled` what the run does to each run-time class of the
  // class (LRM 6.22, 8.25), each for the callable the class took for it.
  // Linking one the run loads resolves each run-time class its own bodies name
  // and what it extends and each interface class it names (LRM 8.26.2);
  // preparing one makes the object holding its static properties, each cell as
  // its type starts (LRM 8.9); initializing it gives each the value its
  // declaration writes, before any procedure of the design starts (LRM 10.5).
  [[nodiscard]] auto DefineRunTimeClassBodies(
      const WalkFrame& declaring_frame, mir::Class& mir_class,
      CompiledClassCode& compiled) const -> diag::Result<void>;

  // The body the run calls on each run-time class of the class once every
  // initializer of the design has run, where the run-time class keeps what the
  // class's bodies keep: it starts the process of each clocking event those
  // bodies read a history by, handed the run-time class, arms the storage they
  // read the sampled value of, `sampled`, and fills each history (LRM 16.5.1,
  // 16.9.3).
  [[nodiscard]] auto Activation(
      const WalkFrame& declaring_frame, mir::Class& mir_class,
      const SampledPlaces& sampled) const -> diag::Result<mir::CallableCode>;

  // Keeps the histories `KeepSampledHistories` says, whatever keeps them.
  [[nodiscard]] auto KeepHistoriesOfBodies(
      const WalkFrame& ctor_frame, ClockingEventProcesses& processes,
      const WalkFrame& activate_frame) const
      -> std::vector<diag::Result<mir::Stmt>>;

  // Whether each run-time class keeps what the class's bodies keep for
  // themselves, as it keeps the static properties: one a namespace holds, which
  // replicates nothing of its own (LRM 8.25).
  [[nodiscard]] auto RunTimeClassKeepsBodyCells() const -> bool {
    return statics_class_.has_value() && declaring_scope_ == nullptr;
  }

  UnitLowerer* owner_;
  hir::ClassId hir_class_id_;
  mir::ClassId class_id_;
  mir::TypeId object_type_;
  const hir::ClassDecl* hir_class_;
  const hir::StructuralScope* replicating_;
  const StructuralScopeLowerer* declaring_scope_;

  // The cells each method keeps past a call, in the order the class lists
  // them.
  base::Translation<hir::MethodId, StaticCellBindings> method_statics_;
  StaticCellBindings ctor_static_bindings_;
  // What the sampled value functions in the initializers of the static
  // properties keep.
  KeptHistories static_init_histories_;
  DeclaredScopes scopes_;
  // The covergroups the class embeds.
  std::deque<CovergroupLowerer> embedded_covergroups_;
  // The class each run-time class makes the object holding its static
  // properties as, none for a class with no run-time class.
  std::optional<mir::ClassId> statics_class_;
};

}  // namespace lyra::lowering::hir_to_mir
