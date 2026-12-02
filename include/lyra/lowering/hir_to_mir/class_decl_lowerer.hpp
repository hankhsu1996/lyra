#pragma once

#include <span>

#include "lyra/base/translation.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/class_id.hpp"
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
// (LRM 6.22), so the object records which instance it belongs to and its bodies
// name that scope's declarations the way a process of the scope does: the
// lowering runs against `declaring_scope`, and the object's creation records
// the instance. A class a namespace unit declares has no such scope, because
// nothing replicates it.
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
  // the class, which takes everything the class keeps for itself once that
  // scope replicates it. Null where no scope declares the class, which is a
  // namespace unit's, since nothing replicates it and it keeps its own cells.
  // `placed_statics` are the cells that scope's published class gives the
  // static properties, alike in every body realizing it.
  auto DeclareShape(
      ClassShape* declaring_shape,
      std::span<const PlacedProperty> placed_statics) -> diag::Result<void>;

  // Composes the class from the already-published shape plus every body,
  // and commits it to the compilation unit. Any cross-class query the
  // bodies make resolves against the unit's declarations, never against
  // another class's still-in-progress state.
  // `owner_bring_up` is where whatever replicates this class's declaration
  // brings its own storage up, which is where the class's type-associated cells
  // come up too: a structural scope's instance, once per instance, or the
  // namespace unit's two design-wide bodies -- either way each cell in place
  // before any initializer of the design runs (LRM 8.9, 10.5).
  auto PopulateBodies(WalkFrame declaring_frame, StorageBringUp owner_bring_up)
      -> diag::Result<void>;

 private:
  // What the class declares, which states what its bodies here compile against.
  [[nodiscard]] auto Declared() const -> const hir::ClassDeclaration&;

  // The frame a body of this class lowers under: the class as the write target,
  // standing where the scope that declares it stands, and the member of the
  // object holding the instance its outward references count from. A body the
  // instance is handed to instead reaches it through that parameter, which
  // binding its implicit parameters settles.
  [[nodiscard]] auto BodyFrame(
      const WalkFrame& declaring_frame, mir::Class& mir_class,
      ScopeChainNode& link) const -> WalkFrame;

  // Compiles into `compiled` what `randomize()` asks of the class (LRM 18.6),
  // each for the callable the class took for it.
  void DefineRandomizationHooks(
      const WalkFrame& declaring_frame, mir::Class& mir_class,
      const RandomizationHooks& hooks, CompiledClassCode& compiled) const;

  // Compiles into `compiled` what answers which instances an object of the
  // class is of (LRM 6.22, 8.26.2), each for the callable the class took for
  // it: the instance each interface class the declaration names reaches, from
  // the instance the class belongs to as the class's code reaches it, and the
  // body recording in a new object the instance it belongs to.
  void DefineInstanceBodies(
      const WalkFrame& declaring_frame, mir::Class& mir_class,
      CompiledClassCode& compiled) const;

  // The body handed a new object and the instance its class belongs to, run
  // before anything else on the object: it records the instance in the object
  // and hands the class this one extends, where that class belongs to one, the
  // instance it belongs to, reached from this class's as where the two are
  // written decides (LRM 6.22, 23.9). Every body run on the object, a base's
  // constructor's arguments and a default among them, may then read it (LRM
  // 8.7, 8.17).
  [[nodiscard]] auto DeclaringInstanceRecorderBody(
      const WalkFrame& declaring_frame, mir::Class& mir_class) const
      -> mir::CallableCode;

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
  DeclaredScopes scopes_;
};

}  // namespace lyra::lowering::hir_to_mir
