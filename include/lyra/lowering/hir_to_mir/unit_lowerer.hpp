#pragma once

#include <cstddef>
#include <cstdint>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/symbol_table.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/class_registry.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/field_id.hpp"
#include "lyra/hir/foreign_import_id.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/design_root_inputs.hpp"
#include "lyra/lowering/hir_to_mir/part_bodies.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/callable_ordinal.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/class_name.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/dpi_abi.hpp"
#include "lyra/support/imported_library_class.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/process_hints.hpp"

namespace lyra::lowering::hir_to_mir {

// Which callbacks the library makes on an object that a class that is no
// interface class answers with a body of its own: for `randomize()` (LRM
// 18.6), declaring its random variables, stating its constraints and naming the
// random objects its handles reach, which every such class does, and calling
// the `pre_randomize` and `post_randomize` it declares, where it declares one
// (LRM 18.6.2); and making a shallow copy of it (LRM 8.12), which every such
// class does. A class of this unit and one another unit published answer it
// alike.
[[nodiscard]] inline auto ClassObjectCallbacks(
    bool declares_pre_randomize, bool declares_post_randomize)
    -> std::vector<support::LibraryCallback> {
  std::vector<support::LibraryCallback> out{
      support::LibraryCallback::kClassRandVariables,
      support::LibraryCallback::kClassConstrain,
      support::LibraryCallback::kClassRandObjects};
  if (declares_pre_randomize) {
    out.push_back(support::LibraryCallback::kClassPreRandomize);
  }
  if (declares_post_randomize) {
    out.push_back(support::LibraryCallback::kClassPostRandomize);
  }
  out.push_back(support::LibraryCallback::kClassClone);
  return out;
}

// The bodies a class of this unit answers those callbacks with: those every
// class gives, of which a class extending another of the same unit calls the
// ones it extends by, and one calling each hook it declares; and the copy
// assignment its shallow copy runs on the object it makes (LRM 8.12).
struct ClassObjectHooks {
  // A hook calling a method the class declares: the hook's body, and the
  // method it calls.
  struct CallsDeclared {
    mir::CallableId body;
    hir::MethodId method;
  };

  mir::CallableId rand_variables;
  mir::CallableId constrain;
  mir::CallableId rand_objects;
  std::optional<CallsDeclared> pre_randomize;
  std::optional<CallsDeclared> post_randomize;
  mir::CallableId clone;
  mir::CallableId copy_assignment;

  // Each body, with the library callback it answers.
  [[nodiscard]] auto Callbacks() const
      -> std::vector<std::pair<mir::CallableId, support::LibraryCallback>> {
    std::vector<std::pair<mir::CallableId, support::LibraryCallback>> out;
    for (const support::LibraryCallback callback : ClassObjectCallbacks(
             pre_randomize.has_value(), post_randomize.has_value())) {
      out.emplace_back(BodyOf(callback), callback);
    }
    return out;
  }

  // The body the class answers `callback` with, one of those it answers.
  [[nodiscard]] auto BodyOf(support::LibraryCallback callback) const
      -> mir::CallableId {
    switch (callback) {
      case support::LibraryCallback::kClassRandVariables:
        return rand_variables;
      case support::LibraryCallback::kClassConstrain:
        return constrain;
      case support::LibraryCallback::kClassRandObjects:
        return rand_objects;
      case support::LibraryCallback::kClassPreRandomize:
        if (pre_randomize.has_value()) {
          return pre_randomize->body;
        }
        break;
      case support::LibraryCallback::kClassPostRandomize:
        if (post_randomize.has_value()) {
          return post_randomize->body;
        }
        break;
      case support::LibraryCallback::kClassClone:
        return clone;
      case support::LibraryCallback::kClassKeepSampled:
      case support::LibraryCallback::kScopeBindChildPorts:
      case support::LibraryCallback::kScopeResolve:
      case support::LibraryCallback::kScopeInitialize:
      case support::LibraryCallback::kScopeCreateProcesses:
        break;
    }
    throw InternalError(
        "ClassObjectHooks: a callback the class gives no body is asked for "
        "its body -- please report this as a bug");
  }
};

// One field of a class as every unit lays it out: the type it holds, and the
// name a referrer reaches it by, where the source declared one.
struct PublishedField {
  std::optional<std::string> name;
  mir::TypeId type;
};

// The field a property of a class is, named as the class declares it, and what
// answers the value it begins with where it does not begin as its type does.
struct PropertyField {
  std::string name;
  mir::TypeId type;
  std::optional<mir::CallableId> initializer = std::nullopt;
};

// The fields of an object of a class, as the class this unit defines and every
// unit declaring it lay them out: each property where the declaration places
// it, then, where the class keeps one, what the object records of where it was
// made -- the run-time class, kept by the first class of a lineage that has any
// (LRM 6.22, 8.25), or what declares a covergroup (LRM 19.3, 19.4). That comes
// after the properties, since what another unit counts a property's position
// out of is the properties alone.
struct ClassFields {
  std::vector<PropertyField> properties;
  std::optional<mir::TypeId> recorded;
};

// Places `fields` in the layout `slots` of an object, naming each property in
// `named`, as every unit declaring the class places them, so the slot answered
// for what the object records, where the class keeps something, is the one
// each of those units gives it.
auto LayOutClassFields(
    ClassFields fields, base::Arena<mir::FieldDecl, mir::FieldId>& slots,
    std::vector<mir::NamedField>& named) -> std::optional<mir::FieldId>;

// Whether an object of the class records the run-time class it was made of
// (LRM 6.22, 8.25): an interface class can have run-time classes too, but no
// object of its own to record one in (LRM 8.26).
[[nodiscard]] inline auto RecordsRunTimeClass(
    const hir::ClassDeclaration& declared) -> bool {
  return hir::HasRunTimeClass(declared) && !declared.is_interface_class;
}

// Whether the class extends one that has a run-time class, which is then of
// the same lineage of such classes, the object recording one run-time class for
// all of them (LRM 6.22, 8.25).
[[nodiscard]] inline auto ExtendsClassWithRunTimeClass(
    const hir::ClassRegistry& classes, const hir::ClassDeclaration& declared)
    -> bool {
  return declared.base.has_value() &&
         hir::HasRunTimeClass(classes.Declaration(*declared.base));
}

// Whether the class is the first of its lineage whose object records the
// run-time class it was made of: it declares the member holding it, which every
// class extending it has by inheritance.
[[nodiscard]] inline auto DeclaresRunTimeClassMember(
    const hir::ClassRegistry& classes, const hir::ClassDeclaration& declared)
    -> bool {
  return RecordsRunTimeClass(declared) &&
         !ExtendsClassWithRunTimeClass(classes, declared);
}

// The callables a class this unit declares has beyond the methods it
// declares, each at the position the declaration fixes after them, so every
// body states the class alike and a class extending it can name them: the
// bodies answering what `randomize()` and a shallow copy ask of it (LRM 18.6,
// 8.12), absent for an interface class, which has no object (LRM 8.26); the
// form a waited evaluation calls of each method with a body that a call hands
// a report (LRM 9.4.2), in method order; the form a constant function call
// runs of each static method one may call (LRM 13.4.3), in method order; for
// each property that is held to a bound from the object's creation on (LRM
// 7.10.5), in property order, what answers the value it begins with; and, for a
// class with run-time classes (LRM 6.22, 8.25), what the run calls on each --
// where the run loads it, linking it and making its static properties, which a
// run-time class the program states names a function for itself; giving them
// their declared values (LRM 10.5); and, where no instance does it for them,
// starting to keep what its bodies sample (LRM 16.5.1, 16.9.3).
struct ClassCallables {
  std::optional<ClassObjectHooks> hooks;
  std::vector<std::pair<hir::MethodId, mir::CallableId>> reporting_forms;
  std::vector<std::pair<hir::MethodId, mir::CallableId>> constant_forms;
  std::vector<std::pair<hir::FieldId, mir::CallableId>> property_initializers;
  std::optional<mir::CallableId> link;
  std::optional<mir::CallableId> prepare;
  std::optional<mir::CallableId> initialize;
  std::optional<mir::CallableId> activate;
};

// The field of a scope's published class each thing the scope published
// occupies: one per member, one per generate construct holding what it built,
// one per disable target holding what a `disable` of it ends, and for a
// generate block one holding the scope that built it.
struct PublishedScopeLayout {
  base::Translation<hir::PublishedMemberId, mir::FieldId> members;
  base::Translation<hir::PublishedLoopId, mir::FieldId> loops;
  base::Translation<hir::PublishedChoiceId, mir::FieldId> choices;
  base::Translation<hir::PublishedDisableTargetId, mir::FieldId>
      disable_targets;
  // A generate block's link to the scope that built it, held as the base
  // every scope extends: whichever body either is, a block reaches its
  // builder through this and views it as the class that scope published.
  std::optional<mir::FieldId> enclosing;
};

// What this unit knows of a scope class some unit published: the class, the
// type each of its fields holds, and where it placed each thing the scope
// published.
struct ScopeClassLayout {
  mir::ClassId cls;
  std::vector<mir::TypeId> field_types;
  PublishedScopeLayout published;
};

// A subroutine a scope published, as the class it published states it: the
// identifier a referrer spells it by, and what a call of it passes and yields.
struct PublishedSubroutine {
  std::string name;
  mir::CallableCode prototype;
};

// One operation of a class whose code is held apart from the class: the
// callable of the class it is, its construction among them, what it is called,
// and what its code takes and answers, read off the class's declaration. A
// method is called what the source calls it, and one the source declares no
// method for what no identifier spells (LRM 5.6): a keyword, or words apart by
// a space.
struct ClassOperation {
  mir::CallableId callable;
  std::string name;
  mir::CallableCode prototype;
};

// The virtual method introduced for one operation of a class whose code is held
// apart from it, its construction among them, whose owner names the class. What
// the operation does is the code of one body among several, so each body
// overrides the method with the code it compiled, and the class reaches it by
// dispatching on an object of that body's: for a class a scope declares, and
// the class a covergroup it declares is written as (LRM 6.22, 19.3), the
// instance its object belongs to, the method being one of the scope's published
// class; for a class of a specialization (LRM 8.25), the object its run-time
// class holds its static properties in, the method being one of that object's
// class. Which methods there are follows from the class's declaration alone, so
// every body stating the class states them alike.
struct ClassCodeSlot {
  mir::CallableId operation_of;
  mir::CallableId slot;
  // What the method is called, which names it where it is dispatched: the
  // class's path as an identity, since two classes of one scope may read alike
  // (LRM 5.6.1), and the operation, apart by a space, which no identifier
  // holds, so no subroutine the scope published shares it.
  std::string name;
  // What the operation's code takes and answers, read off the declaration;
  // the method takes the object it is dispatched on, then that.
  mir::CallableCode operation;
};

// The methods one class introduces for operations held apart, in the order it
// introduces them, and where the one for each operation stands among them.
struct IntroducedClassCode {
  std::vector<ClassCodeSlot> slots;
  std::map<mir::CallableId, std::size_t> by_operation;
};

// What the class a scope published states of one subroutine the scope leaves to
// a connected module to define (LRM 25.7), alike in the unit publishing it and
// in every unit reading the signature. `callback` is the abstract class a
// definition is handed over as, whose one method `invoked`, of the prototype
// `invoke`, takes what the subroutine takes; `bind` is the method of the
// published class a definer hands it to, taking a `handle` to it, and named
// apart by a space, which no identifier holds, so no subroutine the scope
// published shares it.
struct ExternBinding {
  mir::ClassId callback;
  mir::CallableId invoked;
  mir::CallableCode invoke;
  mir::CallableId bind;
  std::string bind_name;
  mir::CallableCode bind_prototype;
  mir::TypeId handle;
  hir::ExternForm form = hir::ExternForm::kExtern;
};

// A class this unit published of its scopes. Several scopes may be published
// as one class -- the bodies a generate block came out as at its several
// places (LRM 27.3) -- so what the signature fixes is held once: where it
// placed what was published, and each subroutine it published, in the order
// the signature gave them.
struct PublishedScope {
  ScopeClassLayout layout;
  base::Translation<hir::PublishedCallableId, PublishedSubroutine> subroutines;
};

// Lowers one HIR compilation unit into one MIR compilation unit, holding that
// unit as it is built along with everything the declaration stages settled
// about it. A body reads a peer's answer from here rather than from the
// lowering that produced it, which is what leaves the bodies free of any order
// among themselves. The finished unit is moved out, and nothing here points
// into it afterwards.
class UnitLowerer {
 public:
  UnitLowerer(
      const hir::CompilationUnit& hir,
      support::CombinationalUpdates combinational_updates,
      support::ProcessHints process_hints, diag::DiagnosticSink& sink)
      : hir_(&hir),
        sink_(&sink),
        combinational_updates_(combinational_updates),
        process_hints_(process_hints) {
    // The class of each scope of the design hierarchy the unit names -- its
    // own scopes' and those of other units it reaches -- takes its identity
    // first: building the tree of the unit's scopes names its own, and a type
    // may name any of them.
    for (const hir::ScopeClassId scope_class : hir.scope_classes.Ids()) {
      scope_class_translations_.emplace(scope_class, unit_.DeclareClass());
    }
  }

  // Lowers a unit whose instances exist as objects: its body (variables,
  // processes, instances, subroutines) composes the unit's top class.
  auto RunObjectRoot() -> std::optional<mir::CompilationUnit>;

  // Lowers a unit of a design element no instance is of, which a virtual
  // interface's type names (LRM 25.9): the classes it publishes of its scopes
  // and of what they declare, and no class realizing a scope, since nothing
  // builds one.
  auto RunUninstantiated() -> std::optional<mir::CompilationUnit>;

  // Lowers the synthetic design-root unit: a module whose root class is the
  // one nothing else constructs, so it alone carries the design's way in, and
  // whose constructor installs the namespaces' storage and whose Initialize
  // phase runs their initializers (LRM 26.2 / 10.5). Which namespaces those are
  // is read off the signatures the root consumes and passed in; the lowering
  // turns each into cross-unit calls, so this input stays at the design-root
  // boundary and never reaches a source unit's lowering. So do the
  // instantiations, from which the root states every specialization's
  // construction table, its own among them.
  auto RunDesignRoot(DesignRootInputs design_root)
      -> std::optional<mir::CompilationUnit>;

  // Lowers a unit that roots no object -- a package (LRM 26), the `$unit`
  // file-set scope (LRM 3.12.1), a class specialization lowered on its own
  // (LRM 8.25) or a text of the tool's. Its functions and tasks lower to
  // receiver-less callables owned by the unit's namespace, so the produced unit
  // has no root class.
  auto RunNamespace() -> std::optional<mir::CompilationUnit>;

  // Reports what a declaration or a body holds that is not yet supported. The
  // walk then goes on to the next, so one run names every such place the unit
  // has; what fails to lower is left out, and nothing comes back of the unit.
  void Report(diag::Diagnostic refused) {
    sink_->Report(std::move(refused));
  }

  // Whether anything the unit holds was reported, after which what reads the
  // whole of a stage's work does not run.
  [[nodiscard]] auto Reported() const -> bool {
    return sink_->HasErrors();
  }

  // Access to the in-progress compilation unit. The const overload is the
  // read-only view downstream consumers see once lowering finishes; the mutable
  // overload lets a handler append unit-wide output -- a synthesized type, a
  // deferred-check site -- to the unit, the same discipline by which nested IR
  // is written through the frame's current targets.
  [[nodiscard]] auto Unit() const -> const mir::CompilationUnit& {
    return unit_;
  }
  [[nodiscard]] auto Unit() -> mir::CompilationUnit& {
    return unit_;
  }

  [[nodiscard]] auto Hir() const -> const hir::CompilationUnit& {
    return *hir_;
  }

  // What triggers the unit's combinational procedures, which the wait each
  // builds states.
  [[nodiscard]] auto CombinationalUpdates() const
      -> support::CombinationalUpdates {
    return combinational_updates_;
  }

  // Which hints the unit's static processes state to the run.
  [[nodiscard]] auto ProcessHints() const -> support::ProcessHints {
    return process_hints_;
  }

  // The record of the definition every scope of this unit comes from (LRM
  // 37.10), a constant of the unit.
  [[nodiscard]] auto DefinitionConstant() const -> mir::ConstantId;

  // The name of the next class this unit's lowering builds for its own use,
  // counted among those alone.
  auto NameUnnamedClass() -> support::UnnamedClass {
    return support::UnnamedClass{.disambiguator = next_unnamed_class_++};
  }

  // What the class `published` states of each subroutine its scope leaves to a
  // connected module, in the order the signature gives them.
  [[nodiscard]] auto ExternBindingsOf(mir::ClassId published) const
      -> const std::vector<ExternBinding>& {
    return extern_bindings_.at(published);
  }

  // The MIR type an HIR type is.
  [[nodiscard]] auto TranslateType(hir::TypeId hir_id) const -> mir::TypeId {
    return type_translations_.Get(hir_id);
  }

  // The class the covergroup `covergroup` is written as (LRM 19.3): this
  // unit's own for one it declares, and otherwise the class the declaring unit
  // writes, declared here.
  [[nodiscard]] auto CovergroupClassIdentity(hir::CovergroupId covergroup) const
      -> mir::ClassId {
    return covergroup_identities_.Get(covergroup);
  }

  // The class the scope class `hir_id` is -- of an instance of some unit, this
  // one included, or a generate block inside one -- as this unit names it.
  [[nodiscard]] auto ScopeClassIdentity(hir::ScopeClassId hir_id) const
      -> mir::ClassId;

  // The type of such an object.
  [[nodiscard]] auto UnitObjectType(hir::ScopeClassId hir_id) const
      -> mir::TypeId;

  // Where the class `published` places what its scopes published, laying the
  // class out from `signature` the first time it is asked. Every scope
  // published as one class states one signature, so whichever asks first
  // settles the same shape.
  auto SettlePublishedScope(
      mir::ClassId published, const hir::ScopeClassSignature& signature)
      -> const PublishedScopeLayout&;

  // Every class the unit published of its scopes.
  [[nodiscard]] auto PublishedScopes() const
      -> const std::map<mir::ClassId, PublishedScope>& {
    return published_scopes_;
  }

  // The class the unit published of its scope `scope`, whichever blocks this
  // body's construction built.
  [[nodiscard]] auto PublishedClassOf(const support::DefPath& scope) const
      -> mir::ClassId;

  // Whether the code of `cls`, a class this unit declares, is held apart from
  // the class, which is then stated alike whichever body it is stated with: in
  // the unit of a design element, whose bodies its instances choose among (LRM
  // 6.22), and in the unit of a class's specializations, whose bodies their
  // arguments do (LRM 8.25). The run-time class is what the code is found by,
  // so a class with none holds its own, and a package is written once and has
  // one body.
  [[nodiscard]] auto HoldsCodeApart(hir::ClassId cls) const -> bool;

  // The class introducing a method for each operation of `cls`, a class this
  // unit declares whose code is held apart from it.
  [[nodiscard]] auto ClassCodeIntroducerOf(hir::ClassId cls) const
      -> mir::ClassId;

  // The virtual methods the class `introducer` introduces for operations of
  // classes whose code is held apart from them, in the order it introduces
  // them, and the one among them for the operation `operation`.
  [[nodiscard]] auto ClassCodeIntroducedBy(mir::ClassId introducer) const
      -> std::span<const ClassCodeSlot>;
  [[nodiscard]] auto ClassCodeSlotOf(
      mir::ClassId introducer, mir::CallableId operation) const
      -> const ClassCodeSlot&;

  // What this unit knows of the scope class `hir_id` records: of one of its
  // own, where that scope's shape placed what was published; of another
  // unit's, the declaration this unit took of it, laid out where the object
  // is consumed. Either is there before any body lowers, so every reach into
  // one finds it.
  [[nodiscard]] auto ScopeClassLayoutOf(hir::ScopeClassId hir_id) const
      -> const ScopeClassLayout&;

  // What every unit states of the class `cls` from its declaration alone into
  // `stated`: whether it is an interface class, what it extends and
  // implements, the fields of an object of it, which of them records the
  // object's run-time class, and the class its run-time classes keep its static
  // properties in an object of.
  void StateDeclaredLayout(hir::ClassId cls, mir::Class& stated) const;

  // How an object of the class `cls`, one whose object records its run-time
  // class, keeps the run-time class the class's code runs as: the member of
  // the first class of its lineage that has run-time classes, which lays it out
  // after its properties, and the super depth of `cls` below that class.
  [[nodiscard]] auto RunTimeClassMemberOf(hir::ClassId cls) const
      -> RunTimeClassThroughMember;

  // The fields of an object of the class `cls`. What each begins with is stated
  // for a class of this unit alone, since only the unit defining a class
  // creates its part of an object.
  [[nodiscard]] auto ClassFieldsOf(hir::ClassId cls) const -> ClassFields;

  // The body that records, in a new object of the class `cls` a covergroup is
  // written as, what declares the covergroup, and hands each class the class
  // extends what declares that one, before anything else runs on the object:
  // what creates an object of the class calls it, since every body run on the
  // object may read it (LRM 8.17, 19.3).
  [[nodiscard]] auto DeclarerRecorderOf(mir::ClassId cls) const
      -> mir::CallableId;

  // The class whose object a run-time class of the class `cls` holds the
  // class's static properties in (LRM 8.25): one cell for each, at the
  // property's position, so every unit naming the class lays it out alike from
  // the declaration. In the unit of a specialization it also introduces a
  // method for each operation of the class.
  [[nodiscard]] auto StaticsClassOf(hir::ClassId cls) const -> mir::ClassId;

  // The field of that class holding the cell of `property`.
  [[nodiscard]] auto StaticsFieldOf(
      const hir::ClassStaticPropertyTarget& property) const
      -> mir::ClassFieldTarget;

  // The cell a static property is kept in, wherever it is kept: an observable
  // one over the property's type, since any process may write it while another
  // waits on it (LRM 8.9, 9.4.2).
  [[nodiscard]] auto StaticCellTypeOf(
      const hir::ClassStaticPropertyTarget& property) const -> mir::TypeId;

  // The fields of the class a scope publishes, in the order `signature`
  // states them: one per member, named as it was published, then one per
  // generate construct, then one per disable target. The scope declaring the
  // class and every unit reaching it lay it out from this, so the two cannot
  // disagree about where anything sits or what it holds.
  [[nodiscard]] auto PublishedFieldsOf(
      const hir::ScopeClassSignature& signature) const
      -> std::vector<PublishedField>;

  // Where each thing `signature` publishes sits, once its published fields were
  // added in order at `slots`.
  [[nodiscard]] static auto PublishedLayoutAt(
      const hir::ScopeClassSignature& signature,
      std::span<const mir::FieldId> slots) -> PublishedScopeLayout;

  // The cell a member of `storage` holds, over a value of `value_type`. A unit
  // that declares the member and a unit reading its signature both reach it
  // through here, so they cannot disagree about what a published member holds.
  [[nodiscard]] auto MemberCellType(
      mir::TypeId value_type, const hir::PublishedStorage& storage) const
      -> mir::TypeId;

  // The callables the class `owner` this unit declares has beyond its
  // methods.
  [[nodiscard]] auto ClassCallablesOf(hir::ClassId owner) const
      -> const ClassCallables& {
    const auto it = class_callables_.find(owner);
    if (it == class_callables_.end()) {
      throw InternalError(
          "UnitLowerer::ClassCallablesOf: only a class this unit declares "
          "takes callables beyond its methods -- please report this as a bug");
    }
    return it->second;
  }

  // The method of the source an instance-method call runs: the one it names,
  // or for a hook a class has without declaring it, the one the nearest class
  // of its lineage declares, since neither hook is virtual (LRM 18.6.2).
  // Nothing where the library runs the hook: no class of the lineage declares
  // one, or the class is an interface class, whose hooks run the object's own
  // class's (LRM 8.26.9, as Lyra reads it).
  [[nodiscard]] auto MethodRunBy(const hir::InstanceMethodCallee& callee) const
      -> std::optional<hir::ClassMethodTarget>;

  // The pointee object type a managed handle to an imported library class
  // names. Each imported class is a fixed library class, so its object type is
  // a well-known type interned once on the unit.
  [[nodiscard]] auto ImportedLibraryObjectType(
      support::ImportedLibraryClass klass) const -> mir::TypeId {
    switch (klass) {
      case support::ImportedLibraryClass::kProcess:
        return unit_.builtins.process_object;
    }
    throw InternalError(
        "UnitLowerer::ImportedLibraryObjectType: unknown imported class");
  }

  // The class `cls` is, in MIR's terms, whichever unit defines it.
  [[nodiscard]] auto ClassIdentity(hir::ClassId cls) const -> mir::ClassId {
    const std::optional<mir::ClassId>& identity = class_identities_.Get(cls);
    if (!identity.has_value()) {
      throw InternalError(
          "UnitLowerer::ClassIdentity: the code names a class it states only "
          "that it holds handles to -- please report this as a bug");
    }
    return *identity;
  }

  // The object type of a class, and of the class a covergroup is written as
  // (LRM 19.3).
  auto ClassPointee(hir::ClassId cls) const -> mir::TypeId;
  auto CovergroupObjectType(hir::CovergroupId covergroup) const -> mir::TypeId;

  // The pointer a body of the class `cls` reaches its object through.
  auto SelfPointerTo(mir::ClassId cls) const -> mir::TypeId;

  // The declaration of the class `key` names stating nothing of what it
  // declares, as an incomplete type is, at `id`: what a class this unit only
  // names is, and what every other declaration of another unit's class starts
  // from.
  auto IncompleteClass(mir::ClassId id, const hir::ClassKey& key) const
      -> mir::Class;
  auto IncompleteClass(mir::ClassId id, const hir::CovergroupKey& key) const
      -> mir::Class;
  auto IncompleteClass(mir::ClassId id, const hir::ScopeClassKey& key) const
      -> mir::Class;

  // A property of a class as its MIR field. The properties a class of another
  // unit publishes are a prefix of its own storage, so the position counted out
  // of its signature is the slot that class gave.
  auto TranslateClassPropertyTarget(
      const hir::ClassPropertyTarget& target) const -> mir::ClassFieldTarget;

  // Where a static property of a class with no run-time class lies: where the
  // class this unit declares placed its cell, and for a class of another unit,
  // the cell the class keeps at the position its declaration gives the
  // property.
  auto TranslateStaticPropertyTarget(
      const hir::ClassStaticPropertyTarget& target) -> StaticStorageHome;

  // A method of a class as the callable it is, whichever unit defines the
  // class: a class of another unit declares here every method it published, in
  // the order it published them.
  auto TranslateMethodTarget(const hir::ClassMethodTarget& target) const
      -> mir::CallableTarget;

  // The part a method takes in its class's dispatch table (LRM 8.20), as the
  // class declares it: an override names the slot of the behavior it
  // overrides, an introducer names itself, and a method in neither takes none.
  // It is read off the declaration rather than off any class's lowered shape,
  // so it is answered the same whatever order the classes are lowered in -- a
  // base declared in an enclosing scope may be lowered after the class
  // extending it.
  [[nodiscard]] auto DispatchRoleOf(const hir::ClassMethodTarget& method) const
      -> std::optional<mir::VirtualDispatchRole>;

  // The slot a behavior names, as a call dispatching on it and a method
  // answering an interface class's behavior name it. Every method a behavior
  // names is in dispatch.
  [[nodiscard]] auto VirtualSlotOf(const hir::ClassMethodTarget& behavior) const
      -> mir::VirtualSlot;

  // What answers each behavior of every interface class a value of the class
  // `cls` is also a value of (LRM 8.26.5), as its declaration states it, each
  // named as a call names it.
  [[nodiscard]] auto ConformanceOf(hir::ClassId cls) const
      -> std::vector<mir::ConformingBehavior>;

  // The callable a subroutine of a namespace is (LRM 26.3): one of this unit's
  // own bodies, or one declared here for another unit's.
  auto MakeNamespaceCallableTarget(const hir::NamespaceSubroutineRef& ref)
      -> mir::DirectTarget;

  // The cell a variable of a namespace is (LRM 26.2): this unit's own, or one
  // declared here for another unit's.
  auto NamespaceVariable(const hir::NamespaceValueRef& ref)
      -> mir::StaticVariableId;

  // The type of that cell.
  [[nodiscard]] auto NamespaceCellType(const hir::NamespaceValueRef& ref)
      -> mir::TypeId;

  // States that this unit's own namespace defines `ref` as `defined`, before
  // anything naming it lowers.
  void DefineOwnNamespaceMember(
      const hir::NamespaceValueRef& ref, mir::StaticVariableId defined);
  void DefineOwnNamespaceMember(
      const hir::NamespaceSubroutineRef& ref, mir::CallableId defined);

  // A subroutine a unit published on the object its instances are (LRM 23.6,
  // 25.7): a virtual method of that unit's published class, which the class
  // the object is answers: the method the published class took at the
  // position the signature gave the subroutine, alike for this unit's own
  // class and another unit's.
  [[nodiscard]] auto PublishedSubroutineSlot(
      hir::ScopeClassId scope_class, hir::PublishedCallableId callable) const
      -> mir::VirtualSlot;

  // Mints a fresh owner-site id for a synthesized binding origin -- a carrier a
  // lowering creates that has no source-level variable (an activation handle, a
  // non-blocking-assignment snapshot). The id only has to be unit-unique and
  // deterministic so the carrier's origin is a stable, collision-free key
  // across every synthesizer in the unit; a monotonic count
  // over the deterministic lowering walk provides that (never a global
  // cross-unit counter, so identity stays stable under incremental / parallel
  // compilation).
  [[nodiscard]] auto NextSynthesizedSite() -> std::uint32_t {
    return next_synthesized_site_++;
  }

  // Settles one class's structural declaration; it is written once and read
  // back by every peer body that names the class.
  void DefineClassShape(mir::ClassId id, ClassShape shape) {
    declarations_.Define(id, std::move(shape));
  }

  [[nodiscard]] auto GetClassShape(mir::ClassId id) const -> const ClassShape& {
    return declarations_.Get(id);
  }

  // Whether the class `id` has its declaration settled already. Two bodies of
  // the unit may declare one class (LRM 27.3), and what it declares is one
  // answer, so whichever is lowered first settles it.
  [[nodiscard]] auto HasClassShape(mir::ClassId id) const -> bool {
    return declarations_.Find(id) != nullptr;
  }

  // The callable the class `cls` declares at `ordinal`. What something other
  // than the class's own lowering names -- a class extending it, a call, every
  // unit reading its declaration -- is taken in the unit's table before any
  // body naming one lowers, whatever order the classes lower in, and defined
  // where the class is, so its ordinal is the order of the takes.
  [[nodiscard]] auto ClassCallableAt(
      mir::ClassId cls, mir::CallableOrdinal ordinal) const -> mir::CallableId;

  // The construction the class `cls` took, the same way.
  [[nodiscard]] auto ClassConstructor(mir::ClassId cls) const
      -> mir::CallableId;

  // The virtual method of a scope's published class `published` the subroutine
  // the scope published at `subroutine` is: the class introduces one per
  // published subroutine, at the ordinal the signature gave it, and leaves it
  // to each class realizing the scope. A realizing class overrides it there and
  // a call names it there, so both read it from here.
  [[nodiscard]] auto PublishedMethodOf(
      mir::ClassId published, hir::PublishedCallableId subroutine) const
      -> mir::CallableId {
    return ClassCallableAt(
        published, mir::CallableOrdinal{.value = subroutine.value});
  }

  // The callable of the class `cls` its declaration's method `method` is: a
  // class takes one for each method its declaration publishes, in the order it
  // publishes them, before any other.
  [[nodiscard]] auto ClassMethodCallable(
      mir::ClassId cls, hir::MethodId method) const -> mir::CallableId {
    return ClassCallableAt(cls, mir::CallableOrdinal{.value = method.value});
  }

  // The callable a call of the DPI-C import `import` names (LRM 35.4), for an
  // import this unit takes part in.
  [[nodiscard]] auto ForeignImportCallable(hir::ForeignImportId import) const
      -> mir::CallableId {
    return foreign_imports_.Get(import);
  }

  // The C structure the DPI-C boundary presents `structure` as (LRM Annex
  // H.7.8), its members of the C types `members`: a record laid out by C's
  // rule, which the unit declares the first time its boundary crosses one and
  // every later crossing of the same structure names.
  [[nodiscard]] auto CStructureOf(
      const support::DpiStruct& structure, std::vector<mir::TypeId> members)
      -> mir::TypeId;

  // What the class `id` extends, read while bodies lower: off the shape this
  // unit settled for a class it defines, and off the declaration of one another
  // unit defines.
  [[nodiscard]] auto BaseOf(mir::ClassId id) const
      -> std::optional<mir::ClassRef> {
    if (const ClassShape* shape = declarations_.Find(id)) {
      return shape->base;
    }
    return unit_.GetClass(id).base;
  }

  // The function of the unit's namespace `known` holds for `key`, or one
  // taken, recorded under `key` and only then given the code `build` makes, so
  // a body reaching its own key -- a type naming itself -- finds it rather than
  // building it again. A function of this kind is built where something first
  // asks for it, as clang emits a function on its first use.
  template <typename Known, typename Build>
  auto GetOrCreateCallable(
      Known& known, const Known::key_type& key, Build build)
      -> mir::CallableId {
    if (const auto found = known.find(key); found != known.end()) {
      return found->second;
    }
    const mir::CallableId id = unit_.TakeNamespaceCallable();
    known.emplace(key, id);
    unit_.StateCallable(id, build());
    return id;
  }

  // The type standing for every type that is the one here but for the bounds of
  // its queue dimensions, by the type with none.
  [[nodiscard]] auto CanonicalTypesUpToBounds()
      -> std::unordered_map<hir::Type, hir::TypeId, hir::Type::Hash>& {
    return canonical_types_up_to_bounds_;
  }

  // Each body reaching a part of a value of a type that a description has
  // asked for so far, by the type and the body.
  [[nodiscard]] auto PartBodiesByType()
      -> std::map<std::pair<hir::TypeId, PartBody>, mir::CallableId>& {
    return part_bodies_;
  }

  // The function answering the unformatted form %u and %z write a value in, of
  // each unpacked structure or union type a print has written that way so far.
  [[nodiscard]] auto UnformattedFormsByType()
      -> std::unordered_map<hir::TypeId, mir::CallableId>& {
    return unformatted_forms_;
  }

  // The bodies reaching a data object a description has reached so far, by
  // the type of its value and the type of its storage.
  [[nodiscard]] auto DataObjectOperationsByType() -> std::map<
      std::pair<hir::TypeId, mir::TypeId>, mir::DataObjectOperations>& {
    return data_object_operations_;
  }

  // The body reading a data object a description has reached so far, by the
  // type of its value and the type of its storage, which a constant each
  // object holds is read through alone.
  [[nodiscard]] auto DataObjectReadsByType()
      -> std::map<std::pair<hir::TypeId, mir::TypeId>, mir::CallableId>& {
    return data_object_reads_;
  }

  // The function answering where a write of storage of each type is told,
  // which a record of what a body accesses names for each part of storage of
  // that type, of each such type a record has named so far.
  [[nodiscard]] auto ReportsToByType()
      -> std::unordered_map<mir::TypeId, mir::CallableId>& {
    return reports_to_;
  }

  // The function answering the assignment-pattern text (LRM 21.2.1.6) of each
  // type a print has read that way so far, by its SystemVerilog type: the
  // declaration decides the text, and a packed tagged union reads as its tag
  // and the member it names where an untagged one reads as its first member,
  // though both project onto one vector below the front end.
  [[nodiscard]] auto AssignmentPatternTextsByType()
      -> std::unordered_map<hir::TypeId, mir::CallableId>& {
    return assignment_pattern_texts_;
  }

 private:
  // Declares in MIR a class another unit defines, as that unit published it.
  // Every class of another unit this unit read is declared, before anything
  // names one: a place reaching a member of a class an ancestor declares walks
  // the lineage over these declarations, so a class the walk only passes
  // through has to be among them, and which classes those are is not a
  // question any one reference can answer. Each takes its identity first, so
  // a declaration naming another names it by that identity.
  //
  // Which of them this unit depends on is a narrower set and is not decided
  // here: a signature is read as soon as the elaborating design asks anything
  // of it, so what is declared includes classes this unit names nowhere.
  auto DeclarePublishedClass(hir::ClassId cls) -> void;

  // States, for the class `published` of a scope, what each subroutine the
  // scope leaves to a connected module takes in MIR: every unit reaching the
  // scope states it alike from the signature, and the one publishing the scope
  // is `defining_unit`'s.
  void DeclareExternBindings(
      mir::ClassId published, const std::optional<std::string>& defining_unit,
      const hir::ScopeClassSignature& scope);

  // Declares in MIR the class a scope of another unit is -- one of its
  // instances, or a generate block inside one -- once per class reached, with a
  // field for each thing the scope published. That class is a class of that
  // unit like any other, so what a reference to one reads is the same
  // declaration.
  auto DeclarePublishedScopeClass(
      hir::ScopeClassId hir_id, const hir::ScopeClassSignature& scope) -> void;

  // Lowers a scope whose root is an object type into the unit's top class,
  // which the unit then names as its root. `design_root` is present for the
  // design root alone, which calls each namespace of the design's install entry
  // from its constructor and its initialize entry from its Initialize phase
  // (LRM 26.2 / 10.5), and which states every construction table.
  void PopulateModuleRoot(std::optional<DesignRootInputs> design_root);

  // States the static data the unit defines whatever its code names: the
  // record of each typedef it declares and the definition of each class it
  // defines, once every class of it is complete.
  void StateDeclaredData();

  // Takes the callables a class this unit declares has beyond its methods,
  // before any declaration settles. Reads nothing but the declarations, so
  // classes take theirs in any order and none waits on another.
  auto TakeClassCallables(hir::ClassId cls) -> ClassCallables;

  // Every operation of `hir_class`, a class this unit declares, that has code:
  // the constructor of a class that has one, every method the declaration does
  // not leave pure (LRM 8.21), what `randomize()` and a shallow copy ask of the
  // class (LRM 18.6, 8.12), the form a waited evaluation calls of each function
  // (LRM 9.4.2), the form a constant function call runs of each static method
  // one may call (LRM 13.4.3), and what the run does to each run-time class of
  // it (LRM 6.22, 10.5). Linking and preparing one are left out where the code
  // is reached through the object preparing it makes. Which there are and what
  // each takes are read off the declaration, so every body stating the class
  // answers alike.
  [[nodiscard]] auto ClassOperationsOf(hir::ClassId hir_class)
      -> std::vector<ClassOperation>;

  // Has the class `introducer` introduce the method answering `operation` of
  // the class at `path`, which each class extending `introducer` overrides with
  // the code it holds.
  void IntroduceClassCode(
      mir::ClassId introducer, const support::DefPath& path,
      ClassOperation operation);

  // Has `introducer` introduce so the method answering each operation of the
  // class `covergroup`, one whose declarer holds its code, is written as: its
  // construction, the recording of its declarer, and the four it has besides.
  void IntroduceCovergroupCode(
      mir::ClassId introducer, hir::CovergroupId covergroup);

  // Publishes everything the unit declares before any root-scope body lowers:
  // every class identity and body, every interned type and the functions each
  // structure type answers a whole-value operation with, the default of each
  // type an array of any kind holds, this unit's record of each object it
  // reaches in another unit, and the prototype of every foreign symbol the unit
  // takes part in. Shared prologue of every unit
  // kind -- a module and a package own the same declaration kinds; they differ
  // only in whether the root scope becomes a top class or a set of namespace
  // callables.
  auto PublishUnitDeclarations() -> diag::Result<void>;

  // The MIR type an HIR type is, before it is one of the unit's.
  [[nodiscard]] auto TranslateType(const hir::Type& type) -> mir::Type;

  // The record type a structure or a union is, its record declared here and
  // defined once every type has its translation: its members may be of types
  // a definition another unit published minted after the type naming it.
  [[nodiscard]] auto DeclareRecord() -> mir::RecordType;

  // The types of a union's members, a `void` one holding no information.
  [[nodiscard]] auto UnionMemberTypes(const hir::UnpackedUnionDefinition& src)
      -> std::vector<mir::TypeId>;

  // The classes the unit declares in the scope `scope` that belong to its
  // instance (LRM 6.22), ordered by path and read off the unit's
  // declarations, so every body stating the scope's class lists them alike,
  // whichever blocks its construction built (LRM 27.5).
  [[nodiscard]] auto InstanceClassesOf(const support::DefPath& scope) const
      -> std::vector<hir::ClassId>;

  // The covergroups the unit declares in that scope (LRM 19.3), ordered by
  // path, as its classes are.
  [[nodiscard]] auto InstanceCovergroupsOf(const support::DefPath& scope) const
      -> std::vector<hir::CovergroupId>;

  // Defines the record `id` the struct or the union `source` names, once: its
  // members, an untagged union's storage, and the unit declaring it where that
  // is another, which a value of it then depends on. A union's storage counts
  // its members' positions, so every record a member holds is defined first.
  void DefineRecord(const hir::Type& source, mir::RecordId id);

  // Defines every record a value of `type` holds, as `DefineRecord` does.
  void DefineRecordsWithin(hir::TypeId type);

  // Declares the methods of the struct or the union `id`, over values of
  // `type`, the interned type naming it, before any record's bodies are built,
  // since a body reaches the methods of its members' records; then states their
  // bodies from `source`, of a record this unit declares, which another unit's
  // states for its own.
  void DeclareRecordMethods(mir::RecordId id, mir::TypeId type);
  void DefineRecordMethods(
      const hir::Type& source, mir::RecordId id, mir::TypeId type);

  const hir::CompilationUnit* hir_;
  diag::DiagnosticSink* sink_;
  support::CombinationalUpdates combinational_updates_;
  support::ProcessHints process_hints_;
  mir::CompilationUnit unit_;
  base::Translation<hir::TypeId, mir::TypeId> type_translations_;
  // The class each class the unit names is, of this unit or another -- nothing
  // for one it only holds handles to, which nothing below HIR names -- and the
  // callables beyond its methods each one this unit declares takes.
  base::Translation<hir::ClassId, std::optional<mir::ClassId>>
      class_identities_;
  std::map<hir::ClassId, ClassCallables> class_callables_;
  base::Translation<hir::ForeignImportId, mir::CallableId> foreign_imports_;
  // Each C structure the boundary has declared, by the structure it presents.
  std::vector<std::pair<support::DpiStruct, mir::TypeId>> c_structures_;
  // The callable and the cell each member of a namespace this unit names is:
  // this unit's own as it defines them, and another's as declared here the
  // first time a reference reaches it.
  std::map<hir::NamespaceSubroutineRef, mir::CallableId> namespace_callables_;
  std::map<hir::NamespaceValueRef, mir::StaticVariableId> namespace_variables_;
  // The class each covergroup the unit names is written as, of this unit or
  // another.
  base::Translation<hir::CovergroupId, mir::ClassId> covergroup_identities_;
  std::map<mir::ClassId, std::vector<ExternBinding>> extern_bindings_;
  // The class each scope class the unit names is, of this unit or another.
  std::map<hir::ScopeClassId, mir::ClassId> scope_class_translations_;
  // This unit's layout of each class a scope of another unit is, by the HIR
  // record of it.
  std::map<hir::ScopeClassId, ScopeClassLayout> scope_layouts_;
  std::map<mir::ClassId, PublishedScope> published_scopes_;
  // By the class introducing them, the methods that code held apart from the
  // class it is of is reached by.
  std::map<mir::ClassId, IntroducedClassCode> class_code_;
  // The body recording, in a new object of a covergroup's class, what declares
  // the covergroup; and the class holding the static properties of each class
  // with run-time classes the unit names with its declaration.
  std::map<mir::ClassId, mir::CallableId> declarer_recorders_;
  std::map<hir::ClassId, mir::ClassId> statics_classes_;
  std::uint32_t next_synthesized_site_ = 0;
  std::uint32_t next_unnamed_class_ = 0;
  // What the declare stage settled about each class, read by every body that
  // names a peer. Lives only on the lowerer; the finished compilation unit
  // holds the only authoritative class representation.
  base::SymbolTable<mir::ClassId, ClassShape> declarations_;
  std::unordered_map<hir::Type, hir::TypeId, hir::Type::Hash>
      canonical_types_up_to_bounds_;
  std::unordered_map<hir::TypeId, mir::CallableId> assignment_pattern_texts_;
  std::map<std::pair<hir::TypeId, PartBody>, mir::CallableId> part_bodies_;
  std::unordered_map<hir::TypeId, mir::CallableId> unformatted_forms_;
  std::map<std::pair<hir::TypeId, mir::TypeId>, mir::DataObjectOperations>
      data_object_operations_;
  std::map<std::pair<hir::TypeId, mir::TypeId>, mir::CallableId>
      data_object_reads_;
  std::unordered_map<mir::TypeId, mir::CallableId> reports_to_;
};

}  // namespace lyra::lowering::hir_to_mir
