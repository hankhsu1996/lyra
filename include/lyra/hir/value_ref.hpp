#pragma once

#include <compare>
#include <cstddef>
#include <optional>
#include <string>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_hops.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

// A name that reaches something in the design hierarchy: a declaration of the
// reader's own scope, of one enclosing it (LRM 23.9), or of any other scope on
// the tree, in this unit or another (LRM 23.6, 23.8). Where the target stands
// is the route -- how many scopes out, then which scopes down -- and the
// reader's own scope is the route that goes nowhere. The route lives in the
// owning scope's table for the use the name is put to, keyed by the id here.
// Every segment is a typed member access: a scope of this unit by its own
// declaration, a scope of another unit by what that unit published of it.
//
// What a name is used for decides what it may reach, and the source's position
// decides the use (LRM 23.6, 9.6.2), so each use is a reference of its own:
// a value read, written or waited on, which ends at data; a name a view defines
// as storage (LRM 25.5.4), which ends at each thing it stands for; the object a
// call is made on; and what a `disable` ends.
struct RoutedValueRefIdTag {
  static constexpr bool kStableWithinBody = true;
};
using RoutedValueRefId = base::Id<RoutedValueRefIdTag>;

struct RoutedValueRef {
  RoutedValueRefId id;

  auto operator<=>(const RoutedValueRef&) const
      -> std::strong_ordering = default;
};

struct RoutedViewPlaceRefIdTag {
  static constexpr bool kStableWithinBody = true;
};
using RoutedViewPlaceRefId = base::Id<RoutedViewPlaceRefIdTag>;

struct RoutedViewPlaceRef {
  RoutedViewPlaceRefId id;

  auto operator<=>(const RoutedViewPlaceRef&) const
      -> std::strong_ordering = default;
};

struct RoutedObjectRefIdTag {
  static constexpr bool kStableWithinBody = true;
};
using RoutedObjectRefId = base::Id<RoutedObjectRefIdTag>;

struct RoutedObjectRef {
  RoutedObjectRefId id;

  auto operator<=>(const RoutedObjectRef&) const
      -> std::strong_ordering = default;
};

// How a body reaches an instance of the design hierarchy a type belongs to
// (LRM 6.22): `hops` scopes out of the body's own, where this unit lays that
// instance out, and otherwise the route to its object.
using InstanceReach = std::variant<StructuralHops, RoutedObjectRef>;

// The type a specialization of a class or a class of instances is (LRM 6.22,
// 8.25), as the run has it: its run-time class. Three things say which.
//
// A structural scope loads, as it resolves, each one of instances the bodies
// standing in it name -- its own processes and subroutines, and the methods of
// the classes it declares -- and keeps it in a slot the reach names. A class a
// namespace holds has no scope to stand in, and one code may serve several
// specializations of it, so its run-time class resolves each one its bodies
// reference, as a JVM resolves a class's symbolic references to other classes,
// and the reach names a position among those. One of no instance is a single
// type for the whole program, so any other body names it outright: by the
// specialization it belongs to and the path in it of the class it is of. The
// class alone does not say which it is, since the specializations one code
// serves are all of one class.
struct RunTimeClassSlotIdTag {
  static constexpr bool kStableWithinBody = true;
};
using RunTimeClassSlotId = base::Id<RunTimeClassSlotIdTag>;

struct RunTimeClassReferenceIdTag {
  static constexpr bool kStableWithinBody = true;
};
using RunTimeClassReferenceId = base::Id<RunTimeClassReferenceIdTag>;

struct ScopeRunTimeClass {
  RunTimeClassSlotId slot;

  auto operator<=>(const ScopeRunTimeClass&) const
      -> std::strong_ordering = default;
};

struct ClassRunTimeClass {
  RunTimeClassReferenceId reference;

  auto operator<=>(const ClassRunTimeClass&) const
      -> std::strong_ordering = default;
};

struct ProgramRunTimeClass {
  std::string specialization;
  support::DefPath class_path;

  auto operator<=>(const ProgramRunTimeClass&) const
      -> std::strong_ordering = default;
};

// What the program states of the run-time classes of the class at `class_path`
// in the specialization named `specialization`, a type of instances (LRM 6.22,
// 8.25), which the run makes one from for each tuple of them.
struct RunTimeClassPattern {
  std::string specialization;
  support::DefPath class_path;

  auto operator<=>(const RunTimeClassPattern&) const
      -> std::strong_ordering = default;
};

using RunTimeClassReach =
    std::variant<ScopeRunTimeClass, ClassRunTimeClass, ProgramRunTimeClass>;

// How a body reaches what declares a covergroup, where that is what makes the
// covergroup a type of its own: the instance of the scope declaring it (LRM
// 6.22), or, for one a class a namespace holds embeds (LRM 19.4), the run-time
// class of that class, since each specialization has its own (LRM 8.25).
using DeclarerReach = std::variant<InstanceReach, RunTimeClassReach>;

// The class a body creates an object of or casts to (LRM 8.7, 8.16), where the
// type of what it creates or casts does not settle it. One code may serve
// several specializations of a class (LRM 8.25), each naming a class of its own
// there, which may have run-time classes under one and none under another, so
// that code names a class of another unit as one its run-time class resolves,
// by its position among those. Any other code names the run-time class meant.
struct ResolvedDefinitionIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ResolvedDefinitionId = base::Id<ResolvedDefinitionIdTag>;

struct ResolvedDefinition {
  ResolvedDefinitionId position;

  auto operator==(const ResolvedDefinition&) const -> bool = default;
};

using ClassReach = std::variant<ResolvedDefinition, RunTimeClassReach>;

// One run-time class a structural scope loads: the class, applied to the
// instances each reach names from the scope, in the class's order of them, and
// the pattern it is made from where the class is a specialization's, which the
// class alone does not say. Absent where an instance declares the class.
struct ScopeRunTimeClassSlot {
  ClassId cls;
  std::optional<RunTimeClassPattern> pattern;
  std::vector<InstanceReach> instances;

  auto operator==(const ScopeRunTimeClassSlot&) const -> bool = default;

  struct Hash {
    auto operator()(const ScopeRunTimeClassSlot& slot) const -> std::size_t {
      std::size_t seed = slot.cls.value;
      if (slot.pattern.has_value()) {
        base::HashField(seed, slot.pattern->specialization);
      }
      for (const InstanceReach& instance : slot.instances) {
        base::HashCombine(seed, instance.index());
        std::visit(
            Overloaded{
                [&](const StructuralHops& hops) {
                  base::HashCombine(seed, hops.value);
                },
                [&](const RoutedObjectRef& object) {
                  base::HashCombine(seed, object.id.value);
                }},
            instance);
      }
      return seed;
    }
  };
};

struct RoutedDisableTargetRefIdTag {
  static constexpr bool kStableWithinBody = true;
};
using RoutedDisableTargetRefId = base::Id<RoutedDisableTargetRefIdTag>;

struct RoutedDisableTargetRef {
  RoutedDisableTargetRefId id;

  auto operator<=>(const RoutedDisableTargetRef&) const
      -> std::strong_ordering = default;
};

// The scope a `disable` or an assertion control task names, when it belongs to
// the declaration scope the statement's own body does. The identity indexes
// that scope's registry, so naming it needs no navigation at all -- the zero
// case of a reach, and the only form available inside a class method or a
// package subroutine, neither of which stands on the design hierarchy a route
// walks.
struct DirectDisableTarget {
  ProceduralScopeId scope;

  auto operator==(const DirectDisableTarget&) const -> bool = default;
};

// The scope a `disable` or an assertion control task names elsewhere on the
// elaborated hierarchy (LRM 23.6): a route to it, walked the way any other
// name's route is. Which of the two forms a statement carries says where the
// target lives and nothing about how the source spelled it.
struct RoutedDisableTarget {
  RoutedDisableTargetRef target;

  auto operator==(const RoutedDisableTarget&) const -> bool = default;
};

using DisableTarget = std::variant<DirectDisableTarget, RoutedDisableTarget>;

// Every instance of an array of instances, each reached as a name selecting it
// would reach it. How many there are and where each stands is what the
// declaration fixed (LRM 23.3.2).
struct RoutedObjectsRef {
  std::vector<RoutedObjectRef> objects;

  auto operator==(const RoutedObjectsRef&) const -> bool = default;
};

// Every block of a loop generate construct the object `holder` reaches built,
// which is that object's construction (LRM 27.4), so the loop is named by where
// the scope holding it published it.
struct LoopBlocksRef {
  RoutedObjectRef holder;
  ScopeClassId scope_class;
  PublishedLoopId loop;

  auto operator==(const LoopBlocksRef&) const -> bool = default;
};

// What a scope named as an argument of a task that takes scopes or assertions
// rather than values stands for (LRM 20.11): one object of the hierarchy, the
// objects of an array, the blocks of a loop, or the extent of a named block or
// a subroutine -- a statement label's block among them (LRM 16.3) -- reached as
// a `disable` naming it would reach it. Only that task reads it.
using ScopeArgument = std::variant<
    RoutedObjectRef, RoutedObjectsRef, LoopBlocksRef, DisableTarget>;

struct ScopeArgumentRef {
  ScopeArgument scope;

  auto operator==(const ScopeArgumentRef&) const -> bool = default;
};

struct ProceduralVarRef {
  ProceduralVarId var;

  auto operator<=>(const ProceduralVarRef&) const
      -> std::strong_ordering = default;
};

// A reference to a class property (LRM 8.4) from within an instance method
// body, where the property is named without an explicit handle and reaches
// the invoking object through the method's receiver. `target` names the
// declaring class and the slot within its property arena. Owner-qualified
// (not derived from the enclosing method body's class) because under
// inheritance (LRM 8.13) a bare name may resolve to a property declared on
// an ancestor class.
struct ClassPropertyRef {
  ClassPropertyTarget target;

  auto operator==(const ClassPropertyRef&) const -> bool = default;
};

// A static property (LRM 8.9) of a class with run-time classes (LRM 6.22,
// 8.25): the property, and the one keeping its cell, as the body reaches it.
struct RunTimeClassStaticTarget {
  ClassStaticPropertyTarget property;
  RunTimeClassReach run_time_class;

  auto operator<=>(const RunTimeClassStaticTarget&) const
      -> std::strong_ordering = default;
};

// A static property of a class of another unit the specialization the code runs
// as settles (LRM 8.9, 8.25), by its position among those that code names.
struct ResolvedStaticIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ResolvedStaticId = base::Id<ResolvedStaticIdTag>;

struct ResolvedStaticTarget {
  ResolvedStaticId position;

  auto operator<=>(const ResolvedStaticTarget&) const
      -> std::strong_ordering = default;
};

// A static property is a cell of each run-time class of its class, and one cell
// the class keeps where it has none, whichever unit declares the class.
using StaticPropertyTarget = std::variant<
    RunTimeClassStaticTarget, ClassStaticPropertyTarget, ResolvedStaticTarget>;

// A reference to a class static property (LRM 8.9). `target` names the
// declaring class and the slot within its static-property arena. A static
// property is one cell owned by the type, not a member replicated into each
// object of it, so this reference carries no receiver: the source form
// `Cls::prop`, an unqualified use inside a method of the same class, and
// `p.prop` where the resolved target happens to be static all resolve to the
// same cell and the same reference shape. Under inheritance,
// `Derived::inherited_prop` still names the base class -- the property lives
// on the base's arena.
//
// How many such cells exist follows from how many types the class is, which is
// what the arms of `target` tell apart. A class with no run-time class is one
// type and has one cell, the program's, named by the class, whichever unit
// declares it. One code may serve several specializations, and a class may be
// a type for each tuple of instances its parts belong to (LRM 6.22, 8.25), so
// each run-time class keeps a cell of its own, reached through it. Code several
// specializations share names a cell of a class each of them settles by its
// position among what they do. What the cell holds is what the class's
// declaration states of the property.
struct StaticPropertyRef {
  StaticPropertyTarget target;

  auto operator<=>(const StaticPropertyRef&) const
      -> std::strong_ordering = default;
};

// A reference to a `with`-clause iteration value (LRM 7.12.4), named by the
// owning clause's identity and the role. Both element and index are variables
// of the loop the method is lowered to, so a clause nested in another's
// expression reads the outer one's by that identity, as any variable is read.
struct IterationBindingRef {
  WithClauseDepth clause;
  IterationBindingRole role = IterationBindingRole::kElement;

  auto operator==(const IterationBindingRef&) const -> bool = default;
};

// A reference to the identifier a pattern binds (LRM 12.6). The pattern
// introduces the scope the identifier is declared in, so the declaration is
// the `VariablePattern` node itself and its `PatternId` is the identity a
// reference carries -- there is no separate variable arena to index. That
// holds wherever the pattern appears: a case item, an if predicate, or a
// conditional expression, in a procedural body or a structural one.
struct PatternVarRef {
  PatternId pattern = {};

  auto operator==(const PatternVarRef&) const -> bool = default;
};

// A reference to a variable a namespace -- a package (LRM 26.2) or the
// compilation-unit scope (LRM 3.12.1) -- keeps: one it declares, or a static
// variable one of its subroutines declares (LRM 6.21), a formal of a static
// one included (LRM 13.3.2). A namespace has no instance and no receiver, so
// its variable is one program-global cell, named by the namespace and the
// variable's position in what it declares, from another unit and from the
// namespace's own bodies alike.
struct NamespaceValueRef {
  NamespaceId owner;
  NamespaceVariableId variable;

  auto operator<=>(const NamespaceValueRef&) const
      -> std::strong_ordering = default;
};

// Where a value's cell is, as the reader reaches it: through a reader-relative
// route to a cell on the design hierarchy, as a member of a namespace, whose
// one program-global cell (LRM 26.2, 3.12.1) has no per-instance storage to
// route to, or as a static property, a cell the class -- or each of its
// run-time classes, where it has any -- keeps rather than any object of it
// (LRM 8.9). One target serves every consumer of the reference --
// value read, value write, and change observation -- so the name is neutral to
// the consumer and owned by none of them. A value with no cell at all has no
// target: a compile-time constant folds where it is used, leaving nothing to
// read through and nothing to observe.
using ValueTarget =
    std::variant<RoutedValueRef, NamespaceValueRef, StaticPropertyRef>;

}  // namespace lyra::hir
