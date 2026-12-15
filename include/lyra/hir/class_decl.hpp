#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/field_id.hpp"
#include "lyra/hir/fixed_name.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/static_property_id.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::hir {

// A source-written property initializer (LRM 8.7): the assignment that
// runs against the receiver during construction, before the user
// constructor body, on the property named by `target`. `value` lives in
// the constructor body's expression arena so an initializer that reads
// another property or a formal parameter reaches the same procedural var
// the body would.
struct FieldInit {
  FieldId target;
  ExprId value;

  auto operator==(const FieldInit&) const -> bool = default;
};

// A source-written initializer of what the class keeps (LRM 8.9, 6.21, 10.5):
// the assignment that runs once before any initial or always procedure, on the
// static property or method's static variable named by `target`. Distinct from
// `FieldInit` because it runs once for the cell rather than once per instance
// constructed. `value` lives in the arena below, separate from the constructor
// body's, because the initializer cannot read a per-instance formal or self and
// must not share the constructor body's expression identities.
struct StaticPropertyInit {
  StaticPropertyId target;
  ExprId value;
  // The block or subroutine of a method the initializer was written in, for a
  // static variable a method declares, whose name a construct in it reports
  // (LRM 21.2.1.5); nothing for a static property, written in the class.
  std::optional<ProceduralScopeId> lexical_scope;

  auto operator==(const StaticPropertyInit&) const -> bool = default;
};

// A construction-protocol fact (LRM 8.7): the arguments the base class's
// constructor is entered with, before this class's own body runs. Its
// expressions live in the enclosing constructor body's expression arena, so an
// argument that reads a formal parameter reaches the same procedural var the
// body would. The list is complete however the source arrived at it -- an
// explicit `super.new(...)`, the arguments on an extends specifier, each
// argument a constructor's `default` keyword took, handed on as the formal it
// was taken as (LRM 8.17), or none where the base constructor declares no
// formal -- so an empty list means the base takes nothing rather than that
// nobody computed one.
//
// Its piece of source is where the source enters the base: the call it wrote,
// or the class where it wrote none.
struct BaseCall {
  std::vector<ExprId> arguments;
  source::SpanId span;

  auto operator==(const BaseCall&) const -> bool = default;
};

// The position of one instance among those a run-time class is applied to
// (LRM 6.22, 8.25), the instance declaring the class first where one does.
struct InstancePosition {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const InstancePosition&) const
      -> std::strong_ordering = default;
};

inline constexpr InstancePosition kDeclaringInstancePosition{0};

// A class a run-time class of a specialization a namespace holds resolves as
// it is linked (LRM 8.25): `cls`, applied to the instances at `positions` among
// those the specialization is applied to, in `cls`'s order of them.
struct RunTimeClassReference {
  ClassId cls;
  std::vector<InstancePosition> positions;

  auto operator==(const RunTimeClassReference&) const -> bool = default;

  struct Hash {
    auto operator()(const RunTimeClassReference& reference) const
        -> std::size_t {
      std::size_t seed = reference.cls.value;
      for (const InstancePosition position : reference.positions) {
        base::HashCombine(seed, position.value);
      }
      return seed;
    }
  };
};

// The run-time classes a class of instances a namespace holds references, each
// kept once however many of its bodies name it.
using RunTimeClassReferences = base::Interner<
    RunTimeClassReference, RunTimeClassReferenceId,
    RunTimeClassReference::Hash>;

// What linking each run-time class of a class that is a type of instances
// (LRM 6.22, 8.25) fills in from other run-time classes: what the class
// extends, where that is such a type too, and each interface class of
// instances its declaration names -- what it implements, or what an interface
// class extends (LRM 8.26.2) -- in the order written, an object of the class
// being of each. A class of instances a namespace holds also lists
// `references`, every one its bodies and these name, which a reach of its own
// names a position of; any other class reaches them as slots of the scope
// declaring it.
struct RunTimeClassLinkage {
  std::optional<RunTimeClassReach> base;
  std::vector<RunTimeClassReach> local_interfaces;
  RunTimeClassReferences references;

  auto operator==(const RunTimeClassLinkage&) const -> bool = default;
};

// The bodies of a class this unit declares (LRM 8): what lowering the class
// compiles, beside what the class declares, which every unit reading it asks
// about and which the class's declaration states -- what it extends and
// implements, whether it is an interface class, what each method is in
// dispatch. A class is a scope of the name tree (LRM 23.9), and the scope that
// declares it says so -- a class declared inside a structural scope is a type
// of that scope's instance (LRM 6.22), so its bodies name that instance's
// declarations and count their hops from it. Each method (LRM 8.6) is a
// subroutine reached through the object, reading the receiver and the class's
// properties through it. A method's identity exists before its lowered form
// does: one method's body may name another the source declared later
// (LRM 13.7), and a method declared `extern` has its body outside the class
// body entirely (LRM 8.24). Every member is at the position the class's
// declaration gives it, so the declaration and the bodies are read with one
// coordinate: a property's is where the class places it, and a method's is its
// position among the methods the class declares.
//
// Its piece of source is where the source declares the class. What is built
// for the class as a whole -- the code linking its run-time class and running
// its static initializers, and what `randomize()` and a copy run -- was written
// nowhere of its own and is reported there, as a C++ compiler places the
// members it declares implicitly at the class.
//
// `constructor` is the class's `new` (LRM 8.7). Every regular class has
// one: the user-written `function new` when the source declares it, the
// implicit one taking every argument of the constructor it extends where the
// class extends `B(default)` and declares none (LRM 8.17), otherwise a
// synthesized empty constructor, matching the implicit `new` the LRM provides
// when the source omits one. An interface class carries a synthesized stub that
// no consumer invokes -- an interface class object cannot be constructed (LRM
// 8.26.5).
//
// `base_call` peers with `constructor` because forwarding to the base is a
// class-level construction fact, not a statement inside the ctor body (LRM
// 8.7) -- the source may state it nowhere, or on the extends specifier, and it
// happens either way. Any argument expression referencing the ctor's own
// formals lives in that body's arena. It is read only where the class extends
// another, and is complete there: a class that extends another enters that
// base's construction, so "nobody computed the arguments" is not a state this
// reaches.
//
// `run_time_class` is what the class names of the types the run makes, where
// it is a type of instances, and empty otherwise.
//
// `field_inits` peers with `constructor` for the same reason: an initializer
// executes as part of the class's construction protocol before the user
// body's statements, and its expressions live in the constructor body's
// arena. Only fields the source declared with an explicit `= value` appear
// here; a field without one takes its type's Table 7-1 default at
// construction.
//
// `static_init` is the arena hosting each static property's initializer
// expression tree (LRM 10.5), kept separate from the constructor body because
// such an initializer runs once for the cell rather than once per instance
// constructed. It is a bare `ProceduralBody` -- no `self`, no receiver --
// because the code carries no per-instance context. They run once for the
// class where it is a type of no instance, and once for each of its run-time
// classes otherwise.
//
// `static_property_inits` pairs each source-written `= value` initializer
// with what the class keeps that it sets -- its static properties in source
// order, then its methods' static variables; expressions live in
// `static_init.exprs`. One without a source initializer takes its type's
// Table 7-1 default and does not appear here.
//
// `fixed_name` is the class's name as far as its text fixes it (LRM
// 21.2.1.5): the class and whatever declares it short of an instance.
//
// `procedural_scopes` owns the lexical declaration scopes (LRM 9.3.4) of
// every body this class declares -- each method's root scope and the
// begin/end, fork, and foreach scopes nested inside it. A class owns its
// methods' declaration scopes the same way a structural scope owns its
// processes', so a body reaches its scope tree the same way wherever it was
// declared.
struct ClassDecl {
  source::SpanId span;
  base::Registry<SubroutineDecl, MethodId> methods;
  SubroutineDecl constructor;
  BaseCall base_call;
  RunTimeClassLinkage run_time_class_linkage;
  std::vector<FieldInit> field_inits;
  ProceduralBody static_init;
  std::vector<StaticPropertyInit> static_property_inits;
  base::Registry<ProceduralScopeDecl, ProceduralScopeId> procedural_scopes;
  FixedName fixed_name;

  auto operator==(const ClassDecl&) const -> bool = default;
};

}  // namespace lyra::hir
