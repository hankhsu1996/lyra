#pragma once

#include <optional>
#include <vector>

#include "lyra/base/registry.hpp"
#include "lyra/diag/source_span.hpp"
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
// The base's part of an object belongs to the instance the base was declared
// in (LRM 6.22), which the object records as it is created, before anything
// runs on it. `declaring_instance` is how this class's own declaring scope
// reaches the base's, and a name in the base's bodies is searched outward from
// there (LRM 23.9) whichever class extends it. Present exactly where the base
// keeps that instance, which is the base's own declaration to say.
//
// `span` is where the source enters the base: the call it wrote, or the class
// where it wrote none.
struct BaseCall {
  std::optional<DeclaringInstanceReach> declaring_instance;
  std::vector<ExprId> arguments;
  diag::SourceSpan span;

  auto operator==(const BaseCall&) const -> bool = default;
};

// One name of an interface class a declaration writes -- what a class
// implements, or what an interface class extends (LRM 8.26.2) -- whose class
// is a type of an instance (LRM 6.22): the interface class, and how the
// declaring scope of the class writing the name reaches the instance whose
// copy it means, as a `new` written there reaches the instance of a class it
// names.
struct InterfaceReach {
  ClassId of;
  DeclaringInstanceReach reach;

  auto operator==(const InterfaceReach&) const -> bool = default;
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
// `interface_reaches` holds one entry for each name of an interface class of
// an instance the declaration writes, in the order written; a name of one that
// belongs to no instance has none. A value of the class is a value of the copy
// each name reaches, and two names of one interface class may reach two
// copies.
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
// because the code carries no per-instance context. Where those expressions
// run is not stated here: it follows what replicates the class declaration,
// which is the declaring scope's to answer.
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
  base::Registry<SubroutineDecl, MethodId> methods;
  SubroutineDecl constructor;
  BaseCall base_call;
  std::vector<InterfaceReach> interface_reaches;
  std::vector<FieldInit> field_inits;
  ProceduralBody static_init;
  std::vector<StaticPropertyInit> static_property_inits;
  base::Registry<ProceduralScopeDecl, ProceduralScopeId> procedural_scopes;
  FixedName fixed_name;

  auto operator==(const ClassDecl&) const -> bool = default;
};

}  // namespace lyra::hir
