#pragma once

#include <cstdint>
#include <optional>
#include <string>
#include <vector>

#include "lyra/base/indexed_arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/field_id.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/randomization_hook.hpp"
#include "lyra/hir/static_property_id.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/random_qualifier.hpp"

namespace lyra::hir {

// One property a class declares (LRM 8.4, 8.9): its name and type, whether it
// is random (LRM 18.4), and whether a shallow copy of an object takes what it
// holds (LRM 8.12). A copy makes no instance of a covergroup the class embeds
// (LRM 19.4), so the variable naming one is not copied, and neither is a
// property Lyra's own text of a class of `std` keeps for the one object, such
// as the list of the processes waiting on it.
struct DeclaredProperty {
  std::string name;
  TypeId type;
  support::RandomQualifier random = support::RandomQualifier::kNone;
  bool copied = true;

  auto operator==(const DeclaredProperty&) const -> bool = default;
};

// The properties of an object of a class, each at the position the class
// places it: the ones another unit may name first, in the order the class
// declares them, then the `local` ones, so adding a `local` property moves no
// position a referrer counted. A class declares at most one member under a
// name, and a property is found by it.
using DeclaredProperties =
    base::IndexedArena<DeclaredProperty, FieldId, base::ByName<std::string>>;

// One variable the class itself keeps rather than an object of it: a static
// property (LRM 8.9), or a static variable a method or the constructor
// declares (LRM 6.21), each named as the class names it -- a property with no
// scope between, a subroutine's static through the subroutine and every block
// between.
struct DeclaredStatic {
  support::QualifiedName name;
  TypeId type;
  support::RandomQualifier random = support::RandomQualifier::kNone;

  auto operator==(const DeclaredStatic&) const -> bool = default;
};

// What the class itself keeps (LRM 8.9, 6.21): its static properties, placed
// as its other properties are, then the static variables of its methods and
// its constructor, subroutine by subroutine in the order the class places its
// methods, the constructor last, and each one's in the order it declares them.
// Each is found by the name the class names it by.
using DeclaredStaticProperties = base::IndexedArena<
    DeclaredStatic, StaticPropertyId, base::ByName<support::QualifiedName>>;

// The methods a class declares, each at the position the class places it: the
// ones it defines, then its pure virtual prototypes (LRM 8.21), then its
// constraint blocks (LRM 18.5), then the method making each covergroup it
// embeds (LRM 19.4.1), so a position counted here is the method's own. A class
// declares at most one method under a name, and a method is found by it.
using DeclaredMethods =
    base::IndexedArena<DeclaredMethod, MethodId, ByPrototypeName>;

// The method among `methods` that `randomize()` calls in place of `hook` on an
// object of the class (LRM 18.6.2), or nothing where the class declares none.
[[nodiscard]] inline auto MethodReplacing(
    const DeclaredMethods& methods, RandomizationHook hook)
    -> std::optional<MethodId> {
  for (const MethodId id : methods.Ids()) {
    if (methods.Get(id).replaces == hook) return id;
  }
  return std::nullopt;
}

// The covergroups a class embeds (LRM 19.4), in the order of the methods
// making them among `methods`.
[[nodiscard]] inline auto EmbeddedCovergroupsOf(const DeclaredMethods& methods)
    -> std::vector<CovergroupId> {
  std::vector<CovergroupId> embedded;
  for (const DeclaredMethod& method : methods) {
    if (method.makes.has_value()) embedded.push_back(*method.makes);
  }
  return embedded;
}

// One behavior of an interface class a value of a class is also a value of
// (LRM 8.26.5), and the behavior of the class's own lineage answering it, as
// the front end resolved its name there (LRM 8.26.2). Nothing answers it where
// the class is abstract and leaves the implementation to a class extending it.
struct ConformingBehavior {
  ClassMethodTarget interface_behavior;
  std::optional<ClassMethodTarget> answered_by;

  auto operator==(const ConformingBehavior&) const -> bool = default;
};

// What a construction of a class is entered with (LRM 8.7): each formal's
// direction and type, as a method's prototype states them, and at the position
// of each formal that has a default, the method evaluating it (LRM 13.5.3).
// That is a method of the class that wrote the default: this class for a formal
// of its own, and for one its `default` keyword took from the constructor it
// extends, the class whose constructor wrote it, since the formal comes with
// that default (LRM 8.17).
struct DeclaredConstructor {
  CalleeInterface interface;
  std::vector<std::optional<ClassMethodTarget>> defaults;

  auto operator==(const DeclaredConstructor&) const -> bool = default;
};

// Who says what the run-time classes of a class are: the types it is, each with
// static properties of its own (LRM 8.9), that one code serves.
//
// A class that is one type for the whole program and whose code serves no
// other has none, its declaration being the whole of what it is. A
// specialization of a parameterized class (LRM 8.25) has them, which the
// program states, and so has any class that extends or implements one, since an
// object records the one type it is of and what it inherits reads that: one
// stated whole where it is a type of no instance, and otherwise a pattern the
// run makes one from for each tuple of instances the types it is given belong
// to. The class's code does not tell the two apart. A class a structural scope
// declares is a type of each instance of it (LRM 6.22), and the instance says
// what its run-time class there names.
enum class RunTimeClassMaker : std::uint8_t { kNone, kProgram, kInstance };

// What a class declares (LRM 8), as the front end elaborated it and as every
// unit asks about it: the one answer to every question about a class, whether
// the unit asking declares it or reaches it in another unit. The unit declaring
// a class computes it once and publishes it as computed (LRM 26.2 puts a
// package's declarations on its signature), so everything another unit's
// compiled output depends on about the class is here and a change to any of it
// is a change to the signature; a unit reaching the class reads it back with
// every identity in it mapped to its own, as rustc's extern providers answer
// the same queries as its local ones, with the same types.
//
// The lists are ordered rather than sets: a property's slot and a virtual
// method's ordinal are counted out of them, so their order is as much a part of
// the signature as their contents.
//
// A class states what it declares and nothing that follows from another class's
// declaration -- no property or method of a class it extends, and no interface
// class it is only by way of one it names -- so a referrer reads each of those
// off the class that declares it. Two things are read along the lineage and
// stated here, so a referrer reads them rather than works them out again: what
// answers each behavior of the interface classes a value of it is also a value
// of, which the front end resolves along the whole lineage (LRM 8.26.2), and
// the method evaluating the default of each formal its constructor's `default`
// keyword took, which belongs to whichever class up a lineage of such
// constructors wrote it (LRM 8.17).
struct ClassDeclaration {
  support::DefPath class_path;
  // The class this one extends, absent where it extends nothing. A referrer
  // reaches an inherited property or method by walking this chain, reading
  // each class's own declaration.
  std::optional<ClassId> base;
  // Whether this is an interface class (LRM 8.26), which holds no storage and
  // whose methods a class implementing it answers through a part of their own.
  bool is_interface_class;
  // The interface classes its declaration names, in the order written (LRM
  // 8.26.2): what a class implements, or what an interface class extends.
  std::vector<ClassId> implements;
  // Every property of an object of the class, as the class places them. A
  // `local` one is named by no other unit (LRM 8.18), but a class of another
  // unit extending this one places its own properties after them all.
  DeclaredProperties properties;
  // Everything the class itself keeps rather than an object of it (LRM 8.9,
  // 6.21). Where the class has no run-time class, each is a cell the class
  // keeps, at its position here; where it has, each is a cell every run-time
  // class of it keeps (LRM 6.22, 8.25), at the same position. A method's static
  // is the class's in the same way, declared here and nowhere in the method's
  // body, so every body and every unit naming it names this entry.
  DeclaredStaticProperties static_properties;
  // What a construction of the class is entered with (LRM 8.7). Absent for an
  // interface class, of which no object is constructed (LRM 8.26.5).
  std::optional<DeclaredConstructor> constructor;
  // Every method the class declares, as the class places them.
  DeclaredMethods methods;
  // Who makes the class's run-time classes. Where it has any, a construction of
  // the class and a call of a method of the class itself are handed the one
  // they are for, and an object records it. An interface class has them as any
  // class does, and has neither a construction nor code (LRM 8.26).
  RunTimeClassMaker run_time_classes;
  // The scope of the design hierarchy declaring the class, where one does: the
  // first instance each of its run-time classes is applied to, whose body's
  // code is the class's code. Absent for a class a namespace holds.
  std::optional<support::DefPath> instance_scope;
  // Which behavior answers each behavior of every interface class a value of
  // the class is also a value of; none for an interface class.
  std::vector<ConformingBehavior> conforming;

  auto operator==(const ClassDeclaration&) const -> bool = default;
};

// Whether the class has a run-time class, whoever makes it: what its code is
// handed and what an object of it records does not depend on the maker.
[[nodiscard]] inline auto HasRunTimeClass(const ClassDeclaration& declared)
    -> bool {
  switch (declared.run_time_classes) {
    case RunTimeClassMaker::kNone:
      return false;
    case RunTimeClassMaker::kProgram:
    case RunTimeClassMaker::kInstance:
      return true;
  }
  throw InternalError("HasRunTimeClass: unknown RunTimeClassMaker");
}

}  // namespace lyra::hir
