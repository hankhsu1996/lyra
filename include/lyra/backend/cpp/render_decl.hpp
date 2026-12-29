#pragma once

#include <span>
#include <string_view>
#include <vector>

#include "lyra/backend/cpp/formatting.hpp"
#include "lyra/backend/cpp/scope_view.hpp"
#include "lyra/backend/cpp/target_text.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::backend::cpp {

// A parameter list, each parameter written as its type then its name. Every
// formal is passed by value, a `ref` one included: its type is itself the
// reference, so the aliasing is carried by the type (LRM 13.5.2).
void WriteParameters(
    const mir::CompilationUnit& unit, const mir::CallableCode& code,
    std::span<const mir::LocalId> params, TargetText& out);

// The implementation of the library's traits for `self_type`: a struct
// declaring each of its items, built as MIR states them, as a static function,
// which takes the object, where it takes one, as its first parameter.
void RenderImpl(
    const mir::CompilationUnit& unit, mir::TypeId self_type,
    std::span<const mir::TypeOperationBody> items, TargetText& out);

// The definition of the item `item`, a static function of the struct holding
// its type's implementation, written in a code file every unit naming the type
// writes alike and the project compiles once.
void RenderImplItemDefinition(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    const mir::TypeOperationBody& item, TargetText& out);

// A body as a free function of the file writing it, `auto name(params) -> R`,
// its object, where it takes one, the first of its parameters: declared, and
// defined as `defined` says, the definition the same text in every file stating
// it, since it names no constant of one unit.
void RenderFreeFunctionDeclaration(
    const mir::CompilationUnit& unit, std::string_view name,
    const mir::CallableCode& code, TargetText& out);
void RenderFreeFunctionDefinition(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    DefinedAs defined, std::string_view name, const mir::CallableCode& code,
    TargetText& out);

// Text for the unit's headers, which other units include, and text for its code
// file.
struct UnitText {
  TargetText signature;
  TargetText code;
};

// `class C;` for every class of the unit no other unit names, written into the
// code file ahead of every class, so a field or parameter can point at a class
// defined later. A class another unit may name is declared by whatever text
// names it, and one declared inside another where that one is defined.
auto RenderUnitInternalForwardDeclarations(const mir::CompilationUnit& unit)
    -> TargetText;

// A class another unit may name, whose text goes into a header.
struct PublishedClass {
  mir::ClassId id;
  TargetText text;
};

// Every class of the unit, split by who reads it. A class another unit may
// name goes into a header, each after the classes it derives from and the one
// it is declared inside, so those sharing a header are in an order that
// compiles; every other class goes into the code file. Member function
// definitions all go into the code file after every class, since one may use
// any class of the unit: a scope's body reads its parent's members, and the
// parent's body builds that scope. So does the definition each class's objects
// carry, defined after them since it names their bodies: at the unit's
// namespace for a class others may name, and in the namespace with no name,
// where the class itself is, for one nothing else names. What a class keeps
// for its own bodies goes into the code file ahead of every body, for each
// class whose definitions are there.
struct UnitClasses {
  std::vector<PublishedClass> published;
  TargetText internal;
  TargetText details;
  TargetText definitions;
  TargetText object_definitions;
  TargetText internal_object_definitions;
};

// Every render below that writes a body reports into `report` what it has no
// form for, and goes on.
auto RenderUnitClasses(
    const mir::CompilationUnit& unit, UnitRenderReport& report) -> UnitClasses;

// The unit's closures: each type declared ahead of the functions the unit's
// types are given, which a function taken at a closure names; each type
// defined; and each body.
struct UnitClosures {
  TargetText forwards;
  TargetText declarations;
  TargetText definitions;
};

// Every closure of the unit as a type of its own: its captures as members and
// its one body. A body that borrows its closure, as Rust's `Fn` and `FnMut`
// take `&self` and `&mut self`, is the call operator, run against the closure
// it was called on; one that takes over the box it was made in, as `FnOnce`
// takes `self`, is a static function taking that box, so the captures live for
// as long as the execution does. Either way the body's first local is the
// closure it reads its captures through. The types are declared ahead of every
// body that builds one, and the bodies after every class, since a body may use
// any of them.
auto RenderUnitClosures(
    const mir::CompilationUnit& unit, UnitRenderReport& report) -> UnitClosures;

// The functions of the unit's namespace as free functions, by who calls one:
// what another unit names -- package functions and tasks, DPI-C imports, the
// entry points of DPI-C exports, the entries a namespace is brought up
// through -- in the unit's own namespace and header; the entry that makes an
// object of one body, which is that body's, in its namespace and header; and
// those nothing outside this artifact names, declared and defined in its code
// file alone, so two bodies of one unit each keep their own. An import is only
// declared; the user's C code defines it.
struct UnitCallables {
  UnitText of_unit;
  UnitText of_body;
  UnitText of_artifact;
};

auto RenderUnitCallables(
    const mir::CompilationUnit& unit, UnitRenderReport& report)
    -> UnitCallables;

// The structs and unions the unit declares, each the C++ type every unit naming
// it spells it as, with its methods as members. Each goes into a header of its
// own, which a unit naming it includes, and every method is defined once, in
// the code file.
struct UnitRecord {
  mir::RecordId id;
  TargetText declaration;
};

struct UnitRecords {
  std::vector<UnitRecord> declared;
  TargetText code;
};

auto RenderUnitRecords(
    const mir::CompilationUnit& unit, UnitRenderReport& report) -> UnitRecords;

// The unit's package variables (LRM 26.2): declared in the header, so other
// units can name them, and defined once in the code file.
auto RenderUnitStaticVariables(const mir::CompilationUnit& unit) -> UnitText;

// The definitions of what the unit describes of itself apart from any class or
// callable, for its code file, after every constant and callable they point at
// is declared: the typespec of each typedef the body declares (LRM 37.25), and,
// where the unit is a package or the compilation unit's scope, what that states
// of itself (LRM 37.10). Every text naming one declares it itself.
auto RenderUnitDescriptions(
    const mir::CompilationUnit& unit, UnitRenderReport& report) -> TargetText;

// A static datum, a `const` variable of static storage duration: its
// declaration, written in the scope it is a member of, and its definition,
// holding `value`, written where `in` says, after every class and body it
// names.
void RenderVarDecl(
    const mir::CompilationUnit& unit, const mir::StaticDataKey& key,
    TargetText& out);
void RenderVarDefinition(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    const mir::StaticDataKey& key, const mir::ConstantValue& value,
    WrittenIn in, TargetText& out);

// The global C symbol for each foreign name the unit declares on a scope. Every
// unit declaring that scope writes the same definition, and the linker keeps
// one.
void RenderForeignScopeSymbols(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    TargetText& out);

}  // namespace lyra::backend::cpp
