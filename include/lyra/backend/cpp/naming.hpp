#pragma once

#include <array>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <variant>

#include "lyra/backend/cpp/target_text.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/block_body_ordinal.hpp"
#include "lyra/mir/bring_up_entry.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/dispatch_table.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/object_of_body.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/static_property_id.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/class_name.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/integral_operation.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/scope_kind.hpp"
#include "lyra/support/value_operation.hpp"
#include "lyra/support/value_step.hpp"

namespace lyra::backend::cpp {

// Every name the compiler makes up starts with `sv_`, and a source name that
// starts with it is escaped rather than written as is. SystemVerilog reserves
// no identifier for the compiler, so without the prefix a made-up name could
// collide with one the design declares.
inline constexpr std::string_view kMintedPrefix = "sv_";

// The file an emitted project defines the program's entry function in.
inline constexpr std::string_view kEntryFile = "main.cpp";

// Words C++ does not accept as a name: keywords, the alternative operator
// spellings, and identifiers with a special meaning ([lex.key], [lex.name]
// table 4). SystemVerilog reserves none of them, so a design may declare any.
// The last group would compile as a name and is listed anyway: escaping one
// only makes it read worse, while missing one breaks the build. `main` is
// listed as well: the program's entry function is defined in `main.cpp`, and a
// body's code file is named after the body.
inline constexpr auto kCppReservedWords = std::to_array<std::string_view>(
    {"alignas",
     "alignof",
     "and",
     "and_eq",
     "asm",
     "auto",
     "bitand",
     "bitor",
     "bool",
     "break",
     "case",
     "catch",
     "char",
     "char16_t",
     "char32_t",
     "char8_t",
     "class",
     "co_await",
     "co_return",
     "co_yield",
     "compl",
     "concept",
     "const",
     "const_cast",
     "consteval",
     "constexpr",
     "constinit",
     "continue",
     "contract_assert",
     "decltype",
     "default",
     "delete",
     "do",
     "double",
     "dynamic_cast",
     "else",
     "enum",
     "explicit",
     "export",
     "extern",
     "false",
     "final",
     "float",
     "for",
     "friend",
     "goto",
     "if",
     "import",
     "inline",
     "int",
     "long",
     "main",
     "module",
     "mutable",
     "namespace",
     "new",
     "noexcept",
     "not",
     "not_eq",
     "nullptr",
     "operator",
     "or",
     "or_eq",
     "override",
     "post",
     "pre",
     "private",
     "protected",
     "public",
     "register",
     "reinterpret_cast",
     "requires",
     "return",
     "short",
     "signed",
     "sizeof",
     "static",
     "static_assert",
     "static_cast",
     "struct",
     "switch",
     "template",
     "this",
     "thread_local",
     "throw",
     "true",
     "try",
     "typedef",
     "typeid",
     "typename",
     "union",
     "unsigned",
     "using",
     "virtual",
     "void",
     "volatile",
     "wchar_t",
     "while",
     "xor",
     "xor_eq"});

// How each kind of name is spelled in the emitted C++. Every site that writes a
// name takes it from here, so a declaration and its uses cannot spell it
// differently. These types are written straight into the output; a site that
// needs the characters as a string, such as a file path, converts them first.
// Each holds views into the MIR or into constant words, which outlive the
// writing.

// A name from the source, as a C++ identifier. SystemVerilog allows any
// printable non-space character in an escaped identifier (LRM 5.6.1), while C++
// allows letters, digits and underscores and reserves some words. A name C++
// accepts, that does not start with `sv_` and that is not a name the emitted
// text writes unqualified for a header's declaration, `std` or `svBitVecVal`,
// is written as is: `count` stays `count`. Anything else becomes `sv_esc_` and
// its bytes, each letter or digit as itself, an underscore doubled and any
// other byte as an underscore and two hex digits, so `\a.b ` becomes
// `sv_esc_a_2eb_20` and a body named `Top#3f` becomes `sv_esc_Top_233f`.
// Replacing the bad characters instead
// (`a.b` -> `a_b`) could turn two different source names into one C++ name,
// and the escaped form can collide with neither a plain name nor a made-up
// one.
//
// Names C++ reserves to the implementation but still compiles -- a double
// underscore, an underscore before a capital -- are left plain.
struct SourceName {
  std::string_view name;
};

// A name made from a kind and a position: `sv_local_3`. Where the source gave
// the declaration an identifier it is appended, `sv_local_3_count`, so the
// output reads like the design while the position alone keeps two
// declarations apart.
struct MintedName {
  std::string_view what;
  std::uint32_t ordinal;
  std::optional<std::string_view> source;
};

// A made-up name with no position, `sv_create`, for a declaration there is only
// ever one of where it stands.
struct MintedWord {
  std::string_view word;
};

// A name written exactly as given, because something outside this compiler
// already spells it that way.
struct VerbatimName {
  std::string_view text;
};

// A name made from the scopes leading to a declaration, for one whose own name
// does not tell it from every other name of the namespace it is declared in:
// `sv_class_b1_g_c1_C` for class `C` declared in block `g`, and
// `sv_type_b1_g_t7_entry_t` for a structure `entry_t` declared there. `what`
// says which kind of declaration it is. Each step is the letter of its kind
// and then the length of its name as a C++ identifier and that identifier, or
// for a step with no name the position it stands at, and after a name whatever
// else tells the step from its siblings, each behind a letter of its own. So
// where one step ends is stated rather than read off a separator and two paths
// never spell alike.
struct MintedPathName {
  std::string_view what;
  std::span<const support::DefPathData> steps;
};

// The name of a variable a scope keeps for one of its subroutines, made from
// the scopes between that scope and the variable and then the variable's own
// name, spelled as a path name's steps are: `sv_static_s5_visit_v5_count` for
// `visit.count`. It shares a namespace with the scope's own variables and
// properties, which keep their source names, so it is made up as every such
// name is.
struct MintedStaticName {
  std::span<const support::DefPathData> steps;
  std::string_view variable;
};

// A source name behind a word saying what kind of declaration it names, for a
// declaration the source names but whose name alone would not do: one declared
// where a header or the runtime declares names of its own, `sv_unit_Top` for
// the namespace of unit `Top`; and one its name alone does not tell from the
// others of its scope, a generate block that is not the first of its scope
// under its label (LRM 27.5), `sv_gen_1_g`, or an application of one the
// design fixed something for (LRM 27.3), `sv_gen_<digest>_g`. What tells it
// apart comes first, and the source name follows so the output reads like the
// design.
struct MintedSourceName {
  std::string_view what;
  std::uint32_t disambiguator;
  std::optional<std::uint64_t> arguments;
  std::string_view source;
};

// The name a method that takes part in dispatch, or answers what the runtime
// library asks of an object, is spelled by in every unit naming it: as the
// source wrote it, or as the library names the function it answers.
using CppDispatchName = std::variant<SourceName, VerbatimName>;

// The name of the entry of a method, made from the method's dispatch name:
// `sv_entry_f` for the entry of a method `f`. A method is named alike in every
// unit that names it, so a unit naming another unit's entry spells it as the
// defining unit does.
struct EntryName {
  CppDispatchName method;
};

// The name of the definition the objects of a class carry, made from the
// class's name as C++ spells it: `sv_definition_D` for class `D`. Every unit
// spells a class's name alike, so every unit spells this one alike.
struct DefinitionName {
  std::string of_class;
};

// The name of the static datum recording what a body accesses (LRM
// 9.2.2.2.1), made from the body's name as C++ spells it: `sv_summary_f` for a
// body `f`, declared beside it, as a static a function declares is named under
// the function's own name. Every unit spells a body's name alike, so every unit
// spells this one alike. Only a body an implicit list follows a call into has
// one, and a class or a namespace declares every such body.
struct AccessSummaryName {
  std::string of_body;
};

// The name of a static datum recording where a piece of source lies, by the
// piece's owner and its number there: `sv_data_2_5`. A piece is numbered
// within the body's own lowering, so the name is the body's, in the body's
// namespace, and the body's data file defines it there.
struct StaticDataName {
  source::SpanId piece;
};

// The name of what the program states of the run-time classes of a class (LRM
// 8.25), made from the word for what that is, the name of the specialization it
// is of and the scopes leading to its class there, spelled as a path name's
// steps are: `sv_run_time_class_n3_p_C_c1_C`. The design root defines every one
// of them in its own namespace, so the specialization is part of the name.
struct RunTimeClassName {
  std::string_view what;
  std::string_view specialization;
  std::span<const support::DefPathData> steps;
};

// Any of the above, for a declaration whose kind decides which.
using CppName = std::variant<
    SourceName, MintedName, MintedWord, VerbatimName, MintedPathName,
    MintedStaticName, MintedSourceName, EntryName, DefinitionName,
    AccessSummaryName, StaticDataName, RunTimeClassName>;

void WriteOne(TargetText& out, SourceName name);
void WriteOne(TargetText& out, const MintedName& name);
void WriteOne(TargetText& out, MintedWord name);
void WriteOne(TargetText& out, VerbatimName name);
void WriteOne(TargetText& out, MintedPathName name);
void WriteOne(TargetText& out, MintedStaticName name);
void WriteOne(TargetText& out, const MintedSourceName& name);
void WriteOne(TargetText& out, const EntryName& name);
void WriteOne(TargetText& out, const DefinitionName& name);
void WriteOne(TargetText& out, const AccessSummaryName& name);
void WriteOne(TargetText& out, StaticDataName name);
void WriteOne(TargetText& out, RunTimeClassName name);
void WriteOne(TargetText& out, const CppName& name);

[[nodiscard]] inline auto ToCppName(std::string_view name) -> SourceName {
  return SourceName{.name = name};
}

// The source name `source` behind the word `what`, `sv_<what>_<source>`.
[[nodiscard]] inline auto MintedCppSourceName(
    std::string_view what, std::string_view source) -> MintedSourceName {
  return MintedSourceName{
      .what = what,
      .disambiguator = 0,
      .arguments = std::nullopt,
      .source = source};
}

// The namespace a unit's declarations live in, `sv_unit_Top` for unit `Top`.
// It is declared at the global scope, where the C library, the header the
// standard gives DPI-C (LRM Annex H) and the runtime declare names and macros
// of their own -- `sync`, `svBit`, `EOF` -- which a unit's name may be, so it
// carries the prefix none of them declares.
[[nodiscard]] inline auto UnitNamespaceOf(std::string_view unit_name)
    -> MintedSourceName {
  return MintedCppSourceName("unit", unit_name);
}

// The qualifier for a reference into a unit's namespace, `::sv_unit_Top`,
// written from the global scope in every text, the unit's own included.
struct UnitScope {
  std::string_view unit_name;
};

void WriteOne(TargetText& out, UnitScope scope);

[[nodiscard]] inline auto CppUnitScope(std::string_view unit_name)
    -> UnitScope {
  return UnitScope{.unit_name = unit_name};
}

// The namespace what only one body of a unit states is in, `sv_body_Top`: one
// inside the unit's, named after the body, so the body's own text sees the
// unit's declarations and another body's stands apart from it.
[[nodiscard]] inline auto BodyNamespaceOf(std::string_view body_name)
    -> MintedSourceName {
  return MintedCppSourceName("body", body_name);
}

// The qualifier for a reference into that namespace,
// `::sv_unit_Top::sv_body_Top`.
struct BodyScope {
  std::string_view unit_name;
  std::string_view body_name;
};

void WriteOne(TargetText& out, BodyScope scope);

[[nodiscard]] inline auto CppBodyScope(
    std::string_view unit_name, std::string_view body_name) -> BodyScope {
  return BodyScope{.unit_name = unit_name, .body_name = body_name};
}

// The files a unit is emitted as. Both the unit writing a file and every unit
// including it compute the name from here, so a unit can include a file of
// another unit without seeing how that unit was emitted. A file name is a
// string rather than output text, because what uses it first is the code that
// writes the file to disk.
//
// A file of the unit is written by each body stating what it holds, and a
// body's own files by that body alone, so no two kinds of file may be named
// alike: each but the unit's own header ends in a word naming its kind, and no
// name a file is made from holds a dot.

// `Top.hpp`: the class every object of the unit is. It carries the unit's
// name alone, since it is the unit as the source declared it.
[[nodiscard]] inline auto UnitSignatureFileOf(std::string_view unit_name)
    -> std::string {
  return TextOf(ToCppName(unit_name), ".hpp");
}

// `Top.opening.hpp`: the cells and functions the unit's namespace declares. Of
// the program it includes only the files of the types its declarations name,
// and declares itself the classes they only point at, so any class file, of
// this unit or another, can include it first.
[[nodiscard]] inline auto UnitOpeningFileOf(std::string_view unit_name)
    -> std::string {
  return TextOf(ToCppName(unit_name), ".opening.hpp");
}

// The scope a member of a unit's namespace is named from, `::sv_unit_P`, where
// text names a function, a variable or a bring-up entry the namespace declares:
// the text then needs those declarations, so it includes the namespace's header
// as it names one.
struct NamespaceMemberScope {
  std::string_view unit_name;
};

inline void WriteOne(TargetText& out, NamespaceMemberScope scope) {
  out.Require(UnitOpeningFileOf(scope.unit_name));
  Write(out, CppUnitScope(scope.unit_name));
}

[[nodiscard]] inline auto CppNamespaceMemberScope(std::string_view unit_name)
    -> NamespaceMemberScope {
  return NamespaceMemberScope{.unit_name = unit_name};
}

// `Body.body.hpp`: the entry that makes an object of one body, which only that
// body writes. The design root's one body is named as its unit is, so this
// name stands apart from the unit's files by its kind alone.
[[nodiscard]] inline auto BodyHeaderFileOf(std::string_view body_name)
    -> std::string {
  return TextOf(ToCppName(body_name), ".body.hpp");
}

// `Body.cpp`: the translation unit of one body, defining everything the
// headers declare.
[[nodiscard]] inline auto BodyCodeFileOf(std::string_view body_name)
    -> std::string {
  return TextOf(ToCppName(body_name), ".cpp");
}

// `Body.data.cpp`: each static datum recording a place the body's code names,
// which that code only declares, so what the data say changes this file and
// leaves the code's alone.
[[nodiscard]] inline auto BodyDataFileOf(std::string_view body_name)
    -> std::string {
  return TextOf(ToCppName(body_name), ".data.cpp");
}

// `Top.Pair.types.hpp`: one struct or union a unit declares, alone in its
// file, which a value of it needs complete wherever it is held. It includes the
// file of each it holds by value, so whichever file is included first, every
// one is defined after what it is built from. None can hold itself by value, so
// those files form no cycle -- while two units' may each hold the other's, so a
// file holding all of one unit's would.
[[nodiscard]] inline auto UnitRecordFileOf(
    std::string_view unit_name, const CppName& record_name) -> std::string {
  return TextOf(ToCppName(unit_name), ".", record_name, ".types.hpp");
}

// `Top.Base.class.hpp`: one class of the unit other than the one its objects
// are -- one the source declared, or the class of a generate block -- alone in
// its file, which a class extending it, or the body building it, needs
// complete. It includes the file of each class it derives from, so whichever
// file is included first, every class is defined after its bases and only
// once.
[[nodiscard]] inline auto UnitClassFileOf(
    std::string_view unit_name, const CppName& declared_as) -> std::string {
  return TextOf(ToCppName(unit_name), ".", declared_as, ".class.hpp");
}

[[nodiscard]] inline auto MintedCppName(
    std::string_view what, std::uint32_t ordinal) -> MintedName {
  return MintedName{.what = what, .ordinal = ordinal, .source = std::nullopt};
}

[[nodiscard]] inline auto MintedCppNameWith(
    std::string_view what, std::uint32_t ordinal,
    std::optional<std::string_view> name) -> MintedName {
  return MintedName{.what = what, .ordinal = ordinal, .source = name};
}

[[nodiscard]] inline auto CppDispatchNameOf(
    const mir::CompilationUnit& unit, mir::CallableId method)
    -> CppDispatchName {
  return std::visit(
      Overloaded{
          [](std::string_view name) -> CppDispatchName {
            return ToCppName(name);
          },
          [](support::LibraryCallback callback) -> CppDispatchName {
            return VerbatimName{.text = support::LibraryCallbackName(callback)};
          }},
      mir::DispatchNameOf(unit, method));
}

// The member holding the body of the behavior `method` introduces, in the
// table of the class declaring `method`: named as the behavior.
[[nodiscard]] inline auto CppTableMemberName(
    const mir::CompilationUnit& unit, mir::CallableId method) -> CppName {
  return std::visit(
      [](const auto& name) -> CppName { return name; },
      CppDispatchNameOf(unit, method));
}

// The entry of `method`: the body entering the method on an object handed over
// as the root every object is. The class defining the method and every unit
// naming the entry spell it from here.
[[nodiscard]] inline auto CppDispatchEntryName(
    const mir::CompilationUnit& unit, mir::CallableId method) -> EntryName {
  return EntryName{.method = CppDispatchNameOf(unit, method)};
}

// The name of a function a class owns -- a method, a process, a lifecycle
// body, or the entry of a method -- spelled from what MIR says spells it: an
// entry as the method it enters, a body answering a library callback as the
// callback, the body recording in a new object of a covergroup's class what
// declares the covergroup as `sv_record_declarer`, the class's copy assignment
// as `sv_copy_assignment`, a named body by its name, and any other as
// `sv_body_<n>`, `n` where it stands among the class's callables. The
// declaration, the definition and every call take it from here.
//
// It spells only a body a class declares, because a function of a namespace can
// also be reached by a foreign linkage name or as a fixed entry, which this
// does not spell.
[[nodiscard]] inline auto CppClassCallableName(
    const mir::CompilationUnit& unit, mir::CallableId body) -> CppName {
  return std::visit(
      Overloaded{
          [&](const mir::ReachedAsMethodEntry& reach) -> CppName {
            return CppDispatchEntryName(unit, reach.method);
          },
          [](const mir::ReachedByCallback& reach) -> CppName {
            return VerbatimName{
                .text = support::LibraryCallbackName(reach.callback)};
          },
          [](mir::ReachedAsDeclarerRecorder) -> CppName {
            return MintedWord{.word = "record_declarer"};
          },
          [](mir::ReachedAsCopyAssignment) -> CppName {
            return MintedWord{.word = "copy_assignment"};
          },
          [](const mir::ReachedByName& reach) -> CppName {
            return ToCppName(reach.name);
          },
          [](const mir::ReachedByPosition& reach) -> CppName {
            return MintedCppName("body", reach.position.value);
          }},
      mir::ClassBodyReachOf(unit, body));
}

// The table a class lays the bodies of its behaviors out in, `sv_table`, a
// structure each class declares over the one of the class it extends, with one
// member per behavior it introduces; an interface's holds one per method
// it declares itself. Its member for a behavior is named as the behavior's
// method.
[[nodiscard]] inline auto CppDispatchTableTypeName() -> MintedWord {
  return MintedWord{.word = "table"};
}

// The constant holding a class's table, `sv_methods`, and the one holding its
// table for the interface at `row` among those it implements,
// `sv_methods_<row>`.
[[nodiscard]] inline auto CppDispatchTableName() -> MintedWord {
  return MintedWord{.word = "methods"};
}

[[nodiscard]] inline auto CppInterfaceTableName(std::uint32_t row)
    -> MintedName {
  return MintedCppName("methods", row);
}

// The name of a class field: `sv_field_<slot>`, plus the source name where
// there is one, `sv_field_1_v`. The source name alone would not do: a C++ class
// has one name space for fields and methods, and a scope's class holds the
// cells of every block nested in it beside the subroutines it publishes, so a
// cell `x` of a named block can stand beside a method `x`.
//
// The class declaring the field and another unit reading it both call this,
// each with the slot and the names the class answers, so the two agree.
[[nodiscard]] inline auto CppFieldName(
    std::span<const mir::NamedField> named, mir::FieldId slot) -> MintedName {
  return MintedCppNameWith("field", slot.value, mir::NameOf(named, slot));
}

// The name of a local: `sv_local_<slot>`, plus the source name where there is
// one. The source name alone would not do: two sibling scopes may each declare
// an `n` -- two `matches` patterns in one block each bind their own (LRM
// 12.6.1) -- and a function's locals are all declared in one C++ scope.
[[nodiscard]] inline auto CppLocalName(
    std::span<const mir::NamedLocal> named, mir::LocalId local) -> MintedName {
  return MintedCppNameWith("local", local.value, mir::NameOf(named, local));
}

// The name of a variable the source reaches by `name` within the scope keeping
// it: its own name where no scope stands between, and otherwise one made from
// the scopes between and its name, since a static variable of a subroutine
// shares the namespace with the properties or variables of the scope keeping
// it, which may carry its name.
[[nodiscard]] inline auto CppQualifiedVariableName(
    const support::QualifiedName& name) -> CppName {
  if (name.within.data.empty()) return ToCppName(name.name);
  return MintedStaticName{
      .steps = std::span<const support::DefPathData>{name.within.data},
      .variable = name.name};
}

// The names of a class's static cells and a unit's static variables: what a
// source name reaches is named as above, and the rest were added by lowering,
// for state that outlives one call, and are `sv_cell_<n>` or
// `sv_variable_<n>`.
[[nodiscard]] inline auto CppStaticPropertyName(
    std::span<const mir::NamedStaticProperty> named, mir::StaticPropertyId slot)
    -> CppName {
  if (const support::QualifiedName* name = mir::NameOf(named, slot)) {
    return CppQualifiedVariableName(*name);
  }
  return MintedCppName("cell", slot.value);
}

[[nodiscard]] inline auto CppStaticVariableName(
    std::span<const mir::NamedStaticVariable> named,
    mir::StaticVariableId variable) -> CppName {
  if (const support::QualifiedName* name = mir::NameOf(named, variable)) {
    return CppQualifiedVariableName(*name);
  }
  return MintedCppName("variable", variable.value);
}

// The name of the class every object of a unit is, `sv_scope_Top` for unit
// `Top`. Text inside a class of the design names the unit's classes
// unqualified, and every such class inherits the members of the runtime's
// class it extends, `Watched` among them, which lookup finds first; so the
// name carries the prefix no member of the runtime's classes has.
[[nodiscard]] inline auto CppScopeClassName(std::string_view name)
    -> MintedSourceName {
  return MintedCppSourceName("scope", name);
}

// A path naming a class ends in a generate block, whose class realizes a scope
// of the design hierarchy (LRM 23.6), in a class the source declared (LRM
// 8.3), or in the class keeping a class's static properties. One ending in
// anything else reached a class's name by a defect.
[[noreturn]] inline void ThrowNamesNoClass() {
  throw InternalError(
      "backend::cpp: a class is named by a path ending in neither a generate "
      "block nor a class -- please report this as a bug");
}

// The name the class another unit reaches as `class_path` of `unit_name` is
// declared under. The declaring unit and every unit naming the class ask here
// with the same two facts, so they spell it alike with no record between them.
//
// The class an instance of the unit is takes the unit's name as a scope's
// class. The class of a generate block is declared in the unit's namespace,
// never inside the class of the scope holding it, since which blocks an object
// holds is a fact of how that object is built and none of what its class
// declares, so only a body building a block states the block's class; it takes
// a name made from its whole path, `sv_block_b1_g`, as javac flattens a nested
// class to `Outer$Inner` at the top level of its package. A class the source
// declared (LRM 8.3) is declared in the unit's namespace whichever scope of the
// unit wrote it, since a class of another unit may extend it, and takes a name
// made from its whole path, `sv_class_c5_Quiet`, with the digest of its
// bindings for a specialization of a generic class (LRM 8.25): the path tells
// it from a class of the same name another scope declares, and the prefix from
// a member the runtime's classes declare under that name. So does the class
// keeping a class's static properties.
[[nodiscard]] inline auto CppPublishedClassName(
    std::string_view unit_name, const support::DefPath& class_path) -> CppName {
  const std::span<const support::DefPathData> steps{class_path.data};
  if (steps.empty()) {
    return CppScopeClassName(unit_name);
  }
  return std::visit(
      Overloaded{
          [&](const support::GenerateBlockStep&) -> CppName {
            return MintedPathName{.what = "block", .steps = steps};
          },
          [&](const support::ClassStep&) -> CppName {
            return MintedPathName{.what = "class", .steps = steps};
          },
          [](const support::SubroutineStep&) -> CppName {
            ThrowNamesNoClass();
          },
          [](const support::NamedBlockStep&) -> CppName {
            ThrowNamesNoClass();
          },
          [](const support::ClockingBlockStep&) -> CppName {
            ThrowNamesNoClass();
          },
          [](const support::UnnamedBlockStep&) -> CppName {
            ThrowNamesNoClass();
          },
          [](const support::TypeStep&) -> CppName { ThrowNamesNoClass(); },
          [](const support::UnnamedTypeStep&) -> CppName {
            ThrowNamesNoClass();
          },
          [&](const support::StaticsStep&) -> CppName {
            return MintedPathName{.what = "class", .steps = steps};
          },
          [](const support::ForeignLayoutStep&) -> CppName {
            ThrowNamesNoClass();
          },
          [](const support::CoverCrossStep&) -> CppName {
            ThrowNamesNoClass();
          }},
      steps.back());
}

// The name of a class where its unit declares it: the name other units reach it
// by, or `sv_scope_<n>` for a class no other unit names, which is what realizes
// a scope of the design hierarchy.
[[nodiscard]] inline auto CppClassName(
    const mir::CompilationUnit& unit, mir::ClassId id) -> CppName {
  const mir::Class& cls = unit.GetClass(id);
  const std::string& defining_unit =
      cls.defining_unit.has_value() ? *cls.defining_unit : unit.name;
  return std::visit(
      Overloaded{
          [&](const support::DefPath& path) -> CppName {
            return CppPublishedClassName(defining_unit, path);
          },
          [](const support::UnnamedClass& unnamed) -> CppName {
            return MintedCppName("scope", unnamed.disambiguator);
          }},
      cls.identity);
}

// A class the unit names, as text anywhere in the unit's namespace names it:
// relative to the unit where the unit defines it, and from the root where it
// declares another unit's.
class ClassPath {
 public:
  ClassPath(const mir::CompilationUnit& unit, mir::ClassId id)
      : unit_(&unit), id_(id) {
  }

  [[nodiscard]] auto Unit() const -> const mir::CompilationUnit& {
    return *unit_;
  }
  [[nodiscard]] auto Id() const -> mir::ClassId {
    return id_;
  }

 private:
  const mir::CompilationUnit* unit_;
  mir::ClassId id_;
};

[[nodiscard]] inline auto CppClassPath(
    const mir::CompilationUnit& unit, mir::ClassId id) -> ClassPath {
  return {unit, id};
}

inline void WriteOne(TargetText& out, const ClassPath& path) {
  const mir::Class& cls = path.Unit().GetClass(path.Id());
  if (cls.defining_unit.has_value()) {
    Write(out, CppUnitScope(*cls.defining_unit), "::");
  }
  Write(out, CppClassName(path.Unit(), path.Id()));
}

// The file that defines a class another unit may name, for text that needs it
// complete; text that only points at it declares it itself. Every party asks
// here with the unit and the class's path in it, so the unit writing a class
// and a unit including it reach the same file.
//
// The class of every object of the unit is defined in the unit's header, and
// every other class in a file of its own: each body writes the files of only
// the classes it states, and two bodies stating one class state it alike, so no
// file is written two ways.
[[nodiscard]] inline auto ClassDefinitionFileOf(
    std::string_view unit_name, const support::DefPath& class_path)
    -> std::string {
  return class_path.data.empty()
             ? UnitSignatureFileOf(unit_name)
             : UnitClassFileOf(
                   unit_name, CppPublishedClassName(unit_name, class_path));
}

// The name the struct or union any unit reaches as `path` of its unit is
// declared under, in the unit's types namespace below. The declaring unit and
// every unit naming it ask here with the same path, so they spell it alike with
// nothing passed between them.
//
// One the unit's own scope declares under a name keeps that name, so the
// output reads as the source does. Every other shares that namespace with types
// of other scopes that may carry its name -- one a generate block, a class or a
// subroutine declares (LRM 6.22) -- or has none, and takes a name made from its
// whole path.
[[nodiscard]] inline auto CppRecordNameOf(const support::DefPath& path)
    -> CppName {
  const std::span<const support::DefPathData> steps{path.data};
  const auto from_whole_path = [&] -> CppName {
    return MintedPathName{.what = "type", .steps = steps};
  };
  if (steps.size() != 1) {
    return from_whole_path();
  }
  return std::visit(
      Overloaded{
          [](const support::TypeStep& type) -> CppName {
            return ToCppName(type.name);
          },
          [&](const support::UnnamedTypeStep&) { return from_whole_path(); },
          [&](const support::GenerateBlockStep&) { return from_whole_path(); },
          [&](const support::ClassStep&) { return from_whole_path(); },
          [&](const support::SubroutineStep&) { return from_whole_path(); },
          [&](const support::NamedBlockStep&) { return from_whole_path(); },
          [&](const support::ClockingBlockStep&) { return from_whole_path(); },
          [&](const support::UnnamedBlockStep&) { return from_whole_path(); },
          [&](const support::StaticsStep&) { return from_whole_path(); },
          [&](const support::ForeignLayoutStep&) { return from_whole_path(); },
          [&](const support::CoverCrossStep&) { return from_whole_path(); }},
      steps.front());
}

// The name of a struct or a union this unit declares.
[[nodiscard]] inline auto CppRecordName(const mir::RecordDecl& decl)
    -> CppName {
  return CppRecordNameOf(decl.path);
}

// The namespace inside a unit's own that the structs and unions the source
// declares are declared in, `sv_types`. A method of one may be written as a
// non-member function beside it, under the name the runtime library calls it
// by, which the source may also give a variable or a subroutine of the unit.
[[nodiscard]] inline auto CppRecordTypesNamespace() -> MintedWord {
  return MintedWord{.word = "types"};
}

// A struct or a union as every unit names it, `::sv_unit_Top::sv_types::Name`.
// A value of it is held whole, so text naming it needs the type defined ahead
// of it, and writing the name says which file that is.
struct RecordQualifiedName {
  std::string_view unit_name;
  CppName name;
};

[[nodiscard]] inline auto CppRecordQualifiedName(
    std::string_view unit_name, const support::DefPath& path)
    -> RecordQualifiedName {
  return RecordQualifiedName{
      .unit_name = unit_name, .name = CppRecordNameOf(path)};
}

inline void WriteOne(TargetText& out, const RecordQualifiedName& ref) {
  out.Require(UnitRecordFileOf(ref.unit_name, ref.name));
  Write(
      out, CppUnitScope(ref.unit_name), "::", CppRecordTypesNamespace(),
      "::", ref.name);
}

// A method of a struct or a union written as a non-member function after it,
// as every unit names it, `::sv_unit_Top::sv_types::WalkRandom`: one whose
// signature names a type the record's class cannot, being incomplete within
// its own definition. The functions of one name after several records are
// overloads told apart by the record they take first, and are declared in
// each record's own file.
struct RecordNonMemberFunctionName {
  RecordQualifiedName record;
  VerbatimName method;
};

inline void WriteOne(TargetText& out, const RecordNonMemberFunctionName& ref) {
  out.Require(UnitRecordFileOf(ref.record.unit_name, ref.record.name));
  Write(
      out, CppUnitScope(ref.record.unit_name), "::", CppRecordTypesNamespace(),
      "::", ref.method);
}

// The name of a closure's type, `sv_closure_<n>`: a position in the unit's
// list of closures, since the source names none.
[[nodiscard]] inline auto CppClosureName(mir::ClosureId id) -> MintedName {
  return MintedCppName("closure", id.value);
}

// A closure's type as every text names it, `::sv_unit_Top::sv_closure_<n>`: a
// function the unit's types are given is declared outside every namespace, and
// one taken at a closure names the closure's type there.
struct ClosureQualifiedName {
  std::string_view unit_name;
  mir::ClosureId id;
};

[[nodiscard]] inline auto CppClosureQualifiedName(
    std::string_view unit_name, mir::ClosureId id) -> ClosureQualifiedName {
  return ClosureQualifiedName{.unit_name = unit_name, .id = id};
}

inline void WriteOne(TargetText& out, const ClosureQualifiedName& ref) {
  Write(out, CppUnitScope(ref.unit_name), "::", CppClosureName(ref.id));
}

// The name of a closure capture, `sv_capture_<n>`. A capture is a member of
// the closure's type, reached from its body through the closure itself, and
// the body's parameters and locals carry source names, so it gets a name no
// source name can produce.
[[nodiscard]] inline auto CppClosureCaptureName(mir::FieldId slot)
    -> MintedName {
  return MintedCppName("capture", slot.value);
}

// The member of a C structure at a position. C code reaches it by where it
// lies, never by this name.
[[nodiscard]] inline auto CppCStructMemberName(std::uint32_t position)
    -> MintedName {
  return MintedCppName("member", position);
}

// The function a closure whose body takes the closure over is called through,
// `sv_call_once`, as Rust's `FnOnce::call_once` takes `self`: it is handed the
// box the closure was made in, so the captures live for as long as the call
// does, a started execution included.
[[nodiscard]] inline auto CppClosureCallOnceName() -> MintedWord {
  return MintedWord{.word = "call_once"};
}

// The member function a class's constructor is, `sv_construct`, entered on an
// object already created whole, so the object is of its own class while every
// constructor runs (LRM 8.17) and a construction left partway leaves it to
// whatever refers to it (LRM 8.29).
[[nodiscard]] inline auto CppConstructorMemberName() -> MintedWord {
  return MintedWord{.word = "construct"};
}

// The member function a class's method the source declares as `name` is, or its
// constructor where there is no name.
[[nodiscard]] inline auto CppMethodMemberName(
    const std::optional<std::string>& name) -> CppName {
  if (name.has_value()) return ToCppName(*name);
  return CppConstructorMemberName();
}

// The name of a constant of the unit, `sv_const_<n>`: a position in the unit's
// list of constants, since the source wrote the value and no name.
[[nodiscard]] inline auto CppConstantName(mir::ConstantId constant)
    -> MintedName {
  return MintedCppName("const", constant.value);
}

// The name of a constant an in-place spelling defines as a static of its own,
// `sv_held_<n>`: its position among the statics that spelling defines, which
// follows the value alone, so every copy of the spelling names it alike.
[[nodiscard]] inline auto CppHeldConstantName(std::uint32_t position)
    -> MintedName {
  return MintedCppName("held", position);
}

// The name a tagged union gives the library type it is built on, `sv_base`,
// through which it takes that type's constructors as its own. A member of the
// declared type, so no source name reaches it.
[[nodiscard]] inline auto CppRecordBaseName() -> MintedWord {
  return MintedWord{.word = "base"};
}

// The library type's accessor for one component, `Component<I>()`, which a
// field step to a component of a struct, a union or a tuple is spelled through.
// It is overloaded on the value category of what it is asked of, so reading a
// component, writing it and moving it out of an expiring value are the one
// access, as a C++ member access is.
[[nodiscard]] inline auto CppTupleComponentAccessor() -> VerbatimName {
  return VerbatimName{.text = "Component"};
}

// The library tagged union's accessor for the position of the member it
// holds, `Discriminant()`, which a read of a tag is spelled through.
[[nodiscard]] inline auto CppDiscriminantAccessor() -> VerbatimName {
  return VerbatimName{.text = "Discriminant"};
}

// The member a type answers an operation on its whole value with -- a record's
// method, or the library array template's own: the operator, or the identifier
// the library's entry for the question declares on every value, so the
// library's own code asking a value of the type finds it by the name it asks
// every value by.
[[nodiscard]] inline auto CppValueOperationMemberName(
    support::ValueOperation operation) -> VerbatimName {
  return std::visit(
      Overloaded{
          // An item the library also answers for other types is called by the
          // name the library's entry for it declares.
          [](support::LibraryAnsweredItem item) -> VerbatimName {
            return CppValueOperationMemberName(support::LibraryEntryOf(item));
          },
          [](support::EqualityItem item) -> VerbatimName {
            switch (item) {
              case support::EqualityItem::kEqual:
                return VerbatimName{.text = "operator=="};
              case support::EqualityItem::kNotEqual:
                return VerbatimName{.text = "operator!="};
              case support::EqualityItem::kCaseEqual:
                return VerbatimName{.text = "CaseEqual"};
            }
            throw InternalError("backend::cpp: unknown equality item");
          },
          [](support::BuiltinFn fn) -> VerbatimName {
            return std::visit(
                Overloaded{
                    [](const support::Method& m) -> VerbatimName {
                      return VerbatimName{.text = m.identifier};
                    },
                    [](const support::StaticFactory& f) -> VerbatimName {
                      return VerbatimName{.text = f.identifier};
                    },
                    [](const support::FreeFunction&) -> VerbatimName {
                      throw InternalError(
                          "backend::cpp: a type's own operation answers a "
                          "question the library asks of a value or of its "
                          "type, and this entry is declared on neither -- "
                          "please report this as a bug");
                    },
                    [](const support::AllocationFunction&) -> VerbatimName {
                      throw InternalError(
                          "backend::cpp: a type's own operation answers a "
                          "question the library asks of a value or of its "
                          "type, and an allocation function is no question "
                          "-- please report this as a bug");
                    },
                    [](const support::ReservedPlacementForm&) -> VerbatimName {
                      throw InternalError(
                          "backend::cpp: a type's own operation answers a "
                          "question the library asks of a value or of its "
                          "type, and the reserved placement form is no "
                          "question -- please report this as a bug");
                    },
                    [](const support::Constructor&) -> VerbatimName {
                      throw InternalError(
                          "backend::cpp: a type's own operation answers a "
                          "question the library asks of a value or of its "
                          "type, and a constructor is no question -- please "
                          "report this as a bug");
                    }},
                support::RuntimeEntryOf(fn).declaration);
          },
          // A step of a value's life a container type states is an item of
          // its implementation of the library's traits, named there.
          [](support::ValueStep) -> VerbatimName {
            throw InternalError(
                "backend::cpp: a step of a value's life is named as a member, "
                "and it is an item of its type's implementation -- please "
                "report this as a bug");
          },
          // An integral operator a type answers with a body is a function of
          // its own, named by the type and the operation.
          [](support::IntegralOp) -> VerbatimName {
            throw InternalError(
                "backend::cpp: an integral operator is named as a member, and "
                "it is a function of its type's own -- please report this as a "
                "bug");
          }},
      operation);
}

// The static function of the struct holding a type's implementation of the
// library's traits answering `operation`: the name a library template asks a
// value by, `CaseEqual`, but `Equal` and `Unequal` for an operator, which a
// static function cannot be, and `Copy`, `Assign` and `End` for the steps of a
// value's life the type states. The library's class for the type calls each by
// this name.
[[nodiscard]] inline auto CppImplItemName(support::ValueOperation operation)
    -> VerbatimName {
  return std::visit(
      Overloaded{
          [](support::EqualityItem item) -> VerbatimName {
            switch (item) {
              case support::EqualityItem::kEqual:
                return VerbatimName{.text = "Equal"};
              case support::EqualityItem::kNotEqual:
                return VerbatimName{.text = "Unequal"};
              case support::EqualityItem::kCaseEqual:
                return VerbatimName{.text = "CaseEqual"};
            }
            throw InternalError("backend::cpp: unknown equality item");
          },
          [&](support::LibraryAnsweredItem) -> VerbatimName {
            return CppValueOperationMemberName(operation);
          },
          [&](support::BuiltinFn) -> VerbatimName {
            return CppValueOperationMemberName(operation);
          },
          [](support::ValueStep step) -> VerbatimName {
            switch (step) {
              case support::ValueStep::kCopy:
                return VerbatimName{.text = "Copy"};
              case support::ValueStep::kAssign:
                return VerbatimName{.text = "Assign"};
              case support::ValueStep::kEnd:
                return VerbatimName{.text = "End"};
              case support::ValueStep::kRelocate:
                break;
            }
            throw InternalError(
                "backend::cpp: a relocation is named as an operation of a "
                "type, and no type states one -- please report this as a "
                "bug");
          },
          [](support::IntegralOp) -> VerbatimName {
            throw InternalError(
                "backend::cpp: an integral operator is named as an item of a "
                "type's implementation of the library's traits, and it is a "
                "function of its type's own -- please report this as a bug");
          }},
      operation);
}

// The name of the part of a class only its own unit's code reads,
// `sv_detail`: a class nested in it and declared there, defined with the
// class's code. It holds what the class keeps for its bodies, which follows
// the class's code rather than what it declares, so text that only reads the
// declaration never has it whole.
[[nodiscard]] inline auto CppClassDetailName() -> MintedWord {
  return MintedWord{.word = "detail"};
}

// That part of the class `of`, as text naming a member of it: `C::sv_detail`.
struct ClassDetailPath {
  ClassPath of;
};

inline void WriteOne(TargetText& out, const ClassDetailPath& path) {
  Write(out, path.of, "::", CppClassDetailName());
}

// Whether a static cell of a class is one the class keeps for its own bodies,
// rather than one its declaration lists -- a property (LRM 8.9) or a static
// variable of a method (LRM 6.21): only one the declaration lists may be named
// by text outside the class's unit, so only it is a member of the class, and
// every other is a member of the class's own part.
[[nodiscard]] inline auto IsKeptForItsBodies(
    std::span<const mir::NamedStaticProperty> named, mir::StaticPropertyId slot)
    -> bool {
  return mir::NameOf(named, slot) == nullptr;
}

// The name a unit's text calls a function C code spells by `linkage_name`,
// `sv_foreign_total`. A linkage name is of a name space of its own (LRM 35.4),
// so the design may declare it, C++ may reserve it and a C header may declare
// it; the function's declaration states it as the function's symbol instead.
[[nodiscard]] inline auto CppForeignFunctionName(std::string_view linkage_name)
    -> MintedSourceName {
  return MintedCppSourceName("foreign", linkage_name);
}

// The name of one of a namespace unit's bring-up entries, such as
// `sv_install_namespace_storage`. The source names neither, but the design
// root calls them, so each has a fixed word both units write.
[[nodiscard]] inline auto CppBringUpEntryName(mir::BringUpEntry entry)
    -> MintedWord {
  switch (entry) {
    case mir::BringUpEntry::kInstallStorage:
      return MintedWord{.word = "install_namespace_storage"};
    case mir::BringUpEntry::kInitializeStorage:
      return MintedWord{.word = "initialize_namespace_storage"};
    case mir::BringUpEntry::kActivate:
      return MintedWord{.word = "activate_namespace"};
  }
  throw InternalError("backend::cpp: unknown bring-up entry");
}

// `sv_create`, the entry that makes an object of a body, in that body's
// namespace, `sv_create_block_<n>` for the block body standing at `n` among the
// body's, or `sv_create_statics_c5_Quiet` for what holds the static properties
// of a class, named by the class's path. The source names none, but the design
// root's data names it, so it is a fixed spelling both units write.
[[nodiscard]] inline auto CppObjectEntryName(const mir::ObjectOfBody& object)
    -> CppName {
  return std::visit(
      Overloaded{
          [](const mir::RootObject&) -> CppName {
            return MintedWord{.word = "create"};
          },
          [](mir::BlockBodyOrdinal block) -> CppName {
            return MintedCppName("create_block", block.value);
          },
          [](const mir::StaticsObject& statics) -> CppName {
            return MintedPathName{
                .what = "create_statics", .steps = statics.class_path.data};
          }},
      object);
}

// The name of a function in a unit's namespace, chosen by how other code
// reaches it: one made from its DPI-C linkage name, its source name, its fixed
// entry word, or `sv_body_<n>` if nothing outside the unit reaches it.
[[nodiscard]] inline auto CppNamespaceCallableName(
    const mir::CompilationUnit& unit, mir::CallableId body) -> CppName {
  return std::visit(
      Overloaded{
          [](const mir::ReachedByLinkageName& r) -> CppName {
            return CppForeignFunctionName(r.name);
          },
          [](const mir::ReachedByName& r) -> CppName {
            return ToCppName(r.name);
          },
          [](const mir::ReachedByBringUpEntry& r) -> CppName {
            return CppBringUpEntryName(r.entry);
          },
          [](const mir::ReachedAsObjectEntry& r) -> CppName {
            return CppObjectEntryName(*r.object);
          },
          [](const mir::ReachedInAnotherUnit& r) -> CppName {
            return ToCppName(r.name);
          },
          [](const mir::ReachedByPosition& r) -> CppName {
            return MintedCppName("body", r.position.value);
          }},
      mir::NamespaceReachOf(unit, body));
}

// The unit whose namespace a callable of the unit's namespace is in: this
// one's, or another unit's whose subroutine this unit only declares.
[[nodiscard]] inline auto CppNamespaceCallableUnit(
    const mir::CompilationUnit& unit, mir::CallableId body)
    -> std::string_view {
  return mir::DefiningUnitOf(
      unit,
      std::get<mir::DeclaredByNamespace>(unit.OwnerOf(body)).defining_unit);
}

// A callable of a unit's namespace as code outside that namespace spells it:
// qualified by the unit's namespace from the global scope, `::sv_unit_P::f`,
// this unit's own included.
struct NamespaceCallablePath {
  const mir::CompilationUnit* unit = nullptr;
  mir::CallableId callable;
};

inline void WriteOne(TargetText& out, const NamespaceCallablePath& path) {
  const mir::CompilationUnit& unit = *path.unit;
  Write(
      out,
      CppNamespaceMemberScope(CppNamespaceCallableUnit(unit, path.callable)),
      "::", CppNamespaceCallableName(unit, path.callable));
}

// A callable of a class, its construction among them, qualified by the class
// declaring it, `::sv_unit_P::sv_class_c1_C::f` or
// `::sv_unit_P::sv_class_c1_C::sv_construct`, as a direct call and an address
// of one both spell it.
struct ClassCallablePath {
  const mir::CompilationUnit* unit = nullptr;
  mir::CallableId callable;
};

inline void WriteOne(TargetText& out, const ClassCallablePath& path) {
  const mir::CompilationUnit& unit = *path.unit;
  std::visit(
      Overloaded{
          [&](const mir::DeclaredByClass& owner) {
            Write(
                out, CppClassPath(unit, owner.cls),
                "::", CppClassCallableName(unit, path.callable));
          },
          [&](const mir::ConstructsClass& owner) {
            Write(
                out, CppClassPath(unit, owner.cls),
                "::", CppConstructorMemberName());
          },
          [](const mir::DeclaredByNamespace&) {
            throw InternalError(
                "backend::cpp: a callable of the unit's namespace is "
                "qualified by a class -- please report this as a bug");
          },
          [](const mir::DeclaredByClosure&) {
            throw InternalError(
                "backend::cpp: a closure's body is qualified by a class -- "
                "please report this as a bug");
          },
          [](const mir::DeclaredByRecord&) {
            throw InternalError(
                "backend::cpp: a record's method is qualified by a class -- "
                "please report this as a bug");
          }},
      unit.OwnerOf(path.callable));
}

// The namespace the text naming a variable is written in, which needs no
// qualifier.
struct EnclosingNamespace {};

// The namespace a variable is declared in, as text elsewhere qualifies a name
// declared there: the one the text is written in; a body's,
// `::sv_unit_Top::sv_body_Top`; or another unit's, `::sv_unit_P`, reached as a
// member of that unit's namespace or as declared beside one of its classes.
using NamespaceQualifier = std::variant<
    EnclosingNamespace, BodyScope, NamespaceMemberScope, UnitScope>;

struct StaticDataMemberOf {
  ClassPath cls;
};

struct NamespaceVariableOf {
  NamespaceQualifier ns;
};

// What a variable of static storage duration is a member of, as clang's
// `VarDecl` states the context it is declared in: a class, whose static data
// member it is, or a namespace. That context decides how its declaration that
// is not a definition is written -- `static` in a class, `extern` in a
// namespace -- and how text elsewhere qualifies it.
using VariableScope = std::variant<StaticDataMemberOf, NamespaceVariableOf>;

// A variable of static storage duration: what it is a member of and the
// unqualified identifier it is declared by there.
struct ScopedVariableName {
  VariableScope scope;
  CppName identifier;
};

// That variable as text outside its scope names it: `C::sv_summary_f`,
// `::sv_unit_P::sv_summary_f`, or `sv_definition_D` from inside its namespace.
inline void WriteOne(TargetText& out, const ScopedVariableName& variable) {
  std::visit(
      Overloaded{
          [&](const StaticDataMemberOf& of) {
            Write(out, of.cls, "::", variable.identifier);
          },
          [&](const NamespaceVariableOf& of) {
            std::visit(
                Overloaded{
                    [&](EnclosingNamespace) {
                      Write(out, variable.identifier);
                    },
                    [&](const BodyScope& ns) {
                      Write(out, ns, "::", variable.identifier);
                    },
                    [&](const NamespaceMemberScope& ns) {
                      Write(out, ns, "::", variable.identifier);
                    },
                    [&](const UnitScope& ns) {
                      Write(out, ns, "::", variable.identifier);
                    }},
                of.ns);
          }},
      variable.scope);
}

// Where the static datum `key` is declared and its name there, which its
// declaration, its definition and every text naming it read: a place in the
// source is a variable of the body's namespace,
// `::sv_unit_Top::sv_body_Top::sv_data_2_5`; what a body accesses is a member
// of the class or the namespace declaring the body,
// `::sv_unit_P::sv_class_c1_C::sv_summary_f`; and a class's definition is a
// variable beside the class, in the namespace of the unit declaring it,
// `::sv_unit_P::sv_definition_sv_class_c1_C`, since a definition is named by
// text that knows the class by its name alone -- a cast toward it (LRM 8.16);
// and a typedef's typespec is a variable of the namespace of the unit
// declaring the typedef, by the typedef's path there,
// `::sv_unit_P::sv_typespec_t6_pair_t`. That name reads the key's path, so it
// is written while the key lives.
[[nodiscard]] inline auto CppStaticDatumOf(
    const mir::CompilationUnit& unit, const mir::StaticDataKey& key)
    -> ScopedVariableName {
  return std::visit(
      Overloaded{
          [&](const mir::SourceLocation& at) {
            return ScopedVariableName{
                .scope =
                    NamespaceVariableOf{
                        .ns = CppBodyScope(unit.name, unit.body_name)},
                .identifier = StaticDataName{.piece = at.piece}};
          },
          [&](const mir::CallableAccesses& of) {
            return std::visit(
                Overloaded{
                    [&](const mir::DeclaredByClass& owner)
                        -> ScopedVariableName {
                      return ScopedVariableName{
                          .scope =
                              StaticDataMemberOf{
                                  .cls = CppClassPath(unit, owner.cls)},
                          .identifier = AccessSummaryName{
                              .of_body = TextOf(
                                  CppClassCallableName(unit, of.callable))}};
                    },
                    [&](const mir::DeclaredByNamespace& owner)
                        -> ScopedVariableName {
                      return ScopedVariableName{
                          .scope =
                              NamespaceVariableOf{
                                  .ns = CppNamespaceMemberScope(
                                      mir::DefiningUnitOf(
                                          unit, owner.defining_unit))},
                          .identifier = AccessSummaryName{
                              .of_body = TextOf(CppNamespaceCallableName(
                                  unit, of.callable))}};
                    },
                    [](const mir::ConstructsClass&) -> ScopedVariableName {
                      throw InternalError(
                          "backend::cpp: a construction states what it "
                          "accesses -- please report this as a bug");
                    },
                    [](const mir::DeclaredByClosure&) -> ScopedVariableName {
                      throw InternalError(
                          "backend::cpp: a closure's body states what it "
                          "accesses -- please report this as a bug");
                    },
                    [](const mir::DeclaredByRecord&) -> ScopedVariableName {
                      throw InternalError(
                          "backend::cpp: a record's method states what it "
                          "accesses -- please report this as a bug");
                    }},
                unit.OwnerOf(of.callable));
          },
          [&](const mir::MethodAccesses& of) {
            return ScopedVariableName{
                .scope = StaticDataMemberOf{.cls = CppClassPath(unit, of.cls)},
                .identifier =
                    AccessSummaryName{.of_body = TextOf(ToCppName(of.name))}};
          },
          [&](const mir::ClassDefinition& of) {
            const mir::Class& cls = unit.GetClass(of.cls);
            const auto scope = [&] -> NamespaceQualifier {
              if (cls.defining_unit.has_value()) {
                return CppUnitScope(*cls.defining_unit);
              }
              return EnclosingNamespace{};
            };
            return ScopedVariableName{
                .scope = NamespaceVariableOf{.ns = scope()},
                .identifier = DefinitionName{
                    .of_class = TextOf(CppClassName(unit, of.cls))}};
          },
          [&](const mir::ProgramRunTimeClass& of) {
            return ScopedVariableName{
                .scope =
                    NamespaceVariableOf{
                        .ns = CppUnitScope(support::kDesignRootName)},
                .identifier = RunTimeClassName{
                    .what = "run_time_class",
                    .specialization = of.specialization,
                    .steps = of.class_path.data}};
          },
          [&](const mir::RunTimeClassPattern& of) {
            return ScopedVariableName{
                .scope =
                    NamespaceVariableOf{
                        .ns = CppUnitScope(support::kDesignRootName)},
                .identifier = RunTimeClassName{
                    .what = "run_time_class_pattern",
                    .specialization = of.specialization,
                    .steps = of.class_path.data}};
          },
          [&](const mir::TypedefTypespec& of) {
            const auto scope = [&] -> NamespaceQualifier {
              if (mir::IsDefinedElsewhere(unit, of)) {
                return CppUnitScope(of.declaration.unit_name);
              }
              return EnclosingNamespace{};
            };
            return ScopedVariableName{
                .scope = NamespaceVariableOf{.ns = scope()},
                .identifier = MintedPathName{
                    .what = "typespec", .steps = of.declaration.path.data}};
          },
          [&](const mir::NamespaceDeclarations& of) {
            const auto scope = [&] -> NamespaceQualifier {
              if (mir::IsDefinedElsewhere(unit, of)) {
                return CppUnitScope(of.unit_name);
              }
              return EnclosingNamespace{};
            };
            return ScopedVariableName{
                .scope = NamespaceVariableOf{.ns = scope()},
                .identifier = MintedWord{.word = "declarations"}};
          }},
      key);
}

// The forward declaration of class `id` that text naming it without needing
// it whole is handed: the namespace of the unit declaring it, the class, and
// the definition its objects carry, each as that unit spells it.
[[nodiscard]] inline auto CppForwardDeclarationOf(
    const mir::CompilationUnit& unit, mir::ClassId id) -> ForwardDeclaration {
  return ForwardDeclaration{
      .cpp_namespace = TextOf(UnitNamespaceOf(
          mir::DefiningUnitOf(unit, unit.GetClass(id).defining_unit))),
      .declared = ForwardClass{
          .cpp_class = TextOf(CppClassName(unit, id)),
          .cpp_definition =
              TextOf(CppStaticDatumOf(unit, mir::ClassDefinition{.cls = id})
                         .identifier)}};
}

// The forward declaration of the typespec of the typedef `of` declares, in the
// namespace of the unit declaring the typedef.
[[nodiscard]] inline auto CppForwardDeclarationOf(
    const mir::CompilationUnit& unit, const mir::TypedefTypespec& of)
    -> ForwardDeclaration {
  return ForwardDeclaration{
      .cpp_namespace = TextOf(UnitNamespaceOf(of.declaration.unit_name)),
      .declared = ForwardConstant{
          .type = support::LibraryDecl::kTypespec,
          .cpp_constant = TextOf(CppStaticDatumOf(unit, of).identifier)}};
}

// The forward declaration of the run-time class `of` names, in the namespace of
// the design root, which defines it.
[[nodiscard]] inline auto CppForwardDeclarationOf(
    const mir::CompilationUnit& unit, const mir::ProgramRunTimeClass& of)
    -> ForwardDeclaration {
  return ForwardDeclaration{
      .cpp_namespace = TextOf(UnitNamespaceOf(support::kDesignRootName)),
      .declared = ForwardConstant{
          .type = support::LibraryDecl::kRunTimeClass,
          .cpp_constant = TextOf(CppStaticDatumOf(unit, of).identifier)}};
}

// The forward declaration of the pattern of run-time classes `of` names, in the
// namespace of the design root, which defines it.
[[nodiscard]] inline auto CppForwardDeclarationOf(
    const mir::CompilationUnit& unit, const mir::RunTimeClassPattern& of)
    -> ForwardDeclaration {
  return ForwardDeclaration{
      .cpp_namespace = TextOf(UnitNamespaceOf(support::kDesignRootName)),
      .declared = ForwardConstant{
          .type = support::LibraryDecl::kRunTimeClassPattern,
          .cpp_constant = TextOf(CppStaticDatumOf(unit, of).identifier)}};
}

// The forward declaration of what the namespace `of` names states of itself, in
// the namespace of the unit it is.
[[nodiscard]] inline auto CppForwardDeclarationOf(
    const mir::CompilationUnit& unit, const mir::NamespaceDeclarations& of)
    -> ForwardDeclaration {
  return ForwardDeclaration{
      .cpp_namespace = TextOf(UnitNamespaceOf(of.unit_name)),
      .declared = ForwardConstant{
          .type = support::LibraryDecl::kScopeDeclarations,
          .cpp_constant = TextOf(CppStaticDatumOf(unit, of).identifier)}};
}

}  // namespace lyra::backend::cpp
