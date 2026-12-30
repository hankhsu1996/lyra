#pragma once

#include <cstdint>
#include <optional>
#include <string_view>
#include <variant>

#include "lyra/backend/cpp/naming.hpp"
#include "lyra/backend/cpp/render_type.hpp"
#include "lyra/backend/cpp/target_text.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/foreign_linkage.hpp"
#include "lyra/support/linkage.hpp"

namespace lyra::backend::cpp {

// These specifiers -- `static`, `extern`, `inline`, a weak definition's
// attribute, the symbol C code spells -- are spelled here and nowhere else,
// each derived from what the declaration states, as clang's `DeclPrinter`
// prints a declaration's specifiers from the declaration alone.

// Whether a variable may change after it is defined.
enum class Constness : std::uint8_t {
  kMutable,
  kConst,
};

// What states a variable's constness, written after its type: ahead of a
// pointer type, `const` would qualify what the pointer points at ([dcl.ptr]).
inline void WriteConstness(TargetText& out, Constness constness) {
  switch (constness) {
    case Constness::kMutable:
      return;
    case Constness::kConst:
      out += " const";
      return;
  }
  throw InternalError("backend::cpp: unknown constness");
}

// Where a definition's text is written: in a header, which every file stating
// what it defines reads, in one code file, or in a code file of its own, which
// every unit stating it writes alike and the project keeps one of.
enum class WrittenIn : std::uint8_t { kHeader, kCodeFile, kOwnFile };

// How a definition is written: how the unit links it, and where its text goes.
struct DefinedAs {
  support::Linkage linkage;
  WrittenIn in;
};

// What C++ spells a definition's linkage with where it is written. A shared
// one is inline in a header, where every file reading it defines it, weak in
// a code file, where a file that only declares it still finds the one the
// link keeps, and nothing in a file of its own, which the project compiles
// once. What only this file names is in the namespace with no name, which
// the layout of the file says, and one defined once needs nothing.
[[nodiscard]] inline auto SpecifiersOf(DefinedAs defined) -> std::string_view {
  switch (defined.linkage) {
    case support::Linkage::kInternal:
    case support::Linkage::kExternal:
      return "";
    case support::Linkage::kShared:
      switch (defined.in) {
        case WrittenIn::kHeader:
          return "inline ";
        case WrittenIn::kCodeFile:
          return "[[gnu::weak]] ";
        case WrittenIn::kOwnFile:
          return "";
      }
      throw InternalError(
          "backend::cpp: unknown place a definition is written");
  }
  throw InternalError("backend::cpp: unknown linkage");
}

// A body taken out of its type to receive what the type cannot name is a
// namespace function, and no member writer writes it.
[[noreturn]] inline void RefuseNonMemberAsMember() {
  throw InternalError(
      "backend::cpp: a body declared after its type is written as a member of "
      "it -- please report this as a bug");
}

// `static ` for a member function C++ hands no object as `this`.
[[nodiscard]] inline auto StaticMemberFunctionSpecifier(
    const std::optional<ReceiverSpelling>& receiver) -> std::string_view {
  if (!receiver.has_value()) return "static ";
  return std::visit(
      Overloaded{
          [](const ReceiverFromThis&) -> std::string_view { return ""; },
          [](ReceiverAsParameter) -> std::string_view { return "static "; },
          [](ReceiverOfNonMemberFunction) -> std::string_view {
            RefuseNonMemberAsMember();
          }},
      *receiver);
}

// The symbol a namespace function is linked by where C code spells it (LRM
// 35.4), ` asm("total")` after the function's type; one C++ names itself has
// nothing here. GCC takes the label only on a declaration that is not a
// definition, and every use has to come after it.
inline void WriteAsmLabel(
    TargetText& out, const std::optional<mir::ForeignLinkage>& foreign) {
  if (!foreign.has_value()) return;
  Write(out, " asm(\"", std::string_view{foreign->foreign_name}, "\")");
}

// The attribute a function's definition opens with where every call of it stays
// a call, which C++ has no word for and the host compilers spell alike.
[[nodiscard]] inline auto InlineAttributeOf(const mir::CallableCode& code)
    -> std::string_view {
  return code.never_inline ? "[[gnu::noinline]] " : "";
}

// What a namespace function's definition is written with: whether it is
// inlined, then how it is linked where its text is written.
inline void WriteFreeFunctionDefinitionSpecifiers(
    TargetText& out, const mir::CallableCode& code, DefinedAs defined) {
  Write(out, InlineAttributeOf(code), SpecifiersOf(defined));
}

// A non-static data member, `T name{};`: a scalar starts at zero rather than at
// whatever the memory held, and code run when the object is set up gives it
// its value.
template <typename Type, typename Name>
void WriteNonStaticDataMember(
    TargetText& out, const Type& type, const Name& name) {
  out.OpenLine();
  Write(out, type, " ", name, "{};\n");
}

// A non-static data member with a default member initializer calling a static
// member function of its class, `T name = initializer();`.
template <typename Type, typename Name, typename Initializer>
void WriteNonStaticDataMember(
    TargetText& out, const Type& type, const Name& name,
    const Initializer& initializer) {
  out.OpenLine();
  Write(out, type, " ", name, " = ", initializer, "();\n");
}

// A static data member declared and defined where its class is, however many
// files include it, `inline static T name{};`.
template <typename Type, typename Name>
void WriteInlineStaticDataMember(
    TargetText& out, const Type& type, const Name& name) {
  out.OpenLine();
  Write(out, "inline static ", type, " ", name, "{};\n");
}

// The declaration of a variable of static storage duration that is not its
// definition, written in the scope it is a member of: `static T const name;`
// in its class, `extern T const name;` in its namespace.
template <typename Type, typename Name>
void WriteStaticDeclaration(
    TargetText& out, const VariableScope& scope, Constness constness,
    const Type& type, const Name& name) {
  out.OpenLine();
  std::visit(
      Overloaded{
          [&](const StaticDataMemberOf&) { out += "static "; },
          [&](const NamespaceVariableOf&) { out += "extern "; }},
      scope);
  Write(out, type);
  WriteConstness(out, constness);
  Write(out, " ", name, ";\n");
}

// Whether a definition in a namespace is written `extern`: where it is constant
// and another file names it, since a constant of a namespace is otherwise its
// file's own ([basic.link]/3.2). A mutable one is named from other files
// without it, and so is an inline one (3.2.3). It is written even where an
// earlier declaration already gives the name its linkage (3.2.4), so the
// definition's linkage does not rest on which declarations its file includes.
[[nodiscard]] inline auto NeedsExternOnDefinition(
    Constness constness, DefinedAs defined) -> bool {
  switch (constness) {
    case Constness::kMutable:
      return false;
    case Constness::kConst:
      switch (defined.linkage) {
        case support::Linkage::kInternal:
          return false;
        case support::Linkage::kExternal:
          return true;
        case support::Linkage::kShared:
          switch (defined.in) {
            case WrittenIn::kHeader:
              return false;
            case WrittenIn::kCodeFile:
            case WrittenIn::kOwnFile:
              return true;
          }
          throw InternalError(
              "backend::cpp: unknown place a definition is written");
      }
      throw InternalError("backend::cpp: unknown linkage");
  }
  throw InternalError("backend::cpp: unknown constness");
}

// The definition of a variable of static storage duration up to its value, as
// `defined` says it is linked: outside its class, `T const C::name`, or in its
// namespace, `extern T const name`.
template <typename Type, typename Name>
void WriteStaticDefinitionHead(
    TargetText& out, const VariableScope& scope, DefinedAs defined,
    Constness constness, const Type& type, const Name& name) {
  out.OpenLine();
  out += SpecifiersOf(defined);
  std::visit(
      Overloaded{
          [&](const StaticDataMemberOf& of) {
            Write(out, type);
            WriteConstness(out, constness);
            Write(out, " ", of.cls, "::");
          },
          [&](const NamespaceVariableOf&) {
            if (NeedsExternOnDefinition(constness, defined)) {
              out += "extern ";
            }
            Write(out, type);
            WriteConstness(out, constness);
            out += " ";
          }},
      scope);
  Write(out, name);
}

// Its one definition, holding what `write_value` writes: `... = value;`.
template <typename Type, typename Name, typename WriteValue>
void WriteStaticDefinition(
    TargetText& out, const VariableScope& scope, DefinedAs defined,
    Constness constness, const Type& type, const Name& name,
    WriteValue write_value) {
  WriteStaticDefinitionHead(out, scope, defined, constness, type, name);
  out += " = ";
  write_value(out);
  out += ";\n";
}

// Its one definition with no value, `... name{};`, so a scalar starts at zero
// and code run as the program is set up gives it its value.
template <typename Type, typename Name>
void WriteStaticDefinition(
    TargetText& out, const VariableScope& scope, DefinedAs defined,
    Constness constness, const Type& type, const Name& name) {
  WriteStaticDefinitionHead(out, scope, defined, constness, type, name);
  out += "{};\n";
}

// A constant a function holds for itself, `static T const name = value; `,
// written in the text of an expression, so it ends on the line it starts.
template <typename Type, typename Name, typename WriteValue>
void WriteStaticLocal(
    TargetText& out, const Type& type, const Name& name,
    WriteValue write_value) {
  Write(out, "static ", type);
  WriteConstness(out, Constness::kConst);
  Write(out, " ", name, " = ");
  write_value(out);
  out += "; ";
}

// `namespace N {` and its closing `}  // namespace N`.
template <typename Name>
void OpenNamespace(TargetText& out, const Name& name) {
  Write(out, "namespace ", name, " {\n");
}

template <typename Name>
void CloseNamespace(TargetText& out, const Name& name) {
  Write(out, "}  // namespace ", name, "\n");
}

// Text built separately, added as a section of this file: set apart by a blank
// line, unless it is empty.
inline void AppendSection(TargetText& out, const TargetText& section) {
  const TargetText::Section placed(out);
  out += section;
}

// The same, inside the namespace `name`, which is opened only around text
// there is.
template <typename Name>
void AppendSectionInNamespace(
    TargetText& out, const Name& name, const TargetText& section) {
  if (section.View().empty()) {
    return;
  }
  const TargetText::Section placed(out);
  OpenNamespace(out, name);
  out += section;
  CloseNamespace(out, name);
}

// The same, inside the namespace with no name, whose declarations no other file
// can name: what only this file states, which another file stating something
// of the same name keeps apart from it.
inline void AppendSectionInUnnamedNamespace(
    TargetText& out, const TargetText& section) {
  if (section.View().empty()) {
    return;
  }
  const TargetText::Section placed(out);
  out += "namespace {\n";
  out += section;
  out += "}  // namespace\n";
}

}  // namespace lyra::backend::cpp
