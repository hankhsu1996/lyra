#include "lyra/backend/cpp/render_decl.hpp"

#include <cstdint>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/backend/cpp/formatting.hpp"
#include "lyra/backend/cpp/naming.hpp"
#include "lyra/backend/cpp/render_constant.hpp"
#include "lyra/backend/cpp/render_expr.hpp"
#include "lyra/backend/cpp/render_stmt.hpp"
#include "lyra/backend/cpp/render_type.hpp"
#include "lyra/backend/cpp/render_type_operations.hpp"
#include "lyra/backend/cpp/scope_view.hpp"
#include "lyra/backend/cpp/target_text.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/closure_decl.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/closure_signature.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/dispatch_table.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/linkage.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::backend::cpp {

void WriteParameters(
    const mir::CompilationUnit& unit, const mir::CallableCode& code,
    std::span<const mir::LocalId> params, TargetText& out) {
  WriteSeparated(out, params, ", ", [&](mir::LocalId param) {
    Write(
        out, CppType(unit, code.locals.Get(param).type), " ",
        CppLocalName(code.named_locals, param));
  });
}

namespace {

// How C++ hands a body its receiver, for a body with one.
auto ReceiverOf(const mir::CompilationUnit& unit, const mir::CallableCode& code)
    -> ReceiverSpelling {
  return ReceiverSpellingAsCpp(unit, code.locals.Get(*code.receiver).type);
}

// The same for a member function, which is handed none where its caller
// enters it on no object (LRM 8.10), or hands it a scope it narrows itself.
auto MemberReceiverOf(
    const mir::CompilationUnit& unit, const mir::CallableCode& code)
    -> std::optional<ReceiverSpelling> {
  if (!code.TakesReceiver()) return std::nullopt;
  return ReceiverOf(unit, code);
}

// How an item of a type's implementation takes the object it is asked of: as
// its first parameter, every item being a static function of the struct
// holding the implementation; one asked of the type takes none.
auto ImplItemReceiver(const mir::CallableCode& code)
    -> std::optional<ReceiverSpelling> {
  if (!code.TakesReceiver()) return std::nullopt;
  return ReceiverAsParameter{};
}

// `static ` for a member function C++ hands no object as `this`.
auto StaticPrefix(const std::optional<ReceiverSpelling>& receiver)
    -> std::string_view {
  if (!receiver.has_value()) return "static ";
  return std::visit(
      Overloaded{
          [](const ReceiverFromThis&) -> std::string_view { return ""; },
          [](ReceiverAsParameter) -> std::string_view { return "static "; }},
      *receiver);
}

// ` noexcept` for code no unwind leaves, which C++ states in the function's
// type as its exception specification, and nothing otherwise.
auto ExceptionSpecificationOf(const mir::CallableCode& code)
    -> std::string_view {
  return code.can_unwind ? "" : " noexcept";
}

// What a member function's declaration and its definition share after its
// name, `(params) const noexcept -> R`: a receiver taken as a parameter leads
// the parameters, and `const` follows them where the body is handed its object
// read-only.
void WriteMemberSignatureTail(
    const mir::CompilationUnit& unit, const mir::CallableCode& code,
    const std::optional<ReceiverSpelling>& receiver,
    std::span<const mir::LocalId> params, TargetText& out) {
  const CppType result(unit, code.result_type);
  out += "(";
  if (!receiver.has_value()) {
    WriteParameters(unit, code, params, out);
    Write(out, ")", ExceptionSpecificationOf(code), " -> ", result);
    return;
  }
  std::visit(
      Overloaded{
          [&](const ReceiverFromThis& from) {
            WriteParameters(unit, code, params, out);
            Write(
                out, ")", CppConstQualifier{from.object},
                ExceptionSpecificationOf(code), " -> ", result);
          },
          [&](ReceiverAsParameter) {
            std::vector<mir::LocalId> taken{*code.receiver};
            taken.insert(taken.end(), params.begin(), params.end());
            WriteParameters(unit, code, taken, out);
            Write(out, ")", ExceptionSpecificationOf(code), " -> ", result);
          }},
      *receiver);
}

// The body's first line, binding its receiver to the object C++ hands it as
// `this`: `C* self = this;` for an object pointed at, `const S& self = *this;`
// for a record referred to. MIR reaches the object through that binding in
// every body. A receiver taken as a parameter is bound already.
void WriteReceiverBinding(
    const mir::CompilationUnit& unit, const mir::CallableCode& code,
    const std::optional<ReceiverSpelling>& receiver, TargetText& out) {
  if (!receiver.has_value()) return;
  std::visit(
      Overloaded{
          [&](const ReceiverFromThis& from) {
            out.OpenLine();
            Write(
                out, CppType(unit, code.locals.Get(*code.receiver).type), " ",
                CppLocalName(code.named_locals, *code.receiver), " = ",
                from.bound_from, ";\n");
          },
          [](ReceiverAsParameter) {}},
      *receiver);
}

// A body declared as a member of the class being written, handed the object
// as `receiver` says, `auto member(params) const -> R;`, static where C++
// hands it no object as `this`.
template <typename Member>
void RenderMemberDeclaration(
    const mir::CompilationUnit& unit, const Member& member,
    const mir::CallableCode& code,
    const std::optional<ReceiverSpelling>& receiver, TargetText& out) {
  out.OpenLine();
  Write(out, StaticPrefix(receiver), "auto ", member);
  WriteMemberSignatureTail(
      unit, code, receiver, code.ParamsAfterReceiver(), out);
  out += ";\n";
}

// Where the definitions of one class or record are written: in the header
// declaring it, which every file stating it reads, in one code file, or in a
// code file of their own, which every unit stating them writes alike and the
// project keeps one of.
enum class WrittenIn : std::uint8_t { kHeader, kCodeFile, kOwnFile };

// How the definitions of one class or record are written: how the unit links
// them, and where their text goes.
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
auto SpecifiersOf(DefinedAs defined) -> std::string_view {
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

// The definition of a member function -- a class's method (LRM 8.6), static
// method (LRM 8.10), process or lifecycle body, the entry a scope answers a
// foreign caller with (LRM 35.5.3), or a record's method -- written
// outside its type so the body can use any type of the unit as a complete one,
// under the name `qualified` spells, qualified by its type, handed the object
// as `receiver` says.
template <typename... Qualified>
void RenderMemberFunctionDef(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    DefinedAs defined, const mir::CallableCode& code,
    const std::optional<ReceiverSpelling>& receiver, TargetText& out,
    const Qualified&... qualified) {
  const diag::ApplySpanId declared_at(report.span, code.span);
  const TargetText::ApplyDefinitionLine defined_at(
      out, SourceLineAt(report, code.span));
  Write(out, SpecifiersOf(defined), "auto ", qualified...);
  WriteMemberSignatureTail(
      unit, code, receiver, code.ParamsAfterReceiver(), out);
  out += " ";
  WriteBody(out, [&] {
    WriteReceiverBinding(unit, code, receiver, out);
    RenderBlockStatements(
        ScopeView::ForCode(unit, code, defined.linkage, report), out);
  });
  out += "\n";
}

// Each field is declared as `Type name{};` and nothing more. Its initial value,
// and any other setup such as how a net resolves its drivers, is done by
// statements in the constructor body.
void RenderFieldList(
    const mir::CompilationUnit& unit,
    std::span<const mir::NamedField> named_fields,
    const base::Arena<mir::FieldDecl, mir::FieldId>& fields, TargetText& out) {
  for (const mir::FieldId slot : fields.Ids()) {
    WriteDeclaration(
        out, VariableDeclaration{
                 .form = VariableForm::kNonStaticDataMember,
                 .constness = Constness::kMutable,
                 .type = CppType(unit, fields.Get(slot).type),
                 .name = CppFieldName(named_fields, slot)});
  }
}

// What a class keeps for itself (LRM 8.9, 6.21), one cell per class. Like a
// field, the declaration holds no value; code run when the class's owner is set
// up gives it one. A cell the class's declaration lists -- a property, or a
// static variable of a method -- is a member of the class, which another unit
// names it as; a cell the class keeps for its own bodies is a member of the
// class's own part, since only those bodies read it and what they keep follows
// their code.
void RenderClassStaticProperties(
    const mir::CompilationUnit& unit, const mir::Class& s, TargetText& declared,
    TargetText& own) {
  for (const mir::StaticPropertyId slot : s.static_properties.Ids()) {
    TargetText& out =
        IsKeptForItsBodies(s.named_static_properties, slot) ? own : declared;
    WriteDeclaration(
        out,
        VariableDeclaration{
            .form = VariableForm::kInlineStaticDataMember,
            .constness = Constness::kMutable,
            .type = CppType(unit, s.static_properties.Get(slot).type),
            .name = CppStaticPropertyName(s.named_static_properties, slot)});
  }
}

// Whether the class this unit renders gives `m` a body, which a method left to
// what extends the class does not (LRM 8.21).
auto HasBody(const mir::CallableDecl& m) -> bool {
  return std::visit(
      Overloaded{
          [](mir::DefinedHere) { return true; },
          [](mir::LeftAbstract) { return false; },
          [](mir::DefinedByAnotherUnit) -> bool {
            throw InternalError(
                "backend::cpp: a class this unit renders defines every body "
                "it has -- please report this as a bug");
          },
          [](mir::DefinedByForeignCode) -> bool {
            throw InternalError(
                "backend::cpp: a foreign function belongs to no class (LRM "
                "35.4) -- please report this as a bug");
          }},
      mir::FormOf(m));
}

// A method left to what extends the class (LRM 8.21) is declared by nothing:
// only a dispatching call reaches its behavior, through the table of the
// object's class.
void RenderClassCallableDecl(
    const mir::CompilationUnit& unit, mir::CallableId id,
    const mir::CallableDecl& m, TargetText& out) {
  if (!HasBody(m)) return;
  RenderMemberDeclaration(
      unit, CppClassCallableName(unit, id), m.code,
      MemberReceiverOf(unit, m.code), out);
}

// The table type a class declares inside it: the one of the class it extends
// first, as its base, then a member for each behavior the class introduces, in
// the order it introduces them, each a pointer to an entry -- so a table of a
// class extending another holds the other's members first, where they lie in
// the other's (LRM 8.20). An interface's table holds a member for each
// method it declares itself (LRM 8.26).
//
//   struct sv_table : B::sv_table {
//     std::add_pointer_t<R(lyra::runtime::GcObject*, int)> f;
//   };
void RenderDispatchTableType(
    const mir::CompilationUnit& unit, mir::ClassId id, const mir::Class& s,
    TargetText& out) {
  out.OpenLine();
  Write(out, "struct ", CppDispatchTableTypeName());
  if (const std::optional<mir::ClassId> base = mir::DeclaredBase(s)) {
    Write(
        out, " : ",
        CppDispatchTableOf{.of = CppClassRef(unit, mir::ClassRef{*base})});
  }
  out += " {\n";
  out.Indent();
  for (const mir::CallableId callable : mir::IntroducedBehaviors(unit, id)) {
    out.OpenLine();
    Write(
        out,
        CppEntryPointerType{
            .unit = &unit, .code = &unit.callables.Get(callable).code},
        " ", CppTableMemberName(unit, callable), ";\n");
  }
  out.Outdent();
  out.OpenLine();
  out += "};\n";
}

// The entry `answered_by` names, as a member of a table holds it, or none.
void WriteTableEntry(
    const mir::CompilationUnit& unit,
    const std::optional<mir::CallableId>& answered_by, TargetText& out) {
  if (!answered_by.has_value()) {
    out += "nullptr";
    return;
  }
  const mir::ClassId declaring = mir::DeclaringClassOf(unit, *answered_by);
  Write(
      out, "&", CppClassRef(unit, declaring),
      "::", CppDispatchEntryName(unit, *answered_by));
}

// The value of the table of `s`, class `id`: the entry of each behavior its
// objects dispatch on, braced as its table type nests the tables of the classes
// it extends, so each class's members are given inside the braces of its own
// table.
//
//   {{&A::sv_entry_f}, &C::sv_entry_g}
void WriteOwnTable(
    const mir::CompilationUnit& unit, mir::ClassId id, const mir::Class& s,
    TargetText& out) {
  std::vector<mir::ClassId> lineage{id};
  for (std::optional<mir::ClassId> at = mir::DeclaredBase(s); at.has_value();
       at = mir::DeclaredBase(unit.GetClass(*at))) {
    lineage.push_back(*at);
  }
  std::span<const mir::DispatchedBehavior> remaining = s.dispatch;
  const auto write = [&](const auto& self, std::size_t level) -> void {
    out += "{";
    bool first = true;
    if (level + 1 < lineage.size()) {
      self(self, level + 1);
      first = false;
    }
    while (
        !remaining.empty() &&
        mir::DeclaringClassOf(unit, remaining.front().behavior.introduced_by) ==
            lineage[level]) {
      if (!first) out += ", ";
      first = false;
      WriteTableEntry(unit, remaining.front().answered_by, out);
      remaining = remaining.subspan(1);
    }
    out += "}";
  };
  write(write, 0);
  if (!remaining.empty()) {
    throw InternalError(
        "backend::cpp: a class dispatches on a behavior no class of its "
        "lineage introduces, or lists one out of the lineage's order -- please "
        "report this as a bug");
  }
}

// The tables an object of the class lays the bodies of its behaviors out in:
// its own, then one for each interface it implements, each declared in
// the class and defined beside its bodies with the entries the class states.
//
//   static const sv_table sv_methods;
//   const C::sv_table C::sv_methods{{&B::sv_entry_f}, &C::sv_entry_g};
void RenderDispatchTables(
    const mir::CompilationUnit& unit, mir::ClassId id, const mir::Class& s,
    DefinedAs defined, TargetText& out, TargetText& code) {
  const std::string_view specifiers = SpecifiersOf(defined);
  if (!s.is_interface) {
    out.OpenLine();
    Write(
        out, "static const ", CppDispatchTableTypeName(), " ",
        CppDispatchTableName(), ";\n");
    code.OpenLine();
    Write(
        code, specifiers, "const ", CppClassPath(unit, id),
        "::", CppDispatchTableTypeName(), " ", CppClassPath(unit, id),
        "::", CppDispatchTableName());
    WriteOwnTable(unit, id, s, code);
    code += ";\n";
  }
  for (std::uint32_t row = 0; row < s.interface_tables.size(); ++row) {
    const mir::InterfaceTable& implemented = s.interface_tables[row];
    const CppDispatchTableOf type{
        .of = CppClassRef(unit, mir::ClassRef{implemented.of})};
    out.OpenLine();
    Write(out, "static const ", type, " ", CppInterfaceTableName(row), ";\n");
    code.OpenLine();
    Write(
        code, specifiers, "const ", type, " ", CppClassPath(unit, id),
        "::", CppInterfaceTableName(row), "{");
    WriteSeparated(
        code, implemented.answered_by, ", ",
        [&](const std::optional<mir::CallableId>& entry) {
          WriteTableEntry(unit, entry, code);
        });
    code += "};\n";
  }
}

// A class function's definition. A method left to what extends the class has
// none.
void RenderClassCallableDef(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    DefinedAs defined, mir::CallableId id, const mir::CallableDecl& m,
    TargetText& out) {
  if (!HasBody(m)) return;
  RenderMemberFunctionDef(
      unit, report, defined, m.code, MemberReceiverOf(unit, m.code), out,
      ClassCallablePath{.unit = &unit, .callable = id});
}

// The constructor, a member function declared in the class and defined in the
// code file, outside the class so the body can build a child whose own body
// uses this class:
//
//   auto C::sv_construct(args) -> void { C* self = this; body }
//
// It is entered on an object already created whole -- every member built by
// the C++ constructor the class leaves implicit, and the object given its
// class by the library function creating it -- so every step of the
// construction, the base's included, is a
// statement of the body, which reaches the object through its receiver as
// every other body does.
void RenderConstructor(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    mir::CallableId ctor, DefinedAs defined, TargetText& signature,
    TargetText& code) {
  const mir::CallableCode& ctor_code = unit.callables.Get(ctor).code;
  const std::optional<ReceiverSpelling> receiver =
      MemberReceiverOf(unit, ctor_code);
  signature.OpenLine();
  Write(signature, "auto ", CppConstructorMemberName());
  WriteMemberSignatureTail(
      unit, ctor_code, receiver, ctor_code.ParamsAfterReceiver(), signature);
  signature += ";\n";
  RenderMemberFunctionDef(
      unit, report, defined, ctor_code, receiver, code,
      ClassCallablePath{.unit = &unit, .callable = ctor});
}

// The definition every object of class `id` carries (LRM 8.16 reads it), which
// text naming the class by its name alone reaches: declared beside the class,
// in the scope declaring it -- the unit's namespace, or for the class of a
// generate block the class of the scope holding it -- and defined in the code
// file, after every body it names. Where every body states the class, each
// code file defines it alike and the link keeps one.
void RenderObjectDefinition(
    const mir::CompilationUnit& unit, UnitRenderReport& report, mir::ClassId id,
    std::optional<mir::ClassId> declared_inside, TargetText& announced,
    TargetText& defined) {
  const mir::Class& cls = unit.GetClass(id);
  const CppType type(
      unit,
      mir::LibraryTypeOf(unit.types, support::LibraryDecl::kObjectDefinition));
  if (!cls.definition.has_value()) {
    throw InternalError(
        "backend::cpp: a class this unit defines has no definition -- please "
        "report this as a bug");
  }
  const support::Linkage linkage = mir::LinkageOf(unit, id);
  const auto write_value = [&](TargetText& value) {
    WriteConstantValue(
        unit, linkage, report, type.Type(), *cls.definition, value);
  };
  const std::string_view specifiers =
      SpecifiersOf(DefinedAs{.linkage = linkage, .in = WrittenIn::kCodeFile});
  if (declared_inside.has_value()) {
    WriteDeclaration(
        defined,
        VariableDeclaration{
            .form = VariableForm::kStaticDataMemberDefinition,
            .constness = Constness::kConst,
            .type = type,
            .name = CppDefinitionName(unit, id),
            .qualifier = CppClassPath(unit, *declared_inside),
            .linkage_specifiers = specifiers},
        write_value);
    return;
  }
  WriteDeclaration(
      announced, VariableDeclaration{
                     .form = VariableForm::kExternDeclaration,
                     .constness = Constness::kConst,
                     .type = type,
                     .name = CppDefinitionName(unit, id)});
  WriteDeclaration(
      defined,
      VariableDeclaration{
          .form = VariableForm::kExternDefinition,
          .constness = Constness::kConst,
          .type = type,
          .name = CppDefinitionName(unit, id),
          .linkage_specifiers = specifiers},
      write_value);
}

// Which classes of a unit C++ declares inside another, by each class's
// position in the unit: the class each is declared inside, and the classes
// each declares inside itself, in the unit's order. A generate block is a
// declaration nested in the scope holding it (LRM 27.3), so the class of one
// is declared inside the class the unit published under its path short of the
// last step.
struct ClassNesting {
  std::vector<std::optional<mir::ClassId>> declared_inside;
  std::vector<std::vector<mir::ClassId>> declares_inside;
};

auto NestingOf(const mir::CompilationUnit& unit) -> ClassNesting {
  std::map<support::DefPath, mir::ClassId> published_at;
  for (const mir::ClassId id : unit.classes.Ids()) {
    if (mir::IsDefinedElsewhere(unit, id)) continue;
    if (const support::DefPath* path =
            support::PathOf(unit.GetClass(id).identity)) {
      published_at.emplace(*path, id);
    }
  }
  ClassNesting nesting{
      .declared_inside =
          std::vector<std::optional<mir::ClassId>>(unit.classes.size()),
      .declares_inside =
          std::vector<std::vector<mir::ClassId>>(unit.classes.size())};
  for (const mir::ClassId id : unit.classes.Ids()) {
    if (mir::IsDefinedElsewhere(unit, id)) continue;
    const support::DefPath* path = support::PathOf(unit.GetClass(id).identity);
    if (path == nullptr || !IsNestedClass(*path)) continue;
    const auto enclosing = published_at.find(support::EnclosingPath(*path));
    if (enclosing == published_at.end()) {
      throw InternalError(
          "backend::cpp: the unit published the class of a generate block and "
          "not the class of the scope holding it -- please report this as a "
          "bug");
    }
    nesting.declared_inside[id.value] = enclosing->second;
    nesting.declares_inside[enclosing->second.value].push_back(id);
  }
  return nesting;
}

// Where the text of one class goes: its declaration; its own part, which
// comes before any body of the unit; the definitions of what it declares,
// beside the declaration or in the code file as the class is linked; and the
// definition its objects carry, which goes into the code file.
struct ClassText {
  TargetText* declaration;
  TargetText* detail;
  TargetText* definitions;
  TargetText* object_definition;
};

void RenderClass(
    const mir::CompilationUnit& unit, UnitRenderReport& report, mir::ClassId id,
    const mir::Class& s, const ClassNesting& nesting, DefinedAs defined,
    ClassText text);

// Writes a class after every class of this unit it derives from or is
// declared inside, which the unit's class list does not guarantee, marking
// written classes in `emitted`. The order matters wherever several classes
// share a file: the code file, and the header a unit's scope classes share.
void AppendClassInDependencyOrder(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    const ClassNesting& nesting, mir::ClassId id, std::vector<bool>& emitted,
    UnitClasses& text) {
  // A class another unit defines is declared in that unit's own header, which
  // the file declaring a class resting on it includes.
  if (emitted[id.value] || mir::IsDefinedElsewhere(unit, id)) return;
  emitted[id.value] = true;
  const mir::Class& cls = unit.GetClass(id);
  if (const auto& enclosing = nesting.declared_inside[id.value]) {
    AppendClassInDependencyOrder(
        unit, report, nesting, *enclosing, emitted, text);
  }
  for (const mir::ClassId rests_on : mir::RestsOnDeclaredClasses(cls)) {
    AppendClassInDependencyOrder(
        unit, report, nesting, rests_on, emitted, text);
  }
  const TargetText::Section defined(text.definitions);
  const TargetText::Section detailed(text.details);
  const support::Linkage linkage = mir::LinkageOf(unit, id);
  switch (linkage) {
    // A class every body states alike is defined beside its declaration, in
    // the header every body reads, since a referrer reads its definition too.
    case support::Linkage::kShared: {
      const TargetText::Section object_defined(text.object_definitions);
      PublishedClass published{.id = id, .text = TargetText{}};
      TargetText definitions;
      RenderClass(
          unit, report, id, cls, nesting,
          DefinedAs{.linkage = linkage, .in = WrittenIn::kHeader},
          ClassText{
              .declaration = &published.text,
              .detail = &definitions,
              .definitions = &definitions,
              .object_definition = &text.object_definitions});
      AppendSection(published.text, definitions);
      text.published.push_back(std::move(published));
      return;
    }
    case support::Linkage::kExternal: {
      const TargetText::Section object_defined(text.object_definitions);
      PublishedClass published{.id = id, .text = TargetText{}};
      RenderClass(
          unit, report, id, cls, nesting,
          DefinedAs{.linkage = linkage, .in = WrittenIn::kCodeFile},
          ClassText{
              .declaration = &published.text,
              .detail = &text.details,
              .definitions = &text.definitions,
              .object_definition = &text.object_definitions});
      text.published.push_back(std::move(published));
      return;
    }
    case support::Linkage::kInternal: {
      const TargetText::Section declared(text.internal);
      const TargetText::Section object_defined(
          text.internal_object_definitions);
      RenderClass(
          unit, report, id, cls, nesting,
          DefinedAs{.linkage = linkage, .in = WrittenIn::kCodeFile},
          ClassText{
              .declaration = &text.internal,
              .detail = &text.details,
              .definitions = &text.definitions,
              .object_definition = &text.internal_object_definitions});
      return;
    }
  }
  throw InternalError("backend::cpp: unknown linkage");
}

void RenderClass(
    const mir::CompilationUnit& unit, UnitRenderReport& report, mir::ClassId id,
    const mir::Class& s, const ClassNesting& nesting, DefinedAs defined,
    ClassText text) {
  TargetText& out = *text.declaration;
  TargetText& detail = *text.detail;
  TargetText& code = *text.definitions;
  const std::span<const mir::ClassId> declares_inside =
      nesting.declares_inside[id.value];
  const CppType object_definition_type(
      unit,
      mir::LibraryTypeOf(unit.types, support::LibraryDecl::kObjectDefinition));
  Write(out, "class ", CppClassPath(unit, id));
  if (s.is_final) {
    out += " final";
  }
  // The class it extends (LRM 8.13) is its one C++ base. The interfaces
  // it implements are none: which body answers one of their methods is read
  // off the object's definition, and no object is laid out with a part for
  // one (LRM 8.26).
  if (s.base.has_value()) {
    Write(out, " : public ", CppBaseClass{.of = CppClassRef(unit, *s.base)});
  }
  out += " {\n";
  out += " public:\n";
  out.Indent();

  // A class declared inside this one is declared here, with the definition its
  // objects carry beside it, and defined after it, outside, so each reads as a
  // class of its own. So is the class's own part.
  {
    const TargetText::Section nested(out);
    for (const mir::ClassId inside : declares_inside) {
      out.OpenLine();
      Write(out, "class ", CppClassName(unit, inside), ";\n");
      WriteDeclaration(
          out, VariableDeclaration{
                   .form = VariableForm::kStaticDataMemberDeclaration,
                   .constness = Constness::kConst,
                   .type = object_definition_type,
                   .name = CppDefinitionName(unit, inside)});
    }
    out.OpenLine();
    Write(out, "struct ", CppClassDetailName(), ";\n");
  }

  {
    const TargetText::Section table_type(out);
    RenderDispatchTableType(unit, id, s, out);
  }

  // The class's own part is defined ahead of every body of the unit, a closure
  // built in one of the class's bodies included, since each may read what the
  // class keeps for it.
  TargetText declared_properties;
  declared_properties.Indent();
  TargetText own;
  own.Indent();
  {
    const TargetText::Section own_properties(own);
    RenderClassStaticProperties(unit, s, declared_properties, own);
  }
  own.Outdent();
  {
    const TargetText::Section own_defined(detail);
    Write(
        detail, "struct ", ClassDetailPath{.of = CppClassPath(unit, id)},
        " {\n");
    detail += own;
    detail += "};\n";
  }

  const mir::DeclaredCallables& callables = unit.CallablesOf(id);
  if (callables.constructor.has_value()) {
    const TargetText::Section declared(out);
    const TargetText::Section constructor_defined(code);
    RenderConstructor(unit, report, *callables.constructor, defined, out, code);
  }

  // Members are public so cross-unit references can reach them directly.
  {
    const TargetText::Section fields(out);
    RenderFieldList(unit, s.named_fields, s.fields, out);
  }

  {
    const TargetText::Section properties(out);
    out += declared_properties;
  }

  // Every function the class owns except the constructor, written above.
  {
    const TargetText::Section declared(out);
    for (const mir::CallableId callable_id : callables.callables) {
      const mir::CallableDecl& callable = unit.callables.Get(callable_id);
      RenderClassCallableDecl(unit, callable_id, callable, out);
      const TargetText::Section callable_defined(code);
      RenderClassCallableDef(
          unit, report, defined, callable_id, callable, code);
    }
  }

  {
    const TargetText::Section tables(out);
    const TargetText::Section tables_defined(code);
    RenderDispatchTables(unit, id, s, defined, out, code);
  }

  out.Outdent();
  out += "};\n";

  RenderObjectDefinition(
      unit, report, id, nesting.declared_inside[id.value], out,
      *text.object_definition);
}

// `extern "C" ` for a body reached by its DPI-C linkage name, whose symbol is
// global and called from C (LRM 35.4); nothing for one reached any other way.
auto RenderFreeCallableLinkage(const mir::NamespaceReach& reach)
    -> std::string_view {
  return std::visit(
      Overloaded{
          [](const mir::ReachedByLinkageName&) -> std::string_view {
            return R"(extern "C" )";
          },
          [](const mir::ReachedByName&) -> std::string_view { return ""; },
          [](const mir::ReachedByBringUpEntry&) -> std::string_view {
            return "";
          },
          [](const mir::ReachedAsObjectEntry&) -> std::string_view {
            return "";
          },
          [](const mir::ReachedInAnotherUnit&) -> std::string_view {
            return "";
          },
          [](const mir::ReachedByPosition&) -> std::string_view { return ""; }},
      reach);
}

// The signature of a namespace function: `linkage auto name(params) -> R`. A
// DPI-C import's declaration, an export's entry point, and a package function
// all write it from here, so they cannot disagree.
void RenderFreeSignature(
    const mir::CompilationUnit& unit, std::string_view linkage,
    const CppName& symbol, const mir::CallableCode& code, TargetText& out) {
  Write(out, linkage, "auto ", symbol, "(");
  WriteParameters(unit, code, code.params, out);
  Write(
      out, ")", ExceptionSpecificationOf(code), " -> ",
      CppType(unit, code.result_type));
}

void RenderFreeCallableSignature(
    const mir::CompilationUnit& unit, mir::CallableId id,
    const mir::CallableDecl& callable, TargetText& out) {
  RenderFreeSignature(
      unit, RenderFreeCallableLinkage(mir::NamespaceReachOf(unit, id)),
      CppNamespaceCallableName(unit, id), callable.code, out);
}

// A function of the unit's namespace, written as a free function. It has no
// receiver and no class, and every name in its body resolves in the unit's
// namespace, where it is written.
void RenderFreeCallable(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    mir::CallableId id, const mir::CallableDecl& callable, TargetText& out) {
  const diag::ApplySpanId declared_at(report.span, callable.code.span);
  const TargetText::ApplyDefinitionLine defined_at(
      out, SourceLineAt(report, callable.code.span));
  RenderFreeCallableSignature(unit, id, callable, out);
  out += " ";
  WriteBody(out, [&] {
    RenderBlockStatements(
        ScopeView::ForCode(
            unit, callable.code,
            mir::LinkageOf(unit, mir::CallableTarget{.callable = id}), report),
        out);
  });
  out += "\n";
}

// A record C code reads: the C structure of its members, a plain aggregate the
// host compiler lays out under the C rule, each member named by its position.
void RenderCStructure(
    const mir::CompilationUnit& unit, const mir::RecordDecl& decl,
    TargetText& declared) {
  Write(declared, "struct ", CppRecordName(decl), " {\n");
  declared.Indent();
  std::uint32_t position = 0;
  for (const mir::TypeId member : mir::ComponentsOf(decl)) {
    WriteDeclaration(
        declared, VariableDeclaration{
                      .form = VariableForm::kNonStaticDataMember,
                      .constness = Constness::kMutable,
                      .type = CppType(unit, member),
                      .name = CppCStructMemberName(position++)});
  }
  declared.Outdent();
  declared += "};\n";
}

// A struct or a union of the language's own values: the library type holding
// its members, as a type of its own so that two declarations with the same
// members stay two types (LRM 6.22.1), whose member functions are its methods
// -- declared in it, and defined apart from it once every one of the unit is
// declared.
void RenderLanguageRecord(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    mir::RecordId id, const mir::RecordDecl& decl, TargetText& declared,
    TargetText& defined) {
  const CppName name = CppRecordName(decl);
  // Every body's code file defines the methods, and another unit calls them
  // with only the declaration in hand, so each is defined in the code file:
  // an `inline` one would be emitted only by a file that calls it, which none
  // of these need to.
  const DefinedAs defined_as{
      .linkage = mir::LinkageOf(unit, id), .in = WrittenIn::kCodeFile};
  const CppRecordBase library_type{.unit = &unit, .of = &decl};
  const MintedWord base = CppRecordBaseName();
  Write(declared, "struct ", name, " : ", library_type, " {\n");
  declared.Indent();
  declared.OpenLine();
  Write(declared, "using ", base, " = ", library_type, ";\n");
  declared.OpenLine();
  Write(declared, "using ", base, "::", base, ";\n");
  for (const mir::CallableId method : unit.RecordMethodsOf(id)) {
    const mir::CallableCode& code = unit.callables.Get(method).code;
    const VerbatimName member =
        CppValueOperationMemberName(mir::AnsweredOperationOf(unit, method));
    const std::optional<ReceiverSpelling> receiver =
        MemberReceiverOf(unit, code);
    RenderMemberDeclaration(unit, member, code, receiver, declared);
    RenderMemberFunctionDef(
        unit, report, defined_as, code, receiver, defined, name, "::", member);
  }
  declared.Outdent();
  declared += "};\n";
}

// A struct or a union the unit declares, laid out as its layout says.
void RenderRecord(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    mir::RecordId id, TargetText& declared, TargetText& defined) {
  const mir::RecordDecl& decl = unit.GetRecord(id);
  std::visit(
      Overloaded{
          [&](const mir::LanguageLayout&) {
            RenderLanguageRecord(unit, report, id, decl, declared, defined);
          },
          [&](const mir::CLayout&) { RenderCStructure(unit, decl, declared); }},
      decl.layout);
}

}  // namespace

auto RenderUnitInternalForwardDeclarations(const mir::CompilationUnit& unit)
    -> TargetText {
  TargetText text;
  for (const mir::ClassId id : unit.classes.Ids()) {
    if (mir::IsDefinedElsewhere(unit, id)) continue;
    switch (mir::LinkageOf(unit, id)) {
      case support::Linkage::kShared:
      case support::Linkage::kExternal:
        continue;
      case support::Linkage::kInternal:
        Write(text, "class ", CppClassName(unit, id), ";\n");
        continue;
    }
    throw InternalError("backend::cpp: unknown linkage");
  }
  return text;
}

auto RenderUnitClasses(
    const mir::CompilationUnit& unit, UnitRenderReport& report) -> UnitClasses {
  UnitClasses text;
  const ClassNesting nesting = NestingOf(unit);
  std::vector<bool> emitted(unit.classes.size(), false);
  for (const mir::ClassId id : unit.classes.Ids()) {
    AppendClassInDependencyOrder(unit, report, nesting, id, emitted, text);
  }
  return text;
}

auto RenderUnitClosures(
    const mir::CompilationUnit& unit, UnitRenderReport& report)
    -> UnitClosures {
  UnitClosures text;
  for (const mir::ClosureId id : unit.closures.Ids()) {
    const mir::ClosureDecl& decl = unit.GetClosure(id);
    const mir::CallableId body = unit.BodyOf(id);
    const mir::CallableCode& code = unit.callables.Get(body).code;
    const MintedName name = CppClosureName(id);
    const diag::ApplySpanId declared_at(report.span, code.span);
    if (!code.receiver.has_value()) {
      throw InternalError(
          "RenderUnitClosures: a closure's body reads its captures through the "
          "closure, yet states no receiver -- please report this as a bug");
    }
    Write(text.forwards, "struct ", name, ";\n");
    const ReceiverSpelling receiver = ReceiverOf(unit, code);
    // The function's name and what follows it, the same in the declaration
    // and the definition. The library calls a body borrowing its closure, as
    // Rust's `Fn` and `FnMut` take `&self` and `&mut self`, as the closure's
    // call operator, and one taking over the box it was made in, as `FnOnce`
    // takes `self`, by a name of its own.
    const auto write_function = [&](TargetText& out) {
      switch (mir::ClosureKindOf(unit.types, code)) {
        case support::ClosureKind::kFn:
        case support::ClosureKind::kFnMut:
          out += "operator()";
          break;
        case support::ClosureKind::kFnOnce:
          Write(out, CppClosureCallOnceName());
          break;
      }
      WriteMemberSignatureTail(unit, code, receiver, code.params, out);
    };
    // The constructor takes each capture in the closure's member order.
    const auto write_constructor_params = [&](TargetText& out) {
      WriteSeparated(out, decl.field_order, ", ", [&](mir::FieldId field) {
        Write(
            out, CppType(unit, decl.fields.Get(field).type), " ",
            CppClosureCaptureName(field));
      });
    };

    {
      TargetText& out = text.declarations;
      const TargetText::Section declared(out);
      // The library holds a closure of no known type by the part it keeps,
      // which leads the value: the definition it calls and ends the closure
      // through, then the captures.
      Write(out, "struct ", name, " final : ", CppClosureBase(), " {\n");
      out.Indent();
      out.OpenLine();
      Write(out, "explicit ", name, "(");
      write_constructor_params(out);
      out += ");\n";
      for (const mir::FieldId field : decl.field_order) {
        WriteDeclaration(
            out, VariableDeclaration{
                     .form = VariableForm::kNonStaticDataMember,
                     .constness = Constness::kMutable,
                     .type = CppType(unit, decl.fields.Get(field).type),
                     .name = CppClosureCaptureName(field)});
      }
      out.OpenLine();
      Write(out, StaticPrefix(receiver), "auto ");
      write_function(out);
      out += ";\n";
      out.Outdent();
      out += "};\n";
      // How the runtime library calls the closure and ends it, which the
      // library reads off the closure's type, as a class's table belongs to
      // the class: it is this file's own, as the type is.
      Write(
          out, "constexpr auto ", CppClosureDefinitionName(id), " = ",
          CppClosureDefinitionOf(), "<", name, ">();\n");
    }

    TargetText& out = text.definitions;
    const TargetText::Section defined(out);
    const MintedName definition = CppClosureDefinitionName(id);
    Write(out, name, "::", name, "(");
    write_constructor_params(out);
    Write(out, ") : ", CppClosureBase(), "(&", definition, ")");
    for (const mir::FieldId field : decl.field_order) {
      const MintedName capture = CppClosureCaptureName(field);
      Write(out, ", ", capture, "(std::move(", capture, "))");
    }
    out += " {}\n";

    const TargetText::ApplyDefinitionLine defined_at(
        out, SourceLineAt(report, code.span));
    Write(out, "auto ", name, "::");
    write_function(out);
    out += " ";
    WriteBody(out, [&] {
      WriteReceiverBinding(unit, code, receiver, out);
      RenderBlockStatements(
          ScopeView::ForCode(
              unit, code,
              mir::LinkageOf(unit, mir::CallableTarget{.callable = body}),
              report),
          out);
    });
    out += "\n";
  }
  return text;
}

// A DPI-C function is written inside the unit's namespace like the others. Its
// symbol is still global (LRM 35.4, 35.7), since `extern "C"` ignores the
// namespace, and inside it an export's entry point can name the unit's classes
// the way every other body does.
auto RenderUnitCallables(
    const mir::CompilationUnit& unit, UnitRenderReport& report)
    -> UnitCallables {
  UnitCallables text;
  // All are declared before any class, because a class's body may call one,
  // and defined after the classes, because an export's entry point uses them.
  // An import has no body here; the user's C code defines it.
  for (const mir::CallableId id : unit.NamespaceCallables()) {
    const mir::CallableDecl& callable = unit.callables.Get(id);
    // Another unit's header declares a function of its own namespace.
    if (mir::IsDefinedElsewhere(unit, id)) continue;
    UnitText& out = std::visit(
        Overloaded{
            [&](const mir::ReachedByLinkageName&) -> UnitText& {
              return text.of_unit;
            },
            [&](const mir::ReachedByName&) -> UnitText& {
              return text.of_unit;
            },
            [&](const mir::ReachedByBringUpEntry&) -> UnitText& {
              return text.of_unit;
            },
            [&](const mir::ReachedAsObjectEntry&) -> UnitText& {
              return text.of_body;
            },
            [&](const mir::ReachedInAnotherUnit&) -> UnitText& {
              throw InternalError(
                  "backend::cpp: a function another unit's namespace defines "
                  "is rendered here -- please report this as a bug");
            },
            [&](const mir::ReachedByPosition&) -> UnitText& {
              return text.of_artifact;
            }},
        mir::NamespaceReachOf(unit, id));
    RenderFreeCallableSignature(unit, id, callable, out.signature);
    out.signature += ";\n";
    // Only a body this unit defines is written here; an import's definition
    // is the user's C.
    std::visit(
        Overloaded{
            [&](const mir::DefinedHere&) {
              const TargetText::Section defined(out.code);
              RenderFreeCallable(unit, report, id, callable, out.code);
            },
            [](const mir::DefinedByForeignCode&) {},
            [](const mir::DefinedByAnotherUnit&) {
              throw InternalError(
                  "backend::cpp: a subroutine of this unit's namespace has no "
                  "body -- please report this as a bug");
            },
            [](const mir::LeftAbstract&) {
              throw InternalError(
                  "backend::cpp: a subroutine of a unit's namespace is left to "
                  "what extends it -- please report this as a bug");
            }},
        mir::FormOf(callable));
  }
  return text;
}

auto RenderUnitRecords(
    const mir::CompilationUnit& unit, UnitRenderReport& report) -> UnitRecords {
  // Another unit names a struct or a union by the declaration it answers to,
  // so it is declared where that unit reads, in the unit's types namespace, and
  // its methods are defined in the same namespace in the code file.
  UnitRecords records;
  TargetText definitions;
  for (const mir::RecordId id : unit.records.Ids()) {
    // A record another unit defines is rendered by that unit.
    if (unit.GetRecord(id).defining_unit.has_value()) continue;
    TargetText declared;
    const TargetText::Section defined_section(definitions);
    RenderRecord(unit, report, id, declared, definitions);
    TargetText declaration;
    AppendSectionInNamespace(declaration, CppRecordTypesNamespace(), declared);
    records.declared.push_back(
        UnitRecord{.id = id, .declaration = std::move(declaration)});
  }
  AppendSectionInNamespace(
      records.code, CppRecordTypesNamespace(), definitions);
  return records;
}

// Package variables (LRM 26.2), one cell for the whole program: declared
// `extern` in the header and defined once in this unit's code file. A unit of a
// design element has none, since its storage is per instance.
auto RenderUnitStaticVariables(const mir::CompilationUnit& unit) -> UnitText {
  UnitText text;
  for (const mir::StaticVariableId id : unit.static_variables.Ids()) {
    // Another unit's header declares a variable of its own namespace.
    if (unit.static_variables.Get(id).defining_unit.has_value()) continue;
    const CppType type(unit, unit.static_variables.Get(id).type);
    const CppName name = CppStaticVariableName(unit.named_static_variables, id);
    WriteDeclaration(
        text.signature, VariableDeclaration{
                            .form = VariableForm::kExternDeclaration,
                            .constness = Constness::kMutable,
                            .type = type,
                            .name = name});
    WriteDeclaration(
        text.code, VariableDeclaration{
                       .form = VariableForm::kNamespaceScopeDefinition,
                       .constness = Constness::kMutable,
                       .type = type,
                       .name = name});
  }
  return text;
}

// Every unit declaring the same foreign scope writes the same definition, which
// is defined in the code file: only C code calls it (LRM 35.4, 35.7), and the
// compiler may drop an inline definition nothing in C++ uses, which would fail
// the link.
void RenderForeignScopeSymbols(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    TargetText& out) {
  for (const mir::ForeignScopeEntry& entry : unit.foreign_scope_entries) {
    const TargetText::Section defined(out);
    const TargetText::ApplyDefinitionLine defined_at(
        out, SourceLineAt(report, entry.definition.span));
    const support::Linkage linkage = mir::ForeignScopeEntryLinkage();
    RenderFreeSignature(
        unit,
        TextOf(
            R"(extern "C" )",
            SpecifiersOf(
                DefinedAs{.linkage = linkage, .in = WrittenIn::kCodeFile})),
        CppForeignSymbolName(entry.linkage.foreign_name), entry.definition,
        out);
    out += " ";
    WriteBody(out, [&] {
      RenderBlockStatements(
          ScopeView::ForCode(unit, entry.definition, linkage, report), out);
    });
    out += "\n";
  }
}

void RenderImpl(
    const mir::CompilationUnit& unit, mir::TypeId self_type,
    std::span<const mir::TypeOperationBody> items, TargetText& out) {
  Write(
      out, "struct ", VerbatimName{.text = ImplStructName(unit, self_type)},
      " {\n");
  out.Indent();
  for (const mir::TypeOperationBody& item : items) {
    RenderMemberDeclaration(
        unit, CppImplItemName(item.source.answers), item.code,
        ImplItemReceiver(item.code), out);
  }
  out.Outdent();
  out += "};\n";
}

void RenderImplItemDefinition(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    const mir::TypeOperationBody& item, TargetText& out) {
  RenderMemberFunctionDef(
      unit, report,
      DefinedAs{
          .linkage = support::Linkage::kShared, .in = WrittenIn::kOwnFile},
      item.code, ImplItemReceiver(item.code), out,
      VerbatimName{.text = ImplStructName(unit, item.source.type)},
      "::", CppImplItemName(item.source.answers));
}

void RenderFreeFunctionDeclaration(
    const mir::CompilationUnit& unit, std::string_view name,
    const mir::CallableCode& code, TargetText& out) {
  RenderFreeSignature(unit, "", VerbatimName{.text = name}, code, out);
  out += ";\n";
}

void RenderFreeFunctionDefinition(
    const mir::CompilationUnit& unit, UnitRenderReport& report,
    std::string_view name, const mir::CallableCode& code, TargetText& out) {
  const diag::ApplySpanId declared_at(report.span, code.span);
  const TargetText::ApplyDefinitionLine defined_at(
      out, SourceLineAt(report, code.span));
  RenderFreeSignature(unit, "", VerbatimName{.text = name}, code, out);
  out += " ";
  WriteBody(out, [&] {
    RenderBlockStatements(
        ScopeView::ForCode(unit, code, support::Linkage::kShared, report), out);
  });
  out += "\n";
}

}  // namespace lyra::backend::cpp
