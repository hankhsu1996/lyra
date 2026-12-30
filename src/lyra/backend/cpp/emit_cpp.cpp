#include <algorithm>
#include <cstddef>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/backend/cpp/api.hpp"
#include "lyra/backend/cpp/artifact.hpp"
#include "lyra/backend/cpp/formatting.hpp"
#include "lyra/backend/cpp/naming.hpp"
#include "lyra/backend/cpp/render_constant.hpp"
#include "lyra/backend/cpp/render_decl.hpp"
#include "lyra/backend/cpp/render_type.hpp"
#include "lyra/backend/cpp/render_type_operations.hpp"
#include "lyra/backend/cpp/scope_view.hpp"
#include "lyra/backend/cpp/string_literal.hpp"
#include "lyra/backend/cpp/target_text.hpp"
#include "lyra/backend/cpp/type_operation_bodies.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/object_of_body.hpp"
#include "lyra/mir/referenced_declarations.hpp"
#include "lyra/mir/static_data_id.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/verify.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/support/class_name.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/runtime_prelude.hpp"

namespace lyra::backend::cpp {

namespace {

void WriteInclude(TargetText& out, std::string_view path) {
  Write(out, "#include \"", path, "\"\n");
}

// A file of the project being laid out: its text, and each file of the project
// it includes, recorded as the include is written. The runtime's headers are
// included with `WriteInclude` and are not among them, since a compile reads
// those as one input of their own.
struct ProjectFile {
  TargetText text;
  std::vector<std::string> includes;

  void Include(std::string path) {
    WriteInclude(text, path);
    includes.push_back(std::move(path));
  }

  [[nodiscard]] auto Into(std::string relpath) && -> CppArtifact {
    return {
        .relpath = std::move(relpath),
        .content = std::move(text).Take(),
        .includes = std::move(includes)};
  }
};

// The constants the unit's code file names, each declared ahead of every text
// naming it and defined once every class is, since a constant may hold the
// address of a class's member: every constant a text of the file names, and
// every constant one of those names, each `const`, defined in the order the
// unit states them, so each is defined after what it names.
struct NamedConstants {
  TargetText declarations;
  TargetText definitions;
};

auto RenderNamedConstants(
    const mir::CompilationUnit& unit, UnitRenderReport& report)
    -> NamedConstants {
  NamedConstants text;
  std::map<mir::ConstantId, TargetText> defined;
  while (defined.size() < report.constants_named.size()) {
    for (const mir::ConstantId named : std::set(report.constants_named)) {
      if (defined.contains(named)) continue;
      const mir::ConstantDecl& constant = unit.constants.Get(named);
      TargetText value;
      WriteConstantValue(
          unit, support::Linkage::kInternal, report, constant.type,
          constant.value, value);
      defined.emplace(named, std::move(value));
    }
  }
  const VariableScope scope = NamespaceVariableOf{.ns = EnclosingNamespace{}};
  for (const auto& [id, value] : defined) {
    const mir::ConstantDecl& constant = unit.constants.Get(id);
    const CppType type(unit, constant.type);
    WriteStaticDeclaration(
        text.declarations, scope, Constness::kConst, type, CppConstantName(id));
    WriteStaticDefinition(
        text.definitions, scope,
        DefinedAs{
            .linkage = support::Linkage::kInternal, .in = WrittenIn::kCodeFile},
        Constness::kConst, type, CppConstantName(id),
        [&](TargetText& out) { out += value; });
  }
  return text;
}

// Each place in the source the unit's code names, declared for the body's
// namespace, since the body's data file defines it there: `extern T const
// sv_data_0_3;`. A datum of a callable or a class is declared with the
// callable or the class, and a typedef's typespec and what a namespace states
// of itself by each text naming it.
auto RenderStaticDataDeclarations(const mir::CompilationUnit& unit)
    -> TargetText {
  TargetText text;
  for (const mir::StaticDataId id : unit.static_data.Ids()) {
    const mir::StaticDataKey& key = unit.static_data.Get(id);
    std::visit(
        Overloaded{
            [&](const mir::SourceLocation&) { RenderVarDecl(unit, key, text); },
            [](const mir::CallableAccesses&) {},
            [](const mir::MethodAccesses&) {},
            [](const mir::ClassDefinition&) {},
            [](const mir::ProgramRunTimeClass&) {},
            [](const mir::RunTimeClassPattern&) {},
            [](const mir::TypedefTypespec&) {},
            [](const mir::NamespaceDeclarations&) {}},
        key);
  }
  return text;
}

// Includes, into the file `self`, each file `text` said it needs ahead of it.
// A declaration may name what it declares, and a file does not include itself.
void WriteRequiredIncludes(
    ProjectFile& file, const TargetText& text, std::string_view self) {
  for (const std::string& required : text.RequiredFiles()) {
    if (required != self) {
      file.Include(required);
    }
  }
}

// Declares, into `file`, each thing `text` named that it needs only declared,
// in the namespace of the unit declaring it: a class with the definition its
// objects carry, `namespace sv_unit_P { class sv_class_c1_D; extern
// ObjectDefinition const sv_definition_sv_class_c1_D; }`, and a constant by
// itself, `namespace sv_unit_P { extern Typespec const
// sv_typespec_t6_pair_t; }`. Each is spelled as that unit spells it, so the
// file reads nothing of that unit to name it.
void WriteForwardDeclarations(
    ProjectFile& file, const TargetText& text,
    const mir::CompilationUnit& unit) {
  const auto write_constant = [&](support::LibraryDecl type,
                                  const std::string& name) {
    WriteStaticDeclaration(
        file.text, NamespaceVariableOf{.ns = EnclosingNamespace{}},
        Constness::kConst, CppType(unit, mir::LibraryTypeOf(unit.types, type)),
        VerbatimName{.text = name});
  };
  std::optional<std::string_view> open;
  for (const ForwardDeclaration& declared : text.DeclaredForward()) {
    const VerbatimName cpp_namespace{.text = declared.cpp_namespace};
    if (open != declared.cpp_namespace) {
      if (open.has_value()) {
        CloseNamespace(file.text, VerbatimName{.text = *open});
      }
      open = declared.cpp_namespace;
      OpenNamespace(file.text, cpp_namespace);
    }
    std::visit(
        Overloaded{
            [&](const ForwardClass& cls) {
              Write(
                  file.text, "class ", VerbatimName{.text = cls.cpp_class},
                  ";\n");
              write_constant(
                  support::LibraryDecl::kObjectDefinition, cls.cpp_definition);
            },
            [&](const ForwardConstant& constant) {
              write_constant(constant.type, constant.cpp_constant);
            }},
        declared.declared);
  }
  if (open.has_value()) CloseNamespace(file.text, VerbatimName{.text = *open});
}

// The header for one declaration of another unit this unit's code names: the
// opening header for its namespace, the header defining one class, or the
// header of the body an object entry makes. A body reaches a member of another
// unit's object without writing the class's name, so its text cannot ask for
// the class's definition; what the unit's MIR names is what says so. Including
// only those means a change elsewhere in that unit does not recompile this one.
auto FileReferenced(const mir::ReferencedDeclaration& referenced)
    -> std::string {
  return std::visit(
      Overloaded{
          [](const mir::ReferencedNamespace& referenced_namespace) {
            return UnitOpeningFileOf(referenced_namespace.unit_name);
          },
          [](const mir::ReferencedClass& referenced_class) {
            return ClassDefinitionFileOf(
                referenced_class.unit_name, referenced_class.class_path);
          },
          [](const mir::ReferencedObjectEntry& referenced_entry) {
            return BodyHeaderFileOf(referenced_entry.body_name);
          }},
      referenced);
}

// One header and the text it carries, gathered from whatever is written into
// it before it is laid out as a file.
struct HeaderFile {
  std::string relpath;
  TargetText text;
};

// Appends `text` to the header `relpath` among `files`, starting that header
// where none has that name yet.
void AppendToHeader(
    std::vector<HeaderFile>& files, std::string relpath,
    const TargetText& text) {
  auto file = std::ranges::find(files, relpath, &HeaderFile::relpath);
  if (file == files.end()) {
    file = files.insert(
        file, HeaderFile{.relpath = std::move(relpath), .text = {}});
  }
  AppendSection(file->text, text);
}

// Lays out `text`, already placed in its namespaces, as the file `relpath`,
// after what `file` starts with: the whole runtime through its one umbrella
// header, which is also what the precompiled header covers, then each file the
// text said it needs included and each class it said it needs declared, then
// the text.
auto LayOut(
    const mir::CompilationUnit& unit, ProjectFile file, std::string relpath,
    const TargetText& text) -> CppArtifact {
  WriteInclude(file.text, support::kRuntimePreludeHeader);
  WriteRequiredIncludes(file, text, relpath);
  file.text += "\n";
  WriteForwardDeclarations(file, text, unit);
  file.text += text.View();
  return std::move(file).Into(std::move(relpath));
}

// `text` inside the namespace `name`, as a text of its own.
auto InNamespace(const MintedSourceName& name, const TargetText& text)
    -> TargetText {
  TargetText placed;
  OpenNamespace(placed, name);
  placed += text;
  CloseNamespace(placed, name);
  return placed;
}

// Lays out `text` as the header `relpath`, in the unit's namespace.
auto HeaderOf(
    const mir::CompilationUnit& unit, std::string relpath,
    const MintedSourceName& unit_namespace, const TargetText& text)
    -> CppArtifact {
  ProjectFile file;
  file.text += "#pragma once\n";
  return LayOut(
      unit, std::move(file), std::move(relpath),
      InNamespace(unit_namespace, text));
}

// `text` placed where what only this body states is, in the body's namespace
// within the unit's.
auto InBodyNamespace(const mir::CompilationUnit& unit, const TargetText& text)
    -> TargetText {
  TargetText placed;
  AppendSectionInNamespace(placed, BodyNamespaceOf(unit.body_name), text);
  return placed;
}

// A unit becomes one C++ namespace, named after it, each body of it a namespace
// inside that one, and each body is written across these files, `Body` being
// the body's name:
//
//   Top.<Record>.types.hpp  one per struct or union the unit declares
//   Top.opening.hpp         namespace functions and variables
//   Body.body.hpp           the entry that makes an object of this body
//   Top.<Class>.class.hpp   one per class the source declared, and one per
//                           generate block's class, named by the block's path
//   Top.hpp                 the class every object of the unit is
//   Body.cpp                every other class, and every other definition
//   Body.data.cpp           each static datum recording a place the body's
//                           code names, which that code only declares; none
//                           for a body naming none
//   impl.<hash>.hpp         one per run-time-sized container type the unit
//                           names, outside every namespace: the struct
//                           holding its implementation of the library's
//                           traits
//   impl.<hash>.cpp         the definition of each of its items and of the
//                           free functions they call, which the project
//                           compiles once
//
// A body states only the declarations its code reaches, and every body stating
// one states it alike, so every file but those named after the body is the
// same text from each body writing it, and a container type's two files are
// the same text from every unit naming the type.
//
// A declaration has a file of its own where a declaration of another unit
// needs it complete ahead of its own -- a class another class may extend, a
// struct or union another holds by value -- or where only some bodies of the
// unit state it, as a generate block's class only the bodies building that
// block do (LRM 27.5), which no file every body writes can hold.
//
// Every file includes what its own text asked for as it named things: the
// header of a base, the header of a record held by value, the header of a
// namespace whose function or variable it names. A class it only points at,
// and a typedef's typespec, it declares itself, so naming one reads nothing of
// the unit declaring it. A class cannot be its own ancestor and a record
// cannot hold itself, and a scope's class holds what it reaches in another
// unit through the class every scope extends, so two units can include each
// other's headers without a cycle. Anything other units never read goes into
// the `.cpp` -- the value of
// the definition a class's objects carry, and, for a class one code file
// defines, what the class keeps for its own bodies -- so changing it
// recompiles no other unit.
auto RenderUnitFiles(
    const mir::CompilationUnit& unit, const TypeOperationBodies& bodies,
    const std::optional<source::LineTables>& lines,
    diag::DiagnosticSink& refusals) -> CppUnitArtifacts {
  // Every body is written before the constants are, since the ones the code
  // file states are the ones those bodies turn out to name.
  UnitRenderReport report{
      .refusals = &refusals, .constants_named = {}, .lines = lines};
  UnitRecords records = RenderUnitRecords(unit, report);
  const UnitCallables callables = RenderUnitCallables(unit, report);
  const UnitText variables = RenderUnitStaticVariables(unit);
  const TargetText described = RenderUnitDescriptions(unit, report);
  const TargetText internal_forwards =
      RenderUnitInternalForwardDeclarations(unit);
  UnitClasses classes = RenderUnitClasses(unit, report);
  const UnitClosures closures = RenderUnitClosures(unit, report);
  TargetText foreign_symbols;
  RenderForeignScopeSymbols(unit, report, foreign_symbols);
  // A container type's class and its operations are written before the
  // constants are too, and name none of the unit's: each is the same text from
  // every unit naming the type.
  const std::size_t constants_before = report.constants_named.size();
  const TypeOperationTexts containers =
      RenderTypeOperations(unit, bodies, report);
  if (report.constants_named.size() != constants_before) {
    throw InternalError(
        "backend::cpp: a container's operation names a constant of the unit "
        "-- please report this as a bug");
  }
  const NamedConstants constants = RenderNamedConstants(unit, report);
  const TargetText data = RenderStaticDataDeclarations(unit);
  const MintedSourceName unit_namespace = UnitNamespaceOf(unit.name);

  std::vector<CppArtifact> declarations;
  std::vector<CppArtifact> shared_code;
  // A container type's files are outside every namespace, since no unit owns
  // the type.
  for (const TypeOperationFileText& header : containers.headers) {
    ProjectFile file;
    file.text += "#pragma once\n";
    declarations.push_back(
        LayOut(unit, std::move(file), header.relpath, header.text));
  }
  for (const TypeOperationFileText& code : containers.code_files) {
    shared_code.push_back(LayOut(unit, ProjectFile{}, code.relpath, code.text));
  }
  for (const UnitRecord& declared : records.declared) {
    declarations.push_back(HeaderOf(
        unit,
        UnitRecordFileOf(unit.name, CppRecordName(unit.GetRecord(declared.id))),
        unit_namespace, declared.declaration));
  }

  // What the unit's namespace offers another unit opens its own header, which
  // every body writes alike; the entries that make an object of this body are
  // in the body's own, in the body's namespace, after what the unit's header
  // declares.
  const std::string opening_file = UnitOpeningFileOf(unit.name);
  const std::string body_file = BodyHeaderFileOf(unit.body_name);
  TargetText opened;
  AppendSection(opened, callables.of_unit.signature);
  AppendSection(opened, variables.signature);
  declarations.push_back(HeaderOf(unit, opening_file, unit_namespace, opened));
  TargetText opened_by_body =
      InBodyNamespace(unit, callables.of_body.signature);
  opened_by_body.Require(opening_file);
  declarations.push_back(
      HeaderOf(unit, body_file, unit_namespace, opened_by_body));

  // Each class other units may name is written into the file that defines it,
  // after whatever that file already holds. The unit's own header comes first
  // and is written for every unit, since it is the file the unit is known by.
  std::vector<HeaderFile> class_files{
      HeaderFile{.relpath = UnitSignatureFileOf(unit.name), .text = {}}};
  for (const PublishedClass& published : classes.published) {
    AppendToHeader(
        class_files,
        ClassDefinitionFileOf(
            unit.name, *support::PathOf(unit.GetClass(published.id).identity)),
        published.text);
  }
  for (const HeaderFile& class_file : class_files) {
    declarations.push_back(
        HeaderOf(unit, class_file.relpath, unit_namespace, class_file.text));
  }

  // What nothing outside this file names -- the classes realizing the unit's
  // scopes, its closures, the functions only its own bodies call, the
  // constants its texts name -- is in the namespace with no name, so another
  // body of the unit stating its own under the same names is no conflict.
  // Their members are still defined in the unit's namespace, which encloses
  // it.
  TargetText own_declarations;
  AppendSection(own_declarations, internal_forwards);
  AppendSection(own_declarations, callables.of_artifact.signature);
  AppendSection(own_declarations, constants.declarations);
  TargetText own_classes;
  AppendSection(own_classes, classes.internal);
  AppendSection(own_classes, closures.declarations);

  TargetText realized;
  AppendSectionInUnnamedNamespace(realized, own_declarations);
  AppendSection(realized, records.code);
  AppendSectionInUnnamedNamespace(realized, own_classes);
  AppendSection(realized, classes.details);
  AppendSection(realized, variables.code);
  AppendSection(realized, closures.definitions);
  AppendSection(realized, classes.definitions);
  AppendSection(realized, classes.object_definitions);
  AppendSection(realized, described);
  AppendSectionInUnnamedNamespace(
      realized, classes.internal_object_definitions);
  AppendSection(realized, callables.of_unit.code);
  AppendSectionInUnnamedNamespace(realized, callables.of_artifact.code);
  AppendSection(realized, foreign_symbols);
  AppendSectionInUnnamedNamespace(realized, constants.definitions);
  realized += "\n";

  // The code file includes every header of this unit, and of every other unit
  // only the headers this unit uses.
  TargetText code;
  code.Require(body_file);
  for (const HeaderFile& class_file : class_files) {
    code.Require(class_file.relpath);
  }
  for (const mir::ReferencedDeclaration& referenced :
       mir::ReferencedDeclarationsOf(unit)) {
    code.Require(FileReferenced(referenced));
  }
  AppendSectionInNamespace(code, unit_namespace, InBodyNamespace(unit, data));
  // The functions MIR builds for the unit's types are declared ahead of every
  // body that may call them, and defined after them, outside every namespace,
  // where the struct holding a type's implementation is. One taken at a
  // closure names the closure's type, declared ahead of it.
  TargetText closure_forwards;
  AppendSectionInUnnamedNamespace(closure_forwards, closures.forwards);
  AppendSectionInNamespace(code, unit_namespace, closure_forwards);
  code += containers.declarations;
  code += InNamespace(unit_namespace, realized);
  AppendSectionInNamespace(
      code, unit_namespace, InBodyNamespace(unit, callables.of_body.code));
  code += containers.definitions;

  return {
      .declarations = std::move(declarations),
      .code = LayOut(unit, ProjectFile{}, BodyCodeFileOf(unit.body_name), code),
      .shared_code = std::move(shared_code)};
}

// `main.cpp`: hands the root unit's `sv_create` entry and the program's
// notices to the runtime, which does everything else about running the program
// -- command line, errors, the simulation itself. `sv_create` is the entry any
// other unit would use to make an object of the root's body, and the runtime
// holds what it makes as a scope, which needs the root's class complete. The
// notices are written a line to a literal, so the file reads as the text does.
auto RenderHostMain(const mir::CompilationUnit& root, std::string_view notices)
    -> CppArtifact {
  if (mir::RootedTreeOf(root) == nullptr) {
    throw InternalError("backend::cpp: the design root roots no tree");
  }

  ProjectFile out;
  WriteInclude(out.text, support::kHostEntryHeader);
  out.Include(UnitSignatureFileOf(root.name));
  out.Include(BodyHeaderFileOf(root.body_name));
  out.text += "\n";
  out.text += "auto main(int argc, char** argv) -> int {\n";
  Write(
      out.text, "  return lyra::runtime::RunDesignRoot(\n      argc, argv, ",
      CppBodyScope(root.name, root.body_name),
      "::", CppObjectEntryName(mir::RootObject{}), ",");
  // Every line is a literal of its own, the first written whatever follows, so
  // a text of no lines is still one literal.
  std::size_t line = 0;
  while (true) {
    const std::size_t end = notices.find('\n', line);
    const std::size_t next =
        end == std::string_view::npos ? notices.size() : end + 1;
    out.text += "\n      ";
    WriteCStringLiteral(notices.substr(line, next - line), out.text);
    line = next;
    if (line == notices.size()) {
      break;
    }
  }
  out.text += ");\n";
  out.text += "}\n";
  return std::move(out).Into(std::string(kEntryFile));
}

// `namespace sv_unit_Top { namespace sv_body_Top { extern T const sv_data_0_3
// = {...}; } }`, each datum defined `extern` so the code naming it links to
// it, its value written as any constant's is. A value is the build's own: it
// names no constant of the unit, which only the code file defines, and nothing
// a design could have this target refuse, so either is the compiler's fault.
auto RenderStaticData(const mir::CompilationUnit& unit) -> CppArtifact {
  diag::DiagnosticSink refusals;
  UnitRenderReport report{
      .refusals = &refusals, .constants_named = {}, .lines = std::nullopt};
  TargetText defined;
  for (const auto& [id, value] : unit.static_data_definitions) {
    RenderVarDefinition(
        unit, report, unit.static_data.Get(id), value, WrittenIn::kOwnFile,
        defined);
  }
  if (!report.constants_named.empty() || refusals.HasErrors()) {
    throw InternalError(
        "backend::cpp: a static datum's value names a constant of the unit or "
        "was refused -- please report this as a bug");
  }
  return LayOut(
      unit, ProjectFile{}, BodyDataFileOf(unit.body_name),
      InNamespace(UnitNamespaceOf(unit.name), InBodyNamespace(unit, defined)));
}

}  // namespace

auto EmitCppUnit(
    const mir::CompilationUnit& unit, const TypeOperationBodies& bodies,
    const std::optional<source::LineTables>& lines,
    diag::DiagnosticSink& refusals) -> CppUnitArtifacts {
  mir::RequireLegalized(unit, "backend::cpp");
  return RenderUnitFiles(unit, bodies, lines, refusals);
}

auto EmitCppHostMain(const mir::CompilationUnit& root, std::string_view notices)
    -> CppArtifact {
  mir::RequireLegalized(root, "backend::cpp");
  return RenderHostMain(root, notices);
}

auto EmitCppStaticData(const mir::CompilationUnit& data) -> CppArtifact {
  return RenderStaticData(data);
}

}  // namespace lyra::backend::cpp
