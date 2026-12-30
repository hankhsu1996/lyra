#include "lyra/lir/symbol_name.hpp"

#include <cstdint>
#include <format>
#include <initializer_list>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lir/value_step.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/class_name.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/value_operation.hpp"
#include "lyra/support/value_step.hpp"

namespace lyra::lir {

namespace {

// The letter standing for each category. A letter is enough because a category
// is the one thing a symbol always opens with, and the parts that follow open
// with a marker of their own.
auto CategoryTag(SymbolCategory category) -> char {
  switch (category) {
    case SymbolCategory::kClassDefinition:
      return 'd';
    case SymbolCategory::kClosureVTable:
      return 'e';
    case SymbolCategory::kConstructor:
      return 'n';
    case SymbolCategory::kClassCallable:
      return 'm';
    case SymbolCategory::kMethodEntry:
      return 'q';
    case SymbolCategory::kRecordMethod:
      return 'r';
    case SymbolCategory::kNamespaceCallable:
      return 'f';
    case SymbolCategory::kNamespaceStorageInstall:
      return 'a';
    case SymbolCategory::kNamespaceStorageInitialize:
      return 'b';
    case SymbolCategory::kNamespaceActivate:
      return 'u';
    case SymbolCategory::kObjectEntry:
      return 'o';
    case SymbolCategory::kNamespaceVariable:
      return 'v';
    case SymbolCategory::kStaticProperty:
      return 'p';
    case SymbolCategory::kClosureInvoke:
      return 'i';
    case SymbolCategory::kTypeOperation:
      return 't';
    case SymbolCategory::kValueStep:
      return 's';
    case SymbolCategory::kBaseObjectCreation:
      return 'g';
    case SymbolCategory::kAllocatingCreation:
      return 'h';
    case SymbolCategory::kBaseObjectDestructor:
      return 'x';
    case SymbolCategory::kDeletingDestructor:
      return 'k';
    case SymbolCategory::kDispatchTable:
      return 'w';
    case SymbolCategory::kStaticData:
      return 'c';
  }
  throw InternalError("SymbolName: unknown symbol category");
}

}  // namespace

auto SymbolPart::Name(std::string_view name) -> SymbolPart {
  return SymbolPart{std::format("$n{}:{}", name.size(), name)};
}

auto SymbolPart::Ordinal(std::uint32_t value) -> SymbolPart {
  return SymbolPart{std::format("$i{};", value)};
}

auto SymbolPart::LibraryCallback(support::LibraryCallback function)
    -> SymbolPart {
  const std::string_view name = support::LibraryCallbackName(function);
  return SymbolPart{std::format("$l{}:{}", name.size(), name)};
}

auto SymbolPart::DeclarerRecorder() -> SymbolPart {
  return SymbolPart{"$r;"};
}

auto SymbolPart::CopyAssignment() -> SymbolPart {
  return SymbolPart{"$o;"};
}

auto SymbolPartOf(std::optional<std::string_view> name, std::uint32_t ordinal)
    -> SymbolPart {
  return name.has_value() ? SymbolPart::Name(*name)
                          : SymbolPart::Ordinal(ordinal);
}

auto SymbolPartOf(const support::DefPath& path) -> SymbolPart {
  // Each step opens with the marker no other part opens with, then its own
  // identity, which states where it ends.
  SymbolPart steps;
  for (const support::DefPathData& step : path.data) {
    steps.encoded += "$";
    steps.encoded += support::DefPathIdentity(support::DefPath{.data = {step}});
  }
  return steps;
}

auto SymbolPartOf(const support::QualifiedName* name, std::uint32_t ordinal)
    -> SymbolPart {
  if (name == nullptr) return SymbolPart::Ordinal(ordinal);
  SymbolPart part = SymbolPartOf(name->within);
  part.encoded += SymbolPart::Name(name->name).encoded;
  return part;
}

auto SymbolPartOf(const support::ClassName& name) -> SymbolPart {
  return std::visit(
      Overloaded{
          [](const support::DefPath& path) { return SymbolPartOf(path); },
          [](const support::UnnamedClass& unnamed) {
            return SymbolPart::Ordinal(unnamed.disambiguator);
          }},
      name);
}

auto SymbolName(
    SymbolCategory category, std::initializer_list<SymbolPart> parts)
    -> std::string {
  std::string out = std::format("${}", CategoryTag(category));
  for (const SymbolPart& part : parts) {
    out += part.encoded;
  }
  return out;
}

auto ConstructorSymbol(std::string_view unit_name, SymbolPart cls)
    -> std::string {
  return SymbolName(
      SymbolCategory::kConstructor,
      {SymbolPart::Name(unit_name), std::move(cls)});
}

auto ClassCallableSymbol(
    std::string_view unit_name, SymbolPart cls, SymbolPart callable)
    -> std::string {
  return SymbolName(
      SymbolCategory::kClassCallable,
      {SymbolPart::Name(unit_name), std::move(cls), std::move(callable)});
}

auto MethodEntrySymbol(
    std::string_view unit_name, SymbolPart cls, SymbolPart method)
    -> std::string {
  return SymbolName(
      SymbolCategory::kMethodEntry,
      {SymbolPart::Name(unit_name), std::move(cls), std::move(method)});
}

auto RecordMethodSymbol(
    std::string_view unit_name, const support::DefPath& record,
    support::ValueOperation operation) -> std::string {
  return SymbolName(
      SymbolCategory::kRecordMethod,
      {SymbolPart::Name(unit_name), SymbolPartOf(record),
       SymbolPart::Name(support::ValueOperationName(operation))});
}

auto StaticPropertySymbol(
    std::string_view unit_name, SymbolPart cls, SymbolPart property)
    -> std::string {
  return SymbolName(
      SymbolCategory::kStaticProperty,
      {SymbolPart::Name(unit_name), std::move(cls), std::move(property)});
}

auto NamespaceCallableSymbol(std::string_view unit_name, SymbolPart callable)
    -> std::string {
  return SymbolName(
      SymbolCategory::kNamespaceCallable,
      {SymbolPart::Name(unit_name), callable});
}

auto NamespaceStorageInstallSymbol(std::string_view unit_name) -> std::string {
  return SymbolName(
      SymbolCategory::kNamespaceStorageInstall, {SymbolPart::Name(unit_name)});
}

auto NamespaceStorageInitializeSymbol(std::string_view unit_name)
    -> std::string {
  return SymbolName(
      SymbolCategory::kNamespaceStorageInitialize,
      {SymbolPart::Name(unit_name)});
}

auto NamespaceActivateSymbol(std::string_view unit_name) -> std::string {
  return SymbolName(
      SymbolCategory::kNamespaceActivate, {SymbolPart::Name(unit_name)});
}

auto ObjectEntrySymbol(
    std::string_view unit_name, std::string_view body_name,
    std::optional<SymbolPart> object) -> std::string {
  if (!object.has_value()) {
    return SymbolName(
        SymbolCategory::kObjectEntry,
        {SymbolPart::Name(unit_name), SymbolPart::Name(body_name)});
  }
  return SymbolName(
      SymbolCategory::kObjectEntry,
      {SymbolPart::Name(unit_name), SymbolPart::Name(body_name),
       *std::move(object)});
}

auto NamespaceVariableSymbol(std::string_view unit_name, SymbolPart variable)
    -> std::string {
  return SymbolName(
      SymbolCategory::kNamespaceVariable,
      {SymbolPart::Name(unit_name), std::move(variable)});
}

auto ClosureInvokeSymbol(std::string_view unit_name, std::uint32_t ordinal)
    -> std::string {
  return SymbolName(
      SymbolCategory::kClosureInvoke,
      {SymbolPart::Name(unit_name), SymbolPart::Ordinal(ordinal)});
}

auto StaticDataSymbol(std::string_view body_name, source::SpanId piece)
    -> std::string {
  return SymbolName(
      SymbolCategory::kStaticData,
      {SymbolPart::Name(body_name), SymbolPart::Ordinal(piece.owner.value),
       SymbolPart::Ordinal(piece.local_id.value)});
}

auto AccessesOfSymbol(std::string_view callable) -> std::string {
  return SymbolName(
      SymbolCategory::kStaticData,
      {SymbolPart::Name(callable), SymbolPart::Name("accesses")});
}

auto TypedefTypespecSymbol(
    std::string_view unit_name, const support::DefPath& typedef_path)
    -> std::string {
  return SymbolName(
      SymbolCategory::kStaticData,
      {SymbolPart::Name(unit_name), SymbolPartOf(typedef_path),
       SymbolPart::Name("typespec")});
}

auto ProgramRunTimeClassSymbol(
    std::string_view specialization, const support::DefPath& class_path)
    -> std::string {
  return SymbolName(
      SymbolCategory::kStaticData,
      {SymbolPart::Name(specialization), SymbolPartOf(class_path),
       SymbolPart::Name("run_time_class")});
}

auto RunTimeClassPatternSymbol(
    std::string_view specialization, const support::DefPath& class_path)
    -> std::string {
  return SymbolName(
      SymbolCategory::kStaticData,
      {SymbolPart::Name(specialization), SymbolPartOf(class_path),
       SymbolPart::Name("run_time_class_pattern")});
}

auto NamespaceDeclarationsSymbol(std::string_view unit_name) -> std::string {
  return SymbolName(
      SymbolCategory::kStaticData,
      {SymbolPart::Name(unit_name), SymbolPart::Name("declarations")});
}

namespace {

// `type` spelled onto `out`: a letter for its kind, then each fact that fixes
// it ended by `;`, then the types it is made of, each spelled the same way, so
// where each spelling ends is told by the spelling itself and no two types
// spell alike.
void SpellType(const CompilationUnit& unit, TypeId type, std::string& out) {
  const auto number = [&](std::uint64_t value) {
    out += std::format("{};", value);
  };
  const auto of = [&](TypeId part) { SpellType(unit, part, out); };
  const auto all = [&](const std::vector<TypeId>& parts) {
    number(parts.size());
    for (const TypeId part : parts) {
      of(part);
    }
  };
  const auto named = [&](std::string_view name) {
    out += SymbolPart::Name(name).encoded;
  };
  const auto kind = [&](char letter) { out += letter; };
  unit.types.Get(type).Visit(
      Overloaded{
          [&](const IntegralType& t) {
            kind('I');
            number(t.bit_width);
            number(std::to_underlying(t.signedness));
            number(std::to_underlying(t.state_kind));
          },
          [&](const ArrayType& t) {
            kind('A');
            number(t.size);
            of(t.element);
          },
          [&](const MachineCStringType&) { kind('c'); },
          [&](const MachineBoolType&) { kind('b'); },
          [&](const MachineIntType& t) {
            kind('i');
            number(BitsOf(t.width));
            number(std::to_underlying(t.signedness));
          },
          [&](const MachineFloatType& t) {
            kind('f');
            number(std::to_underlying(t.width));
          },
          [&](const MachineStructType& t) {
            kind('s');
            all(t.elements);
          },
          [&](const MachineSpanType& t) {
            kind('z');
            of(t.element);
          },
          [&](const MachineFunctionType& t) {
            kind('F');
            all(t.params);
            of(t.result);
          },
          [&](const RealType& t) {
            switch (t.width) {
              case support::FloatWidth::k32:
                kind('h');
                return;
              case support::FloatWidth::k64:
                kind('r');
                return;
            }
            throw InternalError("lir: unknown real width");
          },
          [&](const VoidType&) { kind('v'); },
          [&](const ObjectType& t) {
            kind('O');
            named(DefinitionSymbol(unit, t.class_id));
          },
          [&](const ClosureType& t) {
            kind('K');
            named(VTableSymbol(unit, t.closure_id));
          },
          [&](const ErasedCallableType& t) {
            kind('E');
            all(t.params);
            of(t.result);
          },
          // A type the library declares is its declaration and its arguments,
          // a reference's mutability written as its number.
          [&](const LibraryType& t) {
            kind('l');
            number(std::to_underlying(t.decl));
            number(t.args.size());
            for (const LibraryType::Arg& arg : t.args) {
              std::visit(
                  Overloaded{
                      [&](TypeId part) { of(part); },
                      [&](support::Mutability mutability) {
                        number(std::to_underlying(mutability));
                      }},
                  arg);
            }
          },
          [&](const CoroutineType& t) {
            kind('T');
            of(t.payload);
          },
          [&](const PointerType& t) {
            kind('P');
            number(std::to_underlying(t.ownership));
            number(std::to_underlying(t.mutability));
            of(t.pointee);
          },
          [&](const ManagedRefType& t) {
            kind('H');
            of(t.pointee);
          },
          [&](const UnmanagedRefType& t) {
            kind('C');
            of(t.pointee);
          },
          [&](const TupleType& t) {
            kind('U');
            all(t.elements);
          },
          // A record is the declaration it names: the unit defining it and
          // where in that unit it is declared.
          [&](const RecordType& t) {
            kind('N');
            const RecordDecl& record = unit.records.Get(t.declaration);
            named(
                record.defining_unit.has_value()
                    ? std::string_view{*record.defining_unit}
                    : std::string_view{unit.name});
            out += SymbolPartOf(record.path).encoded;
            out += ';';
          }});
}

}  // namespace

auto SymbolPartOf(const CompilationUnit& unit, TypeId type) -> SymbolPart {
  std::string spelled;
  SpellType(unit, type, spelled);
  return SymbolPart{std::format("$y{}:{}", spelled.size(), spelled)};
}

auto TypeOperationSymbol(
    std::string_view unit_name, SymbolPart type,
    support::ValueOperation operation, std::span<const SymbolPart> arguments)
    -> std::string {
  // Each argument is a type's part, which states where it ends, so the parts
  // laid end to end name the instantiation without a separator.
  SymbolPart instantiated{.encoded = std::format("$i{}", arguments.size())};
  for (const SymbolPart& argument : arguments) {
    instantiated.encoded += argument.encoded;
  }
  return SymbolName(
      SymbolCategory::kTypeOperation,
      {SymbolPart::Name(unit_name), std::move(type),
       SymbolPart::Name(support::ValueOperationName(operation)),
       std::move(instantiated)});
}

auto ValueStepSymbol(
    std::string_view unit_name, SymbolPart type, support::ValueStep step)
    -> std::string {
  return SymbolName(
      SymbolCategory::kValueStep,
      {SymbolPart::Name(unit_name), std::move(type),
       SymbolPart::Name(support::ValueStepName(step))});
}

auto ClassDefinitionSymbol(std::string_view unit_name, SymbolPart cls)
    -> std::string {
  return SymbolName(
      SymbolCategory::kClassDefinition,
      {SymbolPart::Name(unit_name), std::move(cls)});
}

// A declaration this unit compiles carries the names it was emitted under; one
// another unit declares carries the names its signature gave, so both sides
// reach the same parts.
auto DefinitionSymbol(const CompilationUnit& unit, TypeId type)
    -> std::optional<std::string> {
  const std::optional<TypeDeclaration> declaration =
      unit.types.Get(type).Declaration();
  if (!declaration) {
    return std::nullopt;
  }
  return std::visit(
      Overloaded{
          [&](const ObjectType& o) {
            return DefinitionSymbol(unit, o.class_id);
          },
          [&](const ClosureType& c) {
            return VTableSymbol(unit, c.closure_id);
          }},
      *declaration);
}

auto QualifierOf(const CompilationUnit& unit, const support::ClassName& name)
    -> std::string_view {
  return std::visit(
      Overloaded{
          [&](const support::DefPath&) -> std::string_view {
            return unit.name;
          },
          [&](const support::UnnamedClass&) -> std::string_view {
            return unit.body_name;
          }},
      name);
}

auto DefinitionSymbol(const CompilationUnit& unit, ClassId id) -> std::string {
  const Class& cls = unit.classes.Get(id);
  return ClassDefinitionSymbol(
      cls.defining_unit.has_value() ? std::string_view{*cls.defining_unit}
                                    : QualifierOf(unit, cls.identity),
      SymbolPartOf(cls.identity));
}

// A closure has no declaration of the source to take a name from, so what
// identifies it is the position its unit counted it at.
auto VTableSymbol(const CompilationUnit& unit, ClosureId id) -> std::string {
  return SymbolName(
      SymbolCategory::kClosureVTable,
      {SymbolPart::Name(unit.body_name), SymbolPart::Ordinal(id.value)});
}

auto CreationSymbol(std::string_view definition, Creation which)
    -> std::string {
  const SymbolCategory category = [&] {
    switch (which) {
      case Creation::kBaseObject:
        return SymbolCategory::kBaseObjectCreation;
      case Creation::kAllocating:
        return SymbolCategory::kAllocatingCreation;
    }
    throw InternalError("CreationSymbol: unknown creation");
  }();
  return SymbolName(category, {SymbolPart::Name(definition)});
}

auto DestructorSymbol(std::string_view definition, Destructor which)
    -> std::string {
  const SymbolCategory category = [&] {
    switch (which) {
      case Destructor::kBaseObject:
        return SymbolCategory::kBaseObjectDestructor;
      case Destructor::kDeleting:
        return SymbolCategory::kDeletingDestructor;
    }
    throw InternalError("DestructorSymbol: unknown destructor");
  }();
  return SymbolName(category, {SymbolPart::Name(definition)});
}

auto DispatchTableSymbol(std::string_view definition) -> std::string {
  return SymbolName(
      SymbolCategory::kDispatchTable, {SymbolPart::Name(definition)});
}

auto InterfaceTableSymbol(
    std::string_view definition, std::string_view iface_definition)
    -> std::string {
  return SymbolName(
      SymbolCategory::kDispatchTable,
      {SymbolPart::Name(definition), SymbolPart::Name(iface_definition)});
}

}  // namespace lyra::lir
