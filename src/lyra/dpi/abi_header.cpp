#include "lyra/dpi/abi_header.hpp"

#include <algorithm>
#include <cstddef>
#include <format>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/foreign_linkage.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::dpi {

namespace {

// One foreign name and its prototype. The name is the linkage name, which lives
// in the DPI-C name space (LRM 35.4) rather than among the names a unit
// answers. A prototype reaches here from two spellings -- an interned function
// type for an entry that sits on a scope, the callable's own signature for a
// name a unit's namespace owns -- and both are this one list of types, so the
// two cannot publish prototypes that differ.
struct ForeignEntry {
  std::string name;
  mir::TypeId result;
  std::vector<mir::TypeId> params;
};

// The entry of a foreign name whose prototype is an interned function type
// (LRM 35.5.6).
auto EntryOfType(
    const mir::CompilationUnit& unit, mir::TypeId prototype,
    std::string linkage_name) -> ForeignEntry {
  const auto& signature =
      unit.types.Get(prototype).Get<mir::MachineFunctionType>();
  return ForeignEntry{
      .name = std::move(linkage_name),
      .result = signature.result,
      .params = signature.params};
}

// The entry of a foreign name a callable carries the prototype of, as the
// bindings a body can name rather than as a type.
auto EntryOfCallable(const mir::CallableCode& code, std::string linkage_name)
    -> ForeignEntry {
  std::vector<mir::TypeId> params;
  params.reserve(code.params.size());
  for (const mir::LocalId param : code.params) {
    params.push_back(code.locals.Get(param).type);
  }
  return ForeignEntry{
      .name = std::move(linkage_name),
      .result = code.result_type,
      .params = std::move(params)};
}

// The C text a unit's foreign surface is declared in: the declarator of each
// type that crosses the DPI-C boundary (LRM 35.5.6, Annex H), the C target's
// type mapping, the peer of the emitted backend's. A type is named and never
// defined here: the user's C defines every type a value crosses as (H.7.2),
// and the one include file the standard defines, `svdpi.h`, the rest.
class CDeclarations {
 public:
  explicit CDeclarations(const mir::CompilationUnit& unit) : unit_(&unit) {
  }

  // The full C declarator of one foreign name, the text a user's compiler
  // checks their definition or call against; nothing where it names a
  // structure the source declared no name for, which C code can then name
  // only as the user's own C does.
  auto Prototype(const ForeignEntry& entry) -> std::optional<std::string> {
    std::string params;
    for (const mir::TypeId param : entry.params) {
      const std::optional<std::string> declared = Declarator(param, "", false);
      if (!declared.has_value()) return std::nullopt;
      if (!params.empty()) params += ", ";
      params += *declared;
    }
    if (params.empty()) {
      params = "void";
    }
    return Declarator(
        entry.result, std::format("{}({})", entry.name, params), false);
  }

 private:
  // The declarator of `declarator` -- a name, a prototype, or nothing for an
  // abstract one -- at type `id`, the value it names read-only where
  // `read_only` (Annex H.8.7); nothing where the type is a structure the
  // source declared no name for. The set of types is closed: a foreign
  // signature names only machine scalars, a pointer, a C array, a canonical
  // vector chunk, a C structure, or an open-array handle, so anything else
  // reaching here is a boundary the lowering should have rejected.
  auto Declarator(mir::TypeId id, std::string declarator, bool read_only)
      -> std::optional<std::string> {
    const auto crosses_no_boundary = []() -> std::optional<std::string> {
      throw InternalError(
          "CDeclarations: this type does not cross the DPI-C boundary -- "
          "please report this as a bug");
    };
    const auto named = [&](std::string_view base) {
      return std::optional{Named(base, declarator, read_only)};
    };
    return unit_->types.Get(id).Visit(
        Overloaded{
            [&](const mir::VoidType&) { return named("void"); },
            // The C type Table H.1 names for each integer, which C keeps
            // apart from a fixed-width integer of the same size.
            [&](const mir::MachineIntType& m) -> std::optional<std::string> {
              const bool is_signed = m.signedness == mir::Signedness::kSigned;
              switch (m.width) {
                case mir::MachineIntWidth::k8:
                  return named(is_signed ? "char" : "unsigned char");
                case mir::MachineIntWidth::k16:
                  return named(is_signed ? "short" : "unsigned short");
                case mir::MachineIntWidth::k32:
                  return named(is_signed ? "int" : "unsigned int");
                case mir::MachineIntWidth::k64:
                  return named(is_signed ? "long long" : "unsigned long long");
                // No foreign signature names a two-word integer (LRM 35.5.6).
                case mir::MachineIntWidth::k128:
                  throw InternalError(
                      "CDeclarations: a two-word integer does not cross the "
                      "DPI-C boundary -- please report this as a bug");
              }
              throw InternalError("CDeclarations: unknown MachineIntWidth");
            },
            [&](const mir::MachineFloatType& f) -> std::optional<std::string> {
              switch (f.width) {
                case support::FloatWidth::k32:
                  return named("float");
                case support::FloatWidth::k64:
                  return named("double");
              }
              throw InternalError("CDeclarations: unknown FloatWidth");
            },
            [&](const mir::MachineCStringType&) {
              return named("const char*");
            },
            [&](const mir::PointerType& p) {
              return Declarator(
                  p.pointee, "*" + declarator,
                  p.mutability == support::Mutability::kReadOnly);
            },
            // An array's extents follow what it declares, the outermost
            // first, and bind tighter than a pointer to it.
            [&](const mir::MachineArrayType& a) {
              const std::string array = declarator.starts_with('*')
                                            ? "(" + declarator + ")"
                                            : declarator;
              return Declarator(
                  a.element, std::format("{}[{}]", array, a.size), read_only);
            },
            // A structure C code reads is named as the source declared it
            // (LRM Annex H.7.2, H.7.8); one of the language's own values never
            // crosses.
            [&](const mir::RecordType& r) -> std::optional<std::string> {
              const std::optional<std::string> name =
                  DeclaredNameOf(r.declaration);
              if (!name.has_value()) return std::nullopt;
              return named(*name);
            },
            // C has no references (LRM 35.5.6 passes by pointer).
            [&](const mir::ReferenceType&) { return crosses_no_boundary(); },
            // A type the library declares crosses where its declaration gives
            // it a C spelling: a canonical chunk, and an open array's handle.
            [&](const mir::LibraryType& l) -> std::optional<std::string> {
              const std::optional<std::string_view> spelling =
                  support::DeclarationOf(l.decl).c_spelling;
              if (!spelling.has_value()) {
                return crosses_no_boundary();
              }
              return named(*spelling);
            },
            // Every other type is one no foreign signature names, so the
            // boundary lowering should have refused the declaration before a
            // header was asked to spell it.
            [&](const mir::IntegralType&) { return crosses_no_boundary(); },
            [&](const mir::EnumType&) { return crosses_no_boundary(); },
            [&](const mir::UnpackedArrayType&) {
              return crosses_no_boundary();
            },
            [&](const mir::MachineBoolType&) { return crosses_no_boundary(); },
            [&](const mir::MachineSpanType&) { return crosses_no_boundary(); },
            [&](const mir::MachineFunctionType&) {
              return crosses_no_boundary();
            },
            [&](const mir::RealType&) { return crosses_no_boundary(); },
            [&](const mir::UnmanagedRefType&) { return crosses_no_boundary(); },
            [&](const mir::ObjectType&) { return crosses_no_boundary(); },
            [&](const mir::CoroutineType&) { return crosses_no_boundary(); },
            [&](const mir::ManagedRefType&) { return crosses_no_boundary(); },
            [&](const mir::TupleType&) { return crosses_no_boundary(); },
            [&](const mir::ClosureType&) { return crosses_no_boundary(); },
            [&](const mir::ErasedCallableType&) {
              return crosses_no_boundary();
            }});
  }

  // `declarator` of the type C spells `base`, any pointer it starts with
  // written against the type. Reading it only qualifies a type C can write
  // to: a C string is already read-only characters.
  static auto Named(
      std::string_view base, std::string_view declarator, bool read_only)
      -> std::string {
    std::string type = read_only && !base.starts_with("const ")
                           ? std::format("const {}", base)
                           : std::string{base};
    const std::size_t pointers = declarator.find_first_not_of('*');
    if (pointers == std::string_view::npos)
      return type + std::string{declarator};
    return std::format(
        "{}{} {}", type, declarator.substr(0, pointers),
        declarator.substr(pointers));
  }

  // The name the source declared the C structure `id` with, where it declared
  // one.
  [[nodiscard]] auto DeclaredNameOf(mir::RecordId id) const
      -> std::optional<std::string> {
    return std::visit(
        Overloaded{
            [](const mir::LanguageLayout&) -> std::optional<std::string> {
              throw InternalError(
                  "CDeclarations: a record of the language's own values "
                  "crosses the DPI-C boundary -- please report this as a bug");
            },
            [](const mir::CLayout& layout) { return layout.declared_name; }},
        unit_->GetRecord(id).layout);
  }

  const mir::CompilationUnit* unit_;
};

// The unit's foreign surface, split by what the C side does with each name: it
// defines an import and calls an export. That is exactly the fragment's two
// sections, so the split happens once here and neither section filters.
struct ForeignSurface {
  std::vector<ForeignEntry> imports;
  std::vector<ForeignEntry> exports;
};

// Whether this unit already states the name. One declaration is enough for the
// unit, and the front end has already rejected a unit whose declarations of one
// name disagree, so the repeat is nothing to report.
auto AlreadyStated(const ForeignSurface& surface, std::string_view name)
    -> bool {
  const auto named = [&](const ForeignEntry& entry) {
    return entry.name == name;
  };
  return std::ranges::any_of(surface.imports, named) ||
         std::ranges::any_of(surface.exports, named);
}

auto RenderSection(
    CDeclarations& declarations, std::string_view heading,
    std::span<const ForeignEntry> section) -> std::string {
  std::string out = std::format("/* {} */\n", heading);
  for (const ForeignEntry& entry : section) {
    const std::optional<std::string> prototype = declarations.Prototype(entry);
    out += prototype.has_value()
               ? std::format("{};\n", *prototype)
               : std::format(
                     "/* {}: passes a structure whose type has no name; "
                     "declare it with your own. */\n",
                     entry.name);
  }
  return out + "\n";
}

// Everything the unit states about the foreign name space. A name the unit
// supplies a body for is an entry point the C side calls; one the foreign
// program defines is what the C side must define. An entry that sits on a
// scope is compiled once per body of the scope's unit, so it is not among the
// unit's callables and is walked separately.
auto SurfaceOf(const mir::CompilationUnit& unit) -> ForeignSurface {
  ForeignSurface surface;
  for (const mir::CallableId id : unit.NamespaceCallables()) {
    const mir::CallableDecl& callable = unit.callables.Get(id);
    const auto& owner = std::get<mir::DeclaredByNamespace>(callable.owner);
    if (!owner.foreign.has_value() ||
        AlreadyStated(surface, owner.foreign->foreign_name)) {
      continue;
    }
    ForeignEntry entry =
        EntryOfCallable(callable.code, owner.foreign->foreign_name);
    std::vector<ForeignEntry>& side = std::visit(
        Overloaded{
            [&](mir::DefinedHere) -> std::vector<ForeignEntry>& {
              return surface.exports;
            },
            [&](mir::DefinedByForeignCode) -> std::vector<ForeignEntry>& {
              return surface.imports;
            },
            [](mir::LeftAbstract) -> std::vector<ForeignEntry>& {
              throw InternalError(
                  "dpi: a callable of a unit's namespace is left abstract, "
                  "which only a class's can be -- please report this as a bug");
            },
            [](mir::DefinedByAnotherUnit) -> std::vector<ForeignEntry>& {
              throw InternalError(
                  "dpi: a foreign function is declared as another unit's, "
                  "while "
                  "only a unit's own callables are foreign -- please report "
                  "this as a bug");
            }},
        mir::FormOf(callable));
    side.push_back(std::move(entry));
  }
  for (const mir::ForeignScopeEntry& entry : unit.foreign_scope_entries) {
    if (AlreadyStated(surface, entry.linkage.foreign_name)) {
      continue;
    }
    surface.exports.push_back(
        EntryOfType(unit, entry.signature, entry.linkage.foreign_name));
  }
  return surface;
}

}  // namespace

auto AbiFragmentOf(const mir::CompilationUnit& unit)
    -> std::optional<std::string> {
  const ForeignSurface surface = SurfaceOf(unit);
  if (surface.imports.empty() && surface.exports.empty()) {
    return std::nullopt;
  }
  CDeclarations declarations(unit);
  const std::string imports = RenderSection(
      declarations, "Imported by the design; define these in your C sources.",
      surface.imports);
  const std::string exports = RenderSection(
      declarations, "Exported by the design; call these from your C sources.",
      surface.exports);
  return std::format(
      "/* What '{}' states of this design's DPI-C boundary (LRM 35),\n"
      "   generated by Lyra. Reached through the design's own DPI header. */\n"
      "{}{}",
      unit.name, imports, exports);
}

void AddAbiFragment(std::vector<AbiFragment>& fragments, std::string text) {
  fragments.push_back(
      AbiFragment{
          .relpath = std::format("dpi_{}.h", fragments.size()),
          .text = std::move(text)});
}

auto RenderAbiHeader(std::span<const AbiFragment> fragments) -> std::string {
  std::string out;
  out +=
      "/* The DPI-C application binary interface of this design (LRM 35),\n"
      "   generated by Lyra. Include it from the C sources you link with the\n"
      "   design, after the C type of every structure it names (LRM Annex\n"
      "   H.7.2); it is rewritten every time the design is emitted. */\n";
  out += "#ifndef LYRA_DPI_ABI_H\n";
  out += "#define LYRA_DPI_ABI_H\n\n";
  out += "#include \"svdpi.h\"\n\n";
  out += "#ifdef __cplusplus\n";
  out += "extern \"C\" {\n";
  out += "#endif\n\n";
  for (const AbiFragment& fragment : fragments) {
    out += std::format("#include \"{}\"\n", fragment.relpath);
  }
  out += "\n#ifdef __cplusplus\n";
  out += "}\n";
  out += "#endif\n\n";
  out += "#endif\n";
  return out;
}

}  // namespace lyra::dpi
