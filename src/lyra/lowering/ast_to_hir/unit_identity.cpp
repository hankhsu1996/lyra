#include "lyra/lowering/ast_to_hir/unit_identity.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <format>
#include <iterator>
#include <limits>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Scope.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/ast/symbols/CoverSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/DeclaredType.h>
#include <slang/ast/types/Type.h>
#include <slang/numeric/ConstantValue.h>
#include <slang/numeric/SVInt.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/frontend/library_texts.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/generate_construct.hpp"
#include "lyra/lowering/ast_to_hir/library_cell.hpp"
#include "lyra/lowering/ast_to_hir/outside_reach.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::lowering::ast_to_hir {

auto NameDigest(std::string_view bytes) -> std::uint64_t {
  const stable_hash::Fingerprint fingerprint =
      stable_hash::FingerprintOfText(bytes);
  std::uint64_t digest = 0;
  for (std::size_t i = 0; i < sizeof(digest); ++i) {
    digest = (digest << 8U) | fingerprint.bytes.at(i);
  }
  return digest;
}

namespace {

// A name and the digest of what was fixed under it, as one bounded identifier:
// the name alone where nothing was fixed.
auto WithDigest(std::string name, const std::optional<std::uint64_t>& digest)
    -> std::string {
  if (digest.has_value()) name += std::format("__{:016x}", *digest);
  return name;
}

}  // namespace

namespace {

// Whether `type` is one the source declares -- a class, a covergroup, an
// enumeration, a structure or a union, packed or not, named or written in
// place -- which is one type per declaration however alike two are written
// (LRM 6.22.1 c, d, h; 8.3).
auto IsIdentifiedByDeclaration(const slang::ast::Type& type) -> bool {
  using slang::ast::SymbolKind;
  switch (type.kind) {
    case SymbolKind::ClassType:
    case SymbolKind::CovergroupType:
    case SymbolKind::EnumType:
    case SymbolKind::PackedStructType:
    case SymbolKind::UnpackedStructType:
    case SymbolKind::PackedUnionType:
    case SymbolKind::UnpackedUnionType:
      return true;
    default:
      return false;
  }
}

// One type's identity. A declared type answers with the unit declaring it and
// which declaration of that unit it is. A type built out of others answers with
// its own form over the identities of what it holds (LRM 6.22.1 f), and a
// built-in type with its keyword (LRM 6.22.1 a).
//
// Every arm answers with an identity rather than adding to one under
// construction, so a form this does not spell cannot contribute nothing and
// leave two types looking alike.
auto TypeIdentity(const slang::ast::Type& type, const InstanceNames& names)
    -> std::string {
  using slang::ast::SymbolKind;
  const slang::ast::Type& canonical = type.getCanonicalType();
  if (IsIdentifiedByDeclaration(canonical)) {
    const std::string unit = CompilationUnitName(UnitHomeOf(canonical), names);
    return std::format(
        "declared {}:{} {}", unit.size(), unit,
        support::DefPathIdentity(DefPathOf(canonical, names)));
  }

  switch (canonical.kind) {
    case SymbolKind::ScalarType:
    case SymbolKind::PredefinedIntegerType:
    case SymbolKind::FloatingType:
    case SymbolKind::StringType:
    case SymbolKind::CHandleType:
    case SymbolKind::EventType:
    case SymbolKind::VoidType:
    // What the front end gives a mailbox's message type where none was stated
    // (LRM 15.4.9 `dynamic_type`).
    case SymbolKind::UntypedType:
      return canonical.toString();
    case SymbolKind::PackedArrayType: {
      const auto& array = canonical.as<slang::ast::PackedArrayType>();
      return std::format(
          "packed[{}:{}]{}", array.range.left, array.range.right,
          TypeIdentity(array.elementType, names));
    }
    case SymbolKind::FixedSizeUnpackedArrayType: {
      const auto& array =
          canonical.as<slang::ast::FixedSizeUnpackedArrayType>();
      return std::format(
          "[{}:{}]{}", array.range.left, array.range.right,
          TypeIdentity(array.elementType, names));
    }
    case SymbolKind::DynamicArrayType:
      return "[]" +
             TypeIdentity(
                 canonical.as<slang::ast::DynamicArrayType>().elementType,
                 names);
    case SymbolKind::QueueType: {
      const auto& queue = canonical.as<slang::ast::QueueType>();
      return std::format(
          "[${}]{}", queue.maxBound, TypeIdentity(queue.elementType, names));
    }
    case SymbolKind::AssociativeArrayType: {
      const auto& assoc = canonical.as<slang::ast::AssociativeArrayType>();
      const std::string index = assoc.indexType == nullptr
                                    ? std::string{"*"}
                                    : TypeIdentity(*assoc.indexType, names);
      return std::format(
          "[{}]{}", index, TypeIdentity(assoc.elementType, names));
    }
    // LRM 25.9: the type names the interface together with the parameters it
    // was given, and the view it is taken through.
    case SymbolKind::VirtualInterfaceType: {
      const auto& handle = canonical.as<slang::ast::VirtualInterfaceType>();
      const std::string unit = names.InterfaceNameOf(handle.iface);
      return std::format(
          "virtual {}:{} {}", unit.size(), unit,
          handle.modport == nullptr ? std::string_view{}
                                    : handle.modport->name);
    }
    default:
      throw InternalError(
          std::format(
              "TypeIdentity: a {} is no type a parameter is fixed to",
              slang::ast::toString(canonical.kind)));
  }
}

}  // namespace

// Every spelling ends where it can be seen to end, so one joined into an
// aggregate cannot run into its neighbour. A real is spelled by its bits,
// because a decimal rendering spells every NaN alike; a string by its length
// and its text, because a quote and a comma are ordinary characters in one; an
// aggregate through its elements, so each of those holds inside it too.
auto ValueIdentity(const slang::ConstantValue& value) -> std::string {
  if (value.isString()) {
    return std::format("t{}:{}", value.str().size(), value.str());
  }
  if (value.isReal()) {
    return std::format(
        "r{:016x}", std::bit_cast<std::uint64_t>(double{value.real()}));
  }
  if (value.isShortReal()) {
    return std::format(
        "s{:08x}", std::bit_cast<std::uint32_t>(float{value.shortReal()}));
  }
  const auto elements = [](const auto& values) {
    std::string out{'['};
    for (const slang::ConstantValue& element : values) {
      out += ValueIdentity(element);
      out += ',';
    }
    return out + ']';
  };
  if (value.isUnpacked()) {
    return elements(value.elements());
  }
  if (value.isQueue()) {
    return "q" + elements(*value.queue());
  }
  if (value.isMap()) {
    std::string out{"m["};
    for (const auto& [key, element] : *value.map()) {
      out += std::format("{}:{},", ValueIdentity(key), ValueIdentity(element));
    }
    if (value.map()->defaultValue) {
      out += "default:" + ValueIdentity(value.map()->defaultValue);
    }
    return out + ']';
  }
  if (value.isUnion()) {
    const auto& u = *value.unionVal();
    return u.activeMember.has_value()
               ? std::format("u{}:{}", *u.activeMember, ValueIdentity(u.value))
               : std::string{"u-"};
  }
  // An integer by its width, how it is read, and its words. Written as digits
  // it would cost the square of its width, which a parameter of a wide type
  // then makes the cost of naming every unit it reaches.
  if (value.isInteger()) {
    const slang::SVInt& integer = value.integer();
    std::string out = std::format(
        "i{}{}{}:", integer.getBitWidth(), integer.isSigned() ? 's' : 'u',
        integer.hasUnknown() ? 'x' : 'b');
    const std::span<const std::uint64_t> words(
        integer.getRawPtr(), integer.getNumWords());
    for (const std::uint64_t word : words) {
      out += std::format("{:016x}", word);
    }
    return out;
  }
  constexpr slang::bitwidth_t kNeverShortened =
      std::numeric_limits<slang::bitwidth_t>::max();
  constexpr bool kExactUnknowns = true;
  return value.toString(kNeverShortened, kExactUnknowns);
}

namespace {

// What one parameter was fixed to. A parameter is fixed to a value or to a type
// (LRM 6.20.2, 6.20.3), and that is the whole of the split. The parameter
// arrives as its concrete Symbol so this serves both spaces the frontend
// exposes bindings through -- a module body's parameter list and a class
// specialization's generic parameters.
auto ParameterInput(
    const slang::ast::Symbol& symbol, const InstanceNames& names)
    -> ClassKeyInput {
  if (symbol.kind == slang::ast::SymbolKind::Parameter) {
    return ClassKeyInput{
        .name = std::string{symbol.name},
        .kind = BoundValue{
            .value = ValueIdentity(
                symbol.as<slang::ast::ParameterSymbol>().getValue())}};
  }
  return ClassKeyInput{
      .name = std::string{symbol.name},
      .kind = BoundType{
          .type = TypeIdentity(
              symbol.as<slang::ast::TypeParameterSymbol>().targetType.getType(),
              names)}};
}

// Whether `symbol` is the scope a compilation unit is: a package (LRM 26), a
// design element's body (LRM 23.2, 25), or the `$unit` file-set scope (LRM
// 3.12.1).
auto IsCompilationUnit(const slang::ast::Symbol& symbol) -> bool {
  return symbol.kind == slang::ast::SymbolKind::Package ||
         symbol.kind == slang::ast::SymbolKind::InstanceBody ||
         symbol.kind == slang::ast::SymbolKind::CompilationUnit;
}

// The bytes what parameters were bound to folds to. Every part is written with
// its own delimiter, so two lists that differ anywhere differ here; nothing
// rests on this being read back, and nothing compares keys through it -- a key
// answers that itself.
auto InputBytes(std::span<const ClassKeyInput> inputs) -> std::string {
  std::string bytes;
  for (const ClassKeyInput& input : inputs) {
    bytes += input.name;
    bytes += '=';
    bytes += std::visit(
        Overloaded{
            [](const BoundValue& v) { return v.value; },
            [](const BoundType& v) { return v.type; }},
        input.kind);
    bytes += ';';
  }
  return bytes;
}

}  // namespace

auto IsInstanceScope(const slang::ast::Scope& scope) -> bool {
  const slang::ast::SymbolKind kind = scope.asSymbol().kind;
  return kind == slang::ast::SymbolKind::InstanceBody ||
         kind == slang::ast::SymbolKind::GenerateBlock;
}

auto InstantiationOf(const slang::ast::InstanceBodySymbol& body)
    -> const slang::ast::InstanceSymbol& {
  if (body.parentInstance == nullptr) {
    throw InternalError(
        "InstantiationOf: a body is elaborated for an application of a "
        "definition, so one that belongs to none was never built");
  }
  return *body.parentInstance;
}

auto InstantiationArguments(const slang::ast::InstanceBodySymbol& body)
    -> std::vector<const slang::ast::ParameterSymbolBase*> {
  std::vector<const slang::ast::ParameterSymbolBase*> arguments;
  for (const auto* parameter : body.getParameters()) {
    if (!parameter->isLocalParam()) arguments.push_back(parameter);
  }
  return arguments;
}

namespace {

// The body `scope` is or stands in.
auto InstanceBodyHolding(const slang::ast::Scope& scope)
    -> const slang::ast::InstanceBodySymbol& {
  for (const slang::ast::Scope* level = &scope; level != nullptr;
       level = level->asSymbol().getParentScope()) {
    if (const auto* body =
            level->asSymbol().as_if<slang::ast::InstanceBodySymbol>()) {
      return *body;
    }
  }
  throw InternalError(
      "InstanceBodyHolding: the scope stands in the body of no instance");
}

}  // namespace

auto InstanceHolding(const slang::ast::Scope& scope)
    -> const slang::ast::InstanceSymbol& {
  return InstantiationOf(InstanceBodyHolding(scope));
}

auto DefinitionNameOf(const slang::ast::InstanceSymbol& inst) -> std::string {
  const slang::ast::DefinitionSymbol& definition = inst.getDefinition();
  if (!IsNested(definition)) return CellName(definition);

  // A nested declaration is one of the body declaring it, and that body is one
  // the instance stands in, since the name is visible nowhere else.
  return std::format(
      "{}::{}", DefinitionNameOf(InstantiationOf(BodyDeclaring(definition))),
      definition.name);
}

auto PathStepOf(
    const slang::ast::GenerateBlockSymbol& block,
    const GenerateConstructs& generates) -> support::GenerateBlockStep {
  const std::optional<std::uint64_t> index =
      block.getArrayIndex() == nullptr
          ? std::nullopt
          : std::optional{static_cast<std::uint64_t>(LoopIndexOf(block))};
  return support::GenerateBlockStep{
      .label = GenerateBlockLabel(block),
      .disambiguator = generates.LabelDisambiguatorOf(block),
      .distinguisher = index};
}

auto PathNames::NameOf(const slang::ast::InstanceSymbol& inst) const
    -> std::string {
  return inst.getHierarchicalPath();
}

auto PathNames::InterfaceNameOf(const slang::ast::InstanceSymbol& iface) const
    -> std::string {
  return NameOf(iface);
}

auto PathNames::BlockStepOf(const slang::ast::GenerateBlockSymbol& block) const
    -> support::GenerateBlockStep {
  return PathStepOf(block, *generates_);
}

auto ArgumentsDigest(const ClassKey& key) -> std::optional<std::uint64_t> {
  if (key.inputs.empty()) return std::nullopt;
  std::string bytes = InputBytes(key.inputs);
  for (const std::string& instance : key.instance_pattern) {
    bytes += std::format("@{}", instance);
  }
  return NameDigest(bytes);
}

auto UnitName(const ClassKey& key) -> std::string {
  return WithDigest(key.definition, ArgumentsDigest(key));
}

namespace {

// The path of `declaration` from its compilation unit down, every class on the
// way with what its parameters were bound to.
auto WholePathOf(
    const slang::ast::Symbol& declaration, const InstanceNames& names)
    -> support::DefPath;

// The key of the class `cls` under `definition`, the name its declaration is
// told from others by wherever the key is used.
auto ClassKeyUnder(
    std::string definition, const slang::ast::ClassType& cls,
    const InstanceNames& names) -> ClassKey {
  ClassKey key{
      .definition = std::move(definition),
      .inputs = {},
      .instance_pattern = {}};
  if (cls.genericClass == nullptr) {
    return key;
  }
  for (const auto* sym : cls.genericParameters) {
    key.inputs.push_back(ParameterInput(*sym, names));
  }
  key.instance_pattern = InstancePatternOf(cls);
  return key;
}

// A class is declared in a design element, a package, a generate block or
// another class (LRM 8.3, A.1.4, A.1.9), so no other scope stands above one.
[[noreturn]] void ThrowClassDeclaredIn(std::string_view what) {
  throw InternalError(
      std::format("ClassKeyOf: a class is declared inside {}", what));
}

}  // namespace

auto ClassKeyOf(const slang::ast::ClassType& cls, const InstanceNames& names)
    -> ClassKey {
  // The key names a class inside its compilation unit by one string, and the
  // source name alone does not: SystemVerilog scopes the declaration, so
  // sibling generate blocks may each declare the same one (LRM 27.3), and so
  // may two classes (LRM 8.23).
  const support::DefPath path = WholePathOf(cls, names);
  std::string definition;
  for (const support::DefPathData& enclosing :
       std::span{path.data}.first(path.data.size() - 1)) {
    definition += std::visit(
        Overloaded{
            [](const support::GenerateBlockStep& block) -> std::string {
              std::string text = block.label;
              if (block.disambiguator != 0) {
                text += std::format("#{}", block.disambiguator);
              }
              return WithDigest(std::move(text), block.distinguisher);
            },
            [](const support::ClassStep& outer) -> std::string {
              return WithDigest(outer.name, outer.arguments);
            },
            [](const support::SubroutineStep&) -> std::string {
              ThrowClassDeclaredIn("a subroutine");
            },
            [](const support::NamedBlockStep&) -> std::string {
              ThrowClassDeclaredIn("a procedural block");
            },
            [](const support::ClockingBlockStep&) -> std::string {
              ThrowClassDeclaredIn("a clocking block");
            },
            [](const support::UnnamedBlockStep&) -> std::string {
              ThrowClassDeclaredIn("a procedural block");
            },
            [](const support::TypeStep&) -> std::string {
              ThrowClassDeclaredIn("a structure or a union");
            },
            [](const support::UnnamedTypeStep&) -> std::string {
              ThrowClassDeclaredIn("a structure or a union");
            },
            [](const support::StaticsStep&) -> std::string {
              ThrowClassDeclaredIn("what the compiler made");
            },
            [](const support::ForeignLayoutStep&) -> std::string {
              ThrowClassDeclaredIn("what the compiler made");
            },
            [](const support::CoverCrossStep&) -> std::string {
              ThrowClassDeclaredIn("a cross");
            }},
        enclosing);
    definition += '_';
  }
  definition += cls.name;
  return ClassKeyUnder(std::move(definition), cls, names);
}

auto UnitName(const slang::ast::ClassType& cls, const InstanceNames& names)
    -> std::string {
  return UnitName(ClassKeyOf(cls, names));
}

auto InterfaceIdentity(
    const slang::ast::InstanceSymbol& iface, const InstanceNames& names)
    -> std::string {
  std::string identity = DefinitionNameOf(iface);
  const slang::ast::DefinitionSymbol& definition = iface.getDefinition();
  // A definition declared inside another is one of the body declaring it (LRM
  // 23.4), and two such bodies each declare one.
  if (IsNested(definition)) {
    identity += std::format(
        " in {}", names.NameOf(InstantiationOf(BodyDeclaring(definition))));
  }
  std::vector<ClassKeyInput> inputs;
  for (const auto* argument : InstantiationArguments(iface.body)) {
    inputs.push_back(ParameterInput(argument->symbol, names));
  }
  return std::format("{}({})", identity, InputBytes(inputs));
}

auto DeclaringNamespaceUnit(const slang::ast::Symbol& decl)
    -> const slang::ast::Symbol* {
  const slang::ast::Scope* scope = decl.getParentScope();
  while (scope != nullptr &&
         scope->asSymbol().kind == slang::ast::SymbolKind::AnonymousProgram) {
    scope = scope->asSymbol().getParentScope();
  }
  if (scope == nullptr) return nullptr;
  const slang::ast::Symbol& owner = scope->asSymbol();
  if (owner.kind != slang::ast::SymbolKind::Package &&
      owner.kind != slang::ast::SymbolKind::CompilationUnit) {
    return nullptr;
  }
  return &owner;
}

auto DeclaredInLibraryText(const slang::ast::Symbol& decl) -> bool {
  const slang::ast::Scope* scope = decl.getParentScope();
  const slang::ast::CompilationUnitSymbol* unit =
      scope == nullptr ? nullptr : scope->getCompilationUnit();
  return unit != nullptr && frontend::LibraryTextOf(*unit) != nullptr;
}

auto DeclaringCompilationUnit(const slang::ast::Symbol& decl)
    -> const slang::ast::Symbol& {
  for (const slang::ast::Scope* scope = decl.getParentScope(); scope != nullptr;
       scope = scope->asSymbol().getParentScope()) {
    const slang::ast::Symbol& owner = scope->asSymbol();
    if (IsCompilationUnit(owner)) {
      return owner;
    }
  }
  throw InternalError(
      "DeclaringCompilationUnit: every declaration lies in a package, a design "
      "element's body, or the file-set scope");
}

namespace {

auto InstanceOccurrencesOf(const slang::ast::Symbol& type)
    -> std::vector<HandedScope>;

// The instances each part of a type argument belongs to, in the order its
// parts are reached: a type its declaration identifies is of the instances
// that declaration is, a structure or union then of those its fields' types
// are, and a type built of others -- an array's elements, an associative
// array's elements and then its index (LRM 7.8) -- is of theirs.
auto InstanceOccurrencesOfType(const slang::ast::Type& type)
    -> std::vector<HandedScope> {
  using slang::ast::SymbolKind;
  const slang::ast::Type& canonical = type.getCanonicalType();
  if (IsIdentifiedByDeclaration(canonical)) {
    std::vector<HandedScope> reached = InstanceOccurrencesOf(canonical);
    if (canonical.isStruct() || canonical.isUnion()) {
      for (const auto& field : MembersOfType<slang::ast::FieldSymbol>(
               canonical.as<slang::ast::Scope>())) {
        std::ranges::move(
            InstanceOccurrencesOfType(field.getType()),
            std::back_inserter(reached));
      }
    }
    return reached;
  }
  if (canonical.kind == SymbolKind::AssociativeArrayType) {
    const auto& assoc = canonical.as<slang::ast::AssociativeArrayType>();
    std::vector<HandedScope> reached =
        InstanceOccurrencesOfType(assoc.elementType);
    if (assoc.indexType != nullptr) {
      std::ranges::move(
          InstanceOccurrencesOfType(*assoc.indexType),
          std::back_inserter(reached));
    }
    return reached;
  }
  if (const slang::ast::Type* element = canonical.getArrayElementType()) {
    return InstanceOccurrencesOfType(*element);
  }
  return {};
}

// Every instance `type` is a type of, as often as something reaches it: the
// one replicating its declaration, then each specialization's type arguments,
// the outermost specialization first. A class and a covergroup name types in
// their text, which other data types do not.
auto InstanceOccurrencesOf(const slang::ast::Symbol& type)
    -> std::vector<HandedScope> {
  std::vector<HandedScope> reached;
  const slang::ast::Scope& replicating = ReplicatingScope(type);
  if (IsInstanceScope(replicating)) {
    const auto& declared = type.as<slang::ast::Type>();
    reached.push_back(
        HandedScope{
            .scope = &replicating,
            .leads_on = declared.isClass() || declared.isCovergroup()});
  }
  std::vector<const slang::ast::ClassType*> specializations;
  for (const slang::ast::Symbol* level = &type;
       level != nullptr && level != &replicating.asSymbol();
       level = level->getParentScope() == nullptr
                   ? nullptr
                   : &level->getParentScope()->asSymbol()) {
    const auto* cls = level->as_if<slang::ast::ClassType>();
    if (cls != nullptr && cls->genericClass != nullptr) {
      specializations.push_back(cls);
    }
  }
  for (const slang::ast::ClassType* spec :
       std::ranges::reverse_view(specializations)) {
    for (const auto* param : spec->genericParameters) {
      if (const auto* type_param =
              param->as_if<slang::ast::TypeParameterSymbol>()) {
        std::ranges::move(
            InstanceOccurrencesOfType(type_param->targetType.getType()),
            std::back_inserter(reached));
      }
    }
  }
  return reached;
}

// The innermost specialization of a generic class `decl` is or lies in, short
// of its compilation unit.
auto InnermostSpecialization(const slang::ast::Symbol& decl)
    -> const slang::ast::ClassType* {
  for (const slang::ast::Symbol* level = &decl;
       level != nullptr && !IsCompilationUnit(*level);
       level = level->getParentScope() == nullptr
                   ? nullptr
                   : &level->getParentScope()->asSymbol()) {
    const auto* cls = level->as_if<slang::ast::ClassType>();
    if (cls != nullptr && cls->genericClass != nullptr) return cls;
  }
  return nullptr;
}

}  // namespace

auto ReplicatingScope(const slang::ast::Symbol& decl)
    -> const slang::ast::Scope& {
  for (const slang::ast::Symbol* level = &decl;;) {
    const slang::ast::Scope* parent = level->getParentScope();
    if (parent == nullptr) {
      throw InternalError(
          "ReplicatingScope: every declaration lies inside a structural "
          "scope");
    }
    const slang::ast::SymbolKind kind = parent->asSymbol().kind;
    if (kind == slang::ast::SymbolKind::InstanceBody ||
        kind == slang::ast::SymbolKind::GenerateBlock ||
        kind == slang::ast::SymbolKind::Package ||
        kind == slang::ast::SymbolKind::CompilationUnit) {
      return *parent;
    }
    level = &parent->asSymbol();
  }
}

auto DeclaredInAnInstance(const slang::ast::Symbol& decl) -> bool {
  return IsInstanceScope(ReplicatingScope(decl));
}

auto InstancesOf(const slang::ast::Symbol& type) -> TypeInstances {
  TypeInstances instances;
  for (const HandedScope& reached : InstanceOccurrencesOf(type)) {
    instances.Intern(reached.scope);
  }
  return instances;
}

auto ScopesHandedTo(const slang::ast::InstanceSymbol& inst)
    -> std::vector<HandedScope> {
  std::vector<HandedScope> handed;
  const slang::ast::DefinitionSymbol& definition = inst.getDefinition();
  if (IsNested(definition)) {
    handed.push_back(
        HandedScope{.scope = &BodyDeclaring(definition), .leads_on = true});
  }
  for (const auto* argument : InstantiationArguments(inst.body)) {
    if (const auto* type =
            argument->symbol.as_if<slang::ast::TypeParameterSymbol>()) {
      std::ranges::move(
          InstanceOccurrencesOfType(type->targetType.getType()),
          std::back_inserter(handed));
    }
  }
  const std::size_t types = handed.size();
  for (std::size_t i = 0; i < types; ++i) {
    const slang::ast::Scope& scope = *handed[i].scope;
    if (handed[i].leads_on &&
        scope.asSymbol().kind == slang::ast::SymbolKind::GenerateBlock) {
      handed.push_back(
          HandedScope{.scope = &InstanceHolding(scope).body, .leads_on = true});
    }
  }
  return handed;
}

namespace {

// The path of `scope`, a scope of the design hierarchy, as the source names it.
auto HierarchicalPathOf(const slang::ast::Scope& scope) -> std::string {
  return scope.asSymbol().kind == slang::ast::SymbolKind::InstanceBody
             ? InstanceHolding(scope).getHierarchicalPath()
             : scope.asSymbol().getHierarchicalPath();
}

// How code of the instance whose body is `body` reaches `scope`, a scope of
// the design hierarchy a type it names is of, as an identity: each interface
// port and handed scope it passes, and the path down from there.
auto ReachIdentity(
    const slang::ast::InstanceBodySymbol& body, const slang::ast::Scope& scope)
    -> std::string {
  const std::optional<ReachPath> path = ReaderPaths(body, {}).To(scope);
  const auto* through =
      path.has_value() ? std::get_if<ThroughMembers>(&*path) : nullptr;
  if (through == nullptr) {
    // A type of a virtual interface's own instance is no object's, so the
    // interface and its parameters are the whole of what tells it apart.
    return "nowhere " + HierarchicalPathOf(scope);
  }
  std::string identity;
  const slang::ast::Scope* standing = &body;
  for (const ReachStep& step : *through) {
    std::visit(
        Overloaded{
            [&](const PortPassed& passed) {
              std::format_to(
                  std::back_inserter(identity), " port {}[{}]",
                  passed.port->name, passed.position);
              standing = passed.onto;
            },
            [&](const HandedScopePassed& passed) {
              std::format_to(
                  std::back_inserter(identity), " handed {}", passed.position);
              standing = passed.onto;
            }},
        step);
  }
  return identity + " down" +
         HierarchicalPathOf(scope).substr(HierarchicalPathOf(*standing).size());
}

}  // namespace

auto InstancePatternOf(const slang::ast::Symbol& type)
    -> std::vector<std::string> {
  const TypeInstances instances = InstancesOf(type);
  const slang::ast::Scope& declaring = ReplicatingScope(type);
  std::vector<std::string> pattern;
  for (const HandedScope& reached : InstanceOccurrencesOf(type)) {
    pattern.push_back(
        IsInstanceScope(declaring)
            ? ReachIdentity(InstanceBodyHolding(declaring), *reached.scope)
            : std::format("at {}", instances.Find(reached.scope)->value));
  }
  return pattern;
}

auto UnitHomeOf(const slang::ast::Symbol& decl) -> const slang::ast::Symbol& {
  const slang::ast::Scope& replicating = ReplicatingScope(decl);
  if (IsInstanceScope(replicating)) return InstanceBodyHolding(replicating);
  if (const slang::ast::ClassType* spec = InnermostSpecialization(decl)) {
    return *spec;
  }
  return DeclaringCompilationUnit(decl);
}

auto IsDesignElement(const slang::ast::Symbol& unit) -> bool {
  return unit.kind == slang::ast::SymbolKind::InstanceBody;
}

auto RunTimeClassMakerOf(const slang::ast::ClassType& cls)
    -> hir::RunTimeClassMaker {
  const auto* unit =
      DeclaringCompilationUnit(cls).as_if<slang::ast::CompilationUnitSymbol>();
  if (unit != nullptr &&
      frontend::LibraryTextOf(*unit) == &frontend::kCoverageLibrary) {
    return hir::RunTimeClassMaker::kNone;
  }
  if (DeclaredInAnInstance(cls)) return hir::RunTimeClassMaker::kInstance;
  const auto in_specialization = [](const slang::ast::Type* type) {
    return InnermostSpecialization(type->getCanonicalType()) != nullptr;
  };
  for (const slang::ast::Type* at = &cls; at != nullptr;
       at = at->getCanonicalType().as<slang::ast::ClassType>().getBaseClass()) {
    if (in_specialization(at) || std::ranges::any_of(
                                     at->getCanonicalType()
                                         .as<slang::ast::ClassType>()
                                         .getImplementedInterfaces(),
                                     in_specialization)) {
      return hir::RunTimeClassMaker::kProgram;
    }
  }
  return hir::RunTimeClassMaker::kNone;
}

auto CompilationUnitName(
    const slang::ast::Symbol& unit, const InstanceNames& names) -> std::string {
  using slang::ast::SymbolKind;
  if (unit.kind == SymbolKind::Package) {
    return std::string(unit.name);
  }
  if (unit.kind == SymbolKind::InstanceBody) {
    return names.NameOf(
        InstantiationOf(unit.as<slang::ast::InstanceBodySymbol>()));
  }
  if (const auto* spec = unit.as_if<slang::ast::ClassType>()) {
    return std::format(
        "{}__{}", CompilationUnitName(DeclaringCompilationUnit(*spec), names),
        UnitName(*spec, names));
  }
  if (unit.kind == SymbolKind::CompilationUnit) {
    // The anonymous $unit scope has no source name; its distinguishing identity
    // is the compilation-unit input it belongs to, which is the source it was
    // read from and the library it was read into, since one file several
    // libraries list is read into each (LRM 33.5.3). What that source includes
    // is part of the same input (LRM 3.12.1). Folding the name `__FILE__` gives
    // at that source's start, before any line directive renames it, yields a
    // name stable across edits to the scope's body (the property a module's
    // specialization name has), distinct per input, and the same wherever the
    // build runs from, with no shared table; the library qualifies it as it
    // does a cell's name (LRM 33.2.1). A text of Lyra's own is an input that
    // names itself.
    const auto& cu = unit.as<slang::ast::CompilationUnitSymbol>();
    if (const frontend::LibraryText* text = frontend::LibraryTextOf(cu)) {
      return std::string(text->unit);
    }
    return NameInLibrary(
        cu.sourceLibrary,
        std::format(
            "$unit__{:016x}", NameDigest(frontend::SourceFileNameOf(cu))));
  }
  throw InternalError(
      "CompilationUnitName: symbol is not a package, module body, compilation "
      "unit, or specialization");
}

namespace {

// The step a type is in the scope that declares it: under the name of the
// first thing its declaration declares, and where it declares nothing, by
// where it sits. A type written in place of a name is one type for every
// object its declaration declares (LRM 6.22.1 c), while the front end
// elaborates it once per object, and every one of those answers the same
// declared symbol. A type written as what a subroutine returns, or as a
// parameter's value, is declared by nothing.
auto TypeStepOf(const slang::ast::Type& type) -> support::DefPathData {
  if (const slang::ast::Symbol* declaring = type.getDeclaringSymbol()) {
    return support::TypeStep{.name = std::string{declaring->name}};
  }
  return support::UnnamedTypeStep{
      .position = static_cast<std::uint32_t>(type.getIndex())};
}

// The step `scope` is on the path to whatever it holds, or nothing for a scope
// no declaration stands in: a loop generate, whose blocks each already answer
// to the loop's label (LRM 27.4), an anonymous program, whose items share the
// name space of the scope around it (LRM 24.6), and the body of a covergroup or
// a cross, which the front end makes a scope inside the one it is the body of.
auto StepOf(const slang::ast::Symbol& scope, const InstanceNames& names)
    -> std::optional<support::DefPathData> {
  using slang::ast::SymbolKind;
  if (scope.kind == SymbolKind::GenerateBlockArray ||
      scope.kind == SymbolKind::AnonymousProgram ||
      scope.kind == SymbolKind::CovergroupBody ||
      scope.kind == SymbolKind::CoverCrossBody) {
    return std::nullopt;
  }
  if (scope.kind == SymbolKind::CoverCross) {
    return support::CoverCrossStep{
        .position = static_cast<std::uint32_t>(scope.getIndex())};
  }
  if (const auto* block = scope.as_if<slang::ast::GenerateBlockSymbol>()) {
    return names.BlockStepOf(*block);
  }
  // A class is told from the others of its scope by its name and, for a
  // specialization of a generic class, what its parameters were bound to
  // (LRM 8.25).
  if (const auto* cls = scope.as_if<slang::ast::ClassType>()) {
    return support::ClassStep{
        .name = std::string{cls->name},
        .arguments = ArgumentsDigest(
            ClassKeyUnder(std::string{cls->name}, *cls, names))};
  }
  // A covergroup is a type of its scope as a class is (LRM 19.3), in the same
  // name space, so it is told from the others by its name the same way.
  if (const auto* covergroup = scope.as_if<slang::ast::CovergroupType>()) {
    return support::ClassStep{
        .name = std::string{CovergroupNameOf(*covergroup)},
        .arguments = std::nullopt};
  }
  if (scope.kind == SymbolKind::Subroutine ||
      scope.kind == SymbolKind::StatementBlock) {
    return ProceduralStepOf(scope);
  }
  if (scope.kind == SymbolKind::EnumType ||
      scope.kind == SymbolKind::PackedStructType ||
      scope.kind == SymbolKind::PackedUnionType ||
      scope.kind == SymbolKind::UnpackedStructType ||
      scope.kind == SymbolKind::UnpackedUnionType) {
    return TypeStepOf(scope.as<slang::ast::Type>());
  }
  // A typedef is the name it declares in its scope (LRM 6.18).
  if (scope.kind == SymbolKind::TypeAlias) {
    return support::TypeStep{.name = std::string{scope.name}};
  }
  throw InternalError(
      std::format(
          "DefPathOf: a {} is no scope a declaration of a unit is identified "
          "through",
          slang::ast::toString(scope.kind)));
}

}  // namespace

auto SubroutineNameOf(const slang::ast::SubroutineSymbol& subroutine)
    -> std::string {
  const slang::ast::Symbol* qualifier = subroutine.getInterfaceQualifier();
  return qualifier != nullptr
             ? std::format("{} {}", qualifier->name, subroutine.name)
             : std::string{subroutine.name};
}

auto ProceduralStepOf(const slang::ast::Symbol& scope) -> support::DefPathData {
  if (scope.kind == slang::ast::SymbolKind::Subroutine) {
    return support::SubroutineStep{
        .name = SubroutineNameOf(scope.as<slang::ast::SubroutineSymbol>())};
  }
  if (scope.kind != slang::ast::SymbolKind::StatementBlock) {
    throw InternalError(
        std::format(
            "ProceduralStepOf: a {} is neither a subroutine nor a block of "
            "statements",
            slang::ast::toString(scope.kind)));
  }
  if (scope.name.empty()) {
    return support::UnnamedBlockStep{
        .position = static_cast<std::uint32_t>(scope.getIndex())};
  }
  return support::NamedBlockStep{.name = std::string{scope.name}};
}

auto HasStaticStorage(const slang::ast::VariableSymbol& var) -> bool {
  const auto* formal = var.as_if<slang::ast::FormalArgumentSymbol>();
  return var.lifetime == slang::ast::VariableLifetime::Static &&
         (formal == nullptr ||
          formal->direction != slang::ast::ArgumentDirection::Ref);
}

namespace {

// The class or namespace whose statics `subroutine`'s are, and nothing for a
// design element's subroutine, whose statics are the scope's variables.
auto ContextOf(const slang::ast::SubroutineSymbol& subroutine)
    -> std::optional<StaticContext> {
  const slang::ast::Symbol& around = subroutine.getParentScope()->asSymbol();
  if (const auto* cls = around.as_if<slang::ast::ClassType>()) {
    return DeclaredInClass{.cls = cls};
  }
  if (const slang::ast::Symbol* unit = DeclaringNamespaceUnit(subroutine)) {
    return DeclaredInNamespace{.unit = unit};
  }
  return std::nullopt;
}

}  // namespace

auto QualifiedStaticOf(const slang::ast::ValueSymbol& value)
    -> std::optional<QualifiedStatic> {
  if (value.kind != slang::ast::SymbolKind::Variable &&
      value.kind != slang::ast::SymbolKind::FormalArgument) {
    return std::nullopt;
  }
  const auto& var = value.as<slang::ast::VariableSymbol>();
  if (!HasStaticStorage(var)) return std::nullopt;
  std::vector<support::DefPathData> steps;
  for (const slang::ast::Scope* scope = var.getParentScope(); scope != nullptr;
       scope = scope->asSymbol().getParentScope()) {
    const slang::ast::Symbol& holder = scope->asSymbol();
    if (holder.kind == slang::ast::SymbolKind::StatementBlock) {
      steps.push_back(ProceduralStepOf(holder));
      continue;
    }
    if (holder.kind != slang::ast::SymbolKind::Subroutine) return std::nullopt;
    std::optional<StaticContext> context =
        ContextOf(holder.as<slang::ast::SubroutineSymbol>());
    if (!context.has_value()) return std::nullopt;
    steps.push_back(ProceduralStepOf(holder));
    std::ranges::reverse(steps);
    return QualifiedStatic{
        .var = &var,
        .context = *context,
        .name = support::QualifiedName{
            .within = support::DefPath{.data = std::move(steps)},
            .name = std::string{var.name}}};
  }
  return std::nullopt;
}

auto QualifiedStaticsOf(const slang::ast::SubroutineSymbol& subroutine)
    -> std::vector<QualifiedStatic> {
  std::vector<QualifiedStatic> statics;
  const auto collect = [&](const auto& self,
                           const slang::ast::Scope& scope) -> void {
    for (const slang::ast::Symbol& member : MembersOf(scope)) {
      if (const auto* block =
              member.as_if<slang::ast::StatementBlockSymbol>()) {
        self(self, *block);
        continue;
      }
      const auto* value = member.as_if<slang::ast::ValueSymbol>();
      if (value == nullptr) continue;
      if (std::optional<QualifiedStatic> qualified =
              QualifiedStaticOf(*value)) {
        statics.push_back(*std::move(qualified));
      }
    }
  };
  collect(collect, subroutine);
  return statics;
}

auto CovergroupNameOf(const slang::ast::CovergroupType& covergroup)
    -> std::string_view {
  if (!covergroup.name.empty()) return covergroup.name;
  // A covergroup a class embeds is anonymous, and the name its declaration
  // writes declares the class's property of its type (LRM 19.4).
  if (covergroup.classProperty != nullptr) {
    return covergroup.classProperty->name;
  }
  throw InternalError(
      "CovergroupNameOf: a covergroup a class embeds declares the class's "
      "property of its type");
}

namespace {

// The path of `declaration` from its compilation unit down, each scope on the
// way being the step `step_of` answers, or none.
template <typename Step>
auto PathOf(const slang::ast::Symbol& declaration, const Step& step_of)
    -> support::DefPath {
  support::DefPath path;
  for (const slang::ast::Symbol* at = &declaration; !IsCompilationUnit(*at);) {
    if (std::optional<support::DefPathData> step = step_of(*at)) {
      path.data.push_back(*std::move(step));
    }
    const slang::ast::Scope* holder = at->getParentScope();
    if (holder == nullptr) {
      throw InternalError(
          "DefPathOf: every declaration lies in a package, a design element's "
          "body, or the file-set scope");
    }
    at = &holder->asSymbol();
  }
  std::ranges::reverse(path.data);
  return path;
}

auto WholePathOf(
    const slang::ast::Symbol& declaration, const InstanceNames& names)
    -> support::DefPath {
  return PathOf(declaration, [&](const slang::ast::Symbol& at) {
    return StepOf(at, names);
  });
}

}  // namespace

auto DefPathOf(
    const slang::ast::Symbol& declaration, const InstanceNames& names)
    -> support::DefPath {
  bool unit_says_the_rest = false;
  return PathOf(
      declaration,
      [&](const slang::ast::Symbol& at) -> std::optional<support::DefPathData> {
        const auto* cls = at.as_if<slang::ast::ClassType>();
        if (cls == nullptr) return StepOf(at, names);
        unit_says_the_rest = unit_says_the_rest || &UnitHomeOf(*cls) == cls;
        if (!unit_says_the_rest) return StepOf(at, names);
        return support::ClassStep{
            .name = std::string{cls->name}, .arguments = std::nullopt};
      });
}

auto DeclarationNameOf(
    const slang::ast::Symbol& declaration, const InstanceNames& names)
    -> DeclarationName {
  const slang::ast::Symbol& home = UnitHomeOf(declaration);
  std::string publisher = CompilationUnitName(home, names);
  DeclarationName name{
      .unit_name = publisher,
      .path = DefPathOf(declaration, names),
      .specialization = {}};
  if (home.kind == slang::ast::SymbolKind::ClassType) {
    name.unit_name = names.UnitOfSpecialization(publisher);
    if (name.unit_name != publisher) {
      name.specialization = std::move(publisher);
    }
  }
  return name;
}

}  // namespace lyra::lowering::ast_to_hir
