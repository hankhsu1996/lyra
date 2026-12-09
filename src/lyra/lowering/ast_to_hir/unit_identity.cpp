#include "lyra/lowering/ast_to_hir/unit_identity.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <format>
#include <limits>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Compilation.h>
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
#include <slang/parsing/TokenKind.h>
#include <slang/syntax/AllSyntax.h>
#include <slang/text/SourceLocation.h>
#include <slang/text/SourceManager.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/frontend/library_texts.hpp"
#include "lyra/lowering/ast_to_hir/connected_interface.hpp"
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
  if (IsLibraryCell(definition)) return CellName(definition);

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
  const support::DefPath path = DefPathOf(cls, names);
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
  if (!IsLibraryCell(definition)) {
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
    -> std::vector<const slang::ast::Scope*>;

// The instances each part of a type argument belongs to, in the order its
// parts are reached: a type its declaration identifies is of the instances
// that declaration is, and a type built of others -- an array's elements, an
// associative array's elements and then its index (LRM 7.8) -- is of theirs.
auto InstanceOccurrencesOfType(const slang::ast::Type& type)
    -> std::vector<const slang::ast::Scope*> {
  using slang::ast::SymbolKind;
  const slang::ast::Type& canonical = type.getCanonicalType();
  if (IsIdentifiedByDeclaration(canonical)) {
    return InstanceOccurrencesOf(canonical);
  }
  if (canonical.kind == SymbolKind::AssociativeArrayType) {
    const auto& assoc = canonical.as<slang::ast::AssociativeArrayType>();
    std::vector<const slang::ast::Scope*> reached =
        InstanceOccurrencesOfType(assoc.elementType);
    if (assoc.indexType != nullptr) {
      const std::vector<const slang::ast::Scope*> by_index =
          InstanceOccurrencesOfType(*assoc.indexType);
      reached.insert(reached.end(), by_index.begin(), by_index.end());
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
// the outermost specialization first.
auto InstanceOccurrencesOf(const slang::ast::Symbol& type)
    -> std::vector<const slang::ast::Scope*> {
  std::vector<const slang::ast::Scope*> reached;
  const slang::ast::Scope& replicating = ReplicatingScope(type);
  if (IsInstanceScope(replicating)) reached.push_back(&replicating);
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
        const std::vector<const slang::ast::Scope*> by_argument =
            InstanceOccurrencesOfType(type_param->targetType.getType());
        reached.insert(reached.end(), by_argument.begin(), by_argument.end());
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
  for (const slang::ast::Scope* reached : InstanceOccurrencesOf(type)) {
    instances.Intern(reached);
  }
  return instances;
}

namespace {

// Where `scope` stands within the instance holding it: the generate blocks
// from that instance's body down to it, none where it is the body.
auto PathWithinInstance(const slang::ast::Scope& scope) -> std::string {
  if (scope.asSymbol().kind == slang::ast::SymbolKind::InstanceBody) return {};
  const std::string holder = InstanceHolding(scope).getHierarchicalPath();
  return scope.asSymbol().getHierarchicalPath().substr(holder.size());
}

// How code of the instance whose body is `body` reaches `scope`, a scope of
// the design hierarchy, as an identity, where it reaches it lexically: a scope
// of that instance by its path within it; one standing in an instance an
// interface port of it is bound to by the first such port in the order the
// ports are declared, since two ports bound to one instance name one type of
// it (LRM 6.22), and where among the instances bound there that one stands;
// and one of an instance enclosing it by how many instances out. None where
// it reaches `scope` in no such way.
auto LexicalReach(
    const slang::ast::InstanceBodySymbol& body, const slang::ast::Scope& scope)
    -> std::optional<std::string> {
  const slang::ast::InstanceBodySymbol& holder = InstanceBodyHolding(scope);
  const std::string path = PathWithinInstance(scope);
  if (&holder == &body) return std::format("here{}", path);
  for (const slang::ast::Symbol* member : body.getPortList()) {
    const auto* port = member->as_if<slang::ast::InterfacePortSymbol>();
    if (port == nullptr) continue;
    const ConnectedInterface connected =
        ConnectedInterfaceOf(port->getConnection());
    const auto found = std::ranges::find_if(
        connected.instances, [&](const slang::ast::InstanceSymbol* instance) {
          return &instance->body == &holder;
        });
    if (found != connected.instances.end()) {
      return std::format(
          "port {}[{}]{}", port->name,
          std::distance(connected.instances.begin(), found), path);
    }
  }
  std::uint32_t levels = 0;
  for (const slang::ast::Scope* enclosing =
           InstantiationOf(body).getParentScope();
       enclosing != nullptr;
       enclosing =
           InstantiationOf(InstanceBodyHolding(*enclosing)).getParentScope()) {
    if (!IsInstanceScope(*enclosing)) break;
    ++levels;
    if (&InstanceBodyHolding(*enclosing) == &holder) {
      return std::format("up {}{}", levels, path);
    }
  }
  return std::nullopt;
}

}  // namespace

auto InstancePatternOf(const slang::ast::Symbol& type)
    -> std::vector<std::string> {
  const TypeInstances instances = InstancesOf(type);
  const slang::ast::Scope& declaring = ReplicatingScope(type);
  std::vector<std::string> pattern;
  for (const slang::ast::Scope* reached : InstanceOccurrencesOf(type)) {
    if (IsInstanceScope(declaring)) {
      if (std::optional<std::string> reach =
              LexicalReach(InstanceBodyHolding(declaring), *reached)) {
        pattern.push_back(*std::move(reach));
        continue;
      }
    }
    pattern.push_back(std::format("at {}", instances.Find(reached)->value));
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

auto OfInstances(const slang::ast::Symbol& type) -> bool {
  const auto* unit =
      DeclaringCompilationUnit(type).as_if<slang::ast::CompilationUnitSymbol>();
  if (unit != nullptr &&
      frontend::LibraryTextOf(*unit) == &frontend::kCoverageLibrary) {
    return false;
  }
  return !InstanceOccurrencesOf(type).empty();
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
    // is the compilation-unit input it belongs to, named by the source buffer
    // its declarations live in. Folding the name `__FILE__` gives at that
    // buffer's start, before any line directive renames it, yields a name
    // stable across edits to the scope's body (the property a module's
    // specialization name has), distinct per input, and the same wherever the
    // build runs from, with no shared table. A text of Lyra's own is an input
    // that names itself.
    const auto& cu = unit.as<slang::ast::CompilationUnitSymbol>();
    if (const frontend::LibraryText* text = frontend::LibraryTextOf(cu)) {
      return std::string(text->unit);
    }
    const slang::SourceManager* sources =
        cu.getCompilation().getSourceManager();
    if (sources == nullptr) {
      throw InternalError(
          "CompilationUnitName: compilation has no source manager");
    }
    const std::optional<slang::BufferID> buffer = frontend::BufferOf(cu);
    if (!buffer.has_value()) {
      throw InternalError(
          "CompilationUnitName: compilation unit has no located member");
    }
    return std::format(
        "$unit__{:016x}", NameDigest(sources->getPathForFileMacro(
                              slang::SourceLocation(*buffer, 0))));
  }
  throw InternalError(
      "CompilationUnitName: symbol is not a package, module body, compilation "
      "unit, or specialization");
}

namespace {

// The name the declaration whose text wrote `type` declares: the typedef's,
// the nettype's or the type parameter's, or else the first data object, net,
// parameter, port, member or loop variable's. A type written in place of a
// name is one type for every object its declaration declares (LRM 6.22.1 c),
// while the front end elaborates it once per object; what the objects share is
// that text. A type written as what a subroutine returns, or as a parameter's
// value, is named by no declaration.
auto DeclaredNameOf(const slang::ast::Type& type)
    -> std::optional<std::string_view> {
  namespace syntax = slang::syntax;
  const syntax::SyntaxNode* written = type.getSyntax();
  if (written == nullptr) return std::nullopt;
  const syntax::SyntaxNode* statement = written->parent;
  // A port's type sits in its header, and a type parameter's default in the
  // clause after its name.
  if (statement != nullptr &&
      (syntax::PortHeaderSyntax::isKind(statement->kind) ||
       statement->kind == syntax::SyntaxKind::EqualsTypeClause)) {
    statement = statement->parent;
  }
  if (statement == nullptr) return std::nullopt;
  const auto first =
      [](const auto& declarators) -> std::optional<std::string_view> {
    if (declarators.empty()) return std::nullopt;
    return declarators[0]->name.valueText();
  };
  if (const auto* typedef_decl =
          statement->as_if<syntax::TypedefDeclarationSyntax>()) {
    return typedef_decl->name.valueText();
  }
  if (const auto* nettype =
          statement->as_if<syntax::NetTypeDeclarationSyntax>()) {
    return nettype->name.valueText();
  }
  if (const auto* type_param =
          statement->as_if<syntax::TypeAssignmentSyntax>()) {
    return type_param->name.valueText();
  }
  if (const auto* member =
          statement->as_if<syntax::StructUnionMemberSyntax>()) {
    return first(member->declarators);
  }
  if (const auto* loop_var =
          statement->as_if<syntax::ForVariableDeclarationSyntax>()) {
    return loop_var->declarator->name.valueText();
  }
  if (const auto* data = statement->as_if<syntax::DataDeclarationSyntax>()) {
    return first(data->declarators);
  }
  if (const auto* net = statement->as_if<syntax::NetDeclarationSyntax>()) {
    return first(net->declarators);
  }
  if (const auto* param =
          statement->as_if<syntax::ParameterDeclarationSyntax>()) {
    return first(param->declarators);
  }
  if (const auto* port = statement->as_if<syntax::PortDeclarationSyntax>()) {
    return first(port->declarators);
  }
  if (const auto* ansi = statement->as_if<syntax::ImplicitAnsiPortSyntax>()) {
    return ansi->declarator->name.valueText();
  }
  if (const auto* formal = statement->as_if<syntax::FunctionPortSyntax>()) {
    return formal->declarator->name.valueText();
  }
  return std::nullopt;
}

// The step a type is in the scope that declares it: under the name its
// declaration gives it, and where none does, by where it sits. Every unit
// naming the type asks, so the name is read off the text that wrote the type,
// whose cost does not follow what the scope declares.
auto TypeStepOf(const slang::ast::Type& type) -> support::DefPathData {
  if (const std::optional<std::string_view> name = DeclaredNameOf(type)) {
    return support::TypeStep{.name = std::string{*name}};
  }
  return support::UnnamedTypeStep{
      .position = static_cast<std::uint32_t>(type.getIndex())};
}

// The step `scope` is on the path to whatever it holds, or nothing for a scope
// no declaration stands in: a loop generate, whose blocks each already answer
// to the loop's label (LRM 27.4), and an anonymous program, whose items share
// the name space of the scope around it (LRM 24.6).
auto StepOf(const slang::ast::Symbol& scope, const InstanceNames& names)
    -> std::optional<support::DefPathData> {
  using slang::ast::SymbolKind;
  if (scope.kind == SymbolKind::GenerateBlockArray ||
      scope.kind == SymbolKind::AnonymousProgram) {
    return std::nullopt;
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
  throw InternalError(
      std::format(
          "DefPathOf: a {} is no scope a declaration of a unit is identified "
          "through",
          slang::ast::toString(scope.kind)));
}

}  // namespace

auto ExternDefinitionPrefix(const slang::ast::SubroutineSymbol& subroutine)
    -> std::optional<std::string_view> {
  const auto* syntax =
      subroutine.getSyntax() == nullptr
          ? nullptr
          : subroutine.getSyntax()
                ->as_if<slang::syntax::FunctionDeclarationSyntax>();
  const auto* scoped =
      syntax == nullptr
          ? nullptr
          : syntax->prototype->name->as_if<slang::syntax::ScopedNameSyntax>();
  if (scoped == nullptr ||
      scoped->separator.kind != slang::parsing::TokenKind::Dot) {
    return std::nullopt;
  }
  return scoped->left->getFirstToken().valueText();
}

auto SubroutineNameOf(const slang::ast::SubroutineSymbol& subroutine)
    -> std::string {
  const std::optional<std::string_view> prefix =
      ExternDefinitionPrefix(subroutine);
  return prefix.has_value() ? std::format("{} {}", *prefix, subroutine.name)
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
  // writes declares the property of its type (LRM 19.4).
  const slang::syntax::SyntaxNode* declaration = covergroup.getSyntax();
  if (declaration == nullptr) {
    throw InternalError(
        "CovergroupNameOf: a covergroup a class embeds is declared in its "
        "text");
  }
  return declaration->as<slang::syntax::CovergroupDeclarationSyntax>()
      .name.valueText();
}

auto DefPathOf(
    const slang::ast::Symbol& declaration, const InstanceNames& names)
    -> support::DefPath {
  support::DefPath path;
  for (const slang::ast::Symbol* at = &declaration; !IsCompilationUnit(*at);) {
    if (auto step = StepOf(*at, names)) {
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

}  // namespace lyra::lowering::ast_to_hir
