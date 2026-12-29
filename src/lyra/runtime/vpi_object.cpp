#include "lyra/runtime/vpi_object.hpp"

#include <array>
#include <cstdint>
#include <expected>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/hierarchical_name.hpp"
#include "lyra/runtime/name_lookup.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/runtime/scope_holder.hpp"
#include "lyra/runtime/vpi_callbacks.hpp"
#include "lyra/runtime/vpi_parameter.hpp"
#include "lyra/runtime/vpi_time.hpp"
#include "lyra/runtime/vpi_variable.hpp"
#include "lyra/support/scope_kind.hpp"
#include "sv_vpi_user.h"
#include "vpi_user.h"

namespace lyra::runtime {

auto VpiModeNamed(std::string_view name) -> std::optional<VpiMode> {
  constexpr std::array<std::pair<std::string_view, VpiMode>, 8> kVersions = {{
      {"1364v1995", VpiMode::k1364v1995},
      {"1364v2001", VpiMode::k1364v2001},
      {"1364v2005", VpiMode::k1364v2005},
      {"1800v2005", VpiMode::k1800v2005},
      {"1800v2009", VpiMode::k1800v2009},
      {"1800v2012", VpiMode::k1800v2012},
      {"1800v2017", VpiMode::k1800v2012},
      {"1800v2023", VpiMode::k1800v2012},
  }};
  for (const auto& [version, mode] : kVersions) {
    if (name == version) {
      return mode;
    }
  }
  return std::nullopt;
}

auto VpiNotYet(base::DiagFormat<> message) -> std::unexpected<std::string> {
  return std::unexpected(base::DiagMessage(message).TakeText());
}

auto VpiNotAProperty() -> std::unexpected<std::string> {
  return std::unexpected<std::string>("the object has no such property");
}

namespace {

using support::ElaboratedScopeKind;
using support::LexicalScopeKind;

// What holds `object`'s declaration: a constructed scope or a namespace holds
// itself. A typespec, and what a relation from one answers, is a constant of
// no scope.
auto HolderOf(const VpiObject& object) -> std::optional<ScopeHolder> {
  using Held = std::optional<ScopeHolder>;
  return std::visit(
      Overloaded{
          [](Scope* scope) -> Held { return ScopeHolder{scope}; },
          [](const NamespaceObject& ns) -> Held { return ScopeHolder{ns}; },
          [](const ScopeArray& array) -> Held {
            return ScopeHolder{array.holder};
          },
          [](const LexicalScope& scope) -> Held { return scope.holder; },
          [](const VariableObject& variable) -> Held {
            return variable.holder;
          },
          [](const TypespecObject&) -> Held { return std::nullopt; },
          [](const TypespecMemberObject&) -> Held { return std::nullopt; },
          [](const RangeObject&) -> Held { return std::nullopt; },
          [](const ConstantObject&) -> Held { return std::nullopt; },
          [](const EnumConstantObject&) -> Held { return std::nullopt; },
          [](const TypeParameterObject& type) -> Held { return type.holder; },
          [](const DefParamObject& defparam) -> Held {
            return ScopeHolder{defparam.holder};
          },
          [](const ParamAssignObject& assign) -> Held {
            return ScopeHolder{assign.holder};
          },
          [](const CallbackObject&) -> Held { return std::nullopt; },
          [](const TimeQueueObject&) -> Held { return std::nullopt; }},
      object);
}

// Whether names are spelled as a version of 1364 spelled them, which named a
// logic variable a `reg` (LRM 37.17 detail 19).
auto SpellsVerilogNames(VpiMode mode) -> bool {
  switch (mode) {
    case VpiMode::k1364v1995:
    case VpiMode::k1364v2001:
    case VpiMode::k1364v2005:
      return true;
    case VpiMode::k1800v2005:
    case VpiMode::k1800v2009:
    case VpiMode::k1800v2012:
      return false;
  }
  throw InternalError("SpellsVerilogNames: unknown VPI mode");
}

// The constructed scopes `scope` holds, in the order they were attached.
auto ChildrenOf(Scope& scope) -> std::vector<Scope*> {
  std::vector<Scope*> children;
  scope.ForEachChild([&](Scope& child) { children.push_back(&child); });
  return children;
}

// The scopes `array` holds, in the order they were attached.
auto ElementsOf(const ScopeArray& array) -> std::vector<Scope*> {
  std::vector<Scope*> elements;
  array.holder->ForEachChild([&](Scope& child) {
    if (&child.Segment().Declaration() == array.declaration) {
      elements.push_back(&child);
    }
  });
  return elements;
}

// The type of an array of scopes a declaration builds and of each scope in it
// (LRM 37.11, 37.85).
struct ArrayTypes {
  PLI_INT32 array;
  PLI_INT32 element;
};

// The types of the array a declaration of `kind` builds, none where it builds
// one scope.
auto ArrayTypesOf(ElaboratedScopeKind kind) -> std::optional<ArrayTypes> {
  switch (kind) {
    case ElaboratedScopeKind::kModuleArray:
      return ArrayTypes{.array = vpiModuleArray, .element = vpiModule};
    case ElaboratedScopeKind::kInterfaceArray:
      return ArrayTypes{.array = vpiInterfaceArray, .element = vpiInterface};
    case ElaboratedScopeKind::kProgramArray:
      return ArrayTypes{.array = vpiProgramArray, .element = vpiProgram};
    case ElaboratedScopeKind::kGenerateLoop:
      return ArrayTypes{.array = vpiGenScopeArray, .element = vpiGenScope};
    case ElaboratedScopeKind::kModule:
    case ElaboratedScopeKind::kInterface:
    case ElaboratedScopeKind::kProgram:
    case ElaboratedScopeKind::kGenerateBlock:
    case ElaboratedScopeKind::kDesignRoot:
      return std::nullopt;
  }
  throw InternalError("ArrayTypesOf: unknown kind");
}

// The type of a scope the run constructed, which its declaration states: an
// instance's, an element of an array of them as much, and a generate scope's.
auto ScopeType(const Scope& scope) -> PLI_INT32 {
  switch (scope.Segment().Declaration().Kind()) {
    case ElaboratedScopeKind::kModule:
    case ElaboratedScopeKind::kModuleArray:
      return vpiModule;
    case ElaboratedScopeKind::kInterface:
    case ElaboratedScopeKind::kInterfaceArray:
      return vpiInterface;
    case ElaboratedScopeKind::kProgram:
    case ElaboratedScopeKind::kProgramArray:
      return vpiProgram;
    case ElaboratedScopeKind::kGenerateBlock:
    case ElaboratedScopeKind::kGenerateLoop:
      return vpiGenScope;
    case ElaboratedScopeKind::kDesignRoot:
      break;
  }
  throw InternalError(
      "ScopeType: the design's root is no object -- please report this as a "
      "bug");
}

// Whether `scope` is a block a generate built, which answers what a generate
// scope does rather than what its definition states (LRM 37.85).
auto IsGenerateScope(const Scope& scope) -> bool {
  switch (scope.Segment().Declaration().Kind()) {
    case ElaboratedScopeKind::kGenerateBlock:
    case ElaboratedScopeKind::kGenerateLoop:
      return true;
    case ElaboratedScopeKind::kModule:
    case ElaboratedScopeKind::kInterface:
    case ElaboratedScopeKind::kProgram:
    case ElaboratedScopeKind::kModuleArray:
    case ElaboratedScopeKind::kInterfaceArray:
    case ElaboratedScopeKind::kProgramArray:
      return false;
    case ElaboratedScopeKind::kDesignRoot:
      break;
  }
  throw InternalError(
      "IsGenerateScope: the design's root is no object -- please report this "
      "as a bug");
}

auto LexicalScopeType(const abi::LexicalScopeRecord& declaration) -> PLI_INT32 {
  const bool named = declaration.Named();
  switch (declaration.Kind()) {
    case LexicalScopeKind::kBegin:
      return named ? vpiNamedBegin : vpiBegin;
    case LexicalScopeKind::kForkJoin:
    case LexicalScopeKind::kForkJoinAny:
    case LexicalScopeKind::kForkJoinNone:
      return named ? vpiNamedFork : vpiFork;
    case LexicalScopeKind::kFor:
      return vpiFor;
    case LexicalScopeKind::kForeach:
      return vpiForeachStmt;
    case LexicalScopeKind::kTask:
      return vpiTask;
    case LexicalScopeKind::kFunction:
      return vpiFunction;
    case LexicalScopeKind::kClass:
      return vpiClassDefn;
    case LexicalScopeKind::kClockingBlock:
      return vpiClockingBlock;
  }
  throw InternalError("LexicalScopeType: unknown kind");
}

// The types of `array` and of its elements, which its declaration states.
auto TypesOf(const ScopeArray& array) -> ArrayTypes {
  const std::optional<ArrayTypes> types =
      ArrayTypesOf(array.declaration->Kind());
  if (!types.has_value()) {
    throw InternalError(
        "TypesOf: an array is declared as one scope -- please report this as "
        "a bug");
  }
  return *types;
}

auto IsTopLevel(const Scope& scope) -> bool {
  return scope.Parent() != nullptr && scope.Parent()->Parent() == nullptr;
}

// The scopes the run makes no object for that `holder` declares directly in
// it, or directly in `enclosing` where one is given.
auto LexicalScopesIn(
    const ScopeHolder& holder, const abi::LexicalScopeRecord* enclosing)
    -> std::vector<VpiObject> {
  std::vector<VpiObject> found;
  for (const abi::LexicalScopeRecord* declaration :
       ScopeDeclarationsOf(holder).lexical.Entries()) {
    if (declaration->enclosing == enclosing) {
      found.emplace_back(
          LexicalScope{.holder = holder, .declaration = declaration});
    }
  }
  return found;
}

// What `holder` declares directly in `enclosing` -- none for what is written
// in no block -- of the kind `relation` names, a type parameter among its
// parameters (LRM 37.28); none where `relation` names no kind of declaration.
auto DeclaredIn(
    const ScopeHolder& holder, const abi::LexicalScopeRecord* enclosing,
    PLI_INT32 relation, VpiMode mode) -> std::optional<std::vector<VpiObject>> {
  std::optional<std::vector<VpiObject>> declared =
      DataObjectsDeclaredIn(holder, enclosing, relation, mode);
  if (declared.has_value() && relation == vpiParameter) {
    std::vector<VpiObject> types = TypeParametersDeclaredIn(holder, enclosing);
    declared->insert(declared->end(), types.begin(), types.end());
  }
  return declared;
}

// The arrays of instances or of blocks `scope` declares.
auto ArraysIn(Scope& scope) -> std::vector<VpiObject> {
  std::vector<VpiObject> found;
  for (const abi::ElaboratedScopeRecord* declaration :
       scope.Declarations().elaborated.Entries()) {
    if (ArrayTypesOf(declaration->Kind()).has_value()) {
      found.emplace_back(
          ScopeArray{.holder = &scope, .declaration = declaration});
    }
  }
  return found;
}

auto OfType(std::vector<VpiObject> objects, PLI_INT32 type)
    -> std::vector<VpiObject> {
  std::erase_if(objects, [&](const VpiObject& object) {
    return TypeOf(object, VpiMode::k1800v2012) != type;
  });
  return objects;
}

auto FromDesign(RuntimeEffects& run, PLI_INT32 relation)
    -> VpiAnswer<std::vector<VpiObject>> {
  Runtime& runtime = AsRuntime(run);
  std::vector<VpiObject> tops;
  for (Scope* top : ChildrenOf(runtime.DesignRoot())) tops.emplace_back(top);
  switch (relation) {
    case vpiModule:
    case vpiInterface:
    case vpiProgram:
      return OfType(std::move(tops), relation);
    case vpiInstance:
      for (const abi::ScopeDeclarations* ns : runtime.Namespaces()) {
        tops.emplace_back(NamespaceObject{.scope_declarations = ns});
      }
      return tops;
    default:
      return VpiNotYet("this relation from no object is not yet supported");
  }
}

// What a scope or a namespace declares at its own level and answers by its
// own relations, beside its internal scopes (LRM 37.10): its tasks and
// functions, and its classes; none for any other relation.
auto DeclaredAtLevel(const ScopeHolder& holder, PLI_INT32 relation)
    -> std::optional<std::vector<VpiObject>> {
  std::vector<VpiObject> declared = LexicalScopesIn(holder, nullptr);
  switch (relation) {
    case vpiTaskFunc:
      std::erase_if(declared, [](const VpiObject& object) {
        const PLI_INT32 type = TypeOf(object, VpiMode::k1800v2012);
        return type != vpiTask && type != vpiFunction;
      });
      return declared;
    case vpiClassDefn:
      return OfType(std::move(declared), vpiClassDefn);
    default:
      return std::nullopt;
  }
}

auto FromScope(Scope& scope, PLI_INT32 relation, VpiMode mode)
    -> VpiAnswer<std::vector<VpiObject>> {
  if (std::optional<std::vector<VpiObject>> declared =
          DeclaredIn(&scope, nullptr, relation, mode)) {
    return *std::move(declared);
  }
  std::vector<VpiObject> children;
  for (Scope* child : ChildrenOf(scope)) children.emplace_back(child);
  switch (relation) {
    case vpiModule:
    case vpiInterface:
    case vpiProgram:
      return OfType(std::move(children), relation);
    case vpiDefParam:
      return DefParamsOf(scope);
    // The parameters the instantiation building it assigns, which the scope
    // holding that instantiation states (LRM 37.11).
    case vpiParamAssign:
      return ParamAssignsOf(*scope.Parent(), scope.Segment().Declaration());
    case vpiModuleArray:
    case vpiInterfaceArray:
    case vpiProgramArray:
    case vpiGenScopeArray:
      return OfType(ArraysIn(scope), relation);
    case vpiInternalScope: {
      std::vector<VpiObject> declared = LexicalScopesIn(&scope, nullptr);
      children.insert(children.end(), declared.begin(), declared.end());
      return children;
    }
    default:
      break;
  }
  if (std::optional<std::vector<VpiObject>> declared =
          DeclaredAtLevel(&scope, relation)) {
    return *std::move(declared);
  }
  return VpiNotYet("this relation from a scope is not yet supported");
}

auto FromArray(const ScopeArray& array, PLI_INT32 relation)
    -> VpiAnswer<std::vector<VpiObject>> {
  if (relation == vpiParamAssign) {
    return ParamAssignsOf(*array.holder, *array.declaration);
  }
  if (relation != TypesOf(array).element) {
    return VpiNotYet(
        "this relation from an array of instances or of blocks is not yet "
        "supported");
  }
  std::vector<VpiObject> elements;
  for (Scope* scope : ElementsOf(array)) elements.emplace_back(scope);
  return elements;
}

auto FromLexicalScope(
    const LexicalScope& scope, PLI_INT32 relation, VpiMode mode)
    -> VpiAnswer<std::vector<VpiObject>> {
  if (std::optional<std::vector<VpiObject>> declared =
          DeclaredIn(scope.holder, scope.declaration, relation, mode)) {
    return *std::move(declared);
  }
  if (relation != vpiInternalScope) {
    return VpiNotYet(
        "this relation from a block, a subroutine, a class or a clocking "
        "block is not yet supported");
  }
  return LexicalScopesIn(scope.holder, scope.declaration);
}

auto RelatedToObject(PLI_INT32 relation, const VpiObject& from, VpiMode mode)
    -> VpiAnswer<std::vector<VpiObject>> {
  using Answer = VpiAnswer<std::vector<VpiObject>>;
  const auto of_variable = [&] -> Answer {
    return RelatedToVariablePart(relation, from, mode);
  };
  return std::visit(
      Overloaded{
          [&](Scope* scope) { return FromScope(*scope, relation, mode); },
          [&](const NamespaceObject& ns) -> Answer {
            if (std::optional<std::vector<VpiObject>> declared =
                    DeclaredIn(ns, nullptr, relation, mode)) {
              return *std::move(declared);
            }
            if (relation == vpiInternalScope) {
              return LexicalScopesIn(ns, nullptr);
            }
            if (std::optional<std::vector<VpiObject>> declared =
                    DeclaredAtLevel(ns, relation)) {
              return *std::move(declared);
            }
            return VpiNotYet(
                "this relation from a package is not yet supported");
          },
          [&](const ScopeArray& array) { return FromArray(array, relation); },
          [&](const LexicalScope& scope) {
            return FromLexicalScope(scope, relation, mode);
          },
          [&](const VariableObject&) { return of_variable(); },
          [&](const TypespecObject&) { return of_variable(); },
          [&](const TypespecMemberObject&) { return of_variable(); },
          [&](const RangeObject&) { return of_variable(); },
          [&](const ConstantObject&) { return of_variable(); },
          [&](const EnumConstantObject&) { return of_variable(); },
          // LRM 37.28: each of these is related to one object by each of its
          // relations.
          [](const TypeParameterObject&) -> Answer {
            return std::unexpected<std::string>(
                "a type parameter is related to no objects by iteration");
          },
          [](const DefParamObject&) -> Answer {
            return std::unexpected<std::string>(
                "a defparam is related to no objects by iteration");
          },
          [](const ParamAssignObject&) -> Answer {
            return std::unexpected<std::string>(
                "a param assign is related to no objects by iteration");
          },
          // LRM 37.80, 37.81: a callback relates to nothing beside what
          // `vpi_get_cb_info` answers, and a time queue to the callbacks it
          // holds, which are asked of the run.
          [](const CallbackObject&) -> Answer {
            return std::unexpected<std::string>(
                "a callback is related to no objects");
          },
          [](const TimeQueueObject&) -> Answer {
            return std::unexpected<std::string>(
                "a time queue is related only to its callbacks");
          }},
      from);
}

// The nearest instance of a type `is` admits holding what stands at `at`, `at`
// included.
auto InstanceAround(Scope* at, bool (*is)(PLI_INT32 type))
    -> std::optional<VpiObject> {
  for (; at != nullptr && at->Parent() != nullptr; at = at->Parent()) {
    if (is(ScopeType(*at))) return VpiObject{at};
  }
  return std::nullopt;
}

// The nearest instance of a type `is` admits around `object`: above a
// constructed scope, and from the scope holding an array or a declaration on,
// which for one a package holds is the package (LRM 37.10 details 2, 3). A
// namespace lies in none.
auto InstanceAroundObject(const VpiObject& object, bool (*is)(PLI_INT32 type))
    -> std::optional<VpiObject> {
  if (std::holds_alternative<NamespaceObject>(object)) return std::nullopt;
  if (Scope* const* scope = std::get_if<Scope*>(&object)) {
    return InstanceAround((*scope)->Parent(), is);
  }
  const std::optional<ScopeHolder> holder = HolderOf(object);
  if (!holder.has_value()) return std::nullopt;
  return std::visit(
      Overloaded{
          [&](Scope* held) { return InstanceAround(held, is); },
          [&](const NamespaceObject& ns) -> std::optional<VpiObject> {
            if (!is(vpiPackage)) return std::nullopt;
            return VpiObject{ns};
          }},
      *holder);
}

auto IsModule(PLI_INT32 type) -> bool {
  return type == vpiModule;
}

// What LRM 37.10 detail 3 counts an instance: a package, a module, an
// interface or a program.
auto IsInstance(PLI_INT32 type) -> bool {
  return type == vpiPackage || type == vpiModule || type == vpiInterface ||
         type == vpiProgram;
}

// What `part` names inside `at`. An instance or a block the scope built is a
// child, and one it did not build is not there; a variable a scope or a block
// declares is named in it, and a member in a structure or a union variable.
auto Step(NameLookup& names, const VpiObject& at, const NamePart& part)
    -> VpiAnswer<std::optional<VpiObject>> {
  using Answer = VpiAnswer<std::optional<VpiObject>>;
  const Answer none = std::optional<VpiObject>{};
  return std::visit(
      Overloaded{
          [&](Scope* scope) -> Answer {
            if (Scope* child = ChildNamed(*scope, part)) {
              return std::optional<VpiObject>{child};
            }
            return DeclaredObjectNamed(names, scope, nullptr, part);
          },
          [&](const NamespaceObject& ns) {
            return DeclaredObjectNamed(names, ns, nullptr, part);
          },
          [&](const ScopeArray&) { return none; },
          [&](const LexicalScope& scope) {
            return DeclaredObjectNamed(
                names, scope.holder, scope.declaration, part);
          },
          [&](const VariableObject& variable) {
            return MemberNamed(names, variable, part);
          },
          [&](const TypespecObject&) { return none; },
          [&](const TypespecMemberObject&) { return none; },
          [&](const RangeObject&) { return none; },
          [&](const ConstantObject&) { return none; },
          [&](const EnumConstantObject&) { return none; },
          [&](const TypeParameterObject&) { return none; },
          [&](const DefParamObject&) { return none; },
          [&](const ParamAssignObject&) { return none; },
          [&](const CallbackObject&) { return none; },
          [&](const TimeQueueObject&) { return none; }},
      at);
}

// What `parts` name in turn from `at`.
auto Walk(
    NameLookup& names, std::optional<VpiObject> at,
    std::span<const NamePart> parts) -> VpiAnswer<std::optional<VpiObject>> {
  for (const NamePart& part : parts) {
    if (!at.has_value()) return at;
    VpiAnswer<std::optional<VpiObject>> stepped = Step(names, *at, part);
    if (!stepped.has_value()) return stepped;
    at = *std::move(stepped);
  }
  return at;
}

// The package named `identifier`.
auto PackageObjectNamed(const NameLookup& names, std::string_view identifier)
    -> std::optional<VpiObject> {
  const abi::ScopeDeclarations* declared = names.PackageNamed(identifier);
  if (declared == nullptr) {
    return std::nullopt;
  }
  return NamespaceObject{.scope_declarations = declared};
}

// Whether `object` is a compilation unit's scope or lies within one.
auto InCompilationUnit(const VpiObject& object) -> bool {
  const std::optional<ScopeHolder> holder = HolderOf(object);
  if (!holder.has_value()) return false;
  const auto* ns = std::get_if<NamespaceObject>(&*holder);
  return ns != nullptr &&
         support::IsCompilationUnit(ns->scope_declarations->definition->Kind());
}

// The object `name` names from the design's tops, or a package's name alone
// where no top-level instance has that name.
auto NamedFromDesign(Runtime& runtime, const HierarchicalName& name)
    -> VpiAnswer<std::optional<VpiObject>> {
  using Answer = VpiAnswer<std::optional<VpiObject>>;
  NameLookup& names = runtime.Names();
  const auto from_root = [&] {
    return Walk(names, VpiObject{&runtime.DesignRoot()}, name.parts);
  };
  return std::visit(
      Overloaded{
          [&](const BeginsUnstated&) -> Answer {
            const std::optional<std::string_view> lone =
                LoneIdentifierOf(name.parts);
            Answer found = from_root();
            if (!found.has_value() || found->has_value() || !lone.has_value()) {
              return found;
            }
            return PackageObjectNamed(names, *lone);
          },
          [&](const BeginsAtRoot&) -> Answer { return from_root(); },
          [&](const BeginsInPackage& begins) -> Answer {
            return Walk(
                names, PackageObjectNamed(names, begins.package), name.parts);
          }},
      name.beginning);
}

// The object `name` names within `within` and nowhere else (LRM 38.21), so
// one stating where it begins names nothing from there.
auto NamedWithin(
    NameLookup& names, const VpiObject& within, const HierarchicalName& name)
    -> VpiAnswer<std::optional<VpiObject>> {
  using Answer = VpiAnswer<std::optional<VpiObject>>;
  const Answer none = std::optional<VpiObject>{};
  if (InCompilationUnit(within)) return none;
  return std::visit(
      Overloaded{
          [&](const BeginsUnstated&) {
            return Walk(names, within, name.parts);
          },
          [&](const BeginsAtRoot&) { return none; },
          [&](const BeginsInPackage&) { return none; }},
      name.beginning);
}

auto HolderNamePrefix(const ScopeHolder& holder) -> std::string {
  return std::visit(
      Overloaded{
          [](Scope* scope) {
            return std::string(scope->HierarchicalPath().View()) + ".";
          },
          [](const NamespaceObject& ns) { return NamespaceFullName(ns); }},
      holder);
}

// A scope inside an object answers the name `%m` prints inside it: its
// holder's, then each named declaration around it, then its own (LRM
// 21.2.1.5, 37.10). One the source gave no name answers none, and one around
// it adds nothing; a full name is shown rather than looked up, so it need not
// be one that reaches the scope (LRM 9.3.4, 37.10 detail 5).
auto LexicalScopeFullName(const LexicalScope& scope)
    -> std::optional<std::string> {
  if (!scope.declaration->Named()) return std::nullopt;
  std::string full = HolderNamePrefix(scope.holder);
  const char* separator = "";
  for (const abi::LexicalScopeRecord* named :
       NamedEnclosingScopes(scope.declaration)) {
    full.append(separator).append(named->name);
    separator = ".";
  }
  return full;
}

auto JoinType(LexicalScopeKind kind) -> std::optional<PLI_INT64> {
  switch (kind) {
    case LexicalScopeKind::kForkJoin:
      return vpiJoin;
    case LexicalScopeKind::kForkJoinAny:
      return vpiJoinAny;
    case LexicalScopeKind::kForkJoinNone:
      return vpiJoinNone;
    case LexicalScopeKind::kBegin:
    case LexicalScopeKind::kFor:
    case LexicalScopeKind::kForeach:
    case LexicalScopeKind::kTask:
    case LexicalScopeKind::kFunction:
    case LexicalScopeKind::kClass:
    case LexicalScopeKind::kClockingBlock:
      return std::nullopt;
  }
  throw InternalError("JoinType: unknown kind");
}

auto VpiNetType(support::DefaultNetType type) -> PLI_INT64 {
  switch (type) {
    case support::DefaultNetType::kWire:
      return vpiWire;
    case support::DefaultNetType::kTri:
      return vpiTri;
    case support::DefaultNetType::kTri0:
      return vpiTri0;
    case support::DefaultNetType::kTri1:
      return vpiTri1;
    case support::DefaultNetType::kWand:
      return vpiWand;
    case support::DefaultNetType::kTriand:
      return vpiTriAnd;
    case support::DefaultNetType::kWor:
      return vpiWor;
    case support::DefaultNetType::kTrior:
      return vpiTriOr;
    case support::DefaultNetType::kTrireg:
      return vpiTriReg;
    case support::DefaultNetType::kUwire:
      return vpiUwire;
    case support::DefaultNetType::kNone:
      return vpiNone;
  }
  throw InternalError("VpiNetType: unknown kind");
}

auto VpiUnconnDrive(support::UnconnectedDrive drive) -> PLI_INT64 {
  switch (drive) {
    case support::UnconnectedDrive::kNone:
      return vpiHighZ;
    case support::UnconnectedDrive::kPull0:
      return vpiPull0;
    case support::UnconnectedDrive::kPull1:
      return vpiPull1;
  }
  throw InternalError("VpiUnconnDrive: unknown kind");
}

// What every instance and namespace answers of the definition it comes from
// (LRM 37.10). Lyra reads neither the delay mode directives nor the decay
// time one (LRM Annex E), and source protection is not Lyra's.
auto DefinitionIntegerProperty(
    PLI_INT32 property, const abi::DefinitionRecord& definition)
    -> std::optional<PLI_INT64> {
  switch (property) {
    case vpiCellInstance:
      return definition.celldefine;
    case vpiDefNetType:
      return VpiNetType(definition.DefaultNetType());
    case vpiUnconnDrive:
      return VpiUnconnDrive(definition.UnconnectedDrive());
    case vpiAutomatic:
      return definition.automatic;
    case vpiProtected:
    case vpiIsProtected:
      return 0;
    case vpiTimeUnit:
      return definition.time_unit_power;
    case vpiTimePrecision:
      return definition.time_precision_power;
    case vpiDefDelayMode:
      return vpiDelayModeNone;
    case vpiDefDecayTime:
      return vpiUndefined;
    default:
      return std::nullopt;
  }
}

// What a block a generate built answers of itself (LRM 37.85).
auto GenerateScopeProperty(PLI_INT32 property, const Scope& scope)
    -> std::optional<PLI_INT64> {
  switch (property) {
    case vpiArrayMember:
      return scope.Segment().Indices().empty() ? 0 : 1;
    case vpiImplicitDecl:
      return scope.Segment().Declaration().ImplicitlyNamed() ? 1 : 0;
    case vpiProtected:
    case vpiIsProtected:
      return 0;
    default:
      return std::nullopt;
  }
}

// What an instance answers of itself (LRM 37.10, 37.11).
auto InstanceProperty(PLI_INT32 property, const Scope& scope)
    -> std::optional<PLI_INT64> {
  switch (property) {
    case vpiTop:
      return IsTopLevel(scope) ? 1 : 0;
    case vpiTopModule:
      return IsTopLevel(scope) && ScopeType(scope) == vpiModule ? 1 : 0;
    case vpiArrayMember:
      return scope.Segment().Indices().empty() ? 0 : 1;
    default:
      return DefinitionIntegerProperty(property, scope.Definition());
  }
}

auto ScopeProperty(PLI_INT32 property, const Scope& scope)
    -> std::optional<PLI_INT64> {
  return IsGenerateScope(scope) ? GenerateScopeProperty(property, scope)
                                : InstanceProperty(property, scope);
}

// Whether `property` asks where an object was written (LRM 37.10), which no
// object answers yet: no constant of a unit says where its text lies.
auto AsksWhereWritten(PLI_INT32 property) -> bool {
  switch (property) {
    case vpiFile:
    case vpiLineNo:
    case vpiDefFile:
    case vpiDefLineNo:
      return true;
    default:
      return false;
  }
}

auto ObjectIntegerProperty(
    PLI_INT32 property, const VpiObject& object, VpiMode mode)
    -> VpiAnswer<PLI_INT64> {
  using Answer = VpiAnswer<PLI_INT64>;
  if (property == vpiType) return TypeOf(object, mode);
  if (AsksWhereWritten(property)) {
    return VpiNotYet("where an object was written is not yet supported");
  }
  const auto answered = [](std::optional<PLI_INT64> answer) -> Answer {
    if (!answer.has_value()) return VpiNotAProperty();
    return *answer;
  };
  const auto of_variable = [&] {
    return VariablePartIntegerProperty(property, object, mode);
  };
  const auto of_parameter = [&] {
    return ParameterPartIntegerProperty(property, object);
  };
  return std::visit(
      Overloaded{
          [&](Scope* scope) {
            return answered(ScopeProperty(property, *scope));
          },
          [&](const NamespaceObject& ns) -> Answer {
            const abi::DefinitionRecord& definition =
                *ns.scope_declarations->definition;
            if (property == vpiUnit) {
              return support::IsCompilationUnit(definition.Kind()) ? 1 : 0;
            }
            return answered(DefinitionIntegerProperty(property, definition));
          },
          [&](const ScopeArray& array) -> Answer {
            if (property != vpiSize) return VpiNotAProperty();
            return static_cast<PLI_INT64>(ElementsOf(array).size());
          },
          [&](const LexicalScope& scope) -> Answer {
            if (property != vpiJoinType) return VpiNotAProperty();
            return answered(JoinType(scope.declaration->Kind()));
          },
          [&](const VariableObject&) { return of_variable(); },
          [&](const TypespecObject&) { return of_variable(); },
          [&](const TypespecMemberObject&) { return of_variable(); },
          [&](const RangeObject&) { return of_variable(); },
          [&](const ConstantObject&) { return of_variable(); },
          [&](const EnumConstantObject&) { return of_variable(); },
          [&](const TypeParameterObject&) { return of_parameter(); },
          [&](const DefParamObject&) { return of_parameter(); },
          [&](const ParamAssignObject&) { return of_parameter(); },
          // A callback and a time queue answer only their type (LRM 37.80,
          // 37.81).
          [](const CallbackObject&) -> Answer { return VpiNotAProperty(); },
          [](const TimeQueueObject&) -> Answer { return VpiNotAProperty(); }},
      object);
}

// What every instance and namespace answers of the definition it comes from
// as text (LRM 37.10).
auto DefinitionStringProperty(
    PLI_INT32 property, const abi::DefinitionRecord& definition)
    -> VpiAnswer<std::optional<std::string>> {
  switch (property) {
    case vpiDefName:
      return std::string(definition.name);
    // The cell bound to the instance, which a module declared inside another
    // shares with it (LRM 33.2.1, 33.7).
    case vpiCell:
      return std::string(definition.cell);
    case vpiLibrary:
      return std::string(definition.library);
    case vpiConfig:
      return std::optional<std::string>{};
    default:
      return VpiNotAProperty();
  }
}

auto ObjectStringProperty(
    PLI_INT32 property, const VpiObject& object, VpiMode mode)
    -> VpiAnswer<std::optional<std::string>> {
  if (property == vpiType) {
    const std::optional<std::string_view> name =
        TypeName(TypeOf(object, mode), mode);
    if (!name.has_value()) return VpiNotAProperty();
    return std::string(*name);
  }
  if (AsksWhereWritten(property)) {
    return VpiNotYet("where an object was written is not yet supported");
  }
  const auto of_variable = [&] {
    return VariablePartStringProperty(property, object, mode);
  };
  const auto of_parameter = [&] {
    return ParameterPartStringProperty(property, object);
  };
  return std::visit(
      Overloaded{
          [&](Scope* scope) -> VpiAnswer<std::optional<std::string>> {
            switch (property) {
              case vpiName:
                return scope->DisplaySegment();
              case vpiFullName:
                return std::string(scope->HierarchicalPath().View());
              default:
                if (IsGenerateScope(*scope)) return VpiNotAProperty();
                return DefinitionStringProperty(property, scope->Definition());
            }
          },
          [&](const NamespaceObject& ns)
              -> VpiAnswer<std::optional<std::string>> {
            switch (property) {
              case vpiName:
                return std::string(ns.scope_declarations->definition->name);
              case vpiFullName:
                return NamespaceFullName(ns);
              default:
                return DefinitionStringProperty(
                    property, *ns.scope_declarations->definition);
            }
          },
          [&](const ScopeArray& array)
              -> VpiAnswer<std::optional<std::string>> {
            switch (property) {
              case vpiName:
                return std::string(array.declaration->name);
              case vpiFullName:
                return HolderNamePrefix(array.holder) + array.declaration->name;
              default:
                return VpiNotAProperty();
            }
          },
          [&](const LexicalScope& scope)
              -> VpiAnswer<std::optional<std::string>> {
            switch (property) {
              case vpiName:
                if (!scope.declaration->Named()) {
                  return std::optional<std::string>{};
                }
                return std::string(scope.declaration->name);
              case vpiFullName:
                return LexicalScopeFullName(scope);
              default:
                return VpiNotAProperty();
            }
          },
          [&](const VariableObject&) { return of_variable(); },
          [&](const TypespecObject&) { return of_variable(); },
          [&](const TypespecMemberObject&) { return of_variable(); },
          [&](const RangeObject&) { return of_variable(); },
          [&](const ConstantObject&) { return of_variable(); },
          [&](const EnumConstantObject&) { return of_variable(); },
          [&](const TypeParameterObject&) { return of_parameter(); },
          [&](const DefParamObject&) { return of_parameter(); },
          [&](const ParamAssignObject&) { return of_parameter(); },
          [](const CallbackObject&) -> VpiAnswer<std::optional<std::string>> {
            return VpiNotAProperty();
          },
          [](const TimeQueueObject&) -> VpiAnswer<std::optional<std::string>> {
            return VpiNotAProperty();
          }},
      object);
}

}  // namespace

auto DeclarationPrefix(
    const ScopeHolder& holder, const abi::LexicalScopeRecord* enclosing)
    -> std::string {
  std::string prefix = HolderNamePrefix(holder);
  if (enclosing == nullptr) return prefix;
  for (const abi::LexicalScopeRecord* named : NamedEnclosingScopes(enclosing)) {
    prefix.append(named->name).append(".");
  }
  return prefix;
}

auto ScopeAround(
    const ScopeHolder& holder, const abi::LexicalScopeRecord* enclosing)
    -> VpiObject {
  if (enclosing != nullptr) {
    return LexicalScope{.holder = holder, .declaration = enclosing};
  }
  return std::visit([](auto held) { return VpiObject{held}; }, holder);
}

auto VpiObjectHandles::Issue(Target target) -> vpiHandle {
  PLI_UINT32 number = 0;
  if (released_.empty()) {
    number = static_cast<PLI_UINT32>(entries_.size());
    entries_.push_back(Entry{.number = number, .target = std::nullopt});
    issued_.insert(&entries_.back().number);
  } else {
    number = released_.back();
    released_.pop_back();
  }
  Entry& entry = entries_[number];
  entry.target = std::move(target);
  return &entry.number;
}

auto VpiObjectHandles::Find(const PLI_UINT32* handle) -> Target* {
  if (!issued_.contains(handle)) return nullptr;
  Entry& entry = entries_[*handle];
  if (!entry.target.has_value()) return nullptr;
  return &*entry.target;
}

auto VpiObjectHandles::Release(const PLI_UINT32* handle) -> bool {
  if (Find(handle) == nullptr) return false;
  entries_[*handle].target.reset();
  released_.push_back(*handle);
  return true;
}

auto TypeOf(const VpiObject& object, VpiMode mode) -> PLI_INT32 {
  const auto of_variable = [&] { return TypeOfVariablePart(object, mode); };
  const auto of_parameter = [&] { return TypeOfParameterPart(object); };
  return std::visit(
      Overloaded{
          [](Scope* scope) { return ScopeType(*scope); },
          [](const NamespaceObject&) -> PLI_INT32 { return vpiPackage; },
          [](const ScopeArray& array) { return TypesOf(array).array; },
          [](const LexicalScope& scope) {
            return LexicalScopeType(*scope.declaration);
          },
          [&](const VariableObject&) { return of_variable(); },
          [&](const TypespecObject&) { return of_variable(); },
          [&](const TypespecMemberObject&) { return of_variable(); },
          [&](const RangeObject&) { return of_variable(); },
          [&](const ConstantObject&) { return of_variable(); },
          [&](const EnumConstantObject&) { return of_variable(); },
          [&](const TypeParameterObject&) { return of_parameter(); },
          [&](const DefParamObject&) { return of_parameter(); },
          [&](const ParamAssignObject&) { return of_parameter(); },
          [](const CallbackObject&) -> PLI_INT32 { return vpiCallback; },
          [](const TimeQueueObject&) -> PLI_INT32 { return vpiTimeQueue; }},
      object);
}

auto TypeName(PLI_INT32 type, VpiMode mode) -> std::optional<std::string_view> {
  const bool verilog = SpellsVerilogNames(mode);
  switch (type) {
    case vpiLogicVar:
      return verilog ? "vpiReg" : "vpiLogicVar";
    case vpiArrayVar:
      return verilog ? "vpiRegArray" : "vpiArrayVar";
    case vpiVarBit:
      return verilog ? "vpiRegBit" : "vpiVarBit";
    case vpiMemory:
      return "vpiMemory";
    case vpiMemoryWord:
      return "vpiMemoryWord";
    case vpiBitVar:
      return "vpiBitVar";
    case vpiIntVar:
      return "vpiIntVar";
    case vpiShortIntVar:
      return "vpiShortIntVar";
    case vpiLongIntVar:
      return "vpiLongIntVar";
    case vpiByteVar:
      return "vpiByteVar";
    case vpiIntegerVar:
      return "vpiIntegerVar";
    case vpiTimeVar:
      return "vpiTimeVar";
    case vpiRealVar:
      return "vpiRealVar";
    case vpiShortRealVar:
      return "vpiShortRealVar";
    case vpiEnumVar:
      return "vpiEnumVar";
    case vpiStructVar:
      return "vpiStructVar";
    case vpiUnionVar:
      return "vpiUnionVar";
    case vpiPackedArrayVar:
      return "vpiPackedArrayVar";
    case vpiStringVar:
      return "vpiStringVar";
    case vpiChandleVar:
      return "vpiChandleVar";
    case vpiClassVar:
      return "vpiClassVar";
    case vpiVirtualInterfaceVar:
      return "vpiVirtualInterfaceVar";
    case vpiRefObj:
      return "vpiRefObj";
    case vpiNamedEvent:
      return "vpiNamedEvent";
    case vpiNamedEventArray:
      return "vpiNamedEventArray";
    case vpiParameter:
      return "vpiParameter";
    case vpiSpecParam:
      return "vpiSpecParam";
    case vpiTypeParameter:
      return "vpiTypeParameter";
    case vpiDefParam:
      return "vpiDefParam";
    case vpiParamAssign:
      return "vpiParamAssign";
    case vpiBitTypespec:
      return "vpiBitTypespec";
    case vpiLogicTypespec:
      return "vpiLogicTypespec";
    case vpiIntTypespec:
      return "vpiIntTypespec";
    case vpiShortIntTypespec:
      return "vpiShortIntTypespec";
    case vpiLongIntTypespec:
      return "vpiLongIntTypespec";
    case vpiByteTypespec:
      return "vpiByteTypespec";
    case vpiIntegerTypespec:
      return "vpiIntegerTypespec";
    case vpiTimeTypespec:
      return "vpiTimeTypespec";
    case vpiRealTypespec:
      return "vpiRealTypespec";
    case vpiShortRealTypespec:
      return "vpiShortRealTypespec";
    case vpiEnumTypespec:
      return "vpiEnumTypespec";
    case vpiStructTypespec:
      return "vpiStructTypespec";
    case vpiUnionTypespec:
      return "vpiUnionTypespec";
    case vpiPackedArrayTypespec:
      return "vpiPackedArrayTypespec";
    case vpiEventTypespec:
      return "vpiEventTypespec";
    case vpiStringTypespec:
      return "vpiStringTypespec";
    case vpiChandleTypespec:
      return "vpiChandleTypespec";
    case vpiClassTypespec:
      return "vpiClassTypespec";
    case vpiInterfaceTypespec:
      return "vpiInterfaceTypespec";
    case vpiArrayTypespec:
      return "vpiArrayTypespec";
    case vpiTypespecMember:
      return "vpiTypespecMember";
    case vpiEnumConst:
      return "vpiEnumConst";
    case vpiRange:
      return "vpiRange";
    case vpiConstant:
      return "vpiConstant";
    case vpiModule:
      return "vpiModule";
    case vpiInterface:
      return "vpiInterface";
    case vpiProgram:
      return "vpiProgram";
    case vpiPackage:
      return "vpiPackage";
    case vpiModuleArray:
      return "vpiModuleArray";
    case vpiInterfaceArray:
      return "vpiInterfaceArray";
    case vpiProgramArray:
      return "vpiProgramArray";
    case vpiGenScope:
      return "vpiGenScope";
    case vpiGenScopeArray:
      return "vpiGenScopeArray";
    case vpiBegin:
      return "vpiBegin";
    case vpiNamedBegin:
      return "vpiNamedBegin";
    case vpiFork:
      return "vpiFork";
    case vpiNamedFork:
      return "vpiNamedFork";
    case vpiFor:
      return "vpiFor";
    case vpiForeachStmt:
      return "vpiForeachStmt";
    case vpiTask:
      return "vpiTask";
    case vpiFunction:
      return "vpiFunction";
    case vpiClassDefn:
      return "vpiClassDefn";
    case vpiClockingBlock:
      return "vpiClockingBlock";
    case vpiIterator:
      return "vpiIterator";
    case vpiCallback:
      return "vpiCallback";
    case vpiTimeQueue:
      return "vpiTimeQueue";
    default:
      return std::nullopt;
  }
}

auto Related(
    RuntimeEffects& run, PLI_INT32 relation, const Referent& from, VpiMode mode)
    -> VpiAnswer<std::vector<VpiObject>> {
  if (relation == vpiCallback) return CallbacksRelatedTo(run, from);
  if (relation == vpiTimeQueue) {
    if (!std::holds_alternative<Simulation>(from)) {
      return std::unexpected<std::string>(
          "the time queues are related to no object");
    }
    std::vector<VpiObject> queues;
    for (const SimTime at : AsRuntime(run).TimeQueues()) {
      queues.emplace_back(TimeQueueObject{.at = at});
    }
    return queues;
  }
  return std::visit(
      Overloaded{
          [&](const Simulation&) { return FromDesign(run, relation); },
          [&](const VpiObject& object) {
            return RelatedToObject(relation, object, mode);
          },
          [](const VpiIteration*) -> VpiAnswer<std::vector<VpiObject>> {
            return std::unexpected<std::string>(
                "an iterator is related to no objects");
          }},
      from);
}

auto RelatedOne(RuntimeEffects& run, PLI_INT32 relation, const Referent& from)
    -> VpiAnswer<std::optional<VpiObject>> {
  using Answer = VpiAnswer<std::optional<VpiObject>>;
  const auto* iteration = std::get_if<const VpiIteration*>(&from);
  if (iteration != nullptr) {
    if (relation != vpiUse) {
      return std::unexpected<std::string>(
          "an iterator is related only to its use");
    }
    return (*iteration)->use;
  }
  const auto* object = std::get_if<VpiObject>(&from);
  if (object == nullptr) {
    return VpiNotYet("this relation from no object is not yet supported");
  }
  const auto of_variable = [&] {
    return OneRelatedToVariablePart(run, relation, *object);
  };
  const auto of_parameter = [&] {
    return OneRelatedToParameterPart(run, relation, *object);
  };
  switch (relation) {
    case vpiModule:
      return Answer{InstanceAroundObject(*object, IsModule)};
    case vpiInstance:
      return Answer{InstanceAroundObject(*object, IsInstance)};
    // An element of an array has the array as its parent (LRM 37.11, 37.85).
    case vpiParent:
      return std::visit(
          Overloaded{
              [](Scope* scope) -> Answer {
                if (scope->Segment().Indices().empty()) {
                  return VpiNotYet(
                      "the parent of a scope that is no element of an array is "
                      "not yet supported");
                }
                return VpiObject{ScopeArray{
                    .holder = scope->Parent(),
                    .declaration = &scope->Segment().Declaration()}};
              },
              [](const NamespaceObject&) -> Answer {
                return VpiNotYet(
                    "the parent of a package is not yet supported");
              },
              [](const ScopeArray&) -> Answer {
                return VpiNotYet(
                    "the parent of an array of instances or of blocks is not "
                    "yet supported");
              },
              [](const LexicalScope&) -> Answer {
                return VpiNotYet(
                    "the parent of a block, a subroutine, a class or a "
                    "clocking block is not yet supported");
              },
              [&](const VariableObject&) { return of_variable(); },
              [&](const TypespecObject&) { return of_variable(); },
              [&](const TypespecMemberObject&) { return of_variable(); },
              [&](const RangeObject&) { return of_variable(); },
              [&](const ConstantObject&) { return of_variable(); },
              [&](const EnumConstantObject&) { return of_variable(); },
              [&](const TypeParameterObject&) { return of_parameter(); },
              [&](const DefParamObject&) { return of_parameter(); },
              [&](const ParamAssignObject&) { return of_parameter(); },
              [](const CallbackObject&) -> Answer {
                return std::unexpected<std::string>("a callback has no parent");
              },
              [](const TimeQueueObject&) -> Answer {
                return std::unexpected<std::string>(
                    "a time queue has no parent");
              }},
          *object);
    default:
      if (IsVariablePart(*object)) return of_variable();
      if (IsParameterPart(*object)) return of_parameter();
      return VpiNotYet(
          "this relation from a scope, an array of them, a callback or a time "
          "queue is not yet supported");
  }
}

auto DeclaredObjectNamed(
    NameLookup& names, const ScopeHolder& holder,
    const abi::LexicalScopeRecord* enclosing, const NamePart& part)
    -> VpiAnswer<std::optional<VpiObject>> {
  using Answer = VpiAnswer<std::optional<VpiObject>>;
  const NamedDeclaration* declaration = names.DeclarationNamed(
      ScopeDeclarationsOf(holder), enclosing, part.identifier);
  if (declaration == nullptr) return std::optional<VpiObject>{};
  const auto unindexed = [&](VpiObject object) -> Answer {
    if (!part.indices.empty()) return std::optional<VpiObject>{};
    return object;
  };
  return std::visit(
      Overloaded{
          [&](const abi::ElaboratedScopeRecord* scopes) -> Answer {
            if (!ArrayTypesOf(scopes->Kind()).has_value()) {
              return std::optional<VpiObject>{};
            }
            return unindexed(
                ScopeArray{
                    .holder = std::get<Scope*>(holder), .declaration = scopes});
          },
          [&](const abi::LexicalScopeRecord* scope) -> Answer {
            return unindexed(
                LexicalScope{.holder = holder, .declaration = scope});
          },
          [&](DataObjectRow row) -> Answer {
            return DataObjectAt(holder, row, part.indices);
          },
          [&](TypeParameterRow row) -> Answer {
            return unindexed(
                TypeParameterObject{.holder = holder, .row = row.value});
          }},
      *declaration);
}

auto ObjectNamed(
    RuntimeEffects& run, std::string_view name, const Referent& within)
    -> VpiAnswer<std::optional<VpiObject>> {
  const std::optional<HierarchicalName> read = ReadHierarchicalName(name);
  return std::visit(
      Overloaded{
          [&](const Simulation&) -> VpiAnswer<std::optional<VpiObject>> {
            if (!read.has_value()) return std::optional<VpiObject>{};
            return NamedFromDesign(AsRuntime(run), *read);
          },
          [&](const VpiObject& object) -> VpiAnswer<std::optional<VpiObject>> {
            if (!read.has_value()) return std::optional<VpiObject>{};
            return NamedWithin(AsRuntime(run).Names(), object, *read);
          },
          [](const VpiIteration*) -> VpiAnswer<std::optional<VpiObject>> {
            return std::unexpected<std::string>("an iterator holds no names");
          }},
      within);
}

auto ElementAt(const VpiObject& of, std::span<const std::int64_t> indices)
    -> VpiAnswer<std::optional<VpiObject>> {
  if (const auto* variable = std::get_if<VariableObject>(&of)) {
    return VariableElementAt(*variable, indices);
  }
  const auto* array = std::get_if<ScopeArray>(&of);
  if (array == nullptr) {
    return VpiNotYet(
        "an element, by its index, of an object that is neither a variable "
        "nor an array of instances or of blocks is not yet supported");
  }
  Scope* element = array->holder->ChildNamed(
      IdentifierOf(array->declaration->name), indices);
  if (element == nullptr) return std::optional<VpiObject>{};
  return VpiObject{element};
}

auto IntegerProperty(
    RuntimeEffects& run, PLI_INT32 property, const Referent& of, VpiMode mode)
    -> VpiAnswer<PLI_INT64> {
  return std::visit(
      Overloaded{
          [&](const Simulation&) -> VpiAnswer<PLI_INT64> {
            // Both are the simulation time unit (LRM 38.6), as DPI's are (LRM
            // H.13).
            const TimeResolution resolution = TimeResolutionOf(run, nullptr);
            switch (property) {
              case vpiTimeUnit:
                return resolution.unit_power;
              case vpiTimePrecision:
                return resolution.precision_power;
              default:
                return VpiNotAProperty();
            }
          },
          [&](const VpiObject& object) {
            return ObjectIntegerProperty(property, object, mode);
          },
          // An iterator answers its own type and the type it iterates (LRM
          // 37.84).
          [&](const VpiIteration* iteration) -> VpiAnswer<PLI_INT64> {
            switch (property) {
              case vpiType:
                return vpiIterator;
              case vpiIteratorType:
                return iteration->relation;
              default:
                return std::unexpected<std::string>(
                    "an iterator has no such property");
            }
          }},
      of);
}

auto StringProperty(PLI_INT32 property, const Referent& of, VpiMode mode)
    -> VpiAnswer<std::optional<std::string>> {
  return std::visit(
      Overloaded{
          [](const Simulation&) -> VpiAnswer<std::optional<std::string>> {
            return VpiNotAProperty();
          },
          [&](const VpiObject& object) {
            return ObjectStringProperty(property, object, mode);
          },
          [&](const VpiIteration*) -> VpiAnswer<std::optional<std::string>> {
            if (property != vpiType) {
              return std::unexpected<std::string>(
                  "an iterator has no such property");
            }
            return std::string(*TypeName(vpiIterator, mode));
          }},
      of);
}

auto TimeUnitOf(RuntimeEffects& run, const Referent& of)
    -> VpiAnswer<std::int8_t> {
  return std::visit(
      Overloaded{
          [&](const Simulation&) -> VpiAnswer<std::int8_t> {
            return TimeResolutionOf(run, nullptr).unit_power;
          },
          [&](const VpiObject& object) -> VpiAnswer<std::int8_t> {
            const std::optional<ScopeHolder> holder = HolderOf(object);
            return TimeResolutionOf(
                       run, holder.has_value()
                                ? ScopeDeclarationsOf(*holder).definition
                                : nullptr)
                .unit_power;
          },
          [](const VpiIteration*) -> VpiAnswer<std::int8_t> {
            return std::unexpected<std::string>("an iterator reads no time");
          }},
      of);
}

}  // namespace lyra::runtime
