#include "lyra/hir/unit_signature.hpp"

#include <format>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/indexed_arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/class_registry.hpp"
#include "lyra/hir/covergroup.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_import.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

auto ImportCalleeInterface(TypeImporter& importer, CalleeInterface interface)
    -> CalleeInterface {
  for (CalleeParam& param : interface.params) {
    param.type = importer.Import(param.type);
  }
  return interface;
}

auto ImportCallable(TypeImporter& importer, SubroutinePrototype callable)
    -> SubroutinePrototype {
  callable.result_type = importer.Import(callable.result_type);
  callable.interface =
      ImportCalleeInterface(importer, std::move(callable.interface));
  return callable;
}

auto ImportProjection(TypeImporter& importer, MemberProjection projection)
    -> MemberProjection {
  for (PublishedSelector& step : projection.path) {
    std::visit(
        [&](auto& selector) {
          selector.projected_type = importer.Import(selector.projected_type);
        },
        step);
  }
  return projection;
}

auto ImportScopeClass(TypeImporter& importer, ScopeClassSignature published)
    -> ScopeClassSignature {
  // The whole class crosses, and a type is the only part of it that cannot
  // cross as it stands: an identity on one pool indexes the storage that pool
  // carries, so it is answered again out of the other while every other fact
  // is what it already was. Re-pointing the types of what was handed in states
  // exactly that.
  //
  // So every type anywhere on the class is re-pointed below, and a type added
  // to it later has to join that walk. An unlisted field is carried unchanged,
  // which is right for a name, a position and an identity into the class
  // itself, and wrong for a type: it would keep indexing the pool it came from
  // and mean something else here, with nothing to report it.
  ScopeClassSignature imported{
      .class_path = std::move(published.class_path),
      .members = {},
      .callables = {},
      .loops = std::move(published.loops),
      .choices = std::move(published.choices),
      .disable_targets = std::move(published.disable_targets),
      .externs = std::move(published.externs),
      .modports = {},
      .clocking_blocks = std::move(published.clocking_blocks)};
  for (const PublishedMemberId id : published.members.Ids()) {
    PublishedMember member = published.members.Get(id);
    member.type = importer.Import(member.type);
    imported.members.Add(std::move(member));
  }
  for (const PublishedCallableId id : published.callables.Ids()) {
    ScopeCallable callable = published.callables.Get(id);
    callable.prototype =
        ImportCallable(importer, std::move(callable.prototype));
    imported.callables.Add(std::move(callable));
  }
  // A name a view defines by designating storage states the type each step of
  // its descent lands on, so those are types on the class like any other.
  for (const PublishedModport& view : published.modports) {
    PublishedModport taken{.name = view.name, .ports = {}};
    for (PublishedModportPort port : view.ports) {
      std::visit(
          Overloaded{
              [&](ViewDefinedPlace& place) {
                place.type = importer.Import(place.type);
                for (MemberProjection& part : place.parts) {
                  part = ImportProjection(importer, std::move(part));
                }
              },
              // What it names is a callable and the members it reads, both of
              // which are identities into the class itself.
              [](ViewComputedValue&) {}},
          port.meaning);
      taken.ports.Add(std::move(port));
    }
    imported.modports.Add(std::move(taken));
  }
  return imported;
}

auto ImportTypeDefinition(
    TypeImporter& importer, const TypeDefinition& definition)
    -> TypeDefinition {
  const auto fields = [&](const std::vector<UnpackedAggregateField>& declared) {
    std::vector<UnpackedAggregateField> imported;
    imported.reserve(declared.size());
    for (const UnpackedAggregateField& field : declared) {
      imported.push_back(
          UnpackedAggregateField{
              .name = field.name,
              .type = importer.Import(field.type),
              .default_init = field.default_init,
              .random = field.random});
    }
    return imported;
  };
  return std::visit(
      Overloaded{
          [&](const EnumDefinition& enumeration) -> TypeDefinition {
            return EnumDefinition{
                .base_type = importer.Import(enumeration.base_type),
                .members = enumeration.members};
          },
          [&](const UnpackedStructDefinition& structure) -> TypeDefinition {
            return UnpackedStructDefinition{.fields = fields(structure.fields)};
          },
          [&](const UnpackedUnionDefinition& overlay) -> TypeDefinition {
            return UnpackedUnionDefinition{
                .fields = fields(overlay.fields), .tagged = overlay.tagged};
          }},
      definition);
}

auto PublishedTypeDefinition(
    const UnitSignature& signature, const TypeDeclarationRef& declaration)
    -> const TypeDefinition& {
  const TypeDefinition* published =
      signature.type_definitions.Find(declaration);
  if (published == nullptr) {
    throw InternalError(
        std::format(
            "hir::PublishedTypeDefinition: '{}' published no type '{}', and a "
            "type named it -- please report this as a bug",
            declaration.unit_name, support::DisplayOf(declaration.path)));
  }
  return *published;
}

namespace {

// `ports` with every type they name taken into the pool `importer` writes.
auto ImportPorts(TypeImporter& importer, std::vector<PortDecl> ports)
    -> std::vector<PortDecl> {
  for (PortDecl& port : ports) {
    for (PortPart& part : port.parts) {
      std::visit(
          Overloaded{
              [&](DataPortPart& data) {
                data.type = importer.Import(data.type);
                for (MemberProjection& joined : data.target) {
                  joined = ImportProjection(importer, std::move(joined));
                }
              },
              [](InterfacePortPart&) {}},
          part);
    }
  }
  return ports;
}

}  // namespace

void PublishBlocksBuiltBy(UnitSignature& unit, const UnitSignature& later) {
  TypeImportMemo memo;
  TypeImporter importer(
      later.types, unit.types, memo,
      [&](ClassId id) { return unit.ClassIdOf(later.ClassKeyOf(id)); },
      [&](CovergroupId id) {
        return unit.CovergroupIdOf(later.CovergroupKeyOf(id));
      },
      [&](ScopeClassId id) {
        return unit.ScopeClassIdOf(later.ScopeClassKeyOf(id));
      },
      std::identity{});
  for (const auto& [declaration, definition] : later.type_definitions) {
    if (unit.type_definitions.Find(declaration) == nullptr) {
      unit.type_definitions.Define(
          declaration, ImportTypeDefinition(importer, definition));
    }
  }
  for (const ClassDeclaration& declared : later.classes) {
    if (unit.FindClass(declared.class_path) == nullptr) {
      unit.classes.Add(ImportClassDeclaration(importer, declared));
    }
  }
  for (const PublishedCovergroup& declared : later.covergroups) {
    if (unit.FindCovergroup(declared.path) == nullptr) {
      unit.covergroups.Add(importer.Import(declared));
    }
  }
  // A namespace builds no block.
  const auto* built = std::get_if<PublishedDesignElement>(&later.unit);
  auto* element = std::get_if<PublishedDesignElement>(&unit.unit);
  if (built == nullptr || element == nullptr) return;
  for (const ScopeClassSignature& block : built->blocks) {
    if (element->FindScopeClass(block.class_path) == nullptr) {
      element->blocks.Add(ImportScopeClass(importer, block));
    }
  }
}

void VerifyPublishesAsItsUnit(
    const UnitSignature& unit, const UnitSignature& lowering) {
  // Each side's types are taken into one pool of the check's own, so a type
  // is told apart from another by what it is rather than by which pool
  // numbered it, and the unit, which other lowerings read meanwhile, is left
  // as it is.
  TypePool types;
  const base::Interner<ClassKey, ClassId, ClassKey::Hash> classes;
  const base::Interner<CovergroupKey, CovergroupId, CovergroupKey::Hash>
      covergroups;
  const base::Interner<ScopeClassKey, ScopeClassId, ScopeClassKey::Hash>
      scope_classes;
  const auto importer_of = [&](const UnitSignature& side,
                               TypeImportMemo& memo) {
    return TypeImporter(
        side.types, types, memo,
        [&classes, signature = &side](ClassId id) {
          return classes.Intern(signature->ClassKeyOf(id));
        },
        [&covergroups, signature = &side](CovergroupId id) {
          return covergroups.Intern(signature->CovergroupKeyOf(id));
        },
        [&scope_classes, signature = &side](ScopeClassId id) {
          return scope_classes.Intern(signature->ScopeClassKeyOf(id));
        },
        std::identity{});
  };
  TypeImportMemo unit_memo;
  TypeImportMemo lowering_memo;
  TypeImporter from_unit = importer_of(unit, unit_memo);
  TypeImporter from_lowering = importer_of(lowering, lowering_memo);
  const auto differs = [&](const support::DefPath& path) {
    throw InternalError(
        std::format(
            "hir::VerifyPublishesAsItsUnit: a lowering grouped into unit "
            "'{}' publishes '{}' differently from it, so the grouping compared "
            "less than they publish -- please report this as a bug",
            unit.unit_name, support::DisplayOf(path)));
  };
  // Each declaration the lowering publishes, the unit publishes alike.
  const auto alike = [&](const auto* held, const auto& declared,
                         const auto& taken, const support::DefPath& path) {
    if (held == nullptr ||
        taken(from_unit, *held) != taken(from_lowering, declared)) {
      differs(path);
    }
  };
  for (const auto& [declaration, definition] : lowering.type_definitions) {
    alike(
        unit.type_definitions.Find(declaration), definition,
        [](TypeImporter& importer, const TypeDefinition& stated) {
          return ImportTypeDefinition(importer, stated);
        },
        declaration.path);
  }
  for (const ClassDeclaration& declared : lowering.classes) {
    alike(
        unit.FindClass(declared.class_path), declared,
        [](TypeImporter& importer, const ClassDeclaration& stated) {
          return ImportClassDeclaration(importer, stated);
        },
        declared.class_path);
  }
  for (const PublishedCovergroup& declared : lowering.covergroups) {
    alike(
        unit.FindCovergroup(declared.path), declared,
        [](TypeImporter& importer, const PublishedCovergroup& stated) {
          return importer.Import(stated);
        },
        declared.path);
  }
  // What the unit declares outside every block, each lowering declares.
  const auto lacks = [](const support::DefPath& path, bool found) {
    return !found && support::DeclaringScopeClassOf(path).data.empty();
  };
  for (const auto& [declaration, _] : unit.type_definitions) {
    if (lacks(
            declaration.path,
            lowering.type_definitions.Find(declaration) != nullptr)) {
      differs(declaration.path);
    }
  }
  for (const ClassDeclaration& declared : unit.classes) {
    if (lacks(
            declared.class_path,
            lowering.FindClass(declared.class_path) != nullptr)) {
      differs(declared.class_path);
    }
  }
  for (const PublishedCovergroup& declared : unit.covergroups) {
    if (lacks(
            declared.path, lowering.FindCovergroup(declared.path) != nullptr)) {
      differs(declared.path);
    }
  }
  std::visit(
      Overloaded{
          [&](const PublishedDesignElement& element,
              const PublishedDesignElement& built) {
            if (element.unconnected_drive != built.unconnected_drive ||
                ImportScopeClass(from_unit, element.instance_class) !=
                    ImportScopeClass(from_lowering, built.instance_class) ||
                ImportTypes(from_unit, element.handed) !=
                    ImportTypes(from_lowering, built.handed) ||
                ImportPorts(from_unit, element.ports) !=
                    ImportPorts(from_lowering, built.ports)) {
              differs(built.instance_class.class_path);
            }
            // The unit holds the class of every block any of its lowerings
            // built, and this one built some of them.
            for (const ScopeClassSignature& block : built.blocks) {
              alike(
                  element.FindScopeClass(block.class_path), block,
                  [](TypeImporter& importer,
                     const ScopeClassSignature& stated) {
                    return ImportScopeClass(importer, stated);
                  },
                  block.class_path);
            }
          },
          [&](const NamespaceDeclaration& declared,
              const NamespaceDeclaration& again) {
            if (ImportNamespaceDeclaration(from_unit, declared) !=
                ImportNamespaceDeclaration(from_lowering, again)) {
              differs(support::DefPath{});
            }
          },
          [&](const PublishedDesignElement&, const NamespaceDeclaration&) {
            differs(support::DefPath{});
          },
          [&](const NamespaceDeclaration&, const PublishedDesignElement&) {
            differs(support::DefPath{});
          }},
      unit.unit, lowering.unit);
}

auto InPathOrder(UnitSignature signature) -> UnitSignature {
  signature.classes = base::InKeyOrder(signature.classes);
  signature.covergroups = base::InKeyOrder(signature.covergroups);
  if (auto* element = std::get_if<PublishedDesignElement>(&signature.unit)) {
    element->blocks = base::InKeyOrder(element->blocks);
  }
  return signature;
}

auto ReaderImporter(
    const UnitSignature& signature, const SpecializationName& reader,
    TypePool& into, ClassRegistry& classes, CovergroupRegistry& covergroups,
    ScopeClassRegistry& scope_classes, TypeImportMemo& memo) -> TypeImporter {
  const auto as_read = [reader](auto key) {
    if (key.specialization == reader) key.specialization = {};
    return key;
  };
  return {
      signature.types,
      into,
      memo,
      [&signature, &classes, as_read](ClassId id) {
        return classes.Import(as_read(signature.ClassKeyOf(id)));
      },
      [&signature, &covergroups, as_read](CovergroupId id) {
        return covergroups.Import(as_read(signature.CovergroupKeyOf(id)));
      },
      [&signature, &scope_classes](ScopeClassId id) {
        return scope_classes.Import(signature.ScopeClassKeyOf(id));
      },
      as_read};
}

namespace {

// A method of a class, with the class taken into the pool `importer` writes;
// the method's position is its class's own, the same in every unit.
auto ImportMethodTarget(TypeImporter& importer, const ClassMethodTarget& method)
    -> ClassMethodTarget {
  return ClassMethodTarget{
      .owner = importer.ImportClass(method.owner), .method = method.method};
}

}  // namespace

auto ImportClassDeclaration(
    TypeImporter& importer, const ClassDeclaration& declared)
    -> ClassDeclaration {
  const auto import_method = [&](const ClassMethodTarget& method) {
    return ImportMethodTarget(importer, method);
  };
  ClassDeclaration cls{
      .class_path = declared.class_path,
      .base = declared.base.transform(
          [&](ClassId base) { return importer.ImportClass(base); }),
      .is_interface_class = declared.is_interface_class,
      .implements = {},
      .properties = ImportProperties(importer, declared.properties),
      .static_properties =
          ImportStaticProperties(importer, declared.static_properties),
      .constructor = declared.constructor.transform(
          [&](const DeclaredConstructor& stated) {
            DeclaredConstructor imported{
                .interface = ImportCalleeInterface(importer, stated.interface),
                .defaults = {}};
            for (const std::optional<ClassMethodTarget>& evaluator :
                 stated.defaults) {
              imported.defaults.push_back(evaluator.transform(import_method));
            }
            return imported;
          }),
      .methods = ImportMethods(importer, declared.methods),
      .run_time_classes = declared.run_time_classes,
      .instance_scope = declared.instance_scope,
      .conforming = {}};
  for (const ClassId iface : declared.implements) {
    cls.implements.push_back(importer.ImportClass(iface));
  }
  for (const ConformingBehavior& answered : declared.conforming) {
    cls.conforming.push_back(
        ConformingBehavior{
            .interface_behavior = import_method(answered.interface_behavior),
            .answered_by = answered.answered_by.transform(import_method)});
  }
  return cls;
}

auto ImportNamespaceDeclaration(
    TypeImporter& importer, const NamespaceDeclaration& declared)
    -> NamespaceDeclaration {
  NamespaceDeclaration imported;
  for (const NamespaceSubroutine& subroutine : declared.subroutines) {
    imported.subroutines.Add(
        NamespaceSubroutine{
            .prototype = ImportCallable(importer, subroutine.prototype),
            .defaults = subroutine.defaults});
  }
  for (const NamespaceVariable& variable : declared.variables) {
    imported.variables.Add(
        NamespaceVariable{
            .name = variable.name, .type = importer.Import(variable.type)});
  }
  return imported;
}

auto ImportTypes(TypeImporter& importer, std::span<const TypeId> types)
    -> std::vector<TypeId> {
  std::vector<TypeId> imported;
  imported.reserve(types.size());
  for (const TypeId type : types) {
    imported.push_back(importer.Import(type));
  }
  return imported;
}

auto ImportProperties(
    TypeImporter& importer, const DeclaredProperties& properties)
    -> DeclaredProperties {
  DeclaredProperties imported;
  for (const DeclaredProperty& property : properties) {
    DeclaredProperty taken = property;
    taken.type = importer.Import(property.type);
    imported.Add(std::move(taken));
  }
  return imported;
}

auto ImportStaticProperties(
    TypeImporter& importer, const DeclaredStaticProperties& properties)
    -> DeclaredStaticProperties {
  DeclaredStaticProperties imported;
  for (const DeclaredStatic& property : properties) {
    DeclaredStatic taken = property;
    taken.type = importer.Import(property.type);
    imported.Add(std::move(taken));
  }
  return imported;
}

auto ImportMethods(TypeImporter& importer, const DeclaredMethods& methods)
    -> DeclaredMethods {
  DeclaredMethods imported;
  for (const DeclaredMethod& method : methods) {
    // Only an override names a class, the one introducing what it overrides.
    MethodDispatch dispatch = std::visit(
        Overloaded{
            [&](const OverridesVirtual& overriding) -> MethodDispatch {
              return OverridesVirtual{
                  .is_pure = overriding.is_pure,
                  .overridden =
                      ImportMethodTarget(importer, overriding.overridden)};
            },
            [](const TypeAssociated& kept) -> MethodDispatch { return kept; },
            [](const NotVirtual& kept) -> MethodDispatch { return kept; },
            [](const IntroducesVirtual& kept) -> MethodDispatch {
              return kept;
            }},
        method.dispatch);
    imported.Add(
        DeclaredMethod{
            .prototype = ImportCallable(importer, method.prototype),
            .defaults = method.defaults,
            .dispatch = std::move(dispatch),
            .replaces = method.replaces,
            .makes = method.makes.transform([&](CovergroupId made) {
              return importer.ImportCovergroup(made);
            })});
  }
  return imported;
}

}  // namespace lyra::hir
