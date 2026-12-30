#include "lyra/compiler/design_root.hpp"

#include <algorithm>
#include <functional>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/base/work_counter.hpp"
#include "lyra/compiler/unit_pipeline.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/hir/class_registry.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/construction_table.hpp"
#include "lyra/hir/covergroup.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/lowering.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/run_time_class_reference.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/stated_run_time_class.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_import.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/hir/unit_signatures.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/ast_to_hir/declared_design.hpp"
#include "lyra/lowering/ast_to_hir/published_projection.hpp"
#include "lyra/lowering/ast_to_hir/unconnected_input.hpp"
#include "lyra/lowering/hir_to_mir/design_instantiations.hpp"
#include "lyra/lowering/hir_to_mir/design_namespaces.hpp"
#include "lyra/lowering/hir_to_mir/design_root_inputs.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/mir_transform/transform.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/port_direction.hpp"
#include "lyra/support/process_hints.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::compiler {

namespace {

// What each declared type the root names declares, as the unit declaring it
// published it.
void ReadTypeDefinitions(
    hir::CompilationUnit& root, const hir::SignatureReader& signatures) {
  std::map<std::string, hir::TypeImportMemo, std::less<>> memos;
  hir::ForEachNamedDeclaration(
      root.types, [&](const hir::TypeDeclarationRef& declaration) {
        if (root.type_definitions.Find(declaration) != nullptr) return;
        const hir::UnitSignature& signature = signatures.Declaring(declaration);
        hir::TypeImporter importer = hir::ReaderImporter(
            signature, {}, root.types, root.classes, root.covergroups,
            root.scope_classes, memos[hir::PublisherOf(declaration)]);
        root.type_definitions.Define(
            declaration, hir::ImportTypeDefinition(
                             importer, hir::PublishedTypeDefinition(
                                           signature, declaration)));
      });
}

// A top is instantiated once, implicitly, with no connection list (LRM
// 23.3.1), so it omits every input: one with a default takes it (LRM
// 23.2.2.4), and any other is left unconnected and receives what any
// instance's unconnected input does under the pull its definition gives it
// (LRM 22.9). No text writes those connections, so they stand at `span`, where
// the top's design element is declared.
void OmitEveryInput(
    hir::CompilationUnit& root, const hir::PublishedDesignElement& element,
    hir::TypeImporter& importer, hir::ScopeClassId scope_class,
    hir::InstanceMemberId instance, source::SpanId span) {
  const hir::ScopeClassSignature& imported =
      root.scope_classes.Signature(scope_class);
  const hir::OwnedChildStep step{.names = instance, .selects = {}};
  const auto onto_top = [&] {
    return hir::RoutedObjectRef{
        .id = root.root_scope.routes.objects.Intern(
            hir::ObjectRoute{
                .base = hir::InUnitBase{.hops = {}},
                .steps = {hir::AsPathStep(step)},
                .leaf = hir::ScopeLeaf{
                    .type = root.types.Intern(
                        hir::Type{hir::UnitObjectType{
                            .scope_class = scope_class}})}})};
  };
  for (const hir::PortDecl& port : element.ports) {
    for (const hir::PortPart& part : port.parts) {
      const auto* data = std::get_if<hir::DataPortPart>(&part);
      if (data == nullptr ||
          data->direction != support::PortDirection::kInput) {
        continue;
      }
      if (data->target.empty()) continue;
      std::vector<lowering::ast_to_hir::PortMemberPart> parts;
      parts.reserve(data->target.size());
      for (const hir::MemberProjection& joined : data->target) {
        hir::MemberProjection reached = hir::ImportProjection(importer, joined);
        const hir::PublishedMember& member =
            imported.members.Get(reached.member);
        parts.push_back(
            lowering::ast_to_hir::PortMemberPart{
                .route =
                    hir::ValueRoute{
                        .base = hir::InUnitBase{.hops = {}},
                        .steps = {hir::AsPathStep(step)},
                        .leaf =
                            hir::PublishedMemberLeaf{
                                .scope_class = scope_class,
                                .member = reached.member,
                                .storage = member.storage,
                                .type = member.type}},
                .path = std::move(reached.path)});
      }
      const auto cell =
          [&](const lowering::ast_to_hir::PortMemberPart& joined) {
            return hir::RoutedValueRef{
                .id = root.root_scope.routes.values.Intern(joined.route)};
          };
      const lowering::ast_to_hir::ConnectedInput input{
          .unit = &root,
          .exprs = &root.root_scope.code.exprs,
          .type = importer.Import(data->type),
          .parts = parts,
          .cell = cell,
          .part =
              [&](const lowering::ast_to_hir::PortMemberPart& joined) {
                return root.root_scope.code.exprs.Add(
                    lowering::ast_to_hir::ProjectPublishedPath(
                        root.root_scope.code.exprs, root.builtins.int_type,
                        joined.path,
                        hir::MakeRefExpr(
                            cell(joined), hir::CellOf(joined.route.leaf).type,
                            span),
                        span));
              },
          .span = span};
      const auto defaulted = [&] {
        lowering::ast_to_hir::InputLanding landing =
            lowering::ast_to_hir::InputPortLanding(input);
        return hir::DataPortConnection{
            .direction = support::PortDirection::kInput,
            .endpoint = std::move(landing.endpoint),
            .peer = root.root_scope.code.exprs.Add(
                lowering::ast_to_hir::PortDefault(
                    imported, scope_class, *port.default_value, onto_top(),
                    span)),
            .sensitivity = {},
            .writes = std::move(landing.writes)};
      };
      hir::DataPortConnection connection =
          port.default_value.has_value()
              ? defaulted()
              : lowering::ast_to_hir::UnconnectedInputConnection(
                    element.unconnected_drive, input);
      root.root_scope.port_connections.Add(
          hir::PortConnection{
              .span = span, .instance = step, .kind = std::move(connection)});
    }
  }
}

// The design-root unit is a module whose only members are the top-level units,
// instantiated as its owned children. Its constructor then elaborates the
// design through the same owned-child construction any parent uses for a
// submodule, so no code path is special-cased for the top level. Its HIR
// carries only this source-faithful structure; reaching the packages' bring-up
// entries is settled at lowering, not HIR content. It is its unit's one
// lowering, building each top's one lowering. Its pieces of source are
// numbered by `numbering`, which goes on to number what else the root states.
auto BuildDesignRootHir(
    std::span<const lowering::ast_to_hir::TopLevelUnit> tops,
    const hir::SignatureReader& signatures, source::SpanTableBuilder& numbering)
    -> hir::Lowering {
  hir::Lowering lowered{
      .name = std::string{support::kDesignRootName},
      .construction = {},
      .run_time_classes = {},
      .body =
          hir::CompilationUnit{
              std::string{support::kDesignRootName},
              std::string{support::kDesignRootName}},
      .spans = {},
      .reads = {},
      .compiles_its_body = false,
      // The root is composed in every build, from every lowering, so nothing
      // looks it up by what its code states.
      .fingerprint = {}};
  hir::CompilationUnit& root = lowered.body;
  root.source_name = support::kDesignRootName;
  root.definition = hir::UnitDefinition{
      .name = std::string{support::kDesignRootName},
      .library = {},
      .cell = {},
      .form = hir::DesignRoot{}};
  // Like any module, its object is published as the class an instance of the
  // unit is, and what it publishes is every instance it builds (LRM 23.6).
  hir::ScopeClassSignature published{
      .class_path = {},
      .members = {},
      .callables = {},
      .loops = {},
      .choices = {},
      .disable_targets = {},
      .externs = {},
      .modports = {},
      .clocking_blocks = {}};
  std::vector<hir::PublishedDecl> instances;
  const source::OwnerId owner = numbering.Enter(source::Span{}).owner;
  for (const lowering::ast_to_hir::TopLevelUnit& top : tops) {
    // The root reaches a top the way any parent reaches a child it builds:
    // through its own record of the class that unit's signature published.
    // Nothing instantiates a top (LRM 23.3.1), so the root builds it as a
    // parent leaving every parameter to its default does, handing no value for
    // each one the unit takes.
    const hir::UnitSignature& signature =
        signatures.Instantiated(top.unit_name);
    const hir::PublishedDesignElement& element =
        hir::DesignElementOf(signature);
    const hir::ScopeClassSignature& instance_class = element.instance_class;
    const hir::ScopeClassId scope_class = root.scope_classes.Import(
        hir::ScopeClassKey{
            .unit_name = top.unit_name,
            .class_path = instance_class.class_path});
    hir::TypeImportMemo memo;
    hir::TypeImporter importer = hir::ReaderImporter(
        signature, {}, root.types, root.classes, root.covergroups,
        root.scope_classes, memo);
    if (!root.scope_classes.HasSignature(scope_class)) {
      root.scope_classes.SetSignature(
          scope_class, hir::ImportScopeClass(importer, instance_class));
    }
    std::vector<hir::ParameterValueAssignment> left_to_default;
    left_to_default.reserve(element.handed.size());
    for (const hir::TypeId handed : element.handed) {
      left_to_default.push_back(
          hir::ParameterValueAssignment{
              .type = importer.Import(handed), .value = std::nullopt});
    }
    const hir::InstanceMemberId instance =
        root.root_scope.instance_members.Declare();
    root.root_scope.instance_members.Define(
        instance, hir::InstanceMemberDecl{
                      .instance_name = top.name_in_a_path,
                      .instantiated = top.instantiated,
                      .array_dims = {},
                      .alternatives = {hir::InstanceAlternative{
                          .assignments = std::move(left_to_default)}},
                      .taken = {0}});
    lowered.construction.instances.push_back(
        {hir::LoweringRef{.unit = top.unit_name, .lowering = top.lowering}});
    // Where an input lands is numbered by the types of the top's members.
    ReadTypeDefinitions(root, signatures);
    OmitEveryInput(
        root, element, importer, scope_class, instance,
        numbering.Intern(owner, top.span));
    published.members.Add(
        hir::PublishedMember{
            .name = top.instance_name,
            .holder = published.class_path,
            .type = root.types.Intern(
                hir::Type{hir::UnitObjectsType{.ranges = {}}}),
            .storage = hir::OwnedInstanceStorage{}});
    instances.emplace_back(instance);
  }
  const hir::ScopeClassId root_class =
      root.scope_classes.DeclareOwn(published.class_path);
  root.root_scope.published = hir::ScopePublication{
      .scope_class = root_class,
      .signature = std::move(published),
      .members = {instances.size(), std::move(instances)},
      .loops = {},
      .choices = {},
      .disable_targets = {},
      .callables = {}};
  lowered.spans = numbering.Table();
  return lowered;
}

// Each piece of the text supplied to each lowering of `instantiations`,
// numbered by `numbering` as the root's own, in the order of the lowerings'
// names and each lowering's in the order its body reads them. The root states
// where each lies, and numbers it by that order rather than by where it lies,
// so moving the text numbers it alike.
auto NumberSuppliedText(
    const lowering::hir_to_mir::DesignInstantiations& instantiations,
    source::SpanTableBuilder& numbering)
    -> lowering::hir_to_mir::SuppliedPieces {
  const source::OwnerId owner = numbering.Enter(source::Span{}).owner;
  lowering::hir_to_mir::SuppliedPieces supplied;
  for (const auto& [lowering, made] : instantiations.by_lowering) {
    std::vector<source::SpanId>& pieces = supplied[lowering];
    pieces.reserve(made.supplied_text.size());
    for (const source::Span written : made.supplied_text) {
      pieces.push_back(numbering.Intern(owner, written));
    }
  }
  return supplied;
}

// Hands `take` the unit of every lowering made at an instantiation of the
// scope laid out as `layout`, or of any block below it.
template <typename Take>
void TakeEachUnitMade(const hir::ConstructionTable& layout, const Take& take) {
  for (const hir::LoweringRef& made : layout.Instantiated()) {
    take(made.unit);
  }
  for (const hir::GeneratePlaces& generate : layout.Generates()) {
    for (const hir::PlacedBlock& block : generate.places) {
      TakeEachUnitMade(block.made, take);
    }
  }
}

// The object entry of every unit the root's tables make, as each unit
// published it, its types taken into the root's.
auto PublishedObjectEntries(
    const hir::SignatureReader& signatures,
    const lowering::hir_to_mir::DesignInstantiations& instantiations,
    hir::TypePool& into, hir::ClassRegistry& classes,
    hir::CovergroupRegistry& covergroups,
    hir::ScopeClassRegistry& scope_classes)
    -> std::map<
        std::string, lowering::hir_to_mir::PublishedObjectEntry, std::less<>> {
  std::map<std::string, lowering::hir_to_mir::PublishedObjectEntry, std::less<>>
      entries;
  const auto take = [&](const std::string& unit) {
    if (entries.contains(unit)) return;
    const hir::UnitSignature& signature = signatures.Instantiated(unit);
    const hir::PublishedDesignElement& element =
        hir::DesignElementOf(signature);
    hir::TypeImportMemo memo;
    hir::TypeImporter importer = hir::ReaderImporter(
        signature, {}, into, classes, covergroups, scope_classes, memo);
    entries.emplace(
        unit, lowering::hir_to_mir::PublishedObjectEntry{
                  .handed = hir::ImportTypes(importer, element.handed)});
  };
  for (const auto& [_, lowering] : instantiations.by_lowering) {
    TakeEachUnitMade(lowering.made, take);
  }
  return entries;
}

}  // namespace

auto SynthesizeDesignRoot(
    std::span<const lowering::ast_to_hir::TopLevelUnit> tops,
    const hir::UnitSignatures& published,
    lowering::hir_to_mir::DesignInstantiations instantiations,
    const support::CombinationalUpdatesByLibrary& combinational_updates,
    support::ProcessHints process_hints,
    const mir_transform::PassOptions& passes,
    const source::SourceManager& sources, diag::DiagnosticSink& sink)
    -> std::optional<SemanticDesign> {
  // The root states every unit's construction table, so it is made from the
  // whole design and is built again whenever anything is: what it reads of the
  // published signatures decides nothing about whether it is.
  const base::WorkStage building_hir("hir");
  const hir::SignatureReader signatures = hir::SignatureReader::Untracked(
      published, std::string{support::kDesignRootName});
  source::SpanTableBuilder numbering;
  hir::Lowering root_hir = BuildDesignRootHir(tops, signatures, numbering);
  instantiations.by_lowering.emplace(
      root_hir.name, lowering::hir_to_mir::LoweringMade::Of(root_hir));
  lowering::hir_to_mir::SuppliedPieces supplied =
      NumberSuppliedText(instantiations, numbering);
  hir::LoweringRef root{.unit = root_hir.body.name, .lowering = root_hir.name};
  hir::CompilationUnit& root_unit = root_hir.body;
  auto object_entries = PublishedObjectEntries(
      signatures, instantiations, root_unit.types, root_unit.classes,
      root_unit.covergroups, root_unit.scope_classes);
  // The root names the class of each run-time class it states for where its
  // definition lies alone, so it reads nothing of what the class declares.
  hir::StatedRunTimeClasses run_time_classes;
  for (const auto& [_, made] : instantiations.by_lowering) {
    run_time_classes.insert(
        made.run_time_classes.begin(), made.run_time_classes.end());
  }
  const auto import_referenced =
      [&](const std::optional<hir::RunTimeClassReference>& reference) {
        if (!reference.has_value()) return;
        if (const auto* loaded =
                std::get_if<hir::RunTimeClassOnInstances>(&*reference)) {
          root_unit.classes.Import(loaded->cls);
        }
      };
  for (const auto& [_, stated] : run_time_classes) {
    root_unit.classes.Import(stated.cls);
    import_referenced(stated.base);
    for (const auto* named :
         {&stated.local_interfaces, &stated.declared, &stated.references}) {
      std::ranges::for_each(*named, import_referenced);
    }
    // The run-time class of each is of the class itself.
    for (const hir::StatedClass& named : stated.definitions) {
      root_unit.classes.Import(named.cls);
    }
    for (const hir::StatedMethod& method : stated.methods) {
      root_unit.classes.Import(method.cls);
    }
    for (const hir::StatedStatic& property : stated.statics) {
      std::visit(
          Overloaded{
              [&](const hir::StatedStaticOfClass& named) {
                root_unit.classes.Import(named.cls);
              },
              [&](const hir::StatedStaticOfRunTimeClass& kept) {
                import_referenced(kept.run_time_class);
              }},
          property);
    }
  }
  ReadTypeDefinitions(root_unit, signatures);
  const base::WorkStage building_mir("mir");
  auto transformed = WorkOnDesignRoot(
      root_hir.spans, sources, sink,
      [&](const source::PresumedLocs&, diag::DiagnosticSink& refusals)
          -> std::optional<mir::CompilationUnit> {
        lowering::hir_to_mir::UnitLowerer root_lowerer(
            root_unit, combinational_updates.Of(root_unit.definition.library),
            process_hints, refusals);
        auto root_mir = root_lowerer.RunDesignRoot(
            lowering::hir_to_mir::DesignRootInputs{
                .namespaces =
                    lowering::hir_to_mir::DesignNamespaces{
                        .units = signatures.NamespaceUnitNames()},
                .run_time_classes = std::move(run_time_classes),
                .instantiations = std::move(instantiations),
                .supplied = std::move(supplied),
                .root = std::move(root),
                .object_entries = std::move(object_entries)});
        if (!root_mir) {
          return std::nullopt;
        }
        return mir_transform::Transform(*std::move(root_mir), passes);
      });
  if (!transformed) {
    return std::nullopt;
  }
  RecordSemanticForm(*transformed);
  return SemanticDesign{
      .root = *std::move(transformed), .root_spans = std::move(root_hir.spans)};
}

}  // namespace lyra::compiler
