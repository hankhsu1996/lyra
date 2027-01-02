#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <expected>
#include <format>
#include <iterator>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <type_traits>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/statements/MiscStatements.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/CheckerSymbols.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/ast/symbols/CoverSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/SpecifySymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/NetType.h>
#include <slang/ast/types/Type.h>
#include <slang/numeric/SVInt.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/base/work_counter.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/frontend/library_texts.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/clocking_block_id.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/foreign_import_id.hpp"
#include "lyra/hir/lowering.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_clocking.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_identity.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/typespec.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/hir/unit_signatures.hpp"
#include "lyra/hir/verify.hpp"
#include "lyra/lowering/ast_to_hir/bodies.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/clocking_block.hpp"
#include "lyra/lowering/ast_to_hir/environment.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_answer.hpp"
#include "lyra/lowering/ast_to_hir/fixed_name.hpp"
#include "lyra/lowering/ast_to_hir/generate_construct.hpp"
#include "lyra/lowering/ast_to_hir/inferred_clocking.hpp"
#include "lyra/lowering/ast_to_hir/instance_array_shape.hpp"
#include "lyra/lowering/ast_to_hir/parameter_value_source.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/statement/assertions.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/time_resolution.hpp"
#include "lyra/lowering/ast_to_hir/typespec.hpp"
#include "lyra/lowering/ast_to_hir/unit_definition.hpp"
#include "lyra/lowering/ast_to_hir/unit_grouping.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/profiling/time_trace.hpp"
#include "lyra/source/span.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// How many times a lowering's declarations were worked out from the front end,
// and how many bodies were lowered.
constexpr base::WorkCounter kDeclarations{"declarations"};
constexpr base::WorkCounter kLowerings{"lowerings"};

auto ScopeLoweredFor(const slang::ast::Symbol& home)
    -> const slang::ast::Scope& {
  const slang::ast::Symbol& lowered =
      home.kind == slang::ast::SymbolKind::ClassType
          ? DeclaringCompilationUnit(home)
          : home;
  if (const auto* body = lowered.as_if<slang::ast::InstanceBodySymbol>()) {
    return *body;
  }
  if (const auto* package = lowered.as_if<slang::ast::PackageSymbol>()) {
    return *package;
  }
  if (const auto* cu = lowered.as_if<slang::ast::CompilationUnitSymbol>()) {
    return *cu;
  }
  throw InternalError(
      "UnitLowerer: a unit is lowered from the scope of a package, a design "
      "element's body, or a `$unit` scope");
}

// `home` as the scope it is: a specialization, or else the scope the unit is
// lowered from, which is then `home` itself.
auto HomeScopeOf(const slang::ast::Symbol& home) -> const slang::ast::Scope& {
  if (const auto* cls = home.as_if<slang::ast::ClassType>()) return *cls;
  return ScopeLoweredFor(home);
}

// The identifier the source declares `home` under. An instance body is one
// elaboration of a definition and carries the definition's. A compilation
// unit's scope is named `$unit` (LRM 3.12.1), and one read from a text of
// Lyra's by the unit it is compiled as.
auto SourceNameOf(const slang::ast::Symbol& home) -> std::string {
  if (const auto* body = home.as_if<slang::ast::InstanceBodySymbol>()) {
    return std::string(body->getDefinition().name);
  }
  if (const auto* unit = home.as_if<slang::ast::CompilationUnitSymbol>()) {
    const frontend::LibraryText* text = frontend::LibraryTextOf(*unit);
    if (text == nullptr) return "$unit";
    return std::string(text->unit);
  }
  return std::string(home.name);
}

// Whether a bind directive (LRM 23.11) inserted `member` into its scope, which
// the front end states on the body of each instance one inserts and on each
// net its connections declare implicitly (LRM 6.10); an array of instances is
// inserted whole.
auto AddedByBind(const slang::ast::Symbol& member) -> bool {
  if (const auto* net = member.as_if<slang::ast::NetSymbol>()) {
    return net->isFromBind;
  }
  if (const auto* instance = member.as_if<slang::ast::InstanceSymbol>()) {
    return instance->body.flags.has(slang::ast::InstanceFlags::FromBind);
  }
  if (const auto* checker = member.as_if<slang::ast::CheckerInstanceSymbol>()) {
    return checker->body.flags.has(slang::ast::InstanceFlags::FromBind);
  }
  if (const auto* array = member.as_if<slang::ast::InstanceArraySymbol>()) {
    return std::ranges::any_of(
        array->elements, [](const slang::ast::Symbol* element) {
          return AddedByBind(*element);
        });
  }
  return false;
}

// Records what a scope's declaration walk made of `key`. The walk reaches each
// declaration once, so a second record of one is a compiler bug.
template <typename Map, typename Key, typename Value>
void RecordOnce(Map& map, Key key, Value value, std::string_view what) {
  if (!map.emplace(key, std::move(value)).second) {
    throw InternalError(
        std::format(
            "UnitLowerer: the declaration walk of a scope reached {} twice",
            what));
  }
}

// The innermost declared scope declaring `key` and what it made of it, or
// nothing where none does. A declaration of a scope not declared now is
// reached through what that scope published.
template <typename Map, typename Key>
auto FindInDeclaredScopes(
    const std::deque<DeclaredScope>& open, Map DeclaredScope::* in, Key key)
    -> std::optional<
        std::pair<const DeclaredScope*, const typename Map::mapped_type*>> {
  for (const DeclaredScope& scope : std::views::reverse(open)) {
    const Map& map = scope.*in;
    if (const auto found = map.find(key); found != map.end()) {
      return std::pair{&scope, &found->second};
    }
  }
  return std::nullopt;
}

}  // namespace

UnitLowerer::UnitLowerer(
    LoweringFacts facts, const slang::ast::Symbol& home,
    Environment environment, hir::LoweringRef names)
    : facts_(std::move(facts)),
      home_(&HomeScopeOf(home)),
      scope_(&ScopeLoweredFor(home)),
      environment_(std::move(environment)),
      unit_{std::move(names.unit), {}},
      lowering_(std::move(names.lowering)) {
  unit_.source_name = SourceNameOf(home);
  unit_.definition = UnitDefinitionOf(home, *scope_, unit_.source_name);
  unit_.declared_in = home.kind == slang::ast::SymbolKind::ClassType
                          ? CompilationUnitName(scope_->asSymbol(), Names())
                          : unit_.name;
  unit_.force_targets = facts_.ForceTargets();
  unit_.fixed_name = FixedNameOf(*scope_);
  if (home.kind == slang::ast::SymbolKind::ClassType &&
      unit_.name != lowering_) {
    specialization_ = lowering_;
    unit_.code_of = hir::OneSpecialization{.name = lowering_};
  }
  signature_.unit_name = unit_.name;
  signature_.specialization = specialization_;
}

auto UnitLowerer::TypeDeclarationOf(const slang::ast::Symbol& declared) const
    -> hir::TypeDeclarationRef {
  DeclarationName name = DeclarationNameOf(declared, Names());
  if (name.specialization == specialization_) name.specialization = {};
  return hir::TypeDeclarationRef{
      .unit_name = std::move(name.unit_name),
      .path = std::move(name.path),
      .specialization = std::move(name.specialization)};
}

auto UnitLowerer::Owns(const slang::ast::Symbol& decl) const -> bool {
  return &UnitHomeOf(decl) == &home_->asSymbol();
}

auto UnitLowerer::MemberFrame(
    const slang::ast::Symbol& member, const WalkFrame& frame) -> WalkFrame {
  if (!AddedByBind(member)) return frame;
  return frame.WithSourceOwner(
      numbering_.EnterSupplied(frontend::PointSpanOf(member.location)).owner);
}

template <typename Work>
auto UnitLowerer::RunPhase(diag::DiagnosticSink& sink, Work work)
    -> std::invoke_result_t<Work> {
  auto made = diag::ContainFailure(
      numbering_.Table(), sink, [&](diag::DiagnosticSink& lowering_sink) {
        sink_ = &lowering_sink;
        return work();
      });
  sink_ = nullptr;
  return made;
}

auto UnitLowerer::Declare(diag::DiagnosticSink& sink) -> bool {
  const profiling::TimeTraceScope traced(
      "declare unit", [&] { return unit_.name; });
  return RunPhase(sink, [&] {
    const auto in_unit = diag::FailureContext::InUnit(unit_.source_name);
    return DeclareOwn(nullptr);
  });
}

auto UnitLowerer::DescribeForGrouping(
    diag::DiagnosticSink& sink, const BlockClassConsumer& block_classes)
    -> bool {
  const profiling::TimeTraceScope traced(
      "describe lowering", [&] { return lowering_; });
  return RunPhase(sink, [&] {
    const auto in_lowering = diag::FailureContext::InLowering(lowering_);
    return DeclareOwn(&block_classes);
  });
}

auto UnitLowerer::DeclareOwn(const BlockClassConsumer* block_classes) -> bool {
  kDeclarations.Add(1);
  {
    const profiling::TimeTraceScope step("declare structural identities");
    DeclareStructuralIdentities(*scope_);
  }
  {
    const profiling::TimeTraceScope step("declare classes");
    if (auto r = InternOwnClassDeclarations(); !r) {
      Report(std::move(r.error()));
      return false;
    }
  }
  {
    const profiling::TimeTraceScope step("declare types");
    if (auto r = InternOwnTypeDeclarations(); !r) {
      Report(std::move(r.error()));
      return false;
    }
  }
  const profiling::TimeTraceScope step("publish signature");
  if (auto r = PublishSignature(block_classes); !r) {
    Report(std::move(r.error()));
    return false;
  }
  return true;
}

namespace {

// The type a declaration states, where what it states is, or holds as the
// elements of an array, an enumeration, an unpacked structure or an unpacked
// union: the types a declaration declares by being written (LRM 6.19, 7.2,
// 7.3), whether or not a typedef names them.
auto DeclaredTypeOf(const slang::ast::Symbol& member)
    -> const slang::ast::Type* {
  const slang::ast::Type* stated = nullptr;
  if (const auto* alias = member.as_if<slang::ast::TypeAliasType>()) {
    stated = &alias->targetType.getType();
  } else if (const auto* value = member.as_if<slang::ast::ValueSymbol>()) {
    stated = &value->getType();
  } else {
    return nullptr;
  }
  const slang::ast::Type* held = stated;
  while (const slang::ast::Type* element = held->getArrayElementType()) {
    held = element;
  }
  if (!held->isEnum() && !held->isUnpackedStruct() &&
      !held->isUnpackedUnion()) {
    return nullptr;
  }
  return stated;
}

}  // namespace

auto UnitLowerer::InternOwnTypeDeclarations() -> diag::Result<void> {
  // A declaration stating an enumeration, a structure or a union declares the
  // type, and the type brings what it declares and the operations the language
  // defines on its whole value (LRM 6.19, 7.2, 7.3), so the type exists in the
  // unit that declares it whether or not that unit ever holds a value of it --
  // another unit naming it takes its definition and reaches those operations
  // here. That holds of one a typedef names and of one a variable, a net or a
  // parameter states without a name, which another unit reaches through the
  // declaration holding it. It runs after the class walk, because a member may
  // be a handle to any class the unit declares.
  auto visit = [&](const slang::ast::Symbol& member) -> diag::Result<void> {
    const slang::ast::Type* declared = DeclaredTypeOf(member);
    if (declared == nullptr) return {};
    if (auto r = InternType(*declared, frontend::PointSpanOf(member.location));
        !r) {
      return std::unexpected(std::move(r.error()));
    }
    return {};
  };
  return WalkOwnDeclarations(visit);
}

void UnitLowerer::DescribeOwnTypedefs() {
  // A typedef declares a typespec of the scope declaring it (LRM 37.10, 37.11),
  // which a reader reaching any data object declared with it finds, so this
  // unit, which declares it, states it whatever its own objects name. One
  // naming a class reports the class's typespec (LRM 37.32), which names no
  // typedef. One whose type no reader reaching the design by name can describe
  // is left undescribed, as every data object of the type is.
  auto visit = [&](const slang::ast::Symbol& member) {
    const auto* alias = member.as_if<slang::ast::TypeAliasType>();
    if (alias == nullptr) return;
    auto typespec =
        TypespecOf(*this, *alias, frontend::PointSpanOf(member.location));
    if (!typespec || !typespec->has_value()) return;
    if (std::holds_alternative<hir::TypedefTypespec>(
            unit_.typespecs.Get(**typespec).data)) {
      unit_.declared_typedefs.push_back(**typespec);
    }
  };
  WalkOwnDeclarations(visit);
}

auto UnitLowerer::TakeSignature() -> hir::UnitSignature {
  return std::move(signature_);
}

auto UnitLowerer::LowerBodies(
    const hir::UnitSignatures& signatures, Bodies& implementations,
    const ParametersHeldAlike& held_alike, diag::DiagnosticSink& sink)
    -> std::optional<hir::Lowering> {
  // A body is lowered against what its unit publishes, so what this lowering
  // declares has to be that; grouping put it in the unit by comparing less than
  // the whole, and this is where the whole is held to it.
  signatures.VerifyPublishedAlike(signature_);
  signatures_.emplace(signatures, hir::PublisherOf(signature_), reads_);
  held_alike_ = &held_alike;
  return RunPhase(sink, [&] {
    const auto in_unit = diag::FailureContext::InUnit(unit_.source_name);
    return LowerOwnBodies(implementations);
  });
}

auto UnitLowerer::LowerOwnBodies(Bodies& implementations)
    -> std::optional<hir::Lowering> {
  if (std::holds_alternative<hir::NamespaceDeclaration>(
          Signatures().Find(hir::PublisherOf(signature_))->unit)) {
    DeclareOwnNamespace();
  }
  hir::ScopeConstruction construction;
  if (BuildsObjects()) {
    auto own = LowerOwnScope();
    // What follows holds the unit to every member and every class body having
    // been lowered, which a refused one anywhere in it leaves short.
    if (!own || Reported()) return std::nullopt;
    unit_.root_scope = std::move(own->scope);
    construction = std::move(own->construction);
    RequireEveryClassBodyLowered();
  } else {
    // What the unit states of its definition still carries the time unit its
    // scope declares (LRM 3.14), with or without an object.
    unit_.builds_objects = false;
    unit_.root_scope.span = EnterOwner(scope_->asSymbol()).declared_at;
    StateTimeResolution(*scope_, unit_.root_scope);
    // An interface nothing instantiates is still the type of a virtual
    // interface (LRM 25.9), whose holder reaches its members through the class
    // every object of it would be, so this body states that class too.
    ScopeClassOf(unit_.name);
  }
  if (auto declared = ReadOwnDeclarations(); !declared) {
    Report(std::move(declared.error()));
    return std::nullopt;
  }
  if (auto covergroups = ReadSignaturesOfNamedCovergroups(); !covergroups) {
    Report(std::move(covergroups.error()));
    return std::nullopt;
  }
  ResolveCoverageLibrary();
  ReadPendingDeclarations();
  DescribeOwnTypedefs();
  ReadTypeDefinitions();
  if (IsCodeOfAnySpecialization()) {
    unit_.classes.NameByPosition();
    unit_.code_of = hir::AnySpecialization{};
  }
  hir::Verify(unit_, construction);
  unit_.supplied_pieces = numbering_.Table()->SuppliedPieces();
  InternedBody interned = implementations.Intern(unit_, numbering_.Table());
  unit_.body_name = std::move(interned.name);
  // The record leaves with the lowering, so a read after this point would be
  // lost; with no reader it is refused instead.
  signatures_.reset();
  return hir::Lowering{
      .name = std::move(lowering_),
      .construction = std::move(construction),
      .run_time_classes = std::move(run_time_classes_),
      .body = std::move(unit_),
      .spans = numbering_.Table(),
      .reads = std::move(reads_),
      .compiles_its_body = interned.compiles_its_body,
      .fingerprint = interned.fingerprint};
}

auto UnitLowerer::IsCodeOfAnySpecialization() const -> bool {
  if (std::holds_alternative<std::monostate>(specialization_) ||
      states_specialization_) {
    return false;
  }
  return std::ranges::none_of(unit_.types, [](const hir::Type& type) {
    return type.Is<hir::DynamicType>();
  });
}

auto UnitLowerer::BuildsObjects() const -> bool {
  const auto* body = home_->asSymbol().as_if<slang::ast::InstanceBodySymbol>();
  return body == nullptr ||
         VirtualInterfaceInstanceOf(InstantiationOf(*body)) == nullptr;
}

auto UnitLowerer::LowerOwnScope() -> std::optional<BuiltScope> {
  const profiling::TimeTraceScope traced(
      "lower to HIR", [&] { return unit_.name; });
  kLowerings.Add(1);
  WalkFrame frame = OutermostFrame();
  StructuralScopeLowerer root(*this, *scope_);
  return root.Run(frame);
}

auto UnitLowerer::InternBlockBody(hir::StructuralScope scope)
    -> hir::BlockBodyId {
  std::vector<hir::BlockBodyId>& alike =
      block_bodies_by_identity_[hir::IdentityOf(scope)];
  for (const hir::BlockBodyId body : alike) {
    if (unit_.block_bodies.Get(body).scope == scope) return body;
  }
  const hir::BlockBodyId body =
      unit_.block_bodies.Add(hir::BlockBody{.scope = std::move(scope)});
  alike.push_back(body);
  return body;
}

auto UnitLowerer::Holds(const slang::ast::Scope& scope) const -> bool {
  for (const slang::ast::Scope* level = &scope; level != nullptr;
       level = level->asSymbol().getParentScope()) {
    if (level == scope_) return true;
  }
  return false;
}

auto UnitLowerer::InternOwnClassDeclarations() -> diag::Result<void> {
  // A class is held by the unit whose own source fixes it: a
  // non-parameterized one (LRM 8.3) by the unit declaring it, and each live
  // specialization of a parameterized one (LRM 8.25) by the unit its
  // parameters place it in, which the walk reaches it from either way. Minting
  // them before any body lowers keeps class identity queryable through the
  // unit's registry from the moment any body resolves a reference.
  //
  // The walk descends every structural scope, so which scope replicates a
  // class is settled before any body lowers rather than by whichever reference
  // reaches the class first (LRM 23.9 makes a class a scope of the name tree,
  // and a generate block declares its own).
  auto visit = [&](const slang::ast::Symbol& member) -> diag::Result<void> {
    const source::Span span = frontend::PointSpanOf(member.location);
    // A covergroup is a type of its scope as a class is (LRM 19.3), so it is
    // minted on the same walk.
    if (const auto* covergroup = member.as_if<slang::ast::CovergroupType>()) {
      auto r = InternOwnCovergroup(*covergroup, span);
      if (!r) return std::unexpected(std::move(r.error()));
      return {};
    }
    if (member.kind != slang::ast::SymbolKind::ClassType) {
      return {};
    }
    if (auto r = InternOwnClass(member.as<slang::ast::ClassType>(), span); !r) {
      return std::unexpected(std::move(r.error()));
    }
    return {};
  };
  return WalkOwnDeclarations(visit);
}

auto UnitLowerer::NextScopeFrameId() -> ScopeFrameId {
  return ScopeFrameId{.value = next_scope_frame_++};
}

// Each id minted here is the source-order position of what it names among its
// own kind in this scope, which is the arena index the body pass assigns, so a
// call or a hierarchical reference resolves regardless of source order
// (LRM 13.4.2, 23.9).
auto UnitLowerer::DeclareStructuralIdentities(const slang::ast::Scope& scope)
    -> DeclaredScope& {
  DeclaredScope& into = declared_scopes_.emplace_back();
  into.scope = &scope;
  into.frame = NextScopeFrameId();
  into.publication.class_path = ClassPathOf(scope);
  for (const auto& member : OwnMembersOf(scope)) {
    DeclareMemberIdentities(member, into);
  }
  if (const auto* body =
          scope.asSymbol().as_if<slang::ast::InstanceBodySymbol>()) {
    const std::size_t handed = ScopesHandedTo(InstantiationOf(*body)).size();
    for (std::size_t position = 0; position < handed; ++position) {
      const hir::InterfacePortId id =
          into.declarations.interface_ports.Declare();
      into.handed_scopes.push_back(id);
      into.publication.members.Add(
          ScopePublicationRecord::HandedScope{.position = position, .id = id});
    }
  }
  // A `disable` names a block or task by static identity (LRM 9.6.2), so it can
  // name one whose body lowers later, lives in another process entirely, or
  // stands in a block instance its body was not lowered from.
  DeclareProceduralScopes(
      scope, scope, *this, into.declarations.procedural_scopes);
  return into;
}

auto UnitLowerer::ClassPathOf(const slang::ast::Scope& scope) const
    -> support::DefPath {
  if (&scope == scope_) return hir::UnitScopeClassPath();
  const auto* block = scope.asSymbol().as_if<slang::ast::GenerateBlockSymbol>();
  if (block == nullptr) {
    throw InternalError(
        "UnitLowerer::ClassPathOf: a structural scope is the unit's own or a "
        "generate block inside it");
  }
  // A loop's block answers to the loop's label (LRM 27.4), so it is a step of
  // the scope holding the loop.
  const slang::ast::Scope* holder = block->getParentScope();
  if (holder->asSymbol().kind == slang::ast::SymbolKind::GenerateBlockArray) {
    holder = holder->asSymbol().getParentScope();
  }
  return support::Extended(ClassPathOf(*holder), Names().BlockStepOf(*block));
}

auto UnitLowerer::FindDeclaredScope(const slang::ast::Scope& scope)
    -> DeclaredScope* {
  for (DeclaredScope& declared : std::views::reverse(declared_scopes_)) {
    if (declared.scope == &scope) return &declared;
  }
  return nullptr;
}

auto UnitLowerer::FindDeclaredScope(const slang::ast::Scope& scope) const
    -> const DeclaredScope* {
  for (const DeclaredScope& declared : std::views::reverse(declared_scopes_)) {
    if (declared.scope == &scope) return &declared;
  }
  return nullptr;
}

auto UnitLowerer::FindScopeFrame(const slang::ast::Scope& scope) const
    -> std::optional<ScopeFrameId> {
  const DeclaredScope* declared = FindDeclaredScope(scope);
  if (declared == nullptr) return std::nullopt;
  return declared->frame;
}

auto UnitLowerer::BlocksBuiltIn(const slang::ast::Scope& scope) const
    -> std::vector<const slang::ast::GenerateBlockSymbol*> {
  std::vector<const slang::ast::GenerateBlockSymbol*> built;
  for (const auto& member : OwnMembersOf(scope)) {
    if (const auto* array =
            member.as_if<slang::ast::GenerateBlockArraySymbol>()) {
      std::ranges::copy(array->entries, std::back_inserter(built));
      continue;
    }
    const auto* block = member.as_if<slang::ast::GenerateBlockSymbol>();
    if (block == nullptr || !Generates().OpensItsConstruct(*block)) continue;
    for (const auto* arm : Generates().AlternativesOf(*block)) {
      if (!arm->isUninstantiated) built.push_back(arm);
    }
  }
  return built;
}

namespace {

// A loop generate elaborates each iteration into a block of its own
// (LRM 27.4), and a name reaching one means that block. How many scopes the
// construct compiles to belongs to where its bodies are built, so a name
// resolves here without it. The loop is one construct however many blocks it
// counted out: how many is a value of the construction that runs it, so a loop
// that counted none is declared like any other, and each block is a block of
// that construct, read off the loop holding it.
void DeclareLoopGenerate(
    const slang::ast::GenerateBlockArraySymbol& array, DeclaredScope& into) {
  const hir::GenerateId generate = into.declarations.generates.Declare();
  RecordOnce(into.loop_generate_bindings, &array, generate, "a loop generate");
  into.publication.generates.emplace_back(
      ScopePublicationRecord::Loop{.id = generate, .loop = &array});
}

// A name a view defines may stand for a value this unit computes (LRM 25.5.4),
// which is a subroutine of this scope and takes its identity here with every
// other, so the signature can name it before any body is lowered. Every other
// name a view offers designates storage, which is reached rather than asked
// for.
//
// What a view publishes is only the names it defines: an item written as a
// plain identifier is the interface's own item serving twice (LRM 25.5.4),
// already published as a member.
void DeclareModportEvaluators(
    const slang::ast::ModportSymbol& modport, DeclaredScope& into) {
  ScopePublicationRecord& published = into.publication;
  ScopePublicationRecord::View view{.modport = &modport, .names = {}};
  for (const auto& item : MembersOf(modport)) {
    const auto* port = item.as_if<slang::ast::ModportPortSymbol>();
    if (port == nullptr || !ViewDefinesTheName(*port)) continue;
    if (ViewNameDesignatesStorage(*port)) {
      view.names.emplace_back(ScopePublicationRecord::ViewPlace{.port = port});
      continue;
    }
    const hir::StructuralSubroutineId id =
        into.declarations.structural_subroutines.Declare();
    RecordOnce(
        into.evaluator_bindings, &ViewExpressionOf(*port), id, "a view's name");
    view.names.emplace_back(ScopePublicationRecord::ViewComputed{.port = port});
    published.callables.Add(
        ScopePublicationRecord::ViewRead{
            .modport = &modport, .port = port, .id = id});
  }
  published.views.push_back(std::move(view));
}

// A named clocking block clocks a sequence or property it declares wherever the
// declaration is instantiated (LRM 14.13, 16.16), and another unit reaches the
// declaration through a name. The clocking event's operands and qualifiers name
// this scope's declarations, so each is an expression this unit evaluates for
// that unit, a subroutine of this scope as a view's computed name is. A block
// with no name is reached by no name, and is never another unit's clock.
void DeclareClockingEvaluators(
    const slang::ast::ClockingBlockSymbol& block, DeclaredScope& into) {
  if (block.name.empty()) return;
  ScopePublicationRecord& published = into.publication;
  const auto evaluator = [&](const slang::ast::Expression& expression,
                             EvaluatorAnswer answer, std::string name) {
    const hir::StructuralSubroutineId id =
        into.declarations.structural_subroutines.Declare();
    RecordOnce(
        into.evaluator_bindings, &expression, id,
        "a clocking event's expression");
    return published.callables.Add(
        ScopePublicationRecord::ClockingExpression{
            .block = &block,
            .expression = &expression,
            .answer = answer,
            .name = std::move(name),
            .id = id});
  };
  ScopePublicationRecord::Clocking clocking{.block = &block, .events = {}};
  const std::vector<const slang::ast::SignalEventControl*> events =
      ClockingEventsOf(block);
  for (std::size_t at = 0; at < events.size(); ++at) {
    const slang::ast::SignalEventControl& event = *events[at];
    const hir::PublishedCallableId operand = evaluator(
        event.expr, EvaluatorAnswer::kValue, ClockingEventName(block.name, at));
    std::optional<hir::PublishedCallableId> condition;
    if (event.iffCondition != nullptr) {
      condition = evaluator(
          *event.iffCondition, EvaluatorAnswer::kCondition,
          ClockingConditionName(block.name, at));
    }
    clocking.events.push_back(
        ScopePublicationRecord::ClockingEntry{
            .event = &event, .operand = operand, .condition = condition});
  }
  published.clockings.Add(std::move(clocking));
}

// A clocking block is storage of every instance of its scope (LRM 14.7), held
// under the block's name: each input clockvar is the variable holding what it
// last sampled (LRM 14.13), the block's name stands for an event (LRM 14.10),
// and an output drives its signal from a variable inside the block, which
// every drive of it writes (LRM 14.16, 14.16.2), one variable onto which all
// the scope's outputs share. What lands a drive of an output is the scope's,
// since the output's skew is the instance's (LRM 14.4). What a use reaches is
// published, so that a unit reaching the block through a port, a virtual
// interface or a hierarchical name reaches the same storage and the same
// landing. An unnamed block is the default clocking (LRM 14.12), reached by no
// name but counted by every cycle delay of its scope.
void DeclareClockingStorage(
    const slang::ast::ClockingBlockSymbol& block, DeclaredScope& into) {
  // A global clocking block names only an event (LRM 14.14), which nothing here
  // carries.
  if (block.isGlobal) return;
  ScopeDeclarations& decls = into.declarations;
  ScopePublicationRecord& published = into.publication;
  const support::DefPath within = support::Extended(
      published.class_path,
      support::ClockingBlockStep{.name = std::string{block.name}});
  using Holds = ScopePublicationRecord::ClockingVariable::Holds;
  const auto variable = [&](std::string name, Holds holds,
                            const slang::ast::Symbol* symbol,
                            const support::DefPath& holder) {
    const hir::StructuralDataObjectId id =
        decls.structural_data_objects.Declare();
    published.members.Add(
        ScopePublicationRecord::ClockingVariable{
            .name = std::move(name),
            .within = holder,
            .holds = holds,
            .symbol = symbol,
            .id = id});
    return id;
  };
  // A variable output's driving variable is the one every output onto that
  // variable shares, whichever block of the scope declares it.
  const auto driving_variable_of =
      [&](const slang::ast::ClockVarSymbol& clockvar) {
        DrivingVariableNaming naming = DrivingVariableNamingOf(clockvar);
        if (!naming.held_by_scope) {
          return variable(std::move(naming.name), &clockvar, nullptr, within);
        }
        const slang::ast::VariableSymbol* signal =
            std::get<VariableSignal>(OutputSignalOf(clockvar)).variable;
        const auto [shared, first] =
            into.clocking_driving_variable_bindings.try_emplace(signal);
        if (first) {
          shared->second = variable(
              std::move(naming.name), &clockvar, nullptr, published.class_path);
        }
        return shared->second;
      };
  DeclaredClocking declared{
      .home_frame = into.frame,
      .id = decls.clocking_blocks.Declare(),
      .block_event = variable(
          std::string(ClockingBlockEventName()), hir::EventType{}, nullptr,
          within),
      .clockvars = {}};
  std::uint32_t position = 0;
  for (const auto& clockvar :
       MembersOfType<slang::ast::ClockVarSymbol>(block)) {
    DeclaredClockvar parts{
        .position = hir::ClockvarId{.value = position++},
        .sample = std::nullopt,
        .driving = std::nullopt};
    if (IsClockingInput(clockvar) && !InputRefusal(clockvar).has_value()) {
      parts.sample =
          variable(std::string{clockvar.name}, &clockvar, &clockvar, within);
      RecordOnce(
          into.data_object_bindings, &clockvar, *parts.sample,
          "an input clockvar");
    }
    if (IsClockingOutput(clockvar) && !OutputRefusal(clockvar).has_value()) {
      parts.driving = driving_variable_of(clockvar);
      published.callables.Add(
          ScopePublicationRecord::ClockingLanding{
              .name = ClockingLandingName(block.name, clockvar.name),
              .lands = hir::ClockingOutputLanding{
                  .block = declared.id, .clockvar = parts.position}});
    }
    declared.clockvars.emplace(&clockvar, parts);
  }
  RecordOnce(
      into.clocking_bindings, &block, std::move(declared), "a clocking block");
}

}  // namespace

// Every slang symbol kind is listed and there is no `default`, so a kind a
// newer front end adds fails to compile here instead of silently getting no
// identity.
void UnitLowerer::DeclareMemberIdentities(
    const slang::ast::Symbol& member, DeclaredScope& into) {
  using slang::ast::SymbolKind;
  ScopeDeclarations& decls = into.declarations;
  ScopePublicationRecord& published = into.publication;
  // An instance is reached by a hierarchical name stepping onto it (LRM 23.6).
  const auto declare_instance = [&](std::vector<slang::ConstantRange> ranges) {
    const hir::InstanceMemberId id = decls.instance_members.Declare();
    RecordOnce(
        into.owned_child_bindings, &member, DeclaredOwnedChild{id},
        "an instance");
    published.members.Add(
        ScopePublicationRecord::Instance{
            .symbol = &member, .id = id, .ranges = std::move(ranges)});
  };
  switch (member.kind) {
    case SymbolKind::GenerateBlock:
      DeclareConditionalGenerate(
          member.as<slang::ast::GenerateBlockSymbol>(), into);
      return;
    case SymbolKind::GenerateBlockArray:
      DeclareLoopGenerate(
          member.as<slang::ast::GenerateBlockArraySymbol>(), into);
      return;
    case SymbolKind::Instance:
      declare_instance({});
      return;
    // A zero-element array (LRM 23.3.2) and an array of primitive instances
    // construct no instance of a design element, so neither is a member or
    // takes an id.
    case SymbolKind::InstanceArray:
      if (auto shape = ResolveInstanceArrayShape(
              member.as<slang::ast::InstanceArraySymbol>())) {
        declare_instance(std::move(shape->ranges));
      }
      return;
    case SymbolKind::Subroutine:
      DeclareSubroutine(member.as<slang::ast::SubroutineSymbol>(), into);
      return;
    case SymbolKind::MethodPrototype:
      DeclareExternSubroutine(
          member.as<slang::ast::MethodPrototypeSymbol>(), into);
      return;
    // An anonymous program opens no scope: what it declares are members of
    // this one (LRM 24.6).
    case SymbolKind::AnonymousProgram:
      for (const auto& item :
           OwnMembersOf(member.as<slang::ast::AnonymousProgramSymbol>())) {
        DeclareMemberIdentities(item, into);
      }
      return;
    // Nor does a specify block, whose specparams are this scope's (LRM 30.3).
    case SymbolKind::SpecifyBlock:
      for (const auto& item :
           OwnMembersOf(member.as<slang::ast::SpecifyBlockSymbol>())) {
        DeclareMemberIdentities(item, into);
      }
      return;
    case SymbolKind::Modport:
      DeclareModportEvaluators(member.as<slang::ast::ModportSymbol>(), into);
      return;
    // A port's default is an expression of this unit, evaluated in its scope
    // for an instance that leaves the port unconnected (LRM 23.2.2.4), so it
    // is a subroutine of this scope the instantiator asks for.
    case SymbolKind::Port:
      if (const auto& port = member.as<slang::ast::PortSymbol>();
          port.getInitializer() != nullptr) {
        const hir::StructuralSubroutineId id =
            decls.structural_subroutines.Declare();
        RecordOnce(
            into.evaluator_bindings, port.getInitializer(), id,
            "a port's default");
        published.callables.Add(
            ScopePublicationRecord::PortDefault{.port = &port, .id = id});
      }
      return;
    case SymbolKind::ProceduralBlock:
      DeclareProceduralBlock(
          member.as<slang::ast::ProceduralBlockSymbol>(), into);
      return;
    // A hierarchical name reaches storage of any scope (LRM 23.6), and a
    // sibling generate block lowers whole before this scope's own storage is
    // built, so a name from there holds the identity before its declaration.
    case SymbolKind::Variable:
    case SymbolKind::Net: {
      const auto& value = member.as<slang::ast::ValueSymbol>();
      const hir::StructuralDataObjectId id =
          decls.structural_data_objects.Declare();
      RecordOnce(into.data_object_bindings, &value, id, "a variable or a net");
      published.members.Add(
          ScopePublicationRecord::DataObject{
              .symbol = &value, .id = id, .holder = published.class_path});
      return;
    }
    // A parameter or specparam each object built from this scope is handed or
    // works out is held by each of them, so a name this instance writes reaches
    // it there as it reaches a variable (LRM 23.6). One the specialization
    // fixes is a constant of the specialization, which a name reaching it reads
    // as one. A name another instance writes reads either kind as the constant
    // it settled to.
    case SymbolKind::Parameter:
    case SymbolKind::Specparam: {
      const auto& param = member.as<slang::ast::ValueSymbol>();
      if (!HeldByEachObject(param)) return;
      const hir::StructuralDataObjectId id =
          decls.structural_data_objects.Declare();
      RecordOnce(into.data_object_bindings, &param, id, "a parameter");
      published.members.Add(
          ScopePublicationRecord::DataObject{
              .symbol = &param, .id = id, .holder = published.class_path});
      return;
    }
    // An interface port names the instances the parent binds to it (LRM 25.3),
    // and any expression of the scope may name the port -- a static variable's
    // initializer or a parameter's default too, which lower before the scope's
    // members are built.
    case SymbolKind::InterfacePort: {
      const auto& port = member.as<slang::ast::InterfacePortSymbol>();
      const hir::InterfacePortId id = decls.interface_ports.Declare();
      RecordOnce(into.interface_port_bindings, &port, id, "an interface port");
      published.members.Add(
          ScopePublicationRecord::InterfacePort{.symbol = &port, .id = id});
      return;
    }
    // Nothing a body names before it lowers: a connection takes its identity
    // where the member walk builds it, a type is interned where it is declared
    // or used -- a class publishing what it keeps for itself where it is
    // interned -- and the rest belongs to another scope or brings no structure
    // of its own.
    case SymbolKind::ClassType:
    case SymbolKind::GenericClassDef:
    case SymbolKind::ContinuousAssign:
    case SymbolKind::NetAlias:
    case SymbolKind::Sequence:
    case SymbolKind::Property:
    case SymbolKind::AssertionPort:
    case SymbolKind::LocalAssertionVar:
    case SymbolKind::Checker:
    case SymbolKind::CheckerInstance:
    case SymbolKind::CheckerInstanceBody:
    case SymbolKind::PrimitiveInstance:
    case SymbolKind::RandSeqProduction:
    case SymbolKind::UninstantiatedDef:
    case SymbolKind::PredefinedIntegerType:
    case SymbolKind::ScalarType:
    case SymbolKind::FloatingType:
    case SymbolKind::EnumType:
    case SymbolKind::EnumValue:
    case SymbolKind::PackedArrayType:
    case SymbolKind::FixedSizeUnpackedArrayType:
    case SymbolKind::DynamicArrayType:
    case SymbolKind::DPIOpenArrayType:
    case SymbolKind::AssociativeArrayType:
    case SymbolKind::QueueType:
    case SymbolKind::PackedStructType:
    case SymbolKind::UnpackedStructType:
    case SymbolKind::PackedUnionType:
    case SymbolKind::UnpackedUnionType:
    case SymbolKind::VoidType:
    case SymbolKind::NullType:
    case SymbolKind::CHandleType:
    case SymbolKind::StringType:
    case SymbolKind::EventType:
    case SymbolKind::UnboundedType:
    case SymbolKind::TypeRefType:
    case SymbolKind::UntypedType:
    case SymbolKind::SequenceType:
    case SymbolKind::PropertyType:
    case SymbolKind::VirtualInterfaceType:
    case SymbolKind::TypeAlias:
    case SymbolKind::ErrorType:
    case SymbolKind::ForwardingTypedef:
    case SymbolKind::NetType:
    case SymbolKind::TypeParameter:
    case SymbolKind::DefParam:
    case SymbolKind::Genvar:
    case SymbolKind::ExplicitImport:
    case SymbolKind::WildcardImport:
    case SymbolKind::Attribute:
    case SymbolKind::ConfigBlock:
    case SymbolKind::ElabSystemTask:
    case SymbolKind::MultiPort:
    case SymbolKind::ModportPort:
    case SymbolKind::ModportClocking:
    case SymbolKind::InstanceBody:
    case SymbolKind::Package:
    case SymbolKind::CompilationUnit:
    case SymbolKind::Root:
    case SymbolKind::Definition:
    case SymbolKind::Unknown:
    case SymbolKind::DeferredMember:
    case SymbolKind::TransparentMember:
    case SymbolKind::EmptyMember:
    case SymbolKind::StatementBlock:
    case SymbolKind::FormalArgument:
    case SymbolKind::Field:
    case SymbolKind::ClassProperty:
    case SymbolKind::Iterator:
    case SymbolKind::PatternVar:
    case SymbolKind::ConstraintBlock:
    case SymbolKind::CovergroupBody:
    case SymbolKind::Coverpoint:
    case SymbolKind::CoverCross:
    case SymbolKind::CoverCrossBody:
    case SymbolKind::CoverageBin:
    case SymbolKind::Primitive:
    case SymbolKind::PrimitivePort:
    case SymbolKind::TimingPath:
    case SymbolKind::PulseStyle:
    case SymbolKind::SystemTimingCheck:
    case SymbolKind::ClockVar:
    case SymbolKind::LetDecl:
      return;
    case SymbolKind::ClockingBlock: {
      const auto& block = member.as<slang::ast::ClockingBlockSymbol>();
      DeclareClockingEvaluators(block, into);
      DeclareClockingStorage(block, into);
      return;
    }
    // One sampled where a block of the instance begins or ends is told so by a
    // cell the instance keeps for the covergroup's type (LRM 19.3); the type
    // itself is interned where it is declared, as a class is.
    case SymbolKind::CovergroupType: {
      const auto& covergroup = member.as<slang::ast::CovergroupType>();
      const slang::ast::TimingControl* event = covergroup.getCoverageEvent();
      if (DeclaredInAnInstance(covergroup) && event != nullptr &&
          event->kind == slang::ast::TimingControlKind::BlockEventList) {
        published.members.Add(
            ScopePublicationRecord::CovergroupEvent{.symbol = &covergroup});
      }
      return;
    }
  }
  throw InternalError(
      "UnitLowerer::DeclareMemberIdentities: unknown slang SymbolKind");
}

// A conditional generate is one construct however many alternatives it holds
// and whichever of them this elaboration selected (LRM 27.5), so it takes one
// generate id, minted where the first alternative stands, and every
// alternative reads it back. An alternative this elaboration did not select
// carries no runtime object and so declares nothing of its own, but it is
// still one of the construct's and is named as such.
void UnitLowerer::DeclareConditionalGenerate(
    const slang::ast::GenerateBlockSymbol& block, DeclaredScope& into) const {
  if (!Generates().OpensItsConstruct(block)) return;
  const hir::GenerateId generate = into.declarations.generates.Declare();
  for (const auto* arm : Generates().AlternativesOf(block)) {
    RecordOnce(
        into.owned_child_bindings, arm,
        DeclaredOwnedChild{DeclaredGenerateBlock{.generate = generate}},
        "a conditional generate's alternative");
  }
  into.publication.generates.emplace_back(
      ScopePublicationRecord::Choice{
          .id = generate, .construct = block.constructIndex});
}

// A DPI-C import declares no body and takes no subroutine id; the unit interns
// its record on first sight from either side. What it does record here is the
// instantiated scope it is declared in, which a `context` import observes
// during its foreign call (LRM 35.5.3). One a namespace declares observes the
// namespace, which a call names by itself, so nothing is recorded for it.
//
// Every other subroutine is one a caller enables on the scope (LRM 13.3, 23.6,
// 25.7) or on the namespace (LRM 26.3), and so one the scope publishes, along
// with what a `disable` of it ends (LRM 9.6.2) and what a name reaches through
// it (LRM 23.9).
void UnitLowerer::DeclareSubroutine(
    const slang::ast::SubroutineSymbol& sub, DeclaredScope& into) {
  ScopePublicationRecord& published = into.publication;
  // A formal's default is evaluated in this scope each time a call omits it
  // (LRM 13.5.3), wherever the call is, so it is a subroutine of this scope
  // the caller asks for, as a port's default is. An import's is too: declaring
  // one defines a subroutine of the scope (LRM 35.5.4).
  const auto declare_defaults = [&] {
    for (const slang::ast::FormalArgumentSymbol* formal : sub.getArguments()) {
      const slang::ast::Expression* default_value = formal->getDefaultValue();
      if (default_value == nullptr) continue;
      const hir::StructuralSubroutineId evaluator =
          into.declarations.structural_subroutines.Declare();
      RecordOnce(
          into.evaluator_bindings, default_value, evaluator,
          "a formal's default");
      published.callables.Add(
          ScopePublicationRecord::ArgumentDefault{
              .subroutine = &sub, .formal = formal, .id = evaluator});
    }
  };
  if (sub.flags.has(slang::ast::MethodFlags::DPIImport)) {
    if (hir::RootsAnObject(unit_.definition)) {
      into.foreign_imports.insert(&sub);
    }
    declare_defaults();
    return;
  }
  const hir::StructuralSubroutineId id =
      into.declarations.structural_subroutines.Declare();
  RecordOnce(into.subroutine_bindings, &sub, id, "a subroutine");
  published.callables.Add(
      ScopePublicationRecord::Subroutine{.symbol = &sub, .id = id});
  declare_defaults();
  const support::DefPath path =
      support::Extended(published.class_path, ProceduralStepOf(sub));
  published.disable_targets.push_back(
      ScopePublicationRecord::DisableTarget{.symbol = &sub, .path = path});
  DeclareProceduralStatics(sub, into, path);
}

// A subroutine an interface leaves to a connected module to define (LRM 25.7)
// is one of the interface's subroutines like any other, declared and published
// as one, so a caller enables it on the interface wherever it is; the scope
// publishes besides that a module defines it, and how many may.
void UnitLowerer::DeclareExternSubroutine(
    const slang::ast::MethodPrototypeSymbol& prototype, DeclaredScope& into) {
  if (!prototype.flags.has(slang::ast::MethodFlags::InterfaceExtern)) {
    throw InternalError(
        "DeclareExternSubroutine: a structural scope declares a prototype that "
        "leaves nothing to a connected module -- please report this as a bug");
  }
  const slang::ast::SubroutineSymbol& subroutine = *prototype.getSubroutine();
  DeclareSubroutine(subroutine, into);
  into.publication.externs.push_back(
      ScopePublicationRecord::Extern{
          .symbol = &subroutine,
          .form = prototype.flags.has(slang::ast::MethodFlags::ForkJoin)
                      ? hir::ExternForm::kExternForkJoin
                      : hir::ExternForm::kExtern});
}

auto UnitLowerer::DeclaredClockingOf(
    const slang::ast::ClockingBlockSymbol& block) const
    -> const DeclaredClocking& {
  const DeclaredClocking* declared = FindDeclaredClocking(block);
  if (declared == nullptr) {
    throw InternalError(
        "UnitLowerer::DeclaredClockingOf: the declaration pass reserves every "
        "clocking block a scope of this unit declares");
  }
  return *declared;
}

auto UnitLowerer::FindDeclaredClocking(
    const slang::ast::ClockingBlockSymbol& block) const
    -> const DeclaredClocking* {
  const auto found = FindInDeclaredScopes(
      declared_scopes_, &DeclaredScope::clocking_bindings, &block);
  return found.has_value() ? found->second : nullptr;
}

// The front end presents a process as a procedure, and an assertion whose
// enabling condition is 1 too, though it is no procedure the design runs (LRM
// 16.14.5): what starts its attempts is the clock, so it takes no process
// identity. In either, a block's variables are static unless declared
// otherwise, as the scope's are (LRM 6.21), so what they declare is declared
// alike, whether or not the build turns the assertion off.
void UnitLowerer::DeclareProceduralBlock(
    const slang::ast::ProceduralBlockSymbol& proc, DeclaredScope& into) {
  if (StaticConcurrentAssertionOf(proc).assertion == nullptr) {
    RecordOnce(
        into.process_bindings, &proc, into.declarations.processes.Declare(),
        "a process");
  }
  // The frontend hoists a procedure's outermost blocks into this scope's
  // member list -- its body, or where the body opens no scope of its own, each
  // block written directly inside it, an assertion's label or its action --
  // so the procedure is the only place that says which of those blocks are
  // its own. A procedure is unnamed, so each of them stands directly in this
  // scope.
  for (const auto* block : proc.getBlocks()) {
    DeclareBlockStatics(*block, into, into.publication.class_path);
  }
}

void UnitLowerer::DeclareBlockStatics(
    const slang::ast::StatementBlockSymbol& block, DeclaredScope& into,
    const support::DefPath& around) {
  support::DefPath path = support::Extended(around, ProceduralStepOf(block));
  if (ReachedByName(path)) {
    into.publication.disable_targets.push_back(
        ScopePublicationRecord::DisableTarget{.symbol = &block, .path = path});
  }
  DeclareProceduralStatics(block, into, path);
}

void UnitLowerer::DeclareProceduralStatics(
    const slang::ast::Scope& block, DeclaredScope& into,
    const support::DefPath& within) {
  ScopeDeclarations& decls = into.declarations;
  ScopePublicationRecord& published = into.publication;
  for (const auto& member : MembersOf(block)) {
    if (member.kind == slang::ast::SymbolKind::StatementBlock) {
      DeclareBlockStatics(
          member.as<slang::ast::StatementBlockSymbol>(), into, within);
      continue;
    }
    if (IsWrittenConstant(member)) {
      decls.written_constants.push_back(
          WrittenConstant{
              .symbol = &member, .lexical_scope = &block.asSymbol()});
      continue;
    }
    if (!IsStaticLocal(member)) continue;
    const auto& value = member.as<slang::ast::ValueSymbol>();
    const hir::StructuralDataObjectId id =
        decls.structural_data_objects.Declare();
    RecordOnce(into.data_object_bindings, &value, id, "a static local");
    // A design element publishes what a name from elsewhere can reach (LRM
    // 23.6), and one written in a block the source left unnamed is reached by
    // none, so it stays the scope's own. A namespace keeps every variable it
    // has as program storage the units naming it share (LRM 26.2), so it lists
    // them all.
    if (ReachedByName(within) || !hir::RootsAnObject(unit_.definition)) {
      published.members.Add(
          ScopePublicationRecord::DataObject{
              .symbol = &value, .id = id, .holder = within});
    }
    decls.written_statics.push_back(
        WrittenStatic{
            .symbol = &value, .id = id, .lexical_scope = &block.asSymbol()});
  }
}

auto UnitLowerer::ValueSourceOf(const slang::ast::ValueSymbol& param) const
    -> ParameterValueSource {
  // The sources are kept by where a parameter is declared, which another
  // instance of the same definition shares; its value is the constant it
  // settled to whatever its own objects are handed.
  if (!Owns(param)) return ParameterValueSource::kSettledAtElaboration;
  return environment_.Parameters().ValueSourceOf(param);
}

auto UnitLowerer::DeclaresMembersOfTheScope(
    const slang::ast::Scope& block) const -> bool {
  return std::ranges::any_of(
      MembersOf(block), [&](const slang::ast::Symbol& member) {
        return IsStaticLocal(member) || IsWrittenConstant(member);
      });
}

auto UnitLowerer::IsWrittenConstant(const slang::ast::Symbol& member) const
    -> bool {
  const auto* constant = member.as_if<slang::ast::ParameterSymbol>();
  return member.kind == slang::ast::SymbolKind::TypeParameter ||
         (constant != nullptr && !HeldByEachObject(*constant));
}

auto UnitLowerer::IsStaticLocal(const slang::ast::Symbol& member) const
    -> bool {
  const auto* var = member.as_if<slang::ast::VariableSymbol>();
  const auto* constant = member.as_if<slang::ast::ParameterSymbol>();
  return (var != nullptr && HasStaticStorage(*var)) ||
         (constant != nullptr && HeldByEachObject(*constant));
}

auto UnitLowerer::HeldByEachObject(const slang::ast::ValueSymbol& param) const
    -> bool {
  switch (ValueSourceOf(param)) {
    case ParameterValueSource::kSettledAtElaboration:
      return false;
    case ParameterValueSource::kSuppliedAtConstruction:
    case ParameterValueSource::kComputedAtConstruction:
      return true;
  }
  throw InternalError(
      "UnitLowerer::HeldByEachObject: unknown ParameterValueSource");
}

auto UnitLowerer::TakeScopeDeclarations(const slang::ast::Scope& scope)
    -> ScopeDeclarations {
  DeclaredScope* declared = FindDeclaredScope(scope);
  if (declared == nullptr) return {};
  return std::move(declared->declarations);
}

auto UnitLowerer::LookupScopeFrame(const slang::ast::Scope& scope) const
    -> ScopeFrameId {
  const std::optional<ScopeFrameId> frame = FindScopeFrame(scope);
  if (!frame.has_value()) {
    throw InternalError(
        "UnitLowerer::LookupScopeFrame: a walk stands in or inside a scope "
        "only while the scope is declared");
  }
  return *frame;
}

auto UnitLowerer::DeclaringScopeChain(const slang::ast::Scope& scope) const
    -> std::vector<ScopeFrameId> {
  // Walking outward and reversing, rather than descending, because the walk
  // starts from the declaration and the enclosing chain is what slang already
  // holds. A scope with no open record is not a structural scope and
  // contributes no level, which is the same reading the declaration pass
  // applied when it chose which members to descend into.
  std::vector<ScopeFrameId> chain;
  for (const slang::ast::Scope* level = &scope; level != nullptr;
       level = level->asSymbol().getParentScope()) {
    if (const auto frame = FindScopeFrame(*level)) chain.push_back(*frame);
  }
  std::ranges::reverse(chain);
  return chain;
}

auto UnitLowerer::LaidOutByAnotherUnit(const slang::ast::Scope& scope) const
    -> bool {
  return &InstanceHolding(scope).body != &home_->asSymbol();
}

void UnitLowerer::MapStructuralDataObjectBinding(
    const slang::ast::ValueSymbol& var, ScopeFrameId home_frame,
    hir::StructuralDataObjectId local) {
  const auto home =
      std::ranges::find(declared_scopes_, home_frame, &DeclaredScope::frame);
  if (home == declared_scopes_.end()) {
    throw InternalError(
        "UnitLowerer::MapStructuralDataObjectBinding: a data object is bound "
        "in a scope a walk is lowering");
  }
  RecordOnce(home->data_object_bindings, &var, local, "a data object");
}

auto UnitLowerer::TakePublication(const slang::ast::Scope& scope)
    -> std::optional<hir::ScopePublication> {
  // A namespace roots no object, so no class lays out what it publishes;
  // another unit reaches its declarations by name (LRM 26.3).
  if (!hir::RootsAnObject(unit_.definition)) return std::nullopt;
  const ScopePublicationRecord& published = PublicationOf(scope);
  const auto unbound = [] [[noreturn]] (std::string_view what) {
    throw InternalError(
        std::format(
            "UnitLowerer::TakePublication: {} this unit published was given no "
            "identity by the time its scope finished lowering",
            what));
  };

  const auto stated = scope_classes_.find(published.class_path);
  if (stated == scope_classes_.end()) {
    throw InternalError(
        "UnitLowerer::TakePublication: the class a scope published is stated "
        "while the unit declares");
  }
  const std::size_t published_loops = stated->second.loops.size();
  const std::size_t published_choices = stated->second.choices.size();
  const hir::ScopeClassId scope_class =
      ScopeClassOf(unit_.name, stated->second.class_path);
  hir::ScopePublication publication{
      .scope_class = scope_class,
      .signature = stated->second,
      .members =
          base::Translation<hir::PublishedMemberId, hir::PublishedDecl>{
              published.members.size()},
      .loops =
          base::Translation<hir::PublishedLoopId, hir::GenerateId>{
              published_loops},
      .choices =
          base::Translation<hir::PublishedChoiceId, hir::GenerateId>{
              published_choices},
      .disable_targets =
          base::Translation<
              hir::PublishedDisableTargetId, hir::ProceduralScopeId>{
              published.disable_targets.size()},
      .callables = base::Translation<
          hir::PublishedCallableId, hir::PublishedCallableDecl>{
          published.callables.size()}};
  for (const ScopePublicationRecord::Member& member : published.members) {
    publication.members.Append(
        std::visit(
            Overloaded{
                [](const ScopePublicationRecord::DataObject& data)
                    -> hir::PublishedDecl { return data.id; },
                [&](const ScopePublicationRecord::CovergroupEvent& event)
                    -> hir::PublishedDecl {
                  const auto minted = covergroup_cache_.find(event.symbol);
                  if (minted == covergroup_cache_.end()) {
                    unbound("a covergroup's block event");
                  }
                  return hir::CovergroupBlockEvent{
                      .covergroup = minted->second};
                },
                [](const ScopePublicationRecord::Instance& instance)
                    -> hir::PublishedDecl { return instance.id; },
                [](const ScopePublicationRecord::InterfacePort& port)
                    -> hir::PublishedDecl { return port.id; },
                [](const ScopePublicationRecord::HandedScope& handed)
                    -> hir::PublishedDecl { return handed.id; },
                [](const ScopePublicationRecord::ClockingVariable& variable)
                    -> hir::PublishedDecl { return variable.id; }},
            member));
  }
  for (const ScopePublicationRecord::Construct& construct :
       published.generates) {
    std::visit(
        Overloaded{
            [&](const ScopePublicationRecord::Loop& loop) {
              publication.loops.Append(loop.id);
            },
            [&](const ScopePublicationRecord::Choice& choice) {
              publication.choices.Append(choice.id);
            }},
        construct);
  }
  for (const ScopePublicationRecord::DisableTarget& target :
       published.disable_targets) {
    publication.disable_targets.Append(LookupProceduralScope(*target.symbol));
  }
  for (const ScopePublicationRecord::Callable& callable : published.callables) {
    publication.callables.Append(
        std::visit(
            Overloaded{
                [](const ScopePublicationRecord::Subroutine& entered) {
                  return hir::PublishedCallableDecl{entered.id};
                },
                [](const ScopePublicationRecord::PortDefault& entered) {
                  return hir::PublishedCallableDecl{entered.id};
                },
                [](const ScopePublicationRecord::ViewRead& entered) {
                  return hir::PublishedCallableDecl{entered.id};
                },
                [](const ScopePublicationRecord::ArgumentDefault& entered) {
                  return hir::PublishedCallableDecl{entered.id};
                },
                [](const ScopePublicationRecord::ClockingExpression& entered) {
                  return hir::PublishedCallableDecl{entered.id};
                },
                [](const ScopePublicationRecord::ClockingLanding& landing) {
                  return hir::PublishedCallableDecl{landing.lands};
                }},
            callable));
  }
  return publication;
}

auto UnitLowerer::PublicationOf(const slang::ast::Scope& scope) const
    -> const ScopePublicationRecord& {
  const DeclaredScope* declared = FindDeclaredScope(scope);
  if (declared == nullptr) {
    throw InternalError(
        "UnitLowerer::PublicationOf: what a scope publishes is read while the "
        "scope is declared");
  }
  return declared->publication;
}

auto UnitLowerer::ClockingExpressionsOf(
    const slang::ast::ClockingBlockSymbol& block) const
    -> std::vector<const ScopePublicationRecord::ClockingExpression*> {
  const ScopePublicationRecord& published =
      PublicationOf(*block.getParentScope());
  const std::optional<hir::PublishedClockingBlockId> clocking =
      published.clockings.IdOf(&block);
  if (!clocking.has_value()) return {};
  const auto expression_at = [&](hir::PublishedCallableId id) {
    return &std::get<ScopePublicationRecord::ClockingExpression>(
        published.callables.Get(id));
  };
  std::vector<const ScopePublicationRecord::ClockingExpression*> of_block;
  for (const ScopePublicationRecord::ClockingEntry& event :
       published.clockings.Get(*clocking).events) {
    of_block.push_back(expression_at(event.operand));
    if (event.condition.has_value()) {
      of_block.push_back(expression_at(*event.condition));
    }
  }
  return of_block;
}

auto ScopePublicationRecord::BySymbol::operator()(const Member& member) const
    -> Key {
  return std::visit(
      [](const auto& entry) -> Key { return entry.symbol; }, member);
}

auto ScopePublicationRecord::ByHolder::operator()(
    const Callable& callable) const -> Key {
  return std::visit(
      Overloaded{
          [](const Subroutine& sub) -> Key { return sub.symbol; },
          [](const PortDefault& port) -> Key { return port.port; },
          [](const ViewRead& read) -> Key { return read.port; },
          [](const ArgumentDefault& argument) -> Key {
            return argument.formal;
          },
          [](const ClockingExpression&) -> Key { return nullptr; },
          [](const ClockingLanding&) -> Key { return nullptr; }},
      callable);
}

auto UnitLowerer::ReservedInterfacePort(
    const slang::ast::InterfacePortSymbol& port) const -> hir::InterfacePortId {
  const auto found = FindInDeclaredScopes(
      declared_scopes_, &DeclaredScope::interface_port_bindings, &port);
  if (!found.has_value()) {
    throw InternalError(
        "UnitLowerer::ReservedInterfacePort: the declaration pass reserves an "
        "identity for every interface port a scope declares");
  }
  return *found->second;
}

auto UnitLowerer::ReservedHandedScope(std::size_t position) const
    -> hir::InterfacePortId {
  const DeclaredScope* own = FindDeclaredScope(*scope_);
  if (own == nullptr) {
    throw InternalError(
        "UnitLowerer::ReservedHandedScope: a unit's own scope is declared "
        "while anything of it lowers");
  }
  return own->handed_scopes.at(position);
}

void UnitLowerer::DefineHandedScopes(
    const slang::ast::Scope& scope, hir::StructuralScope& into) const {
  const DeclaredScope* declared = FindDeclaredScope(scope);
  if (declared == nullptr) {
    throw InternalError(
        "UnitLowerer::DefineHandedScopes: a scope is declared before it is "
        "built");
  }
  for (std::size_t at = 0; at < declared->handed_scopes.size(); ++at) {
    into.interface_ports.Define(
        declared->handed_scopes[at],
        hir::InterfacePortDecl{.name = HandedScopeName(at), .array_dims = {}});
  }
}

auto UnitLowerer::ReservedDataObject(const slang::ast::ValueSymbol& declared)
    const -> hir::StructuralDataObjectId {
  const auto binding = LookupStructuralDataObjectBinding(declared);
  if (!binding.has_value()) {
    throw InternalError(
        "UnitLowerer::ReservedDataObject: the declaration pass reserves an "
        "identity for every variable and net a scope declares");
  }
  return binding->var_id;
}

auto UnitLowerer::LookupStructuralDataObjectBinding(
    const slang::ast::ValueSymbol& var) const
    -> std::optional<StructuralDataObjectBinding> {
  const auto found = FindInDeclaredScopes(
      declared_scopes_, &DeclaredScope::data_object_bindings, &var);
  if (!found.has_value()) return std::nullopt;
  return StructuralDataObjectBinding{
      .home_frame = found->first->frame, .var_id = *found->second};
}

auto UnitLowerer::FindEvaluator(const slang::ast::Expression& evaluated) const
    -> std::optional<hir::StructuralSubroutineId> {
  const auto found = FindInDeclaredScopes(
      declared_scopes_, &DeclaredScope::evaluator_bindings, &evaluated);
  if (!found.has_value()) return std::nullopt;
  return *found->second;
}

auto UnitLowerer::EvaluatorOf(const slang::ast::Expression& evaluated) const
    -> hir::StructuralSubroutineId {
  const std::optional<hir::StructuralSubroutineId> evaluator =
      FindEvaluator(evaluated);
  if (!evaluator.has_value()) {
    throw InternalError(
        "UnitLowerer::EvaluatorOf: an expression another unit asks for takes "
        "its identity with the unit's other structural declarations");
  }
  return *evaluator;
}

auto UnitLowerer::InternDeclaredType(const slang::ast::Symbol& holder)
    -> diag::Result<hir::TypeId> {
  const auto span = frontend::PointSpanOf(holder.location);
  if (const auto* declared = holder.as_if<slang::ast::PortSymbol>()) {
    return InternType(declared->getType(), span);
  }
  if (const auto* offered = holder.as_if<slang::ast::ModportPortSymbol>()) {
    return InternType(offered->getType(), span);
  }
  throw InternalError(
      "UnitLowerer::InternDeclaredType: only a port and a name a view offers "
      "declare a type here");
}

auto UnitLowerer::LookupSubroutineBinding(
    const slang::ast::SubroutineSymbol& sym) const
    -> std::optional<SubroutineBinding> {
  const auto found = FindInDeclaredScopes(
      declared_scopes_, &DeclaredScope::subroutine_bindings, &sym);
  if (!found.has_value()) return std::nullopt;
  return SubroutineBinding{
      .owner_frame = found->first->frame, .subroutine_id = *found->second};
}

auto UnitLowerer::LookupForeignImportScope(
    const slang::ast::SubroutineSymbol& sym) const
    -> std::optional<ScopeFrameId> {
  for (const DeclaredScope& open : std::views::reverse(declared_scopes_)) {
    if (open.foreign_imports.contains(&sym)) return open.frame;
  }
  return std::nullopt;
}

auto UnitLowerer::EnsureForeignImport(const slang::ast::SubroutineSymbol& sym)
    -> diag::Result<hir::ForeignImportId> {
  if (const auto it = foreign_import_bindings_.find(&sym);
      it != foreign_import_bindings_.end()) {
    return it->second;
  }
  auto decl_or = LowerForeignImport(*this, sym);
  if (!decl_or) return std::unexpected(std::move(decl_or.error()));
  // Declarations stating the same import -- one name for one C identifier,
  // whose signature LRM 35.5.4 requires every declaration of it to agree on --
  // are one import and not several. The record is therefore interned by what
  // it states rather than by which declaration stated it: two generate blocks
  // each declaring the same import is the ordinary case, and recording it
  // twice makes two blocks that state the same thing hold different ids for
  // it.
  const hir::ForeignImportId id =
      unit_.foreign_imports.Intern(*std::move(decl_or));
  foreign_import_bindings_.emplace(&sym, id);
  return id;
}

void UnitLowerer::MapPatternVar(
    const slang::ast::PatternVarSymbol& sym, hir::PatternId pattern) {
  const auto [_, inserted] = pattern_var_bindings_.emplace(&sym, pattern);
  if (!inserted) {
    throw InternalError(
        "UnitLowerer::MapPatternVar: pattern-bound identifier already mapped; "
        "its id indexes one body's arena, so a second mapping would silently "
        "redirect the first body's references");
  }
}

auto UnitLowerer::LookupPatternVar(const slang::ast::PatternVarSymbol& sym)
    const -> std::optional<hir::PatternId> {
  const auto it = pattern_var_bindings_.find(&sym);
  if (it == pattern_var_bindings_.end()) return std::nullopt;
  return it->second;
}

auto UnitLowerer::LookupOwnedChildBinding(const slang::ast::Symbol& child) const
    -> std::optional<OwnedChildBinding> {
  // A loop's block is a block of the loop's one construct (LRM 27.4).
  if (const slang::ast::Scope* holder = child.getParentScope()) {
    if (const auto* loop =
            holder->asSymbol().as_if<slang::ast::GenerateBlockArraySymbol>()) {
      const auto found = FindInDeclaredScopes(
          declared_scopes_, &DeclaredScope::loop_generate_bindings, loop);
      if (!found.has_value()) return std::nullopt;
      return OwnedChildBinding{
          .home_frame = found->first->frame,
          .child = DeclaredGenerateBlock{.generate = *found->second}};
    }
  }
  const auto found = FindInDeclaredScopes(
      declared_scopes_, &DeclaredScope::owned_child_bindings, &child);
  if (!found.has_value()) return std::nullopt;
  return OwnedChildBinding{
      .home_frame = found->first->frame, .child = *found->second};
}

auto UnitLowerer::GenerateIdOf(const slang::ast::Symbol& construct) const
    -> hir::GenerateId {
  const std::optional<OwnedChildBinding> binding =
      LookupOwnedChildBinding(construct);
  if (!binding.has_value()) {
    throw InternalError(
        "UnitLowerer::GenerateIdOf: a generate construct was given no "
        "identity by the declaration pass");
  }
  return std::visit(
      Overloaded{
          [](hir::InstanceMemberId) -> hir::GenerateId {
            throw InternalError(
                "UnitLowerer::GenerateIdOf: a generate construct was given an "
                "instance's identity");
          },
          [](DeclaredGenerateBlock block) { return block.generate; }},
      binding->child);
}

auto UnitLowerer::GenerateIdOf(
    const slang::ast::GenerateBlockArraySymbol& loop) const -> hir::GenerateId {
  const auto found = FindInDeclaredScopes(
      declared_scopes_, &DeclaredScope::loop_generate_bindings, &loop);
  if (!found.has_value()) {
    throw InternalError(
        "UnitLowerer::GenerateIdOf: a loop generate was given no identity by "
        "the declaration pass");
  }
  return *found->second;
}

auto UnitLowerer::InstanceMemberIdOf(const slang::ast::Symbol& instance) const
    -> hir::InstanceMemberId {
  const auto found = FindInDeclaredScopes(
      declared_scopes_, &DeclaredScope::owned_child_bindings, &instance);
  const auto* id = found.has_value()
                       ? std::get_if<hir::InstanceMemberId>(found->second)
                       : nullptr;
  if (id == nullptr) {
    throw InternalError(
        "UnitLowerer::InstanceMemberIdOf: an instance was given no instance "
        "identity by the declaration pass");
  }
  return *id;
}

auto UnitLowerer::InferredProcedureClock(const slang::ast::Symbol& containing)
    const -> const slang::ast::TimingControl* {
  const auto* proc = containing.as_if<slang::ast::ProceduralBlockSymbol>();
  if (proc == nullptr) {
    return nullptr;
  }
  return Sensitivity().AnalyzeProcedureClock(*proc);
}

auto UnitLowerer::LookupProcessBinding(
    const slang::ast::ProceduralBlockSymbol& proc) const
    -> std::optional<hir::ProcessId> {
  const auto found = FindInDeclaredScopes(
      declared_scopes_, &DeclaredScope::process_bindings, &proc);
  if (!found.has_value()) return std::nullopt;
  return *found->second;
}

void UnitLowerer::DeclareProceduralScope(
    const slang::ast::Symbol& symbol, const slang::ast::Scope& owner,
    hir::ProceduralScopeId scope) {
  if (DeclaredScope* structural = FindDeclaredScope(owner)) {
    RecordOnce(
        structural->procedural_scope_bindings, &symbol, scope,
        "a procedural scope");
    return;
  }
  RecordOnce(
      class_procedural_scopes_, &symbol,
      MintedProceduralScope{.owner = &owner, .scope = scope},
      "a class's procedural scope");
}

auto UnitLowerer::LookupProceduralScope(const slang::ast::Symbol& symbol) const
    -> hir::ProceduralScopeId {
  const std::optional<MintedProceduralScope> minted =
      LookupMintedProceduralScope(symbol);
  if (!minted.has_value()) {
    throw InternalError(
        "UnitLowerer::LookupProceduralScope: a procedural scope was not "
        "declared before its body lowered");
  }
  return minted->scope;
}

auto UnitLowerer::LookupMintedProceduralScope(const slang::ast::Symbol& symbol)
    const -> std::optional<MintedProceduralScope> {
  if (const auto found = FindInDeclaredScopes(
          declared_scopes_, &DeclaredScope::procedural_scope_bindings,
          &symbol)) {
    return MintedProceduralScope{
        .owner = found->first->scope, .scope = *found->second};
  }
  const auto minted = class_procedural_scopes_.find(&symbol);
  if (minted == class_procedural_scopes_.end()) return std::nullopt;
  return minted->second;
}

namespace {

// The subroutine body a scope member declares, or nothing when it declares
// none. A scope holds the subroutine itself where the source wrote the body
// inline, and holds a prototype where the source put the body outside the class
// (LRM 8.24) -- one declaration, reached two ways. Three members declare no
// body at all: a pure virtual method (LRM 8.21) is a signature and nothing
// else, and a DPI-C import (LRM 35.4) and a compiler-generated class built-in
// (the randomize family, LRM 18.6) are provided rather than lowered from
// source.
auto DeclaredSubroutineBody(const slang::ast::Symbol& member)
    -> const slang::ast::SubroutineSymbol* {
  if (member.kind == slang::ast::SymbolKind::MethodPrototype) {
    const auto& proto = member.as<slang::ast::MethodPrototypeSymbol>();
    return proto.flags.has(slang::ast::MethodFlags::Pure)
               ? nullptr
               : proto.getSubroutine();
  }
  if (member.kind != slang::ast::SymbolKind::Subroutine) {
    return nullptr;
  }
  const auto& sub = member.as<slang::ast::SubroutineSymbol>();
  const bool provided =
      sub.flags.has(slang::ast::MethodFlags::DPIImport) || IsBuiltInMethod(sub);
  return provided ? nullptr : &sub;
}

// What one member of a declaration scope gives this pass: the symbol whose
// procedural-scope identity is minted now, and the scope the walk continues
// into. The two are independent questions and all four answers occur -- a
// subroutine gives both, an unnamed block only a scope to walk, a procedural
// block only an identity, and a variable or a type neither -- so they are
// answered as data rather than decided inside a branch that then acts.
struct ScopeContribution {
  const slang::ast::Symbol* minted = nullptr;
  const slang::ast::Scope* walked = nullptr;
  std::span<const slang::ast::StatementBlockSymbol* const> blocks = {};
};

auto ContributionOf(const slang::ast::Symbol& member, const UnitLowerer& owner)
    -> ScopeContribution {
  if (const auto* body = DeclaredSubroutineBody(member); body != nullptr) {
    return {.minted = body, .walked = body};
  }
  // A constraint block is a scope the source named (LRM 18.5), and the loop
  // variables of a `foreach` in it live in it (LRM 18.5.7).
  if (member.kind == slang::ast::SymbolKind::ConstraintBlock) {
    const auto& block = member.as<slang::ast::ConstraintBlockSymbol>();
    return {.minted = &member, .walked = &block};
  }
  if (member.kind == slang::ast::SymbolKind::ProceduralBlock) {
    const auto& proc = member.as<slang::ast::ProceduralBlockSymbol>();
    // A statement label creates a named block around the statement it labels
    // (LRM 16.3), and the front end lists that block beside the process rather
    // than inside it, so the process contributes its blocks.
    return {.minted = &member, .blocks = proc.getBlocks()};
  }
  if (member.kind == slang::ast::SymbolKind::StatementBlock) {
    const auto& block = member.as<slang::ast::StatementBlockSymbol>();
    // A block needs an identity before the bodies lower where something other
    // than its own body names it: a name from elsewhere, which reaches only a
    // block the source named, or a static variable or a constant written in
    // it, which the scope declares as written there. A block slang recorded
    // for its own reasons -- the implicit scope a pattern arm's bindings live
    // in, the one a loop's control variables live in -- is reached only by the
    // walk that lowers it, which mints its identity there.
    const bool named_ahead =
        !block.name.empty() || owner.DeclaresMembersOfTheScope(block);
    return {.minted = named_ahead ? &member : nullptr, .walked = &block};
  }
  // An anonymous program opens no scope, so its subroutines are this scope's
  // (LRM 24.6).
  if (member.kind == slang::ast::SymbolKind::AnonymousProgram) {
    return {.walked = &member.as<slang::ast::AnonymousProgramSymbol>()};
  }
  return {};
}

}  // namespace

void DeclareProceduralScopes(
    const slang::ast::Scope& declaring, const slang::ast::Scope& walked,
    UnitLowerer& owner,
    base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>& scopes) {
  // A process's own blocks are listed beside it here as well, so the pass
  // gathers them first and then leaves them to the process that answers for
  // them; reaching one from this loop as well would mint it a second identity,
  // and nothing would go on to fill that one.
  std::unordered_set<const slang::ast::Symbol*> process_blocks;
  for (const auto& member : owner.OwnMembersOf(walked)) {
    if (member.kind != slang::ast::SymbolKind::ProceduralBlock) {
      continue;
    }
    for (const auto* block :
         member.as<slang::ast::ProceduralBlockSymbol>().getBlocks()) {
      process_blocks.insert(block);
    }
  }
  for (const auto& member : owner.OwnMembersOf(walked)) {
    // Slang lists a base class's members in the derived class's member list
    // too (LRM 8.13 inheritance), and this pass mints for one declaration
    // scope: a member declared elsewhere is that declaration's own to mint,
    // and minting a second identity for it would leave one of them unfilled,
    // as would minting one for a member another unit holds, which is why the
    // pass reads only what this unit holds.
    if (member.getParentScope() != &walked ||
        process_blocks.contains(&member)) {
      continue;
    }
    const ScopeContribution contribution = ContributionOf(member, owner);
    if (contribution.minted != nullptr) {
      owner.DeclareProceduralScope(
          *contribution.minted, declaring, scopes.Declare());
    }
    for (const auto* block : contribution.blocks) {
      const ScopeContribution owned = ContributionOf(*block, owner);
      if (owned.minted != nullptr) {
        owner.DeclareProceduralScope(
            *owned.minted, declaring, scopes.Declare());
      }
      DeclareProceduralScopes(declaring, *block, owner, scopes);
    }
    if (contribution.walked != nullptr) {
      DeclareProceduralScopes(declaring, *contribution.walked, owner, scopes);
    }
  }
}

}  // namespace lyra::lowering::ast_to_hir
