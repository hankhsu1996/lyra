#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <expected>
#include <format>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/field_id.hpp"
#include "lyra/hir/foreign_export.hpp"
#include "lyra/hir/foreign_import.hpp"
#include "lyra/hir/foreign_import_id.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/randomization_hook.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/static_property_id.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/class_code.hpp"
#include "lyra/lowering/hir_to_mir/class_decl_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/class_definition.hpp"
#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/declared_initial_value.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/design_root_inputs.hpp"
#include "lyra/lowering/hir_to_mir/equivalence_identity.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/dpi_call.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/queue_bounds.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/sampled_history.hpp"
#include "lyra/lowering/hir_to_mir/scope_table.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_bring_up.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_body_ordinal.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/bring_up_entry.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/static_property_id.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/visit.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Whether `signature` is what a generate block published: a block keeps the
// scope that built it (LRM 27.3), which a unit's own scope does not.
auto IsPublishedBlock(const hir::ScopeClassSignature& signature) -> bool {
  return !signature.class_path.data.empty() &&
         std::holds_alternative<support::GenerateBlockStep>(
             signature.class_path.data.back());
}

// The handle a member holds on each object it stands for. A handle reaches one
// object, so where the member stands for several the multiplicity stays outside
// it: a sequence of handles, never one handle on the sequence.
auto BorrowedObjectHandles(const mir::TypePool& types, mir::TypeId value_type)
    -> mir::TypeId {
  if (types.Get(value_type).IsDeclaredBy(support::LibraryDecl::kSequence)) {
    return mir::SequenceOf(
        types,
        BorrowedObjectHandles(
            types, mir::SequenceElementType(types, value_type)),
        1);
  }
  return types.Intern(
      mir::Type{mir::PointerType{
          .pointee = value_type,
          .ownership = mir::PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kMutable}});
}

// A body is a tree of blocks -- a predicate that declares identifiers (LRM
// 12.6.3) puts the arms it guards in one of its own -- so what the body reads
// is the union over the whole tree, gathered here as the walk descends.
void GatherUnitsReadBy(
    const mir::CompilationUnit& unit, const mir::Block& body,
    std::unordered_set<std::string>& units) {
  mir::VisitExprs(body, [&](mir::ExprId, const mir::Expr& expr) {
    const auto* reference = std::get_if<mir::ReferenceExpr>(&expr.data);
    if (reference == nullptr) {
      return;
    }
    if (const auto* ref =
            std::get_if<mir::StaticVariableRef>(&reference->target)) {
      if (const std::optional<std::string>& defining =
              unit.static_variables.Get(ref->variable).defining_unit) {
        units.emplace(*defining);
      }
    }
    if (const auto* ref =
            std::get_if<mir::StaticPropertyRef>(&reference->target)) {
      if (const std::optional<std::string>& defining =
              unit.GetClass(ref->owner).defining_unit) {
        units.emplace(*defining);
      }
    }
  });
  for (const mir::BlockId id : body.child_scopes.Ids()) {
    GatherUnitsReadBy(unit, body.child_scopes.Get(id), units);
  }
}

// The other units whose namespace-owned cells `body` reads -- a variable of the
// namespace itself, or one of its classes' type-associated cells, the two being
// one kind of storage differing in how far the name is qualified. Each named
// once and in name order, because what is done with the answer is emitting a
// call per unit and a design compiles to the same program each time.
auto UnitsReadBy(const mir::CompilationUnit& unit, const mir::Block& body)
    -> std::vector<std::string> {
  std::unordered_set<std::string> gathered;
  GatherUnitsReadBy(unit, body, gathered);
  std::vector<std::string> units(gathered.begin(), gathered.end());
  std::ranges::sort(units);
  return units;
}

// Brings the cells the unit's namespace owns directly up in the two bodies the
// design root runs at time zero: `install_frame` receives each cell's declared
// representation and default, and `value_frame` each LRM 10.5 value
// initializer. What this covers is the namespace's own -- its variables (LRM
// 26.2), those its subroutines write among them, and the cells the compiler
// keeps for its bodies, one program-global cell each; the cells the unit's
// classes own join the same two bodies from the class lowering. The design
// root installs every unit before initializing any, so a value initializer
// always reaches installed storage. Neither this unit's cells nor another's sit
// on an instance, so an initializer here lowers with no enclosing scope and no
// receiver: a sibling cell is this unit's own, and another unit's is the cell
// declared here for it.
auto PopulateNamespaceOwnStorage(
    UnitLowerer& unit_lowerer, const hir::StructuralScope& scope,
    const base::Translation<hir::StructuralSubroutineId, StaticCellBindings>&
        subroutine_statics,
    const DeclaredScopes& scopes, const WalkFrame& install_frame,
    const WalkFrame& value_frame) -> diag::Result<void> {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder install_block = install_frame.Builder();
  mir::Builder value_block = value_frame.Builder();

  // An initializer names what its namespace declares as members of it, so it
  // counts its hops from no scope. None of its sampled value functions keeps a
  // piece of an operand.
  const KeptHistories none_kept;
  ExprLowerer expr_lowerer(unit_lowerer, nullptr, scope.code, none_kept);

  const auto make_cell = [&](mir::Builder block, mir::StaticVariableId variable,
                             mir::TypeId cell_type) -> mir::ExprId {
    return block.Add(
        mir::Expr{
            .data =
                mir::ReferenceExpr{
                    .target = mir::StaticVariableRef{.variable = variable}},
            .type = cell_type});
  };

  // Every variable the namespace keeps has its cell before any initializer
  // lowers, since an initializer may call a subroutine declared after it (LRM
  // 13.7), and a name through one may reach that subroutine's statics;
  // each comes up in the install body with its declared representation and
  // default, and then in the value body by the user initializer (LRM 10.5),
  // which writes through the cell and reports the scope it was written in (LRM
  // 21.2.1.5).
  const hir::CompilationUnit& hir_unit = unit_lowerer.Hir();
  const hir::NamespaceDefinition& defined = *hir_unit.namespace_definition;
  const hir::NamespaceId own = defined.entry;
  const hir::NamespaceDeclaration& declared =
      hir_unit.namespaces.Declaration(own);
  for (const hir::NamespaceVariableId id : defined.variables.Ids()) {
    const hir::NamespaceValueRef ref{.owner = own, .variable = id};
    const mir::TypeId cell_type = unit_lowerer.NamespaceCellType(ref);
    if (!unit.types.Get(cell_type).IsDeclaredBy(support::LibraryDecl::kCell)) {
      return diag::Fail(
          diag::DiagCode::kUnsupportedExpressionForm,
          "a package variable of this type is not yet supported");
    }
    const mir::StaticVariableId variable = unit.static_variables.Add(
        mir::StaticVariableDecl{
            .type = cell_type, .defining_unit = std::nullopt});
    unit.named_static_variables.push_back(
        mir::NamedStaticVariable{
            .name = declared.variables.Get(id).name, .variable = variable});
    unit_lowerer.DefineOwnNamespaceMember(ref, variable);
  }
  for (const hir::NamespaceVariableId id : defined.variables.Ids()) {
    const hir::NamespaceValueRef ref{.owner = own, .variable = id};
    const mir::StaticVariableId variable = unit_lowerer.NamespaceVariable(ref);
    const mir::TypeId cell_type = unit_lowerer.NamespaceCellType(ref);
    const mir::ExprId prototype = BuildDeclaredInitialValue(
        unit_lowerer, install_frame, declared.variables.Get(id).type);
    install_block.AppendStmt(
        mir::ExprStmt{
            .expr = install_block.Add(
                mir::MakeCapabilityInstallCallExpr(
                    make_cell(install_block, variable, cell_type), prototype,
                    support::BuiltinFn::kInitialize,
                    unit.builtins.void_type))});
    // A variable the namespace's own scope declares is written there; a
    // static of one of its subroutines is written in that subroutine (LRM
    // 21.2.1.5).
    const hir::StructuralDataObjectDecl& object =
        scope.structural_data_objects.Get(defined.variables.Get(id));
    const auto* as_variable =
        std::get_if<hir::StructuralVariableDecl>(&object.kind);
    // A package declares no ports, so nothing here stands for storage another
    // scope owns; a net is the only other kind a package-scope declaration
    // reaches this as.
    if (as_variable == nullptr) {
      return diag::Fail(
          diag::DiagCode::kUnsupportedExpressionForm,
          "a net declared in a package is not yet supported");
    }
    if (!as_variable->initializer.has_value()) continue;
    auto value_or = expr_lowerer.LowerExpr(
        scope.code.exprs.Get(*as_variable->initializer),
        LexicalScopeFrame(value_frame, scopes, object));
    if (!value_or) return std::unexpected(std::move(value_or.error()));
    const mir::ExprId value_id = value_block.Add(*std::move(value_or));
    value_block.AppendStmt(
        mir::ExprStmt{
            .expr = value_block.Add(BuildStoreExpr(
                unit, value_block,
                AccessPath{
                    .owner = make_cell(value_block, variable, cell_type),
                    .descent = {}},
                value_id))});
  }

  // What else a package subroutine keeps past one call -- the control an
  // assertion control task selects -- comes up in the same two bodies.
  for (const hir::StructuralSubroutineId id :
       scope.structural_subroutines.Ids()) {
    const hir::SubroutineDecl& src = scope.structural_subroutines.Get(id);
    const diag::FailureContext at(src.span);
    const StaticCellBindings& statics = subroutine_statics.Get(id);
    ProcessLowerer body_lowerer(
        unit_lowerer, nullptr, src.body, std::nullopt,
        WalkFrame{}.WithScopeName(unit_lowerer.Hir().fixed_name), scopes,
        statics);
    for (const StaticCellBinding& binding : statics) {
      BringUpStaticCell(
          body_lowerer, src.body,
          StorageBringUp{
              .construct = install_frame,
              .resolve = install_frame,
              .value = value_frame},
          binding);
    }
  }

  return {};
}

// A namespace's initializers run exactly once, and whichever call reaches them
// first is the one that runs them: the design's bring-up reaches every
// namespace, and a namespace whose own initializers read another's cells
// reaches that one ahead of its own (LRM 26.2 / 10.5). Taking the claim before
// descending is what makes running once true and what ends a cycle among them.
// The order LRM 26.2 leaves open is therefore these calls executed.
//
// A read reaches another unit's cell, so that unit is already one this one
// references; the call it adds here names no declaration the target did not
// publish.
void GuardNamespaceInitialization(
    mir::CompilationUnit& unit, mir::CallableCode& code,
    std::span<const std::string> reads) {
  mir::Block outer;
  mir::Builder outer_builder(outer, source::SpanId{});
  const mir::ExprId name =
      outer_builder.Add(mir::MakeStringLiteral(unit, unit.name));
  const mir::ExprId claimed = outer_builder.Add(
      mir::MakeRuntimeCall(
          unit, outer_builder,
          mir::Direct{.target = support::BuiltinFn::kClaimNamespaceInitialize},
          {name}, unit.builtins.machine_int64));
  const mir::ExprId took_it = outer_builder.Add(
      mir::MakeBinary(
          unit, outer, mir::BinaryOp::kInequality, claimed,
          mir::BuildMachineIntLiteral(unit, outer_builder, 0),
          unit.builtins.machine_bool));

  mir::Block bring_up;
  mir::Builder bring_up_builder(bring_up, source::SpanId{});
  for (const std::string& read : reads) {
    bring_up_builder.AppendStmt(
        mir::ExprStmt{
            .expr = bring_up_builder.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target =
                            mir::ExternalBringUpTarget{
                                .unit_name = read,
                                .entry =
                                    mir::BringUpEntry::kInitializeStorage}},
                    {}, unit.builtins.void_type))});
  }
  const mir::BlockId initializers =
      bring_up_builder.AddScope(std::move(code.Body()));
  bring_up_builder.AppendStmt(mir::BlockStmt{.scope = initializers});

  const mir::BlockId bring_up_id = outer_builder.AddScope(std::move(bring_up));
  outer_builder.AppendStmt(
      mir::IfStmt{
          .condition = took_it,
          .then_scope = bring_up_id,
          .else_scope = std::nullopt});
  code.Body() = std::move(outer);
}

// Publishes the three bodies the design root calls. Every namespace unit
// publishes all three entries. One that owns no cell publishes a body that
// installs none, one that initializes none and one that activates none -- zero
// declarations is a count, not another kind of unit -- so the design root calls
// each without first finding out what this one supplied. What the value body
// reads of other units is read off the initializers before the extent is
// wrapped around them, and becomes calls that body makes.
//
// Where the unit is an object of the run (`described`), installing its
// storage is where the design brings it up, so the install body ends handing
// the library what the unit holds of what it states of itself, read through
// the cells just installed.
void PublishNamespaceStorageBringUp(
    UnitLowerer& unit_lowerer, mir::CompilationUnit& unit,
    mir::CallableCode install_code, mir::CallableCode value_code,
    mir::CallableCode activate_code,
    std::optional<mir::ScopeDeclarations> described, source::SpanId span) {
  const std::vector<std::string> reads = UnitsReadBy(unit, value_code.Body());
  WrapInNamespaceStaticInitExtent(unit_lowerer, value_code.Body());
  GuardNamespaceInitialization(unit, value_code, reads);

  const mir::CallableId install_storage = unit.TakeNamespaceCallable();
  const mir::CallableId initialize_storage = unit.TakeNamespaceCallable();
  const mir::CallableId activate = unit.TakeNamespaceCallable();
  const bool registers = described.has_value();
  unit.content = mir::BroughtUpNamespace{
      .install_storage = install_storage,
      .initialize_storage = initialize_storage,
      .activate = activate,
      .scope_declarations = std::move(described)};
  if (registers) {
    DefineNamespaceDeclarations(unit);
    mir::Builder install(install_code.Body(), span);
    const mir::ExprId info =
        BuildNamespaceDeclarationsRead(unit, install, unit.name);
    install.AppendStmt(
        mir::ExprStmt{
            .expr = install.Add(BuildBuiltinMethodCall(
                unit, install, support::BuiltinFn::kRegisterNamespace,
                std::nullopt, {info}, unit.builtins.void_type))});
  }
  unit.StateCallable(install_storage, std::move(install_code));
  unit.StateCallable(initialize_storage, std::move(value_code));
  unit.StateCallable(activate, std::move(activate_code));
}

// Publishes the one body that makes an object of this unit. A unit that
// instantiates this one read what this one published, which states what may
// be reached and never how much storage an object takes -- so it asks here
// instead of making one, and the construction it would otherwise have written
// sits on the side that knows the answer. The party that builds the design's
// tops asks the same way, having no more than any other referrer.
//
// Beside where the object hangs, it takes the construction table the object
// is built with -- handed in by whoever asks, unless `table` says the unit
// states its own -- and the values an instance is handed at construction, and
// passes them on. It stands where the unit's design element is declared, at
// `declared_at`.
//
// What it makes is the class that realizes the object; what it answers with is
// the scope every object of the design is, since whoever asks holds what it
// builds as that and reaches into it only as the class its own environment
// knows the object to be.
auto PublishObjectEntry(
    mir::CompilationUnit& unit, source::SpanId declared_at, mir::ClassId root,
    std::span<const ConstructionValue> handed,
    const ConstructionTableSource& table) -> mir::CallableId {
  const mir::TypeId object =
      unit.types.Intern(mir::Type{mir::ObjectType{.of = root}});
  const mir::TypeId made = mir::BoxOf(unit.types, object);
  const mir::TypeId owning = mir::ScopeBox(unit.types);

  mir::CallableCode code = mir::CallableCode::Defined(declared_at);
  const mir::TypeId table_type = mir::ConstructionTablePointer(unit.types);
  const mir::LocalId parent = code.AddLocal(unit.builtins.scope_ptr);
  const mir::LocalId segment = code.AddLocal(unit.builtins.hierarchy_segment);
  code.params = {parent, segment};
  code.result_type = owning;

  mir::Builder body(code.Body(), source::SpanId{});
  std::vector<mir::ExprId> arguments{
      body.ReadLocal(parent, unit.builtins.scope_ptr),
      body.ReadLocal(segment, unit.builtins.hierarchy_segment),
      std::visit(
          Overloaded{
              [&](const ConstructionTableSupplied&) {
                const mir::LocalId handed_in = code.AddLocal(table_type);
                code.params.push_back(handed_in);
                return body.ReadLocal(handed_in, table_type);
              },
              [&](const mir::ConstantRef& own) {
                return body.Add(
                    mir::MakeAddressOfExpr(
                        body.Add(
                            mir::Expr{
                                .data = mir::ReferenceExpr{.target = own},
                                .type = mir::LibraryTypeOf(
                                    unit.types,
                                    support::LibraryDecl::kConstructionTable)}),
                        table_type));
              }},
          table)};
  for (const ConstructionValue& value : handed) {
    const mir::LocalId param = code.AddLocal(value.type);
    code.params.push_back(param);
    arguments.push_back(body.ReadLocal(param, value.type));
  }
  const mir::ExprId built = body.Add(
      mir::MakeNewExpr(
          body.Add(
              mir::MakeObjectConstructionExpr(object, std::move(arguments))),
          made));
  body.AppendStmt(mir::ReturnStmt{.value = ObjectAs(body, built, owning)});

  return unit.AddNamespaceCallable(std::move(code));
}

}  // namespace

auto UnitLowerer::MemberCellType(
    mir::TypeId value_type, const hir::PublishedStorage& storage) const
    -> mir::TypeId {
  return std::visit(
      Overloaded{
          [&](const hir::VariableStorage&) {
            return mir::ObservableCellOf(unit_.types, value_type);
          },
          // The storage a variable takes, over-provisioned only by what
          // nothing ever waits on.
          [&](const hir::ConstantStorage&) {
            return mir::ObservableCellOf(unit_.types, value_type);
          },
          // A net whose net type resolves its drivers resolves them by
          // position; any other is a net with no resolution function, which
          // its one driver gives whole (LRM 6.6.7).
          [&](const hir::NetStorage& net) {
            return mir::LibraryTypeOf(
                unit_.types,
                net.declaration.resolved ? support::LibraryDecl::kResolvedNet
                                         : support::LibraryDecl::kUnresolvedNet,
                value_type);
          },
          // Mutable because an assignment computing its value writes it.
          [&](const hir::DrivenVariableStorage&) {
            return mir::VariableReferenceTo(
                unit_.types, support::LibraryDecl::kDrivenVariable, value_type,
                support::Mutability::kMutable);
          },
          [&](const hir::ReferenceStorage& reference) {
            const auto mutability = [&] {
              switch (reference.binding) {
                case hir::ReferenceBinding::kRef:
                  return support::Mutability::kMutable;
                case hir::ReferenceBinding::kConstRef:
                  return support::Mutability::kReadOnly;
              }
              throw InternalError("MemberCellType: unknown reference binding");
            }();
            return mir::VariableReferenceTo(
                unit_.types, support::LibraryDecl::kReferenceWrapper,
                value_type, mutability);
          },
          [&](const hir::BorrowedObjectStorage&) {
            return BorrowedObjectHandles(unit_.types, value_type);
          }},
      storage);
}

auto UnitLowerer::ScopeClassIdentity(hir::ScopeClassId hir_id) const
    -> mir::ClassId {
  const auto it = scope_class_translations_.find(hir_id);
  if (it == scope_class_translations_.end()) {
    throw InternalError(
        "UnitLowerer::ScopeClassIdentity: a scope class this unit names took "
        "no identity before types translated -- please report this as a bug");
  }
  return it->second;
}

auto UnitLowerer::UnitObjectType(hir::ScopeClassId hir_id) const
    -> mir::TypeId {
  return unit_.types.Intern(
      mir::Type{mir::ObjectType{.of = ScopeClassIdentity(hir_id)}});
}

auto UnitLowerer::SettlePublishedScope(
    mir::ClassId published, const hir::ScopeClassSignature& signature)
    -> const PublishedScopeLayout& {
  if (const auto settled = published_scopes_.find(published);
      settled != published_scopes_.end()) {
    return settled->second.layout.published;
  }
  ClassShape shape;
  shape.identity = signature.class_path;
  shape.base = mir::ClassRef{mir::ObjectTreeRootRef{}};
  shape.self_pointer_type = SelfPointerTo(published);
  // A class realizing the scope constructs this one first, whichever is
  // lowered first.
  unit_.TakeClassConstructor(published);
  // Each published subroutine is a virtual method it introduces, its identity
  // taken here at the position the signature gave the subroutine, so a body
  // reaching another instance of this unit calls it by position before any
  // class realizing the scope is built. Which body runs is the answer of the
  // class the object is, which it carries.
  const auto introduce_pure = [&](mir::CallableId method) {
    unit_.StateDispatchRole(
        method, mir::IntroducesVirtualSlot{.is_pure = true});
  };
  base::Translation<hir::PublishedCallableId, PublishedSubroutine> subroutines{
      signature.callables.size()};
  for (const hir::ScopeCallable& listed : signature.callables) {
    const hir::SubroutinePrototype& callable = listed.prototype;
    introduce_pure(unit_.TakeClassCallable(published));
    subroutines.Append(
        PublishedSubroutine{
            .name = callable.name,
            .prototype =
                PrototypeOf(*this, callable, shape.self_pointer_type)});
  }

  // Then the method a definer hands each subroutine the scope leaves to a
  // connected module to, at the position every reader of the signature gives
  // it, since each of those calls it.
  DeclareExternBindings(published, std::nullopt, signature);
  for (const ExternBinding& binding : ExternBindingsOf(published)) {
    introduce_pure(binding.bind);
  }

  // Then one virtual method per operation of each class the unit declares in
  // the scope, which each body realizing the scope answers with the code it
  // compiled for it: the constructor of a class that has one, every method the
  // declaration does not leave pure (LRM 8.21), what `randomize()` and a
  // shallow copy ask of the class (LRM 18.6, 8.12), the form a waited
  // evaluation calls of each function (LRM 9.4.2), the form a constant function
  // call runs of each static method one may call (LRM 13.4.3), and the
  // completing of each run-time class of it and the giving of its static
  // properties their declared values (LRM 6.22, 10.5). Which there are and what
  // each takes are read off the declarations, so a body whose construction
  // built none of the scope states them alike.
  std::vector<ClassCodeSlot> class_code;
  const auto introduce = [&](const support::DefPath& path,
                             mir::CallableId operation_of,
                             std::string_view operation,
                             const mir::CallableCode& code) {
    const mir::CallableId method = unit_.TakeClassCallable(published);
    introduce_pure(method);
    class_code.push_back(
        ClassCodeSlot{
            .operation_of = operation_of,
            .slot = method,
            .name =
                std::format("{} {}", support::DefPathIdentity(path), operation),
            .operation = code});
  };
  for (const hir::ClassId hir_class : InstanceClassesOf(signature.class_path)) {
    const hir::ClassDeclaration& declared =
        hir_->classes.Declaration(hir_class);
    const mir::ClassId cls = ClassIdentity(hir_class);
    const support::DefPath& path = hir_->classes.PathOf(hir_class);
    if (declared.constructor.has_value()) {
      introduce(
          path, ClassConstructor(cls), "new",
          ClassConstructorPrototype(*this, hir_class));
    }
    for (const hir::MethodId method : declared.methods.Ids()) {
      const hir::DeclaredMethod& m = declared.methods.Get(method);
      if (hir::IsLeftAbstract(m.dispatch)) continue;
      introduce(
          path, ClassMethodCallable(cls, method), m.prototype.name,
          ClassMethodPrototype(*this, hir_class, method));
    }
    const ClassCallables& callables = ClassCallablesOf(hir_class);
    if (callables.hooks.has_value()) {
      for (const auto& [body, callback] : callables.hooks->Callbacks()) {
        introduce(
            path, body,
            std::format("hook {}", support::LibraryCallbackName(callback)),
            ClassHookPrototype(*this, hir_class, callback));
      }
      introduce(
          path, callables.hooks->copy_assignment, "copy assignment",
          ClassCopyAssignmentPrototype(unit_, SelfPointerTo(cls)));
    }
    for (const auto& [method, form] : callables.reporting_forms) {
      const std::string operation = std::format(
          "{} reporting", declared.methods.Get(method).prototype.name);
      const mir::CallableCode prototype =
          ClassMethodPrototype(*this, hir_class, method);
      introduce(path, form, operation, prototype);
    }
    for (const auto& [method, form] : callables.constant_forms) {
      introduce(
          path, form,
          std::format(
              "{} constant", declared.methods.Get(method).prototype.name),
          ClassMethodPrototype(*this, hir_class, method));
    }
    if (callables.link.has_value()) {
      introduce(
          path, *callables.link, "link", RunTimeClassOperationPrototype(unit_));
    }
    if (callables.initialize.has_value()) {
      introduce(
          path, *callables.initialize, "initialize",
          RunTimeClassOperationPrototype(unit_));
    }
  }
  // A covergroup's class has four operations besides its constructor and the
  // recording of its instance, each the code of the scope declaring it.
  for (const hir::CovergroupId covergroup :
       InstanceCovergroupsOf(signature.class_path)) {
    const mir::ClassId cls = CovergroupClassIdentity(covergroup);
    const support::DefPath& path = hir_->covergroups.PathOf(covergroup);
    const auto operation = [&](mir::CallableId operation_of,
                               std::string_view name) {
      introduce(
          path, operation_of, name,
          CovergroupOperationPrototype(*this, covergroup, operation_of));
    };
    introduce(
        path, DeclaringInstanceRecorderOf(cls), "record instance",
        ClassDeclaringInstanceRecorderPrototype(
            unit_, SelfPointerTo(cls), unit_.builtins.scope_ptr));
    operation(ClassConstructor(cls), "new");
    for (const CovergroupOperation& made : CovergroupOperations()) {
      operation(ClassCallableAt(cls, made.position), made.name);
    }
  }

  std::vector<mir::FieldId> slots;
  std::vector<mir::TypeId> field_types;
  for (PublishedField& field : PublishedFieldsOf(signature)) {
    field_types.push_back(field.type);
    slots.push_back(
        field.name.has_value()
            ? shape.AddNamedField(*std::move(field.name), field.type)
            : shape.AddField(field.type));
  }
  DefineClassShape(published, std::move(shape));
  const auto settled = published_scopes_.emplace(
      published, PublishedScope{
                     .layout =
                         ScopeClassLayout{
                             .cls = published,
                             .field_types = std::move(field_types),
                             .published = PublishedLayoutAt(signature, slots)},
                     .subroutines = std::move(subroutines),
                     .class_code = std::move(class_code)});
  return settled.first->second.layout.published;
}

auto UnitLowerer::PublishedClassOf(const support::DefPath& scope) const
    -> mir::ClassId {
  for (const hir::ScopeClassId id : hir_->scope_classes.Ids()) {
    if (hir_->scope_classes.IsOwn(id) &&
        hir_->scope_classes.KeyOf(id).class_path == scope) {
      return ScopeClassIdentity(id);
    }
  }
  throw InternalError(
      std::format(
          "UnitLowerer::PublishedClassOf: the unit published no class of its "
          "scope '{}' -- please report this as a bug",
          support::DisplayOf(scope)));
}

auto UnitLowerer::InstanceCovergroupsOf(const support::DefPath& scope) const
    -> std::vector<hir::CovergroupId> {
  std::vector<hir::CovergroupId> covergroups;
  for (const hir::CovergroupId covergroup : hir_->covergroups.OwnIds()) {
    if (hir_->covergroups.Published(covergroup).instance_scope == scope) {
      covergroups.push_back(covergroup);
    }
  }
  std::ranges::sort(
      covergroups, {}, [&](hir::CovergroupId covergroup) -> const auto& {
        return hir_->covergroups.PathOf(covergroup);
      });
  return covergroups;
}

auto UnitLowerer::InstanceClassesOf(const support::DefPath& scope) const
    -> std::vector<hir::ClassId> {
  std::vector<hir::ClassId> classes;
  for (const hir::ClassId cls : hir_->classes.OwnIds()) {
    if (hir_->classes.Declaration(cls).instance_scope == scope) {
      classes.push_back(cls);
    }
  }
  std::ranges::sort(classes, {}, [&](hir::ClassId cls) -> const auto& {
    return hir_->classes.PathOf(cls);
  });
  return classes;
}

auto UnitLowerer::ClassCodeSlotOf(
    mir::ClassId published, mir::CallableId operation) const
    -> mir::CallableId {
  for (const ClassCodeSlot& code : published_scopes_.at(published).class_code) {
    if (code.operation_of == operation) return code.slot;
  }
  throw InternalError(
      std::format(
          "UnitLowerer::ClassCodeSlotOf: the class {} published of a scope "
          "introduces no method for callable {} of a class the scope declares "
          "-- please report this as a bug",
          published.value, operation.value));
}

auto UnitLowerer::ClassCodePrototypeOf(
    mir::ClassId published, mir::CallableId operation) const
    -> const mir::CallableCode& {
  for (const ClassCodeSlot& code : published_scopes_.at(published).class_code) {
    if (code.operation_of == operation) return code.operation;
  }
  throw InternalError(
      "UnitLowerer::ClassCodePrototypeOf: a scope's published class "
      "introduces a method for every operation of each class the scope "
      "declares -- please report this as a bug");
}

auto UnitLowerer::ClassCallableAt(
    mir::ClassId cls, mir::CallableOrdinal ordinal) const -> mir::CallableId {
  const std::vector<mir::CallableId>& taken = unit_.CallablesOf(cls).callables;
  if (ordinal.value >= taken.size()) {
    throw InternalError(
        std::format(
            "UnitLowerer::ClassCallableAt: class {} took no callable at "
            "ordinal {} -- please report this as a bug",
            cls.value, ordinal.value));
  }
  return taken[ordinal.value];
}

auto UnitLowerer::ClassConstructor(mir::ClassId cls) const -> mir::CallableId {
  const std::optional<mir::CallableId>& taken =
      unit_.CallablesOf(cls).constructor;
  if (!taken.has_value()) {
    throw InternalError(
        std::format(
            "UnitLowerer::ClassConstructor: class {} is constructed and took "
            "no constructor -- please report this as a bug",
            cls.value));
  }
  return *taken;
}

auto UnitLowerer::TakeClassCallables(hir::ClassId cls) -> ClassCallables {
  const hir::ClassDeclaration& declared = hir_->classes.Declaration(cls);
  // Each method the class declares took the callable at its position with
  // the class's identity, so a method is named alike in this unit and in
  // every unit reading the declaration; everything else follows in one
  // order.
  const mir::ClassId id = ClassIdentity(cls);
  const auto take = [&] { return unit_.TakeClassCallable(id); };
  ClassCallables taken{
      .hooks = std::nullopt,
      .reporting_forms = {},
      .constant_forms = {},
      .property_initializers = {},
      .link = std::nullopt,
      .initialize = std::nullopt};
  if (!declared.is_interface_class) {
    const auto calls_declared = [&](hir::MethodId method) {
      return ClassObjectHooks::CallsDeclared{.body = take(), .method = method};
    };
    taken.hooks = ClassObjectHooks{
        .rand_variables = take(),
        .constrain = take(),
        .rand_objects = take(),
        .pre_randomize =
            hir::MethodReplacing(
                declared.methods, hir::RandomizationHook::kPreRandomize)
                .transform(calls_declared),
        .post_randomize =
            hir::MethodReplacing(
                declared.methods, hir::RandomizationHook::kPostRandomize)
                .transform(calls_declared),
        .clone = take(),
        .copy_assignment = take()};
  }
  // A pure method has no body (LRM 8.21), and the method making an embedded
  // covergroup is written whole rather than compiled from a body.
  for (const hir::MethodId method : declared.methods.Ids()) {
    const hir::DeclaredMethod& m = declared.methods.Get(method);
    if (hir::IsLeftAbstract(m.dispatch) || m.makes.has_value() ||
        !ReportParamTypeOf(unit_, m.prototype.interface.kind).has_value()) {
      continue;
    }
    taken.reporting_forms.emplace_back(method, take());
  }
  // A static method a constant function call may call (LRM 13.4.3) has the
  // form such a call runs too.
  for (const hir::MethodId method : declared.methods.Ids()) {
    const hir::DeclaredMethod& m = declared.methods.Get(method);
    if (hir::IsLeftAbstract(m.dispatch) || m.makes.has_value() ||
        !std::holds_alternative<hir::TypeAssociated>(m.dispatch) ||
        !AdmitsConstantCall(m.prototype.interface)) {
      continue;
    }
    taken.constant_forms.emplace_back(method, take());
  }
  for (const hir::FieldId property : declared.properties.Ids()) {
    if (HoldsBoundedQueue(*this, declared.properties.Get(property).type)) {
      taken.property_initializers.emplace_back(property, take());
    }
  }
  if (declared.of_instances) {
    taken.link = take();
    if (RecordsRunTimeClass(declared)) {
      taken.initialize = take();
    }
  }
  return taken;
}

auto UnitLowerer::PublishUnitDeclarations() -> diag::Result<void> {
  unit_.name = hir_->name;
  unit_.body_name = hir_->body_name;
  unit_.source_name = hir_->source_name;

  // Every class the unit names takes its identity before any declaration
  // settles, whichever unit declares it, and so does the class each covergroup
  // is written as (LRM 19.3): a type names one, and so does a declaration
  // naming the class it extends or whose behavior it overrides. Nothing here
  // reads a declaration, so no declaration has to settle before another.
  class_identities_ =
      base::Translation<hir::ClassId, mir::ClassId>{hir_->classes.size()};
  for (std::size_t i = 0; i < hir_->classes.size(); ++i) {
    class_identities_.Append(unit_.DeclareClass());
  }
  covergroup_identities_ = base::Translation<hir::CovergroupId, mir::ClassId>{
      hir_->covergroups.size()};
  for (std::size_t i = 0; i < hir_->covergroups.size(); ++i) {
    covergroup_identities_.Append(unit_.DeclareClass());
  }
  // So does what a peer names of a class: each method a class declares, which
  // a class extending it overrides and a call names, and each operation of the
  // class a covergroup is written as, at the position every unit counts it at;
  // the body answering an object's run-time class, which the definition of
  // every class extending the one declaring it enters; the body recording in a
  // new object of a covergroup's class the instance it belongs to, which
  // whatever creates the object and a class extending it call; its
  // construction; and, for a class of instances, the class its run-time classes
  // hold its static properties in, which every body reaching one names.
  for (const hir::ClassId hir_id : hir_->classes.Ids()) {
    if (!hir_->classes.HasDeclaration(hir_id)) continue;
    const hir::ClassDeclaration& declared = hir_->classes.Declaration(hir_id);
    const mir::ClassId id = ClassIdentity(hir_id);
    for (std::size_t m = 0; m < declared.methods.size(); ++m) {
      unit_.TakeClassCallable(id);
    }
    if (DeclaresRunTimeClassMember(hir_->classes, declared)) {
      run_time_class_getters_.emplace(id, unit_.TakeClassCallable(id));
    }
    if (RecordsRunTimeClass(declared)) {
      statics_classes_.emplace(hir_id, unit_.DeclareClass());
    }
    if (declared.constructor.has_value()) {
      unit_.TakeClassConstructor(id);
    }
  }
  for (const hir::CovergroupId covergroup : hir_->covergroups.Ids()) {
    if (!hir_->covergroups.IsOwn(covergroup) &&
        !hir_->covergroups.IsPublished(covergroup)) {
      continue;
    }
    const mir::ClassId id = CovergroupClassIdentity(covergroup);
    for (std::size_t i = 0; i < CovergroupOperations().size(); ++i) {
      unit_.TakeClassCallable(id);
    }
    if (TakesDeclaringInstance(*this, covergroup)) {
      declaring_instance_recorders_.emplace(id, unit_.TakeClassCallable(id));
    }
    unit_.TakeClassConstructor(id);
  }
  for (const hir::ClassId hir_id : hir_->classes.OwnIds()) {
    class_callables_.emplace(hir_id, TakeClassCallables(hir_id));
  }

  // AST-to-HIR rejects the forms MIR has no shape for, so this projection
  // never fails. A composite type's translation reads the translations of its
  // components, which HIR minted before it, so the answers land one at a time
  // and each one can see the ones before it.
  type_translations_ =
      base::Translation<hir::TypeId, std::optional<mir::TypeId>>{
          hir_->types.size()};
  for (const hir::TypeId hir_id : hir_->types.Ids()) {
    type_translations_.Append(TranslateType(hir_->types.Get(hir_id))
                                  .transform([&](mir::Type translated) {
                                    return unit_.types.Intern(
                                        std::move(translated));
                                  }));
  }
  // A struct or a union is named before what it holds is settled, since its
  // members may be of types minted after it; each is defined once every type
  // has its translation. The methods of one this unit declares, which take
  // values of its type and read what its members hold, follow once every
  // record is defined.
  struct NamedRecord {
    const hir::Type* source;
    mir::RecordId id;
    mir::TypeId type;
  };
  std::vector<NamedRecord> records;
  for (const hir::TypeId hir_id : hir_->types.Ids()) {
    const std::optional<mir::TypeId>& translated =
        type_translations_.Get(hir_id);
    if (!translated.has_value()) continue;
    const mir::RecordId* id = mir::RecordOf(unit_.types.Get(*translated));
    if (id == nullptr) continue;
    records.push_back(
        NamedRecord{
            .source = &hir_->types.Get(hir_id),
            .id = *id,
            .type = *translated});
  }
  for (const NamedRecord& record : records) {
    DefineRecord(*record.source, record.id);
  }
  for (const NamedRecord& record : records) {
    DeclareRecordMethods(record.id, record.type);
  }
  for (const NamedRecord& record : records) {
    DefineRecordMethods(*record.source, record.id, record.type);
  }

  for (const hir::ClassId published : hir_->classes.ImportedIds()) {
    DeclarePublishedClass(published);
  }
  // The class another unit writes for each of its covergroups this one names,
  // laid out from what it published (LRM 26.3).
  for (const hir::CovergroupId published : hir_->covergroups.ImportedIds()) {
    const mir::ClassId id = CovergroupClassIdentity(published);
    if (hir_->covergroups.IsPublished(published)) {
      unit_.DefineClass(id, PublishedCovergroupClass(*this, published));
      continue;
    }
    const hir::CovergroupKey& key = hir_->covergroups.KeyOf(published);
    DeclareIncompleteClass(id, key.unit_name, key.path);
  }

  // Each scope class of another unit this unit reaches is declared before any
  // body lowers, so a body reaching a child's member reads that declaration
  // rather than building one. A scope class only named here -- the class of
  // an object a type names, never reached into -- is declared with nothing of
  // what it holds.
  for (const hir::ScopeClassId id : hir_->scope_classes.Ids()) {
    if (hir_->scope_classes.HasSignature(id)) {
      DeclarePublishedScopeClass(id, hir_->scope_classes.Signature(id));
    } else if (!hir_->scope_classes.IsOwn(id)) {
      const hir::ScopeClassKey& key = hir_->scope_classes.KeyOf(id);
      DeclareIncompleteClass(
          ScopeClassIdentity(id), key.unit_name, key.class_path);
    }
  }

  // A class or a covergroup this body names that the unit declares in a block
  // its construction did not build (LRM 27.5) has no code here, and is stated
  // from its declaration, alike by every body stating it.
  std::set<hir::ClassId> compiled_classes;
  std::set<hir::CovergroupId> compiled_covergroups;
  const auto compiled_by = [&](const hir::StructuralScope& scope) {
    for (const hir::ReplicatedClass& replicated : scope.replicated_classes) {
      compiled_classes.insert(replicated.id);
    }
    for (const hir::ReplicatedCovergroup& replicated :
         scope.replicated_covergroups) {
      compiled_covergroups.insert(replicated.id);
    }
  };
  compiled_by(hir_->root_scope);
  for (const hir::BlockBodyId id : hir_->block_bodies.Ids()) {
    compiled_by(hir_->block_bodies.Get(id).scope);
  }
  for (const hir::ClassId own : hir_->classes.OwnIds()) {
    if (!compiled_classes.contains(own)) {
      const mir::ClassId id = ClassIdentity(own);
      mir::Class stated = StateClassFromDeclaration(*this, own);
      unit_.DefineClass(id, std::move(stated));
      if (RecordsRunTimeClass(hir_->classes.Declaration(own))) {
        DefineStaticsClass(*this, own);
      }
    }
  }
  for (const hir::CovergroupId own : hir_->covergroups.OwnIds()) {
    if (!compiled_covergroups.contains(own)) {
      const mir::ClassId id = CovergroupClassIdentity(own);
      mir::Class stated = StateCovergroupClassFromDeclaration(*this, own);
      unit_.DefineClass(id, std::move(stated));
    }
  }

  // Every DPI-C import this unit takes part in (LRM 35.4), declared in the
  // unit's namespace: the DPI-C name space contains no class, so no class owns
  // one. Every call to the import names the one callable its declaration
  // answers, whichever unit wrote the source declaration.
  foreign_imports_ = base::Translation<hir::ForeignImportId, mir::CallableId>{
      hir_->foreign_imports.size()};
  for (const hir::ForeignImportDecl& import : hir_->foreign_imports) {
    foreign_imports_.Append(AddForeignImport(*this, import));
  }
  return {};
}

auto UnitLowerer::RunObjectRoot() -> std::optional<mir::CompilationUnit> {
  PopulateModuleRoot(std::nullopt);
  if (Reported()) return std::nullopt;
  return std::move(unit_);
}

auto UnitLowerer::RunUninstantiated() -> std::optional<mir::CompilationUnit> {
  const diag::FailureContext at_unit(hir_->root_scope.span);
  if (auto declared = PublishUnitDeclarations(); !declared) {
    Report(std::move(declared.error()));
    return std::nullopt;
  }
  StructuralScopeLowerer::DefinePublishedClasses(*this);
  unit_.content = mir::UninstantiatedScope{};
  StateDeclaredData();
  return std::move(unit_);
}

void UnitLowerer::StateDeclaredData() {
  DefineDeclaredTypedefs(
      unit_, *hir_, [&](hir::TypeId type) { return TranslateType(type); });
  StateObjectDefinitions(unit_);
}

auto UnitLowerer::DefinitionConstant() const -> mir::ConstantId {
  return DefinitionRecordConstant(unit_, *hir_);
}

auto UnitLowerer::RunDesignRoot(DesignRootInputs design_root)
    -> std::optional<mir::CompilationUnit> {
  PopulateModuleRoot(std::move(design_root));
  if (Reported()) return std::nullopt;
  return std::move(unit_);
}

void UnitLowerer::PopulateModuleRoot(
    std::optional<DesignRootInputs> design_root) {
  const diag::FailureContext at_unit(hir_->root_scope.span);
  // The scope lowerers are built first, each naming the class it is published
  // as. What the design root brings up and states ride on the root scope's
  // lowering, and a source module has neither.
  const StructuralScopeLowerer::Tree tree = StructuralScopeLowerer::ForRoot(
      *this, hir_->root_scope, std::move(design_root));
  StructuralScopeLowerer& root = *tree.root;
  if (auto prologue = PublishUnitDeclarations(); !prologue) {
    Report(std::move(prologue.error()));
    return;
  }

  // Two-sweep structural lowering: the first sweep settles every class's
  // declaration; the second lowers every body and commits the composed class
  // to the unit. A body reads the declarations, so a declaration refused stops
  // the unit before its bodies. What the unit published is stated from its
  // signature alone, so it is complete before any body reads it, as the class
  // another unit published is.
  auto top_r = root.DeclareShape();
  if (!top_r) Report(std::move(top_r.error()));
  for (const std::unique_ptr<StructuralScopeLowerer>& block : tree.blocks) {
    if (auto r = block->DeclareShape(); !r) {
      Report(std::move(r.error()));
    }
  }
  if (Reported()) return;
  StructuralScopeLowerer::DefinePublishedClasses(*this);
  root.PopulateBodies();
  for (const std::unique_ptr<StructuralScopeLowerer>& block : tree.blocks) {
    block->PopulateBodies();
  }
  if (Reported()) return;

  std::map<mir::CallableId, mir::BlockBodyOrdinal> block_entries;
  for (const hir::BlockBodyId id : hir_->block_bodies.Ids()) {
    block_entries.emplace(
        tree.blocks[id.value]->PublishBlockEntry(), BlockBodyOrdinalOf(id));
  }
  const std::span<const ConstructionValue> handed = root.ConstructionValues();
  unit_.content = mir::RootedTree{
      .root = *top_r,
      .object_entry = PublishObjectEntry(
          unit_, hir_->root_scope.span, *top_r, handed,
          root.ConstructionTable()),
      .block_entries = std::move(block_entries)};
  StateDeclaredData();
}

auto UnitLowerer::RunNamespace() -> std::optional<mir::CompilationUnit> {
  const diag::FailureContext at_unit(hir_->root_scope.span);
  if (auto prologue = PublishUnitDeclarations(); !prologue) {
    Report(std::move(prologue.error()));
    return std::nullopt;
  }

  // A package's root scope holds no processes and no instances -- only its
  // variables, functions, and tasks (LRM 26.2). Each function and task lowers
  // to a receiver-less callable, and each variable to unit-level static
  // storage, so a package produces no root class and never enters the
  // structural-scope body machinery. A static variable a body writes is one of
  // those variables, and a cell the compiler keeps for a body takes the same
  // unit-level storage. The frame has no owner class, so the produced body
  // carries no `self`. Every body the namespace owns starts from one frame,
  // which says what a name reported in it begins with, and gathers what its
  // code reads sampled values of.
  const hir::StructuralScope& scope = hir_->root_scope;
  SampledPlaces sampled_places;
  const WalkFrame namespace_frame = WalkFrame{}
                                        .WithScopeName(hir_->fixed_name)
                                        .WithSampledPlaces(sampled_places);

  // The covergroups the namespace declares, each the class it is written as
  // (LRM 19.3). Nothing replicates one, so one sampled where a block of the
  // namespace begins or ends keeps the event that block triggers for its type
  // itself, and its shape is settled before those blocks are given what they
  // trigger.
  std::deque<CovergroupLowerer> covergroup_lowerers;
  BlockEventTriggers block_events;
  for (const hir::ReplicatedCovergroup& covergroup :
       scope.replicated_covergroups) {
    CovergroupLowerer& lowerer =
        covergroup_lowerers.emplace_back(*this, covergroup, nullptr);
    lowerer.DeclareShape(nullptr, std::nullopt);
    lowerer.AddTypeBlockEvents(block_events);
  }
  const DeclaredScopes package_scopes = ScopesOwningDisableTargets(
      scope.procedural_scopes, hir_->fixed_name,
      UnitStorage{.variables = &unit_.static_variables},
      mir::LibraryTypeOf(
          unit_.types, support::LibraryDecl::kCancellationTarget),
      block_events);

  base::Translation<hir::StructuralSubroutineId, StaticCellBindings>
      subroutine_statics{scope.structural_subroutines.size()};
  for (const hir::SubroutineDecl& src : scope.structural_subroutines) {
    const diag::FailureContext at(src.span);
    subroutine_statics.Append(BindBodyCells(
        *this, scope.procedural_scopes,
        UnitStorage{.variables = &unit_.static_variables}, src.body));
  }

  // The callable each package subroutine lowered to, so an export below names
  // its own by identity. Every identity and every name is published before any
  // body this namespace owns is lowered -- a variable's initializer, a body of
  // a class it declares, and its own subroutines alike -- because any of them
  // may call a subroutine the source declared after it, or itself, and what
  // such a call names is the position, which has to exist and to answer to the
  // identifier the source spelled before the body that spells it is walked
  // (LRM 13.7, 26.2).
  base::Translation<hir::StructuralSubroutineId, mir::CallableId>
      subroutine_callables{scope.structural_subroutines.size()};
  for (const hir::StructuralSubroutineId id :
       scope.structural_subroutines.Ids()) {
    const mir::CallableId body = unit_.TakeNamespaceCallable();
    // A package subroutine is what another unit spells (LRM 26.3), so the
    // unit's namespace records the name against the body it reaches.
    unit_.named_callables.push_back(
        mir::NamedCallable{
            .name = scope.structural_subroutines.Get(id).name, .body = body});
    subroutine_callables.Append(body);
  }
  const hir::NamespaceDefinition& defined = *hir_->namespace_definition;
  // The variable of the namespace each data object of its scope declares, which
  // is how a reference names a variable a subroutine keeps.
  std::map<hir::StructuralDataObjectId, hir::NamespaceVariableId>
      variable_declaring;
  for (const hir::NamespaceVariableId variable : defined.variables.Ids()) {
    variable_declaring.emplace(defined.variables.Get(variable), variable);
  }
  for (const hir::NamespaceSubroutineId id : defined.subroutines.Ids()) {
    DefineOwnNamespaceMember(
        hir::NamespaceSubroutineRef{.owner = defined.entry, .subroutine = id},
        subroutine_callables.Get(defined.subroutines.Get(id)));
  }

  // The three bodies the design root calls at time zero. They exist before
  // anything that fills them, because everything the namespace owns comes up in
  // them -- its own variables and the type-associated cells of the classes it
  // declares, and what keeps each history its code reads -- and the class
  // lowering writes into them as it goes.
  mir::CallableCode install_code =
      mir::CallableCode::Defined(hir_->root_scope.span);
  install_code.result_type = unit_.builtins.void_type;
  CallableBindings install_bindings(unit_, install_code);
  const WalkFrame install_frame =
      namespace_frame.WithBlock(&install_code.Body())
          .WithBindings(&install_bindings);

  mir::CallableCode value_code =
      mir::CallableCode::Defined(hir_->root_scope.span);
  value_code.result_type = unit_.builtins.void_type;
  CallableBindings value_bindings(unit_, value_code);
  const WalkFrame value_frame = namespace_frame.WithBlock(&value_code.Body())
                                    .WithBindings(&value_bindings);

  mir::CallableCode activate_code =
      mir::CallableCode::Defined(hir_->root_scope.span);
  activate_code.result_type = unit_.builtins.void_type;
  CallableBindings activate_bindings(unit_, activate_code);
  const WalkFrame activate_frame =
      namespace_frame.WithBlock(&activate_code.Body())
          .WithBindings(&activate_bindings);

  // The classes this unit holds. A namespace replicates nothing, so an object
  // of one belongs to no instance and its bodies name no scope's declarations
  // -- which is the same relation a module's scope carries, with the instance
  // absent rather than a second arrangement. Nothing replicates the class, so
  // its type-associated cells are its own and come up where the namespace
  // brings up the rest of what it owns (LRM 8.9, 10.5).
  std::vector<ClassDeclLowerer> class_lowerers;
  class_lowerers.reserve(scope.replicated_classes.size());
  for (const hir::ReplicatedClass& replicated : scope.replicated_classes) {
    const mir::ClassId identity = ClassIdentity(replicated.id);
    const mir::TypeId pointee = ClassPointee(replicated.id);
    class_lowerers.emplace_back(
        *this, replicated, identity, pointee, scope, nullptr);
  }
  // A body reads the shapes of the classes, and so does the initializer of a
  // variable of the namespace (LRM 26.2), so every shape is settled before
  // either, and one refused stops the unit there.
  for (ClassDeclLowerer& class_lowerer : class_lowerers) {
    if (auto r = class_lowerer.DeclareShape(nullptr); !r) {
      Report(std::move(r.error()));
    }
  }
  if (Reported()) return std::nullopt;

  if (auto own = PopulateNamespaceOwnStorage(
          *this, scope, subroutine_statics, package_scopes, install_frame,
          value_frame);
      !own) {
    // Every body below reads the namespace's variables through their storage.
    Report(std::move(own.error()));
    return std::nullopt;
  }

  // A package and the compilation unit's scope are each one object of the run
  // beside the instance tree (LRM 37.10), which states of itself the
  // definition it is, the scopes it declares (LRM 37.12), and the variables
  // and parameters it keeps, described once each has its cell. A class lowered
  // alone and a text of the tool's are no such object.
  std::optional<mir::ScopeDeclarations> described;
  if (hir::IsNamespaceObject(hir_->definition)) {
    const ScopeTable declared = StateScopeTable(unit_, *hir_, scope);
    described = mir::ScopeDeclarations{
        .definition = DefinitionConstant(),
        .elaborated = declared.elaborated,
        .lexical = declared.lexical,
        .data_objects = {},
        .type_parameters = {},
        .def_params = {},
        .param_assigns = {},
        .exports = {}};
    DescribeScope(StructuralScopeLowerer(*this, scope), declared, *described);
    LocateDisableTargets(declared, *described, package_scopes);
  }

  const StorageBringUp namespace_bring_up{
      .construct = install_frame,
      .resolve = install_frame,
      .value = value_frame};
  for (ClassDeclLowerer& class_lowerer : class_lowerers) {
    class_lowerer.PopulateBodies(namespace_frame, namespace_bring_up);
  }
  for (CovergroupLowerer& covergroup_lowerer : covergroup_lowerers) {
    covergroup_lowerer.PopulateBodies(namespace_frame, namespace_bring_up);
  }

  const SubroutineStatics kept_for_every_call(scope);
  for (const hir::StructuralSubroutineId id :
       scope.structural_subroutines.Ids()) {
    const hir::SubroutineDecl& src = scope.structural_subroutines.Get(id);
    const diag::FailureContext at(src.span);
    ProcessLowerer subroutine_lowerer(
        *this, nullptr, src.body, src.root_stmt, namespace_frame,
        package_scopes, subroutine_statics.Get(id));
    // A function a constant function call may call (LRM 13.4.3) has the form
    // such a call runs, on a variable of its own for each the subroutine keeps
    // for every call -- one of the namespace's, which a reference names as
    // such.
    const std::vector<SubroutineStatic> made_anew =
        kept_for_every_call.Of(src, [&](hir::StructuralDataObjectId declared) {
          return SubroutineStaticOrigin{
              .variable = hir::NamespaceValueRef{
                  .owner = defined.entry,
                  .variable = variable_declaring.at(declared)}};
        });
    auto code_or = subroutine_lowerer.Run(
        src, subroutine_callables.Get(id), std::nullopt, std::nullopt,
        AdmitsConstantCall(src)
            ? std::optional<ConstantForm>{ConstantForm{
                  .made_anew = made_anew, .at = std::nullopt}}
            : std::nullopt);
    if (!code_or) {
      Report(std::move(code_or.error()));
      continue;
    }
    auto accesses_or =
        subroutine_lowerer.SubroutineAccessesOf(src, std::nullopt);
    if (!accesses_or) {
      Report(std::move(accesses_or.error()));
      continue;
    }
    StateSubroutine(
        unit_, subroutine_callables.Get(id), *std::move(code_or),
        *std::move(accesses_or));
  }
  if (Reported()) return std::nullopt;

  // What a sampled value function of the namespace's code keeps (LRM 16.9.3)
  // is kept by the process of its clocking event, which the design root starts
  // and which has nothing to run on, since the namespace has no instance. Its
  // history is filled once what the namespace's code samples is armed, as an
  // instance arms its own.
  ClockingEventProcesses clocked(*this, namespace_frame);
  std::vector<mir::Stmt> fills;
  const auto take_fills = [&](std::vector<diag::Result<mir::Stmt>> kept) {
    for (diag::Result<mir::Stmt>& fill : kept) {
      if (!fill) {
        Report(std::move(fill.error()));
        continue;
      }
      fills.push_back(*std::move(fill));
    }
  };
  for (const hir::StructuralSubroutineId id :
       scope.structural_subroutines.Ids()) {
    const hir::SubroutineDecl& src = scope.structural_subroutines.Get(id);
    ProcessLowerer reader(
        *this, nullptr, src.body, src.root_stmt, namespace_frame,
        package_scopes, subroutine_statics.Get(id));
    take_fills(KeepSampledHistories(reader, clocked, activate_frame));
  }
  for (const ClassDeclLowerer& class_lowerer : class_lowerers) {
    take_fills(class_lowerer.KeepSampledHistories(
        namespace_frame, clocked, activate_frame));
  }
  for (const CovergroupLowerer& covergroup_lowerer : covergroup_lowerers) {
    take_fills(covergroup_lowerer.KeepSampledHistories(
        namespace_frame, clocked, activate_frame));
  }
  for (ClockingEventProcess& process : clocked.Build()) {
    const mir::CallableId body = unit_.TakeNamespaceCallable();
    unit_.StateCallable(body, std::move(process.code));
    AppendDesignRootProcessRegistration(
        *this, activate_frame, body, process.written_at);
  }
  const KeptHistories none_kept;
  ExprLowerer namespace_exprs(*this, nullptr, scope.code, none_kept);
  ArmSampledPlaces(namespace_exprs, activate_frame, sampled_places);
  for (mir::Stmt& fill : fills) {
    activate_frame.Builder().AppendStmt(std::move(fill));
  }
  if (Reported()) return std::nullopt;

  // The namespace is the scope of each export it declares (LRM 35.5.3, Annex
  // H.9.2), so it answers the name with the entry, as an instance does. The C
  // symbol belongs to no scope (LRM 35.4).
  for (const hir::ForeignExportDecl& export_decl : scope.foreign_exports) {
    if (!described.has_value()) {
      throw InternalError(
          "hir_to_mir: a unit that is no object of the run exports a "
          "subroutine -- please report this as a bug");
    }
    const mir::CallableId callable_id =
        subroutine_callables.Get(export_decl.subroutine);
    const mir::TypeId result_type =
        unit_.callables.Get(callable_id).code.result_type;
    ForeignExportEntry entry = SynthesizeForeignExportEntry(
        *this, namespace_frame, mir::CallableTarget{.callable = callable_id},
        result_type, export_decl);
    PublishForeignScopeName(*this, entry);
    const mir::CallableId entry_id =
        unit_.AddNamespaceCallable(std::move(entry.code));
    described->exports.push_back(
        mir::NamedCallable{
            .name = std::move(entry.linkage.foreign_name), .body = entry_id});
  }

  PublishNamespaceStorageBringUp(
      *this, unit_, std::move(install_code), std::move(value_code),
      std::move(activate_code), std::move(described), namespace_frame.span);
  StateDeclaredData();

  return std::move(unit_);
}

auto UnitLowerer::ClassPointee(hir::ClassId cls) const -> mir::TypeId {
  return unit_.types.Intern(
      mir::Type{mir::ObjectType{.of = ClassIdentity(cls)}});
}

auto UnitLowerer::CovergroupObjectType(hir::CovergroupId covergroup) const
    -> mir::TypeId {
  return unit_.types.Intern(
      mir::Type{mir::ObjectType{.of = CovergroupClassIdentity(covergroup)}});
}

auto UnitLowerer::MethodRunBy(const hir::InstanceMethodCallee& callee) const
    -> std::optional<hir::ClassMethodTarget> {
  const auto* builtin = std::get_if<hir::BuiltinHookCallee>(&callee);
  if (builtin == nullptr) {
    return std::get<hir::ClassMethodTarget>(callee);
  }
  if (hir_->classes.IsInterfaceClass(builtin->cls)) {
    return std::nullopt;
  }
  for (std::optional<hir::ClassId> at = builtin->cls; at.has_value();
       at = hir_->classes.BaseOf(*at)) {
    if (const std::optional<hir::MethodId> declared = hir::MethodReplacing(
            hir_->classes.Declaration(*at).methods, builtin->hook)) {
      return hir::ClassMethodTarget{.owner = *at, .method = *declared};
    }
  }
  return std::nullopt;
}

auto UnitLowerer::SelfPointerTo(mir::ClassId cls) const -> mir::TypeId {
  return unit_.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = unit_.types.Intern(mir::Type{mir::ObjectType{.of = cls}}),
          .ownership = mir::PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kMutable}});
}

auto UnitLowerer::DeclareIncompleteClass(
    mir::ClassId id, std::string unit_name, support::DefPath class_path)
    -> void {
  unit_.DefineClass(
      id, IncompleteClass(id, std::move(unit_name), std::move(class_path)));
}

auto UnitLowerer::IncompleteClass(
    mir::ClassId id, std::string unit_name, support::DefPath class_path) const
    -> mir::Class {
  mir::Class declared{};
  declared.defining_unit = std::move(unit_name);
  declared.identity = std::move(class_path);
  declared.self_pointer_type = SelfPointerTo(id);
  return declared;
}

auto UnitLowerer::DeclarePublishedClass(hir::ClassId cls) -> void {
  const hir::ClassKey& key = hir_->classes.KeyOf(cls);
  const mir::ClassId id = ClassIdentity(cls);
  // A class only named here -- a handle's type, never reached into -- is
  // declared with nothing of what it declares, as an incomplete type is.
  if (!hir_->classes.HasDeclaration(cls)) {
    DeclareIncompleteClass(id, key.unit_name, key.class_path);
    return;
  }
  mir::Class declared = IncompleteClass(id, key.unit_name, key.class_path);
  const hir::ClassDeclaration& published = hir_->classes.Declaration(cls);
  StateDeclaredLayout(cls, declared);
  // The body answering an object's run-time class is the other unit's, which
  // the definition of a class here extending this one enters as its own.
  if (DeclaresRunTimeClassMember(hir_->classes, published)) {
    const mir::CallableId getter = RunTimeClassGetterOf(id);
    unit_.StateClassCallable(
        getter, std::nullopt,
        ClassRunTimeClassPrototype(unit_, declared.self_pointer_type));
    declared.run_time_class = getter;
  }
  // Each run-time class holds its static properties in an object of a class
  // the other unit defines too, laid out alike from the declaration.
  if (RecordsRunTimeClass(published)) {
    unit_.DefineClass(
        StaticsClassOf(cls),
        StaticsClassFromDeclaration(*this, cls, key.unit_name));
  }
  // A class of no instance keeps its static properties itself, each at the
  // position its declaration gives it.
  if (!published.of_instances) {
    for (const hir::StaticPropertyId prop : published.static_properties.Ids()) {
      const hir::DeclaredStatic& property =
          published.static_properties.Get(prop);
      declared.named_static_properties.push_back(
          mir::NamedStaticProperty{
              .name = property.name,
              .slot = declared.static_properties.Add(
                  mir::StaticPropertyDecl{
                      .type = TranslateType(property.type)})});
    }
  }
  // Every method it published, at the position it published it, with what it
  // takes and the part it takes in dispatch: the body is the other unit's, and
  // what a call of it hands over is read off the prototype here.
  for (const hir::MethodId method : published.methods.Ids()) {
    const hir::DeclaredMethod& declared_method = published.methods.Get(method);
    const mir::CallableId callable = ClassMethodCallable(id, method);
    unit_.StateClassCallable(
        callable,
        DispatchRoleOf(hir::ClassMethodTarget{.owner = cls, .method = method}),
        ClassMethodPrototype(*this, cls, method));
    declared.named_callables.push_back(
        mir::NamedCallable{
            .name = declared_method.prototype.name, .body = callable});
  }
  // Every class but an interface class answers with a body of its own each
  // callback `randomize()` and a shallow copy make on every class, the hooks
  // among them where it declares a method taking a hook's place (LRM 18.6.2),
  // and has a copy assignment, which a class here extending it runs first.
  if (!published.is_interface_class) {
    for (const support::LibraryCallback function : ClassObjectCallbacks(
             hir::MethodReplacing(
                 published.methods, hir::RandomizationHook::kPreRandomize)
                 .has_value(),
             hir::MethodReplacing(
                 published.methods, hir::RandomizationHook::kPostRandomize)
                 .has_value())) {
      const mir::CallableId body = unit_.AddClassCallable(
          id, std::nullopt, ClassHookPrototype(*this, cls, function));
      declared.library_callbacks.emplace(function, body);
    }
    declared.copy_assignment = unit_.AddClassCallable(
        id, std::nullopt,
        ClassCopyAssignmentPrototype(unit_, declared.self_pointer_type));
  }
  // How its objects are built is the other unit's too; what a construction
  // hands over is read off the prototype.
  if (const std::optional<mir::CallableId> constructor =
          unit_.CallablesOf(id).constructor) {
    unit_.StateCallable(*constructor, ClassConstructorPrototype(*this, cls));
  }
  unit_.DefineClass(id, std::move(declared));
}

void UnitLowerer::DeclareExternBindings(
    mir::ClassId published, const std::optional<std::string>& defining_unit,
    const hir::ScopeClassSignature& scope) {
  const mir::TypeId scope_pointer = SelfPointerTo(published);
  std::vector<ExternBinding> bindings;
  bindings.reserve(scope.externs.size());
  for (const hir::PublishedExtern& declared : scope.externs) {
    const hir::SubroutinePrototype& subroutine =
        scope.callables.Get(declared.callable).prototype;
    const mir::ClassId callback = unit_.DeclareClass();
    mir::CallableCode invoke =
        PrototypeOf(*this, subroutine, SelfPointerTo(callback));

    // Every unit names the callback class by the path of the subroutine it
    // stands for, and the unit publishing the scope is the one defining it.
    mir::Class stated{};
    stated.defining_unit = defining_unit;
    stated.identity = support::Extended(
        support::Extended(
            scope.class_path, support::SubroutineStep{.name = subroutine.name}),
        support::ClassStep{.name = "callback", .arguments = std::nullopt});
    stated.self_pointer_type = SelfPointerTo(callback);
    stated.is_interface = true;
    const mir::CallableId invoked = unit_.AddClassCallable(
        callback, mir::IntroducesVirtualSlot{.is_pure = true}, invoke);
    stated.named_callables.push_back(
        mir::NamedCallable{.name = "invoke", .body = invoked});
    unit_.DefineClass(callback, std::move(stated));

    const mir::TypeId handle = unit_.types.Intern(
        mir::Type{mir::ManagedRefType{
            .pointee = unit_.types.Intern(
                mir::Type{mir::ObjectType{.of = callback}})}});
    mir::CallableCode bind;
    const mir::LocalId self = bind.AddLocal(scope_pointer);
    const mir::LocalId definition = bind.AddLocal(handle);
    bind.params = {self, definition};
    bind.receiver = self;
    bind.result_type = unit_.builtins.void_type;
    bindings.push_back(
        ExternBinding{
            .callback = callback,
            .invoked = invoked,
            .invoke = std::move(invoke),
            .bind = unit_.TakeClassCallable(published),
            .bind_name = std::format("{} bind", subroutine.name),
            .bind_prototype = std::move(bind),
            .handle = handle,
            .form = declared.form});
  }
  extern_bindings_.emplace(published, std::move(bindings));
}

auto UnitLowerer::DeclarePublishedScopeClass(
    hir::ScopeClassId hir_id, const hir::ScopeClassSignature& scope) -> void {
  const hir::ScopeClassKey& key = hir_->scope_classes.KeyOf(hir_id);
  // A class this unit published is its own, and every body stating it states
  // it alike from what the unit published, whichever of its scopes this body's
  // instances built.
  const mir::ClassId id = ScopeClassIdentity(hir_id);
  if (hir_->scope_classes.IsOwn(hir_id)) {
    SettlePublishedScope(id, scope);
    return;
  }
  // The class of a scope of another unit -- one of its instances, or a
  // generate block inside one -- is a class of that unit, reached the way any
  // other is. It is a scope of the design hierarchy, so it extends the
  // library's root of that tree, and what the scope published is its first
  // fields. What the unit adds while lowering its bodies is placed after them
  // and named by nothing, so the declaration states none of it; no other unit
  // extends the class, and its own unit makes every object of it, so nothing
  // here needs its size. A published subroutine is a virtual method it
  // introduces and leaves to the classes realizing the scope, in the order the
  // signature gives them, stated with what a call of it hands over, as the
  // unit defining it states it.
  mir::Class declared = IncompleteClass(id, key.unit_name, key.class_path);
  declared.base = mir::ClassRef{mir::ObjectTreeRootRef{}};
  std::vector<mir::FieldId> slots;
  std::vector<mir::TypeId> field_types;
  for (PublishedField& field : PublishedFieldsOf(scope)) {
    const mir::FieldId slot =
        declared.fields.Add(mir::FieldDecl{.type = field.type});
    if (field.name.has_value()) {
      declared.named_fields.push_back(
          mir::NamedField{.name = *std::move(field.name), .slot = slot});
    }
    slots.push_back(slot);
    field_types.push_back(field.type);
  }
  const auto introduce_pure = [&](std::string name, mir::CallableId method,
                                  mir::CallableCode prototype) {
    unit_.StateClassCallable(
        method, mir::IntroducesVirtualSlot{.is_pure = true},
        std::move(prototype));
    declared.named_callables.push_back(
        mir::NamedCallable{.name = std::move(name), .body = method});
  };
  for (const hir::ScopeCallable& listed : scope.callables) {
    const hir::SubroutinePrototype& callable = listed.prototype;
    introduce_pure(
        callable.name, unit_.TakeClassCallable(id),
        PrototypeOf(*this, callable, SelfPointerTo(id)));
  }
  DeclareExternBindings(id, key.unit_name, scope);
  for (const ExternBinding& binding : ExternBindingsOf(id)) {
    introduce_pure(binding.bind_name, binding.bind, binding.bind_prototype);
  }
  unit_.DefineClass(id, std::move(declared));
  scope_layouts_.emplace(
      hir_id, ScopeClassLayout{
                  .cls = id,
                  .field_types = std::move(field_types),
                  .published = PublishedLayoutAt(scope, slots)});
}

auto UnitLowerer::ScopeClassLayoutOf(hir::ScopeClassId hir_id) const
    -> const ScopeClassLayout& {
  // What is known of a class is one question with two answers: the layout this
  // unit gave a class of its own, and the one it gave its declaration of
  // another unit's.
  if (hir_->scope_classes.IsOwn(hir_id)) {
    const auto it = published_scopes_.find(ScopeClassIdentity(hir_id));
    if (it == published_scopes_.end()) {
      throw InternalError(
          "UnitLowerer::ScopeClassLayoutOf: every scope class of this unit is "
          "laid out before any body lowers");
    }
    return it->second.layout;
  }
  const auto it = scope_layouts_.find(hir_id);
  if (it == scope_layouts_.end()) {
    throw InternalError(
        "UnitLowerer::ScopeClassLayoutOf: every scope class of another unit "
        "this unit reaches is declared before any body lowers");
  }
  return it->second;
}

auto UnitLowerer::DeclaringInstanceRecorderOf(mir::ClassId cls) const
    -> mir::CallableId {
  const auto it = declaring_instance_recorders_.find(cls);
  if (it == declaring_instance_recorders_.end()) {
    throw InternalError(
        std::format(
            "UnitLowerer::DeclaringInstanceRecorderOf: class {} is no class of "
            "a covergroup "
            "belonging to an instance, and so took no body recording one -- "
            "please report this as a bug",
            cls.value));
  }
  return it->second;
}

auto UnitLowerer::RunTimeClassGetterOf(mir::ClassId cls) const
    -> mir::CallableId {
  const auto it = run_time_class_getters_.find(cls);
  if (it == run_time_class_getters_.end()) {
    throw InternalError(
        std::format(
            "UnitLowerer::RunTimeClassGetterOf: class {} declares no member "
            "recording an object's run-time class, and so took no body "
            "answering it -- please report this as a bug",
            cls.value));
  }
  return it->second;
}

auto UnitLowerer::StaticsClassOf(hir::ClassId cls) const -> mir::ClassId {
  const auto it = statics_classes_.find(cls);
  if (it == statics_classes_.end()) {
    throw InternalError(
        "UnitLowerer::StaticsClassOf: only a class of instances this unit "
        "names with its declaration holds its static properties in a class of "
        "their own -- please report this as a bug");
  }
  return it->second;
}

auto UnitLowerer::StaticsFieldOf(const hir::ClassStaticPropertyTarget& property)
    const -> mir::ClassFieldTarget {
  return mir::ClassFieldTarget{
      .owner = StaticsClassOf(property.owner),
      .slot = mir::FieldId{property.prop.value}};
}

auto UnitLowerer::StaticCellTypeOf(
    const hir::ClassStaticPropertyTarget& property) const -> mir::TypeId {
  return mir::ObservableCellOf(
      unit_.types, TranslateType(hir_->classes.Declaration(property.owner)
                                     .static_properties.Get(property.prop)
                                     .type));
}

auto UnitLowerer::ClassFieldsOf(hir::ClassId cls) const -> ClassFields {
  const hir::ClassDeclaration& declared = hir_->classes.Declaration(cls);
  // An object records one run-time class, the one it was made of, so only the
  // first class of a lineage that records one declares the member, and every
  // class extending it has it by inheritance.
  ClassFields fields{
      .properties = {},
      .recorded = DeclaresRunTimeClassMember(hir_->classes, declared)
                      ? std::optional{mir::RunTimeClassPointer(unit_.types)}
                      : std::nullopt};
  for (const hir::DeclaredProperty& property : declared.properties) {
    fields.properties.push_back(
        PropertyField{
            .name = property.name, .type = TranslateType(property.type)});
  }
  if (const auto own = class_callables_.find(cls);
      own != class_callables_.end()) {
    for (const auto& [property, initializer] :
         own->second.property_initializers) {
      fields.properties.at(property.value).initializer = initializer;
    }
  }
  return fields;
}

void UnitLowerer::StateDeclaredLayout(
    hir::ClassId cls, mir::Class& stated) const {
  const hir::ClassDeclaration& declared = hir_->classes.Declaration(cls);
  stated.is_interface = declared.is_interface_class;
  // A class extending nothing the source wrote extends the root every built
  // object does. An interface class holds no storage and no value is built of
  // one, so nothing is placed after it (LRM 8.26).
  if (!declared.is_interface_class) {
    stated.base = declared.base.has_value()
                      ? mir::ClassRef{ClassIdentity(*declared.base)}
                      : mir::ClassRef{mir::ClassObjectRootRef{}};
  }
  for (const hir::ClassId iface : declared.implements) {
    stated.implements.push_back(ClassIdentity(iface));
  }
  LayOutClassFields(ClassFieldsOf(cls), stated.fields, stated.named_fields);
}

auto UnitLowerer::RunTimeClassMemberOf(hir::ClassId cls) const
    -> RunTimeClassThroughMember {
  const hir::ClassRegistry& classes = hir_->classes;
  if (!RecordsRunTimeClass(classes.Declaration(cls))) {
    throw InternalError(
        std::format(
            "RunTimeClassMemberOf: no object of class {} records a run-time "
            "class -- please report this as a bug",
            cls.value));
  }
  hir::ClassId first = cls;
  std::uint32_t super_depth = 0;
  while (ExtendsClassOfInstances(classes, classes.Declaration(first))) {
    first = *classes.Declaration(first).base;
    ++super_depth;
  }
  // The member is where the first class's own layout places it.
  base::Arena<mir::FieldDecl, mir::FieldId> slots;
  std::vector<mir::NamedField> named;
  const std::optional<mir::FieldId> member =
      LayOutClassFields(ClassFieldsOf(first), slots, named);
  if (!member.has_value()) {
    throw InternalError(
        "RunTimeClassMemberOf: the first class of a lineage recording a "
        "run-time class declares no member for it -- please report this as a "
        "bug");
  }
  return RunTimeClassThroughMember{
      .member =
          mir::ClassFieldTarget{.owner = ClassIdentity(first), .slot = *member},
      .super_depth = super_depth};
}

auto LayOutClassFields(
    ClassFields fields, base::Arena<mir::FieldDecl, mir::FieldId>& slots,
    std::vector<mir::NamedField>& named) -> std::optional<mir::FieldId> {
  for (PropertyField& property : fields.properties) {
    named.push_back(
        mir::NamedField{
            .name = std::move(property.name),
            .slot = slots.Add(
                mir::FieldDecl{
                    .type = property.type,
                    .initializer = property.initializer})});
  }
  return fields.recorded.transform([&](mir::TypeId type) {
    return slots.Add(mir::FieldDecl{.type = type});
  });
}

auto UnitLowerer::PublishedFieldsOf(const hir::ScopeClassSignature& signature)
    const -> std::vector<PublishedField> {
  std::vector<PublishedField> fields;
  const std::size_t member_count = signature.members.size();
  const std::size_t loop_count = signature.loops.size();
  const std::size_t choice_count = signature.choices.size();
  const std::size_t disable_target_count = signature.disable_targets.size();
  fields.reserve(
      member_count + loop_count + choice_count + disable_target_count);
  for (const hir::PublishedMember& member : signature.members) {
    fields.push_back(
        PublishedField{
            .name = member.name,
            .type =
                MemberCellType(TranslateType(member.type), member.storage)});
  }
  // The member holding the blocks a loop built, each under the value its
  // index stood at, which is what a name reaching one asks for.
  const mir::TypeId loop_blocks =
      mir::LibraryTypeOf(unit_.types, support::LibraryDecl::kLoopBlocks);
  for (std::size_t i = 0; i < signature.loops.size(); ++i) {
    fields.push_back(PublishedField{.name = std::nullopt, .type = loop_blocks});
  }
  // The member holding the one block a construct building at most one built.
  // Each alternative is published under a class of its own, and which of them
  // an object built is settled as it is constructed, so the handle holds the
  // base every alternative extends, as a C++ header keeps a pointer to a base
  // whose derived classes its implementation defines; a name reaching the
  // block views it as the class it knows the block to be.
  for (std::size_t i = 0; i < signature.choices.size(); ++i) {
    fields.push_back(
        PublishedField{.name = std::nullopt, .type = unit_.builtins.scope_ptr});
  }
  const mir::TypeId cancellation_target = mir::LibraryTypeOf(
      unit_.types, support::LibraryDecl::kCancellationTarget);
  for (std::size_t i = 0; i < signature.disable_targets.size(); ++i) {
    fields.push_back(
        PublishedField{.name = std::nullopt, .type = cancellation_target});
  }
  if (IsPublishedBlock(signature)) {
    fields.push_back(
        PublishedField{.name = std::nullopt, .type = unit_.builtins.scope_ptr});
  }
  return fields;
}

auto UnitLowerer::PublishedLayoutAt(
    const hir::ScopeClassSignature& signature,
    std::span<const mir::FieldId> slots) -> PublishedScopeLayout {
  const std::size_t members = signature.members.size();
  const std::size_t loops = signature.loops.size();
  const std::size_t choices = signature.choices.size();
  const std::size_t disable_targets = signature.disable_targets.size();
  const std::size_t enclosing = IsPublishedBlock(signature) ? 1 : 0;
  if (slots.size() != members + loops + choices + disable_targets + enclosing) {
    throw InternalError(
        "UnitLowerer::PublishedLayoutAt: a published class holds one field "
        "per thing its scope published");
  }
  const auto part = [&](std::size_t first, std::size_t count) {
    return std::vector<mir::FieldId>(
        slots.begin() + static_cast<std::ptrdiff_t>(first),
        slots.begin() + static_cast<std::ptrdiff_t>(first + count));
  };
  return PublishedScopeLayout{
      .members = {members, part(0, members)},
      .loops = {loops, part(members, loops)},
      .choices = {choices, part(members + loops, choices)},
      .disable_targets =
          {disable_targets, part(members + loops + choices, disable_targets)},
      .enclosing = enclosing == 0 ? std::nullopt : std::optional{slots.back()}};
}

// A member is at the position its class's declaration gives it, in this unit
// and in every unit reading the declaration alike, so the MIR member is that
// position of the class's MIR identity.
auto UnitLowerer::TranslateClassPropertyTarget(
    const hir::ClassPropertyTarget& target) const -> mir::ClassFieldTarget {
  return mir::ClassFieldTarget{
      .owner = ClassIdentity(target.owner),
      .slot = mir::FieldId{target.field.value}};
}

auto UnitLowerer::TranslateStaticPropertyTarget(
    const hir::ClassStaticPropertyTarget& target) -> StaticStorageHome {
  if (hir_->classes.Declaration(target.owner).of_instances) {
    throw InternalError(
        "UnitLowerer::TranslateStaticPropertyTarget: a static property of a "
        "class of instances is reached through a run-time class -- please "
        "report this as a bug");
  }
  if (hir_->classes.IsOwn(target.owner)) {
    return GetClassShape(ClassIdentity(target.owner))
        .static_property_translation.Get(target.prop);
  }
  return ClassCellHome{
      .owner = ClassIdentity(target.owner),
      .property = mir::StaticPropertyId{target.prop.value}};
}

auto UnitLowerer::TranslateMethodTarget(
    const hir::ClassMethodTarget& target) const -> mir::CallableTarget {
  return mir::CallableTarget{
      .callable =
          ClassMethodCallable(ClassIdentity(target.owner), target.method)};
}

auto UnitLowerer::DispatchRoleOf(const hir::ClassMethodTarget& method) const
    -> std::optional<mir::VirtualDispatchRole> {
  const hir::DeclaredMethod& declared =
      hir_->classes.Declaration(method.owner).methods.Get(method.method);
  return std::visit(
      Overloaded{
          [](const hir::TypeAssociated&)
              -> std::optional<mir::VirtualDispatchRole> {
            return std::nullopt;
          },
          [](const hir::NotVirtual&)
              -> std::optional<mir::VirtualDispatchRole> {
            return std::nullopt;
          },
          [](const hir::IntroducesVirtual& introduces)
              -> std::optional<mir::VirtualDispatchRole> {
            return mir::VirtualDispatchRole{
                mir::IntroducesVirtualSlot{.is_pure = introduces.is_pure}};
          },
          [&](const hir::OverridesVirtual& overriding)
              -> std::optional<mir::VirtualDispatchRole> {
            return mir::VirtualDispatchRole{mir::OverridesVirtualSlot{
                .overridden = VirtualSlotOf(overriding.overridden),
                .is_pure = overriding.is_pure}};
          }},
      declared.dispatch);
}

// A behavior is named by the method introducing it, at its position.
auto UnitLowerer::VirtualSlotOf(const hir::ClassMethodTarget& behavior) const
    -> mir::VirtualSlot {
  return mir::VirtualSlot{
      .introduced_by = TranslateMethodTarget(behavior).callable};
}

auto UnitLowerer::ConformanceOf(hir::ClassId cls) const
    -> std::vector<mir::ConformingBehavior> {
  const auto slot_of = [&](const hir::ClassMethodTarget& behavior) {
    return VirtualSlotOf(behavior);
  };
  std::vector<mir::ConformingBehavior> conforming;
  for (const hir::ConformingBehavior& answered :
       hir_->classes.Declaration(cls).conforming) {
    conforming.push_back(
        mir::ConformingBehavior{
            .interface_behavior = slot_of(answered.interface_behavior),
            .answered_by = answered.answered_by.transform(slot_of)});
  }
  return conforming;
}

auto UnitLowerer::MakeNamespaceCallableTarget(
    const hir::NamespaceSubroutineRef& ref) -> mir::DirectTarget {
  if (const auto known = namespace_callables_.find(ref);
      known != namespace_callables_.end()) {
    return mir::CallableTarget{.callable = known->second};
  }
  if (hir_->namespaces.IsOwn(ref.owner)) {
    throw InternalError(
        "MakeNamespaceCallableTarget: this unit's namespace defines every "
        "subroutine it declares before anything naming one lowers -- please "
        "report this as a bug");
  }
  // Another unit's subroutine is declared here with the signature that unit
  // published, under the identifier it published it by, which is how the
  // program's link spells it.
  const hir::SubroutinePrototype& published =
      hir_->namespaces.SubroutineOf(ref.owner, ref.subroutine).prototype;
  const mir::CallableId callable = unit_.AddSubroutineOfUnit(
      hir_->namespaces.KeyOf(ref.owner).unit_name,
      PrototypeOf(*this, published, std::nullopt));
  unit_.named_callables.push_back(
      mir::NamedCallable{.name = published.name, .body = callable});
  namespace_callables_.emplace(ref, callable);
  return mir::CallableTarget{.callable = callable};
}

auto UnitLowerer::NamespaceCellType(const hir::NamespaceValueRef& ref)
    -> mir::TypeId {
  return mir::ObservableCellOf(
      unit_.types,
      TranslateType(hir_->namespaces.VariableOf(ref.owner, ref.variable).type));
}

auto UnitLowerer::NamespaceVariable(const hir::NamespaceValueRef& ref)
    -> mir::StaticVariableId {
  if (const auto known = namespace_variables_.find(ref);
      known != namespace_variables_.end()) {
    return known->second;
  }
  if (hir_->namespaces.IsOwn(ref.owner)) {
    throw InternalError(
        "UnitLowerer::NamespaceVariable: this unit's namespace defines every "
        "variable it keeps before anything naming one lowers -- please report "
        "this as a bug");
  }
  // Another unit's variable is a cell declared here under the name that unit
  // published it by, which is how the program's link spells it.
  const mir::StaticVariableId variable = unit_.static_variables.Add(
      mir::StaticVariableDecl{
          .type = NamespaceCellType(ref),
          .defining_unit = hir_->namespaces.KeyOf(ref.owner).unit_name});
  unit_.named_static_variables.push_back(
      mir::NamedStaticVariable{
          .name = hir_->namespaces.VariableOf(ref.owner, ref.variable).name,
          .variable = variable});
  namespace_variables_.emplace(ref, variable);
  return variable;
}

void UnitLowerer::DefineOwnNamespaceMember(
    const hir::NamespaceValueRef& ref, mir::StaticVariableId defined) {
  if (!namespace_variables_.emplace(ref, defined).second) {
    throw InternalError(
        "UnitLowerer::DefineOwnNamespaceMember: this unit's namespace defines "
        "a variable twice -- please report this as a bug");
  }
}

void UnitLowerer::DefineOwnNamespaceMember(
    const hir::NamespaceSubroutineRef& ref, mir::CallableId defined) {
  if (!namespace_callables_.emplace(ref, defined).second) {
    throw InternalError(
        "UnitLowerer::DefineOwnNamespaceMember: this unit's namespace defines "
        "a subroutine twice -- please report this as a bug");
  }
}

auto UnitLowerer::PublishedSubroutineSlot(
    hir::ScopeClassId scope_class, hir::PublishedCallableId callable) const
    -> mir::VirtualSlot {
  return mir::VirtualSlot{
      .introduced_by =
          PublishedMethodOf(ScopeClassIdentity(scope_class), callable)};
}

}  // namespace lyra::lowering::hir_to_mir
