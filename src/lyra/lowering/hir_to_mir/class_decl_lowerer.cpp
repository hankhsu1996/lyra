#include "lyra/lowering/hir_to_mir/class_decl_lowerer.hpp"

#include <algorithm>
#include <expected>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/class_code.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/declared_initial_value.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/randomization.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_bring_up.hpp"
#include "lyra/lowering/hir_to_mir/subroutine_call.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/random_qualifier.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Whether a property of type `type` holds class handles, itself or as the
// elements of an array of them, so what is random of it is the objects they
// reach (LRM 18.4) rather than a value of its own.
auto HoldsHandles(const hir::TypePool& types, hir::TypeId type) -> bool {
  const hir::Type& chosen = types.Get(ChosenValueType(types, type));
  return chosen.Is<hir::ClassHandleType>() ||
         chosen.Is<hir::ImportedClassHandleType>();
}

// One of what `randomize()` asks of a class, as its body is written: handed
// the object, and then the call's problem, as a reference to it, where
// `problem_type` is that reference's type.
class HookBody {
 public:
  // A body handed the problem, and where the call of `randomize()` was written
  // where `reports_at_the_call`, which every call in it that reports takes as
  // its own.
  template <typename MakeFrame>
  HookBody(
      UnitLowerer& unit_lowerer, const ClassShape& shape,
      const MakeFrame& make_frame, std::optional<mir::TypeId> problem_type,
      bool reports_at_the_call)
      : unit_lowerer_(&unit_lowerer),
        code_(mir::CallableCode::Defined(diag::SourceSpan{})),
        bindings_(unit_lowerer.Unit(), code_),
        bound_(BindImplicitParameters(
            unit_lowerer,
            make_frame(link_)
                .WithBlock(&code_.Body())
                .WithBindings(&bindings_)
                .WithRunsAsFunctionCall(true),
            shape, CallableForm::kInstanceMember)),
        problem_(problem_type.transform([&](mir::TypeId type) {
          return Handed{
              .local = bindings_.DeclareAnonymous(type), .type = type};
        })) {
    if (problem_.has_value()) {
      bound_.params.push_back(problem_->local);
    }
    if (reports_at_the_call) {
      code_.caller_location = bindings_.DeclareAnonymous(
          unit_lowerer.Unit().builtins.source_location);
      bound_.params.push_back(*code_.caller_location);
    }
  }
  HookBody(const HookBody&) = delete;
  auto operator=(const HookBody&) -> HookBody& = delete;
  HookBody(HookBody&&) = delete;
  auto operator=(HookBody&&) -> HookBody& = delete;
  ~HookBody() = default;

  [[nodiscard]] auto Unit() const -> mir::CompilationUnit& {
    return unit_lowerer_->Unit();
  }
  [[nodiscard]] auto Block() const -> mir::Builder {
    return bound_.frame.Builder();
  }
  [[nodiscard]] auto Frame() const -> const WalkFrame& {
    return bound_.frame;
  }

  // The object the hook runs on, as the pointer its body holds.
  [[nodiscard]] auto Self() const -> mir::ExprId {
    return Block().Add(MakeSelfRefExpr(Frame()));
  }
  // The problem, as the reference the hook was handed, and as itself.
  [[nodiscard]] auto ProblemReference() -> mir::ExprId {
    return Block().ReadLocal(problem_->local, problem_->type);
  }
  [[nodiscard]] auto ProblemLocal() const -> mir::LocalId {
    return problem_->local;
  }
  [[nodiscard]] auto HandedType() const -> mir::TypeId {
    return problem_->type;
  }
  [[nodiscard]] auto Problem() -> mir::ExprId {
    return Block().Read(
        Block().Add(
            mir::MakeDerefExpr(
                ProblemReference(), Unit().builtins.constraint_problem)));
  }

  [[nodiscard]] auto Call(
      mir::Callee callee, std::vector<mir::ExprId> arguments,
      mir::TypeId type) const -> mir::ExprId {
    return Block().Add(
        mir::Expr{
            .data =
                mir::CallExpr{
                    .callee = std::move(callee),
                    .arguments = std::move(arguments)},
            .type = type});
  }
  void Run(mir::Callee callee, std::vector<mir::ExprId> arguments) const {
    Block().AppendStmt(
        mir::ExprStmt{
            .expr = Call(
                std::move(callee), std::move(arguments),
                Unit().builtins.void_type)});
  }

  // A reference to the part `path` reaches, of type `type`.
  [[nodiscard]] auto Name(const AccessPath& path, mir::TypeId type)
      -> NamedReference {
    mir::Builder block = Block();
    const mir::TypeId reference_type =
        *ParamTypeOf(Unit(), type, hir::ParamDirection::kRef);
    const mir::LocalId reference = bindings_.DeclareAnonymous(reference_type);
    block.AppendStmt(
        mir::LocalDeclStmt{
            .target = reference,
            .init = AtType(
                Unit(), block, PathReference(Unit(), block, path),
                reference_type)});
    return NamedReference{
        .local = reference, .reference_type = reference_type, .type = type};
  }

  // The finished body, which the library calls on an object of the class.
  [[nodiscard]] auto Finish() -> mir::CallableCode {
    code_.params = std::move(bound_.params);
    code_.result_type = Unit().builtins.void_type;
    return std::move(code_);
  }

 private:
  UnitLowerer* unit_lowerer_;
  ScopeChainNode link_{};
  mir::CallableCode code_;
  CallableBindings bindings_;
  BoundImplicitParameters bound_;
  // The parameter the problem is handed in, and its type.
  struct Handed {
    mir::LocalId local;
    mir::TypeId type;
  };
  std::optional<Handed> problem_;
};

// The body the class `base` answers `callback` with, one of the callbacks
// every class answers for `randomize()`, which a class extending it calls
// directly to do what its base does first.
auto BaseHookTarget(
    UnitLowerer& unit_lowerer, hir::ClassId base,
    support::LibraryCallback callback) -> mir::DirectTarget {
  if (unit_lowerer.Hir().classes.IsOwn(base)) {
    return mir::CallableTarget{
        .callable =
            unit_lowerer.ClassCallablesOf(base).hooks->BodyOf(callback)};
  }
  const mir::ClassId declared = unit_lowerer.ClassIdentity(base);
  const std::optional<mir::CallableId> body =
      unit_lowerer.Unit().GetClass(declared).CallbackBody(callback);
  if (!body.has_value()) {
    throw InternalError(
        "BaseHookTarget: a class of another unit gives no body to a callback "
        "every class answers for randomize() -- please report this as a bug");
  }
  return mir::CallableTarget{.callable = *body};
}

// One body of the class and the cells it keeps past an activation, paired so
// each is brought up against the body its identity is scoped to.
struct BodyStatics {
  const hir::ProceduralBody* body;
  std::string_view name;
  std::span<const StaticCellBinding> statics;
};

// Brings up the cells this class owns rather than an object of it (LRM 8.9),
// into the bodies its owner brings its own storage up in (LRM 10.5). Which
// owner that is was settled where the cells were declared; this only writes
// where it was told.
//
// Every cell the class keeps -- its static properties and its methods' static
// variables alike -- takes its declared representation and its type's value
// where the owner constructs its storage, because the storage arrives with
// none and an initializer of any instance may reach the cell before this
// owner's own initializers run (LRM 10.5). A source-written value then stores
// through the cell in the value phase, and the default case needs no statement
// there. The values are written in the order the class lists them, because an
// initializer may read a property declared before it. What the class's bodies
// keep for themselves -- what a `disable` or an assertion control acts on --
// follows, its cell being the class's for the same reason.
auto LowerStaticStorageInto(
    UnitLowerer& unit_lowerer, const StructuralScopeLowerer* declaring_scope,
    const hir::ClassDecl& hir_class, const hir::ClassDeclaration& declared,
    const ClassShape& shape, const DeclaredScopes& scopes,
    std::span<const BodyStatics> body_statics, const StorageBringUp& bring_up)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const WalkFrame& frame = bring_up.value;
  mir::Builder block = frame.Builder();
  mir::Builder construct_block = bring_up.construct.Builder();
  ProcessLowerer lowerer(
      unit_lowerer, declaring_scope, hir_class.static_init, std::nullopt, frame,
      scopes, {});

  const auto cell_type_of = [&](hir::StaticPropertyId property) {
    return mir::ObservableCellOf(
        unit.types, unit_lowerer.TranslateType(
                        declared.static_properties.Get(property).type));
  };
  for (const hir::StaticPropertyId prop_id : declared.static_properties.Ids()) {
    const mir::ExprId installed = construct_block.Add(BuildStaticStorageAccess(
        unit, bring_up.construct,
        shape.static_property_translation.Get(prop_id), cell_type_of(prop_id),
        mir::EnclosingHops{}));
    const mir::ExprId prototype = BuildDeclaredInitialValue(
        unit_lowerer, bring_up.construct,
        declared.static_properties.Get(prop_id).type);
    construct_block.AppendStmt(
        mir::ExprStmt{
            .expr = construct_block.Add(
                mir::MakeCapabilityInstallCallExpr(
                    installed, prototype, support::BuiltinFn::kInitialize,
                    unit.builtins.void_type))});
  }
  for (const hir::StaticPropertyInit& init : hir_class.static_property_inits) {
    // The initializer is written in the class, or in the block or method of it
    // declaring the variable, whose name a construct in it reports (LRM
    // 21.2.1.5).
    const hir::Expr& value = hir_class.static_init.exprs.Get(init.value);
    const WalkFrame named = frame.WithScopeName(
        init.lexical_scope.has_value() ? scopes.Get(*init.lexical_scope).name
                                       : hir_class.fixed_name);
    auto value_or = lowerer.LowerExpr(value, named);
    if (!value_or) return std::unexpected(std::move(value_or.error()));
    const mir::ExprId value_id = block.Add(*std::move(value_or));
    const mir::ExprId target = block.Add(BuildStaticStorageAccess(
        unit, frame, shape.static_property_translation.Get(init.target),
        cell_type_of(init.target), mir::EnclosingHops{}));
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(BuildStoreExpr(
                unit, block, AccessPath{.owner = target, .descent = {}},
                value_id))});
  }

  // What a body keeps for itself comes up in the same phases. Each body is
  // lowered against its own cells, since a declaration's identity is scoped to
  // the body's arena.
  for (const BodyStatics& body : body_statics) {
    ProcessLowerer body_lowerer(
        unit_lowerer, declaring_scope, *body.body, std::nullopt, frame, scopes,
        body.statics);
    for (const StaticCellBinding& binding : body.statics) {
      BringUpStaticCell(body_lowerer, *body.body, bring_up, binding);
    }
  }
  return {};
}

}  // namespace

auto ClassDeclLowerer::Declared() const -> const hir::ClassDeclaration& {
  return owner_->Hir().classes.Declaration(hir_class_id_);
}

auto ClassDeclLowerer::DeclareShape(
    ClassShape* declaring_shape, std::span<const PlacedProperty> placed_statics)
    -> diag::Result<void> {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::ClassDecl& hir_class = *hir_class_;
  const hir::ClassDeclaration& declared = Declared();

  const mir::TypeId self_pointer_type = unit_lowerer.Unit().types.Intern(
      mir::Type{mir::PointerType{
          .pointee = object_type_,
          .ownership = mir::PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kMutable}});

  // A class extending nothing the source wrote still extends the root every
  // object does; an interface class has no object and extends nothing at all
  // (LRM 8.26).
  std::optional<mir::ClassRef> base_ref;
  if (declared.base.has_value()) {
    base_ref = mir::ClassRef(unit_lowerer.ClassIdentity(*declared.base));
  } else if (!declared.is_interface_class) {
    base_ref = mir::ClassRef{mir::ClassObjectRootRef{}};
  }
  std::vector<mir::ClassId> implements;
  implements.reserve(declared.implements.size());
  for (const hir::ClassId iface : declared.implements) {
    implements.push_back(unit_lowerer.ClassIdentity(iface));
  }

  ClassShape shape{
      .identity = unit_lowerer.Hir().classes.PathOf(hir_class_id_),
      .base = base_ref,
      .implements = std::move(implements),
      .self_pointer_type = self_pointer_type,
      .declaring_instance = std::nullopt,
      .scope_declarations = std::nullopt,
      .ctor_prefix_params = {},
      .fields = {},
      .named_fields = {},
      .static_properties = {},
      .named_static_properties = {},
      .library_callbacks = {},
      .static_property_translation = {},
      .contained = {},
      .is_final = false,
      .is_interface = declared.is_interface_class};

  // A property (LRM 8.4) becomes the field at its position, laid out as every
  // unit declaring the class lays it out. The instance the class's objects
  // belong to (LRM 6.22) is a borrow: it is built during elaboration and
  // outlives every object of the class, so nothing here owns it.
  ClassFields fields = unit_lowerer.ClassFieldsOf(declared);
  for (PropertyField& property : fields.properties) {
    shape.AddNamedField(std::move(property.name), property.type);
  }
  if (declared.instance_scope.has_value()) {
    const std::optional<mir::FieldId> member =
        fields.declaring_instance.transform(
            [&](mir::TypeId type) { return shape.AddField(type); });
    shape.declaring_instance = DeclaringInstance{
        .type = unit_lowerer.Unit().builtins.scope_ptr, .member = member};
    if (member.has_value()) {
      unit_lowerer.RecordDeclaringInstanceField(class_id_, *member);
    }
  }

  // Everything the class keeps for itself rather than per object goes to one
  // pool, chosen by what replicates the class declaration (LRM 6.22, 8.9): a
  // class a namespace unit declares owns its cells, and one a structural scope
  // declares is replicated with that scope, so its cells are fields of the
  // instance and each instance has its own. Static properties -- its methods'
  // static variables among them -- and what a `disable` naming one of its
  // blocks invalidates all take the same answer, because the question is the
  // same one.
  const StaticStorageOwner class_storage =
      declaring_shape != nullptr
          ? StaticStorageOwner{InstanceStorage{
                .owner = declaring_scope_->ClassId(), .shape = declaring_shape}}
          : StaticStorageOwner{
                ClassStorage{.owner = class_id_, .shape = &shape}};

  // What the class keeps (LRM 8.9, 6.21) takes its cells in the order its list
  // places it, recorded as the loop goes. That pool also takes what the
  // class's bodies keep for themselves -- what a `disable` or an assertion
  // control acts on -- so a cell's position in it is not its position in the
  // source.
  //
  // Each is an observable cell, as every variable no object holds is. A static
  // property needs no object, so any process may write it while another waits
  // on it, and a continuous assignment may take it as an operand and must
  // re-evaluate when it changes (LRM 8.9, 9.4.2, 10.3.2). An instance property
  // is watched through the object holding it, and stays a plain value.
  shape.static_property_translation =
      base::Translation<hir::StaticPropertyId, StaticStorageHome>{
          declared.static_properties.size()};
  for (const hir::StaticPropertyId id : declared.static_properties.Ids()) {
    const hir::DeclaredStatic& sp = declared.static_properties.Get(id);
    const mir::TypeId cell_type = mir::ObservableCellOf(
        unit_lowerer.Unit().types, unit_lowerer.TranslateType(sp.type));
    const auto placed =
        std::ranges::find(placed_statics, id, &PlacedProperty::property);
    const StaticStorageHome home =
        placed != placed_statics.end()
            ? StaticStorageHome{InstanceFieldHome{.field = placed->field}}
            : DeclareStaticCell(class_storage, cell_type);
    // The class answers the name the source reaches the cell by only where the
    // class owns the cell. Where a structural scope replicates the class the
    // cell is storage of that scope's instance, reached as the field it is, and
    // the class-qualified name a source reference carries is resolved before
    // this layer rather than spelled on the storage.
    std::visit(
        Overloaded{
            [&](const ClassCellHome& cell) {
              shape.named_static_properties.push_back(
                  mir::NamedStaticProperty{
                      .name = sp.name, .slot = cell.property});
            },
            [](const InstanceFieldHome&) {},
            [](const UnitCellHome&) {
              throw InternalError(
                  "DeclareStaticProperties: a class property took a cell of a "
                  "unit's namespace");
            }},
        home);
    shape.static_property_translation.Append(home);
  }

  const auto bind_statics = [&](const hir::SubroutineDecl& decl) {
    return BindBodyCells(
        unit_lowerer, hir_class.procedural_scopes, class_storage, decl.body);
  };

  // Everything a peer may need about a method before its body exists is
  // settled here, in one pass over what the class declares. Each method is the
  // callable at its position, so a call resolves whatever order the two bodies
  // reach (LRM 13.7). What its body keeps past a call takes its cells on this
  // same shape. The method making a covergroup the class embeds (LRM
  // 19.4.1) is virtual, so a class extending this one makes its extension of
  // the covergroup through it.
  // The class states each once, whichever body settles its shape first.
  if (!unit_lowerer.HasClassShape(class_id_)) {
    for (const hir::MethodId id : declared.methods.Ids()) {
      if (std::optional<mir::VirtualDispatchRole> role =
              unit_lowerer.DispatchRoleOf(
                  hir::ClassMethodTarget{
                      .owner = hir_class_id_, .method = id})) {
        unit_lowerer.Unit().StateDispatchRole(
            unit_lowerer.ClassMethodCallable(class_id_, id), *std::move(role));
      }
    }
  }
  std::vector<StaticCellBindings> method_statics;
  method_statics.reserve(hir_class.methods.size());
  for (const hir::MethodId id : hir_class.methods.Ids()) {
    method_statics.push_back(bind_statics(hir_class.methods.Get(id)));
  }
  // Every callable after the methods sits at the identity the class took for
  // it; those answering what `randomize()` asks (LRM 18.6) are the bodies the
  // library calls.
  const ClassCallables& callables =
      unit_lowerer.ClassCallablesOf(hir_class_id_);
  if (callables.hooks.has_value()) {
    for (const auto& [id, callback] : callables.hooks->Callbacks()) {
      shape.library_callbacks.emplace(callback, id);
    }
  }
  method_statics_ = {hir_class.methods.size(), std::move(method_statics)};
  ctor_static_bindings_ = bind_statics(hir_class.constructor);

  // A class object is reached by member select rather than by scope name (LRM
  // 23.7), so no hierarchical path reaches a block inside a method through an
  // object. A `disable` written inside a method's block still names the block,
  // and what such a target belongs to is the class:
  // a method is automatic (LRM 8.6), and LRM 9.6.2 disables a block inside an
  // automatic task for every concurrent execution of it, so one cell serves
  // every object of the class.
  //
  // A block of a method a covergroup the class embeds is sampled at triggers
  // the event of the record of each instance the object holds (LRM 19.3).
  BlockEventTriggers block_events;
  AddEmbeddedBlockEvents(
      unit_lowerer, hir_class_id_, *replicating_, block_events);
  scopes_ = ScopesOwningDisableTargets(
      hir_class.procedural_scopes, hir_class.fixed_name, class_storage,
      mir::LibraryTypeOf(
          unit_lowerer.Unit().types, support::LibraryDecl::kCancellationTarget),
      block_events);

  if (!unit_lowerer.HasClassShape(class_id_)) {
    unit_lowerer.DefineClassShape(class_id_, std::move(shape));
  }
  return {};
}

auto ClassDeclLowerer::BodyFrame(
    const WalkFrame& declaring_frame, mir::Class& mir_class,
    ScopeChainNode& link) const -> WalkFrame {
  const WalkFrame frame = declaring_frame
                              .WithClass(
                                  {.cls = &mir_class,
                                   .id = class_id_,
                                   .enclosing = std::nullopt,
                                   .published = std::nullopt},
                                  link)
                              .WithScopeName(hir_class_->fixed_name);
  const std::optional<DeclaringInstance>& instance =
      owner_->GetClassShape(class_id_).declaring_instance;
  // An interface class keeps no instance; what of its code runs is handed one.
  if (!instance.has_value() || !instance->member.has_value()) {
    return frame.WithStructuralBase(NoScope{});
  }
  return frame.WithStructuralBase(
      ScopeThroughMember{.member = *instance->member});
}

// Each hook starts with what the class it extends does -- a source class by
// the body that class gave it, which it calls directly, and the part every
// object starts with by nothing at all -- and then adds what the class
// declares itself.
void ClassDeclLowerer::DefineRandomizationHooks(
    const WalkFrame& declaring_frame, mir::Class& mir_class,
    const RandomizationHooks& hooks, CompiledClassCode& compiled) const {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::ClassDecl& hir_class = *hir_class_;
  const hir::ClassDeclaration& declared = Declared();
  const ClassShape& shape = unit_lowerer.GetClassShape(class_id_);
  const auto make_frame = [&](ScopeChainNode& link) {
    return BodyFrame(declaring_frame, mir_class, link);
  };
  // A hook is handed the problem as each constraint block it calls is.
  const std::optional<mir::TypeId> handed = ConstraintProblemParamTypeOf(
      unit_lowerer.Unit(), hir::SubroutineKind::kConstraintBlock);
  const auto finish = [&](HookBody& body, support::LibraryCallback callback) {
    compiled.callables.emplace(hooks.BodyOf(callback), body.Finish());
  };
  const auto begin = [&](HookBody& body, support::LibraryCallback callback) {
    if (!declared.base.has_value()) {
      return;
    }
    body.Run(
        mir::Direct{
            .target = BaseHookTarget(unit_lowerer, *declared.base, callback),
            .receiver =
                BuildObjectDeref(body.Unit(), body.Block(), body.Self())},
        {body.ProblemReference()});
  };
  // Each random variable the class declares (LRM 18.4): each property
  // declared random, an instance one through the object and a static one
  // through its cell, and of a structure declared random each member its type
  // declares random, at any depth. Each is visited with the part of its type
  // the source wrote, which says whether it holds handles, whose objects are
  // what is random of it.
  const auto each_random_variable = [&](HookBody& body, const auto& visit) {
    mir::CompilationUnit& unit = body.Unit();
    const hir::CompilationUnit& hir = unit_lowerer.Hir();
    const auto walk = [&](const auto& self, AccessPath path,
                          hir::TypeId hir_type, mir::TypeId type,
                          support::RandomQualifier random) -> void {
      const hir::Type& held = hir.types.Get(hir_type);
      const auto* structure_type = held.As<hir::UnpackedStructType>();
      if (structure_type == nullptr) {
        visit(path, hir_type, type, random);
        return;
      }
      const hir::UnpackedStructDefinition& structure =
          hir.DefinitionOf(*structure_type);
      for (std::uint32_t i = 0; i < structure.fields.size(); ++i) {
        const hir::UnpackedAggregateField& member = structure.fields[i];
        if (!support::IsRandom(member.random)) {
          continue;
        }
        const mir::TypeId member_type = unit_lowerer.TranslateType(member.type);
        self(
            self,
            DescendInto(
                path, MemberStep(
                          unit_lowerer, body.Block(), held,
                          base::ComponentIndex{.value = i}, member_type)),
            member.type, member_type, member.random);
      }
    };
    for (const hir::FieldId id : declared.properties.Ids()) {
      const hir::DeclaredProperty& field = declared.properties.Get(id);
      if (!support::IsRandom(field.random)) {
        continue;
      }
      const mir::FieldId slot{id.value};
      const mir::TypeId type = mir_class.fields.Get(slot).type;
      walk(
          walk,
          AccessPath{
              .owner =
                  ObjectProperty{
                      .object = body.Self(),
                      .property =
                          mir::ClassFieldTarget{
                              .owner = class_id_, .slot = slot},
                      .type = type},
              .descent = {}},
          field.type, type, field.random);
    }
    for (const hir::StaticPropertyId id : declared.static_properties.Ids()) {
      const hir::DeclaredStatic& property = declared.static_properties.Get(id);
      if (!support::IsRandom(property.random)) {
        continue;
      }
      const mir::TypeId type = unit_lowerer.TranslateType(property.type);
      walk(
          walk,
          AccessPath{
              .owner = body.Block().Add(BuildStaticStorageAccess(
                  unit, body.Frame(), shape.static_property_translation.Get(id),
                  mir::ObservableCellOf(unit.types, type),
                  mir::EnclosingHops{})),
              .descent = {}},
          property.type, type, property.random);
    }
  };

  {
    HookBody body(unit_lowerer, shape, make_frame, handed, true);
    begin(body, support::LibraryCallback::kClassRandVariables);
    each_random_variable(
        body, [&](const AccessPath& path, hir::TypeId hir_type,
                  mir::TypeId type, support::RandomQualifier random) {
          if (HoldsHandles(unit_lowerer.Hir().types, hir_type)) {
            return;
          }
          const NamedReference named = body.Name(path, type);
          if (const std::optional<mir::ExprId> members =
                  ChosenMembers(unit_lowerer, body.Block(), hir_type)) {
            body.Run(
                mir::Direct{.target = support::BuiltinFn::kConstraintMembers},
                {body.Problem(), named.Reference(body.Block()), *members});
          }
          AppendRandomWalk(
              body.Unit(), body.Block(), [&] { return body.Problem(); },
              random == support::RandomQualifier::kRandc
                  ? support::BuiltinFn::kConstraintRandc
                  : support::BuiltinFn::kConstraintRand,
              {}, named);
        });
    finish(body, support::LibraryCallback::kClassRandVariables);
  }

  {
    HookBody body(unit_lowerer, shape, make_frame, handed, false);
    begin(body, support::LibraryCallback::kClassConstrain);
    for (const hir::MethodId id : hir_class.methods.Ids()) {
      const hir::SubroutineDecl& method = hir_class.methods.Get(id);
      const mir::CallableId callable =
          unit_lowerer.ClassMethodCallable(class_id_, id);
      const std::optional<mir::VirtualDispatchRole>& role =
          mir::VirtualDispatchOf(unit_lowerer.Unit(), callable);
      // A block overriding one of the class it extends is reached by that
      // class's call, which dispatches to it.
      if (!role.has_value() ||
          !std::holds_alternative<mir::IntroducesVirtualSlot>(*role)) {
        continue;
      }
      mir::Builder block = body.Block();
      mir::CompilationUnit& unit = body.Unit();
      const auto name = [&](std::string text) {
        return BuildStringValueExpr(unit, block, std::move(text));
      };
      mir::ExprId enabled{};
      switch (method.kind) {
        case hir::SubroutineKind::kTask:
        case hir::SubroutineKind::kFunction:
          continue;
        case hir::SubroutineKind::kConstraintBlock:
          enabled = body.Call(
              mir::Direct{
                  .target = support::BuiltinFn::kConstraintBlockEnabled},
              {block.AsValue(unit.types, body.Self()), name(method.name)},
              unit.builtins.machine_bool);
          break;
        case hir::SubroutineKind::kStaticConstraintBlock:
          enabled = body.Call(
              mir::Direct{
                  .target = support::BuiltinFn::kStaticConstraintBlockEnabled},
              {name(StaticConstraintModeKey(
                  unit_lowerer.Hir(), hir_class_id_, method.name))},
              unit.builtins.machine_bool);
          break;
      }
      const mir::VirtualSlot slot = CanonicalVirtualSlot(callable, *role);
      mir::Block then_block;
      mir::Builder then_block_builder = block.Into(then_block);
      then_block_builder.AppendStmt(
          mir::ExprStmt{
              .expr = then_block_builder.Add(
                  mir::Expr{
                      .data =
                          mir::CallExpr{
                              .callee =
                                  mir::Virtual{
                                      .receiver = BuildObjectDeref(
                                          unit, then_block_builder,
                                          AsIntroducer(
                                              unit, then_block_builder,
                                              then_block_builder.Add(
                                                  MakeSelfRefExpr(
                                                      body.Frame())),
                                              slot)),
                                      .slot = slot},
                              .arguments = {then_block_builder.ReadLocal(
                                  body.ProblemLocal(), body.HandedType())}},
                      .type = unit.builtins.void_type})});
      block.AppendStmt(
          mir::IfStmt{
              .condition = enabled,
              .then_scope = block.AddScope(std::move(then_block)),
              .else_scope = std::nullopt});
    }
    finish(body, support::LibraryCallback::kClassConstrain);
  }

  {
    HookBody body(unit_lowerer, shape, make_frame, handed, true);
    begin(body, support::LibraryCallback::kClassRandObjects);
    each_random_variable(
        body, [&](const AccessPath& path, hir::TypeId hir_type,
                  mir::TypeId type, support::RandomQualifier) {
          if (!HoldsHandles(unit_lowerer.Hir().types, hir_type)) {
            return;
          }
          AppendRandomWalk(
              body.Unit(), body.Block(), [&] { return body.Problem(); },
              support::BuiltinFn::kRandomizeNested, {}, body.Name(path, type));
        });
    finish(body, support::LibraryCallback::kClassRandObjects);
  }

  // The `pre_randomize` or `post_randomize` the class declares, called on the
  // object as a call written in the class names it: directly, since neither is
  // virtual, and handing on no report, since no evaluation makes the call.
  const auto calls_own =
      [&](const std::optional<RandomizationHooks::CallsDeclared>& hook) {
        if (!hook.has_value()) {
          return;
        }
        const hir::MethodId method = hook->method;
        HookBody body(unit_lowerer, shape, make_frame, std::nullopt, false);
        std::vector<mir::ExprId> arguments;
        if (ReportParamTypeOf(body.Unit(), hir_class.methods.Get(method).kind)
                .has_value()) {
          arguments.push_back(BuildReportHandedOn(body.Unit(), body.Frame()));
        }
        const mir::ExprId receiver =
            BuildObjectDeref(body.Unit(), body.Block(), body.Self());
        const mir::TypeId call_type =
            SubroutineCallTypeOf(unit_lowerer, hir_class.methods.Get(method));
        const mir::ExprId called = body.Call(
            mir::Direct{
                .target =
                    mir::CallableTarget{
                        .callable = unit_lowerer.ClassMethodCallable(
                            class_id_, method)},
                .receiver = receiver},
            std::move(arguments), call_type);
        body.Block().AppendStmt(mir::ExprStmt{.expr = called});
        compiled.callables.emplace(hook->body, body.Finish());
      };
  calls_own(hooks.pre_randomize);
  calls_own(hooks.post_randomize);
}

void ClassDeclLowerer::DefineInstanceBodies(
    const WalkFrame& declaring_frame, mir::Class& mir_class,
    CompiledClassCode& compiled) const {
  UnitLowerer& unit_lowerer = *owner_;
  const ClassShape& shape = unit_lowerer.GetClassShape(class_id_);
  const ClassCallables& callables =
      unit_lowerer.ClassCallablesOf(hir_class_id_);
  const mir::TypeId instance_type = unit_lowerer.Unit().builtins.scope_ptr;
  const auto define = [&](mir::CallableId callable, mir::CallableCode code) {
    compiled.callables.emplace(callable, std::move(code));
  };
  // What the object keeps reads the class's layout alone, which every body
  // states the class with, so only what it takes is stated here; what records
  // it in a new object climbs from this body's instance to the base's, so its
  // code is this body's.
  if (const std::optional<mir::CallableId> kept =
          callables.declaring_instance) {
    define(
        *kept, ClassDeclaringInstancePrototype(
                   shape.self_pointer_type, instance_type));
    define(
        unit_lowerer.DeclaringInstanceRecorderOf(class_id_),
        DeclaringInstanceRecorderBody(declaring_frame, mir_class));
  }
  // The declaration took one reach for each name of an interface class of an
  // instance it writes, in the order written, and the code states the way
  // each one goes.
  const std::vector<hir::InterfaceReach>& written =
      hir_class_->interface_reaches;
  const bool aligned =
      written.size() == callables.reaches.size() &&
      std::ranges::equal(
          written, callables.reaches,
          [&](const hir::InterfaceReach& named,
              const mir::InterfaceReach& taken) {
            return unit_lowerer.ClassIdentity(named.of) == taken.of;
          });
  if (!aligned) {
    throw InternalError(
        "ClassDeclLowerer::DefineInstanceBodies: the code of a class states "
        "the way to an instance for other than the interface classes its "
        "declaration names -- please report this as a bug");
  }
  for (std::size_t i = 0; i < written.size(); ++i) {
    // Handed the instance the class belongs to, as a static method is (LRM
    // 8.10), since the name reaches the same instance whatever object asks.
    mir::CallableCode code = mir::CallableCode::Defined(diag::SourceSpan{});
    CallableBindings bindings(unit_lowerer.Unit(), code);
    ScopeChainNode link{};
    BoundImplicitParameters bound = BindImplicitParameters(
        unit_lowerer,
        BodyFrame(declaring_frame, mir_class, link)
            .WithBlock(&code.Body())
            .WithBindings(&bindings)
            .WithRunsAsFunctionCall(true),
        shape, CallableForm::kTypeAssociated);
    const mir::ExprId instance = BuildImplicitInstanceArgument(
        *declaring_scope_, bound.frame, written[i].reach);
    bound.frame.Builder().AppendStmt(mir::ReturnStmt{.value = instance});
    code.params = std::move(bound.params);
    code.result_type = instance_type;
    define(callables.reaches[i].reach, std::move(code));
  }
}

auto ClassDeclLowerer::DeclaringInstanceRecorderBody(
    const WalkFrame& declaring_frame, mir::Class& mir_class) const
    -> mir::CallableCode {
  UnitLowerer& unit_lowerer = *owner_;
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::CallableCode code = mir::CallableCode::Defined(diag::SourceSpan{});
  CallableBindings bindings(unit, code);
  ScopeChainNode link{};
  BoundImplicitParameters bound = BindImplicitParameters(
      unit_lowerer,
      BodyFrame(declaring_frame, mir_class, link)
          .WithBlock(&code.Body())
          .WithBindings(&bindings)
          .WithRunsAsFunctionCall(true),
      unit_lowerer.GetClassShape(class_id_),
      CallableForm::kRecordsDeclaringInstance);
  if (const std::optional<hir::DeclaringInstanceReach>& reach =
          hir_class_->base_call.declaring_instance) {
    mir::Builder block = bound.frame.Builder();
    const mir::ExprId instance =
        BuildImplicitInstanceArgument(*declaring_scope_, bound.frame, *reach);
    AppendDeclaringInstanceRecord(
        unit_lowerer, block, unit_lowerer.ClassIdentity(*Declared().base),
        block.Add(MakeSelfRefExpr(bound.frame)), instance);
  }
  code.params = std::move(bound.params);
  code.result_type = unit.builtins.void_type;
  return code;
}

auto ClassDeclLowerer::PopulateBodies(
    WalkFrame declaring_frame, StorageBringUp owner_bring_up)
    -> diag::Result<void> {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::ClassDecl& hir_class = *hir_class_;
  const hir::ClassDeclaration& declared = Declared();
  const ClassShape& shape = unit_lowerer.GetClassShape(class_id_);

  mir::Class mir_class = shape.OpenClass();
  mir_class.conforming = unit_lowerer.ConformanceOf(hir_class_id_);
  CompiledClassCode compiled;

  mir::CallableCode ctor_code =
      mir::CallableCode::Defined(declaring_frame.span);
  CallableBindings ctor_bindings(unit_lowerer.Unit(), ctor_code);
  mir::Builder ctor_block(ctor_code.Body(), declaring_frame.span);
  ScopeChainNode scope_link{};
  // The object it builds, which records from its creation the instance each
  // class of its lineage belongs to.
  BoundImplicitParameters bound = BindImplicitParameters(
      unit_lowerer,
      BodyFrame(declaring_frame, mir_class, scope_link)
          .WithBlock(&ctor_block.Body())
          .WithBindings(&ctor_bindings)
          .WithRunsAsFunctionCall(true),
      shape, CallableForm::kInstanceMember);
  const WalkFrame& frame = bound.frame;
  std::vector<mir::LocalId> ctor_params = std::move(bound.params);

  const hir::SubroutineDecl& ctor = hir_class.constructor;
  ProcessLowerer ctor_lowerer(
      unit_lowerer, declaring_scope_, ctor.body, ctor.root_stmt, frame, scopes_,
      ctor_static_bindings_);

  // Register the ctor formals early so a base-constructor arg (LRM 8.7) can
  // reference them: `super.new(a * 2)` in the derived ctor reads its own `a`
  // formal, and that lookup resolves through the same procedural-var
  // registry the ctor body uses. Formals land as MIR locals after the leading
  // parameters; the base-call arg exprs and every field initializer below read
  // them through that registry.
  ctor_lowerer.RegisterConstructorFormals(ctor, frame, ctor_params);
  // A construction is handed where to report what it reads (LRM 9.4.2), after
  // its formals, as a function is, and everything it evaluates -- its base's
  // arguments, its property initializers, its body -- states there what it
  // reaches through a handle as it reaches it.
  const mir::LocalId report = ctor_bindings.DeclareAnonymous(
      unit_lowerer.Unit().builtins.read_report_ptr);
  ctor_params.push_back(report);
  DeclareCallerLocation(
      unit_lowerer.Unit(), ctor.track_caller, ctor_bindings, ctor_code,
      ctor_params);
  auto reported_or =
      ctor_lowerer.BuildConstructionReport(frame, ctor.reads, report);
  if (!reported_or) return std::unexpected(std::move(reported_or.error()));
  const WalkFrame reporting =
      frame.WithEvaluationContext(ReportingEvaluation{.report = report});

  // Base construction (LRM 8.7): a derived class always constructs its base,
  // with the arguments the class states for it, as a statement of this
  // constructor before any property is initialized. The object is already of
  // the class it was created as (LRM 8.17 NOTE 2), so the base's constructor
  // runs on it as it is.
  if (declared.base.has_value()) {
    auto actuals = EmitConstructionActuals(
        ctor_lowerer, reporting, *declared.base, hir_class.base_call.arguments,
        [&] { return ctor_block.Add(MakeSelfRefExpr(frame)); });
    if (!actuals) return std::unexpected(std::move(actuals.error()));
    std::vector<mir::ExprId> base_args = *std::move(actuals);
    // The base's construction is part of this one, so it reports where this
    // one does.
    base_args.push_back(ctor_block.ReadLocal(
        report, unit_lowerer.Unit().builtins.read_report_ptr));
    mir::Builder entering_base = ctor_block.At(hir_class.base_call.span);
    const mir::ExprId object = BuildObjectDeref(
        unit_lowerer.Unit(), entering_base,
        entering_base.Add(MakeSelfRefExpr(frame)));
    entering_base.AppendStmt(
        mir::ExprStmt{
            .expr = entering_base.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target =
                            mir::CallableTarget{
                                .callable = unit_lowerer.ClassConstructor(
                                    unit_lowerer.ClassIdentity(
                                        *declared.base))},
                        .receiver = object},
                    std::move(base_args),
                    unit_lowerer.Unit().builtins.void_type))});
  }

  // Every property starts as a declaration that writes none does (LRM Table
  // 6-7), and then each one the source wrote an initializer for is assigned
  // that value, in the order the source declares them (LRM 8.7), before the
  // constructor body runs -- lowered through the constructor lowerer so a
  // property read resolves against the receiver, and in that order because an
  // initializer may read a property declared before it (LRM 10.5).
  const auto store = [&](hir::FieldId property, mir::ExprId value_id) {
    const mir::FieldId slot{property.value};
    const mir::ExprId self_ref = ctor_block.Add(MakeSelfRefExpr(frame));
    const mir::ExprId self_object =
        BuildObjectDeref(unit_lowerer.Unit(), ctor_block, self_ref);
    const mir::ExprId target = ctor_block.Add(
        mir::MakeFieldAccessExpr(
            self_object,
            mir::ClassFieldTarget{.owner = class_id_, .slot = slot},
            mir_class.fields.Get(slot).type));
    ctor_block.AppendStmt(
        mir::ExprStmt{
            .expr = ctor_block.Add(BuildStoreExpr(
                unit_lowerer.Unit(), ctor_block,
                AccessPath{.owner = target, .descent = {}}, value_id))});
  };
  for (const hir::FieldId property : declared.properties.Ids()) {
    store(
        property,
        BuildDeclaredInitialValue(
            unit_lowerer, frame, declared.properties.Get(property).type));
  }
  for (const hir::FieldInit& init : hir_class.field_inits) {
    auto value_or =
        ctor_lowerer.LowerExpr(ctor.body.exprs.Get(init.value), reporting);
    if (!value_or) return std::unexpected(std::move(value_or.error()));
    store(init.target, ctor_block.Add(*std::move(value_or)));
  }

  // Each method (LRM 8.6) is lowered as a callable this class owns, at its
  // position, where a call site that resolved before this body lowered already
  // reaches it; its body resolves `self` to the managed handle. A method is
  // what a name reaches, here and from another unit, so the class records the
  // name against the body.
  //
  // A pure virtual prototype (LRM 8.21) has no source-defined body to walk;
  // its MIR record still carries the signature -- receiver, named parameters,
  // and result type -- so the backend can emit the class's declaration, but
  // no body is produced, and the absence of one is what states the shape.
  const auto lower_method =
      [&](const hir::SubroutineDecl& method, CallableForm form,
          hir::MethodId method_id,
          const StaticCellBindings& statics) -> diag::Result<void> {
    const mir::CallableId callable =
        unit_lowerer.ClassMethodCallable(class_id_, method_id);
    mir_class.named_callables.push_back(
        mir::NamedCallable{.name = method.name, .body = callable});
    if (!method.root_stmt.has_value()) {
      // A prototype declares the interface its definitions implement, so it
      // reads that interface from the same declaration they do.
      compiled.callables.emplace(
          callable, PrototypeOf(unit_lowerer, method, shape.self_pointer_type));
      return {};
    }
    ScopeChainNode method_link{};
    const WalkFrame method_owner_frame =
        BodyFrame(declaring_frame, mir_class, method_link);
    ProcessLowerer method_lowerer(
        unit_lowerer, declaring_scope_, method.body, method.root_stmt,
        method_owner_frame, scopes_, statics);
    // A function's form a waited evaluation calls, and the form a constant
    // function call runs, go where the class took them.
    const ClassCallables& taken = unit_lowerer.ClassCallablesOf(hir_class_id_);
    const auto taken_for =
        [&](std::span<const std::pair<hir::MethodId, mir::CallableId>> forms)
        -> std::optional<TakenForm> {
      for (const auto& [of, form_id] : forms) {
        if (of == method_id) {
          return TakenForm{.callable = form_id, .compiled = &compiled};
        }
      }
      return std::nullopt;
    };
    // A method is automatic (LRM 8.6), so its formals and its result are its
    // body's own already; what it keeps for every call is a static variable it
    // declares, which the class keeps under the method's name.
    std::vector<SubroutineStatic> kept;
    for (const hir::StaticPropertyId property :
         declared.static_properties.Ids()) {
      const hir::DeclaredStatic& variable =
          declared.static_properties.Get(property);
      const std::vector<support::DefPathData>& within =
          variable.name.within.data;
      if (within.empty() ||
          within.front() != support::DefPathData{
                                support::SubroutineStep{.name = method.name}}) {
        continue;
      }
      kept.push_back(
          SubroutineStatic{
              .origin =
                  SubroutineStaticOrigin{
                      .variable =
                          hir::ClassStaticPropertyTarget{
                              .owner = hir_class_id_, .prop = property}},
              .name = variable.name.name,
              .type = variable.type});
    }
    const std::optional<TakenForm> constant_at =
        taken_for(taken.constant_forms);
    auto method_code_or = method_lowerer.Run(
        method, form, taken_for(taken.reporting_forms),
        constant_at.transform([&](const TakenForm& at) {
          return ConstantForm{.made_anew = kept, .at = at};
        }));
    if (!method_code_or) {
      return std::unexpected(std::move(method_code_or.error()));
    }
    compiled.callables.emplace(callable, *std::move(method_code_or));
    return {};
  };
  for (const hir::MethodId method_id : hir_class.methods.Ids()) {
    const hir::SubroutineDecl& method = hir_class.methods.Get(method_id);
    const CallableForm form =
        CallableFormOf(declared.methods.Get(method_id).dispatch);
    const StaticCellBindings& statics = method_statics_.Get(method_id);
    if (auto lowered = lower_method(method, form, method_id, statics);
        !lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
  }

  // The method making each covergroup the class embeds (LRM 19.4.1), named by
  // the covergroup's name, as the class's signature publishes it.
  for (const hir::MethodId method_id : declared.methods.Ids()) {
    const std::optional<hir::CovergroupId>& made =
        declared.methods.Get(method_id).makes;
    if (!made.has_value()) {
      continue;
    }
    const hir::CovergroupId covergroup = *made;
    const mir::CallableId callable =
        unit_lowerer.ClassMethodCallable(class_id_, method_id);
    ScopeChainNode factory_link{};
    auto factory = LowerCovergroupFactory(
        unit_lowerer, BodyFrame(declaring_frame, mir_class, factory_link),
        shape, covergroup, hir::CodeOf(*replicating_, covergroup));
    if (!factory) return std::unexpected(std::move(factory.error()));
    mir_class.named_callables.push_back(
        mir::NamedCallable{
            .name = hir::CovergroupFactoryName(
                unit_lowerer.Hir().covergroups.PathOf(covergroup)),
            .body = callable});
    compiled.callables.emplace(callable, *std::move(factory));
  }
  if (const std::optional<RandomizationHooks>& hooks =
          unit_lowerer.ClassCallablesOf(hir_class_id_).hooks) {
    DefineRandomizationHooks(declaring_frame, mir_class, *hooks, compiled);
  }
  DefineInstanceBodies(declaring_frame, mir_class, compiled);

  // The constructor body statements (LRM 8.7) run after base construction
  // and property initialization, so they follow both, already appended to the
  // ctor block. They are the body of `new`, a function the source named (LRM
  // 8.7), so a name reported inside them is that function's.
  auto body_or = ctor_lowerer.LowerConstructorBodyInto(
      ctor_lowerer.InRootScope(reporting));
  if (!body_or) return std::unexpected(std::move(body_or.error()));

  ctor_code.params = std::move(ctor_params);
  ctor_code.result_type = unit_lowerer.Unit().builtins.void_type;
  if (!declared.is_interface_class) {
    compiled.callables.emplace(
        unit_lowerer.ClassConstructor(class_id_), std::move(ctor_code));
  }

  std::vector<BodyStatics> body_statics;
  body_statics.reserve(hir_class.methods.size() + 1);
  for (const hir::MethodId method_id : hir_class.methods.Ids()) {
    const auto& method = hir_class.methods.Get(method_id);
    body_statics.push_back(
        BodyStatics{
            .body = &method.body,
            .name = method.name,
            .statics = method_statics_.Get(method_id)});
  }
  body_statics.push_back(
      BodyStatics{
          .body = &ctor.body,
          .name = "<ctor>",
          .statics = ctor_static_bindings_});

  // The cells these initializers write go wherever what replicates the class
  // declaration puts them, so the statements go wherever that owner is brought
  // up: a class a structural scope declares has them as fields of the instance,
  // brought up where that instance brings up its own, and one a namespace unit
  // declares has them as its own, brought up where that namespace brings up the
  // rest of what it owns. Either way once, each cell in place before any
  // initializer of the design runs (LRM 10.5).
  if (auto r = LowerStaticStorageInto(
          unit_lowerer, declaring_scope_, hir_class, declared, shape, scopes_,
          body_statics, owner_bring_up);
      !r) {
    return std::unexpected(std::move(r.error()));
  }

  // A class a design element's unit declares keeps its code in the body
  // realizing the scope its object's instance is, and is itself what every
  // body of the unit states alike.
  if (hir::RootsAnObject(unit_lowerer.Hir().definition)) {
    MoveCodeIntoBody(
        unit_lowerer, class_id_, std::move(compiled), declaring_frame,
        declaring_scope_->PublishedClassId());
    if (!unit_lowerer.Unit().classes.IsDefined(class_id_)) {
      unit_lowerer.Unit().DefineClass(
          class_id_, StateClassFromDeclaration(unit_lowerer, hir_class_id_));
    }
    return {};
  }
  DefineCompiledClass(
      unit_lowerer, class_id_, std::move(mir_class), std::move(compiled));
  return {};
}

}  // namespace lyra::lowering::hir_to_mir
