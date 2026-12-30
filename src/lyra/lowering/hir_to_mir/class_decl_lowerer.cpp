#include "lyra/lowering/hir_to_mir/class_decl_lowerer.hpp"

#include <algorithm>
#include <expected>
#include <functional>
#include <iterator>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/field_id.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/resolved_method.hpp"
#include "lyra/hir/static_property_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/class_code.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/declared_initial_value.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/object_change.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/sampled_history.hpp"
#include "lyra/lowering/hir_to_mir/sampled_places.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_bring_up.hpp"
#include "lyra/lowering/hir_to_mir/static_init_order.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/subroutine_call.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/enum_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/object_of_body.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/random_qualifier.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A body every class gives for what is asked of its objects, as it is written:
// handed the object, and then one value more where `handed_type` is its type --
// the problem of a call of `randomize()`, as a reference to it, where the
// object a shallow copy makes goes, or the object a copy assignment copies.
class HookBody {
 public:
  // A body of the class declared at `declared_at`, handed that value, and
  // where the call of `randomize()` or the copy was written where
  // `reports_at_the_call`, which every call in it that reports takes as its
  // own.
  template <typename MakeFrame>
  HookBody(
      UnitLowerer& unit_lowerer, source::SpanId declared_at,
      const ClassShape& shape, const MakeFrame& make_frame,
      std::optional<mir::TypeId> handed_type, bool reports_at_the_call)
      : unit_lowerer_(&unit_lowerer),
        code_(mir::CallableCode::Defined(declared_at)),
        bindings_(unit_lowerer.Unit(), code_),
        bound_(BindImplicitParameters(
            unit_lowerer,
            make_frame(link_)
                .WithBlock(&code_.Body())
                .WithBindings(&bindings_)
                .WithRunsAsFunctionCall(true),
            shape, CallableForm::kInstanceMember)),
        handed_(handed_type.transform([&](mir::TypeId type) {
          return HandedParameter{
              .local = bindings_.DeclareAnonymous(type), .type = type};
        })) {
    if (handed_.has_value()) {
      bound_.params.push_back(handed_->local);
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
  // The value the body was handed past the object, as the parameter holding
  // it and as read from there; and the problem, where that value is a
  // reference to the problem of a call of `randomize()`.
  [[nodiscard]] auto HandedLocal() const -> mir::LocalId {
    return handed_->local;
  }
  [[nodiscard]] auto HandedType() const -> mir::TypeId {
    return handed_->type;
  }
  [[nodiscard]] auto Handed() const -> mir::ExprId {
    return Block().ReadLocal(handed_->local, handed_->type);
  }
  [[nodiscard]] auto Problem() const -> mir::ExprId {
    return Block().Read(
        Block().Add(
            mir::MakeDerefExpr(Handed(), Unit().builtins.constraint_problem)));
  }

  [[nodiscard]] auto Call(
      mir::Callee callee, std::vector<mir::ExprId> arguments,
      mir::TypeId type) const -> mir::ExprId {
    return Block().Add(
        mir::MakeCallExpr(std::move(callee), std::move(arguments), type));
  }
  void Run(mir::Callee callee, std::vector<mir::ExprId> arguments) const {
    Block().AppendStmt(
        mir::ExprStmt{
            .expr = Call(
                std::move(callee), std::move(arguments),
                Unit().builtins.void_type)});
  }

  // A reference to the part `path` reaches, of type `type`.
  [[nodiscard]] auto Name(const AccessPath& path, mir::TypeId type) const
      -> NamedReference {
    mir::Builder block = Block();
    const mir::TypeId reference_type =
        *ParamTypeOf(Unit(), type, hir::ParamDirection::kRef);
    const mir::LocalId reference = DeclareLocal(
        Frame(),
        AtType(
            Unit(), block, PathReference(Unit(), block, path), reference_type));
    return NamedReference{
        .local = reference, .reference_type = reference_type, .type = type};
  }

  // The finished body, entered on an object of the class.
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
  // The parameter the value past the object is handed in, and its type.
  struct HandedParameter {
    mir::LocalId local;
    mir::TypeId type;
  };
  std::optional<HandedParameter> handed_;
};

// The body the class `base` answers `callback` with, one of the callbacks
// every class answers, which a class extending it calls directly to do what
// its base does first.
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
        "every class answers -- please report this as a bug");
  }
  return mir::CallableTarget{.callable = *body};
}

// The copy assignment of the class `base` (LRM 8.12), which a class extending
// it runs first, whichever unit defines `base`.
auto BaseCopyAssignment(UnitLowerer& unit_lowerer, hir::ClassId base)
    -> mir::DirectTarget {
  if (unit_lowerer.Hir().classes.IsOwn(base)) {
    return mir::CallableTarget{
        .callable = unit_lowerer.ClassCallablesOf(base).hooks->copy_assignment};
  }
  const std::optional<mir::CallableId> body =
      unit_lowerer.Unit()
          .GetClass(unit_lowerer.ClassIdentity(base))
          .copy_assignment;
  if (!body.has_value()) {
    throw InternalError(
        "BaseCopyAssignment: a class of another unit that a class extends has "
        "no copy assignment -- please report this as a bug");
  }
  return mir::CallableTarget{.callable = *body};
}

// One body of the class and the cells it keeps past an activation, paired so
// each is brought up against the body its identity is scoped to.
struct BodyStatics {
  const hir::ProceduralBody* body;
  std::span<const StaticCellBinding> statics;
};

// Each body of `hir_class` -- its methods, by `method_statics`, and its
// construction, by `ctor_statics` -- with the cells it keeps.
auto BodyStaticsOf(
    const hir::ClassDecl& hir_class,
    const base::Translation<hir::MethodId, StaticCellBindings>& method_statics,
    const StaticCellBindings& ctor_statics) -> std::vector<BodyStatics> {
  std::vector<BodyStatics> bodies;
  bodies.reserve(hir_class.methods.size() + 1);
  for (const hir::MethodId method_id : hir_class.methods.Ids()) {
    bodies.push_back(
        BodyStatics{
            .body = &hir_class.methods.Get(method_id).body,
            .statics = method_statics.Get(method_id)});
  }
  bodies.push_back(
      BodyStatics{
          .body = &hir_class.constructor.body, .statics = ctor_statics});
  return bodies;
}

// Gives every static property of the class `cls` -- its methods' static
// variables among them (LRM 6.21, 8.9) -- its declared representation and its
// type's value, in the body `frame` lowers where the owner of the cells
// constructs its storage, because the storage arrives with none and an
// initializer of any instance may reach the cell before the owner's own
// initializers run (LRM 10.5).
void InstallStaticProperties(
    UnitLowerer& unit_lowerer, hir::ClassId cls, const ClassShape& shape,
    const WalkFrame& frame) {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::ClassDeclaration& declared =
      unit_lowerer.Hir().classes.Declaration(cls);
  mir::Builder block = frame.Builder();
  for (const hir::StaticPropertyId prop_id : declared.static_properties.Ids()) {
    const mir::ExprId installed = block.Add(BuildStaticStorageAccess(
        unit, frame, shape.static_property_translation.Get(prop_id),
        unit_lowerer.StaticCellTypeOf(
            hir::ClassStaticPropertyTarget{.owner = cls, .prop = prop_id}),
        mir::EnclosingHops{}));
    const mir::ExprId prototype = BuildDeclaredInitialValue(
        unit_lowerer, frame, declared.static_properties.Get(prop_id).type);
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeCapabilityInstallCallExpr(
                    installed, prototype, support::BuiltinFn::kInitialize,
                    unit.builtins.void_type))});
  }
}

// A class whose static properties an initializer uses, or runs code that may,
// by how the initializer names it: its run-time class; and, for one the
// specialization settles (LRM 8.25), what the initializer names of it -- a
// static property, the class it constructs an object of, or the static method
// it calls, entered with the class's run-time class.
using ClassUse = std::variant<
    hir::RunTimeClassReach, hir::ResolvedStaticId, hir::ResolvedDefinition,
    hir::ResolvedMethodId>;

// The class `expr`, of the class `hir_class`, itself uses: one whose static
// property it names, whose static method it calls, or which it constructs an
// object of. Nothing where it uses none that keeps anything of its own; a cast
// only compares types, so it uses none.
auto ClassUsedBy(const hir::ClassDecl& hir_class, const hir::Expr& expr)
    -> std::optional<ClassUse> {
  const auto of_reach = [](const std::optional<hir::RunTimeClassReach>& reach) {
    return reach.transform(
        [](const hir::RunTimeClassReach& named) { return ClassUse{named}; });
  };
  if (const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data)) {
    const auto* property = std::get_if<hir::StaticPropertyRef>(&primary->data);
    if (property == nullptr) return std::nullopt;
    return std::visit(
        Overloaded{
            [](const hir::RunTimeClassStaticTarget& kept) {
              return std::optional<ClassUse>{kept.run_time_class};
            },
            [](const hir::ResolvedStaticTarget& resolved) {
              return std::optional<ClassUse>{resolved.position};
            },
            [](const hir::ClassStaticPropertyTarget&) {
              return std::optional<ClassUse>{};
            }},
        property->target);
  }
  if (const auto* call = std::get_if<hir::CallExpr>(&expr.data)) {
    if (const auto* named =
            std::get_if<hir::StaticMethodCallRef>(&call->callee)) {
      return of_reach(named->run_time_class);
    }
    const auto* resolved =
        std::get_if<hir::ResolvedMethodCallRef>(&call->callee);
    if (resolved == nullptr) return std::nullopt;
    switch (hir_class.resolved.methods.Get(resolved->method).lead) {
      case hir::ResolvedMethodLead::kRunTimeClass:
        return ClassUse{resolved->method};
      case hir::ResolvedMethodLead::kObject:
      case hir::ResolvedMethodLead::kNone:
        return std::nullopt;
    }
    throw InternalError("ClassUsedBy: unknown ResolvedMethodLead");
  }
  if (const auto* made = std::get_if<hir::ClassNewExpr>(&expr.data)) {
    return std::visit(
        Overloaded{
            [&](const hir::NamedConstruction& named) {
              return of_reach(named.run_time_class);
            },
            [](const hir::ResolvedConstruction& resolved) {
              return std::optional<ClassUse>{resolved.definition};
            }},
        made->construction);
  }
  return std::nullopt;
}

// The classes the static initializers of `hir_class` use, each once, which are
// initialized ahead of it as JVMS 5.5 has a class initialized before the first
// use of it.
auto ClassesInitializersUse(const hir::ClassDecl& hir_class)
    -> std::vector<ClassUse> {
  std::vector<ClassUse> uses;
  for (const hir::Expr& expr : hir_class.static_init.code.exprs) {
    std::optional<ClassUse> used = ClassUsedBy(hir_class, expr);
    if (used.has_value() && !std::ranges::contains(uses, *used)) {
      uses.push_back(*std::move(used));
    }
  }
  return uses;
}

// Appends to `frame`'s block what gives the class `used` names the values its
// declarations assign, where nothing has yet. `reader` reads what a body of the
// class reaches a run-time class through.
void AppendInitializationOf(
    const UnitLowerer& unit_lowerer, const ExprLowerer& reader,
    const WalkFrame& frame, const ClassUse& used) {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  std::visit(
      Overloaded{
          [&](const hir::RunTimeClassReach& reach) {
            AppendRuntimeEffectStmt(
                unit_lowerer, block,
                support::BuiltinFn::kInitializeRunTimeClass,
                {BuildReachedRunTimeClass(reader, frame, reach)});
          },
          [&](hir::ResolvedStaticId property) {
            AppendRuntimeEffectStmt(
                unit_lowerer, block,
                support::BuiltinFn::kInitializeResolvedStatic,
                {BuildOwnRunTimeClass(frame, unit),
                 mir::BuildMachineCount(unit, block, property.value)});
          },
          [&](const hir::ResolvedDefinition& constructed) {
            AppendRuntimeEffectStmt(
                unit_lowerer, block,
                support::BuiltinFn::kInitializeResolvedDefinition,
                OperandsNamingResolvedDefinition(unit, frame, constructed));
          },
          [&](hir::ResolvedMethodId method) {
            AppendRuntimeEffectStmt(
                unit_lowerer, block,
                support::BuiltinFn::kInitializeRunTimeClass,
                {BuildRunTimeClassOfResolvedMethod(unit, frame, method)});
          }},
      used);
}

// Stores, in the body `frame` lowers, the value the source wrote for each
// static property that has one, through its cell. They are written in the
// order the class lists them, because an initializer may read a property
// declared before it; the default case needs no statement. `histories` is
// where the sampled value functions of the initializers keep their operands.
auto InitializeStaticProperties(
    UnitLowerer& unit_lowerer, const StructuralScopeLowerer* declaring_scope,
    const hir::ClassDecl& hir_class, hir::ClassId cls, const ClassShape& shape,
    const DeclaredScopes& scopes, const KeptHistories& histories,
    const WalkFrame& frame) -> diag::Result<void> {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  ExprLowerer lowerer(
      unit_lowerer, declaring_scope, hir_class.static_init.code, histories);
  for (const hir::StaticPropertyInit& init : hir_class.static_property_inits) {
    // The initializer is written in the class, or in the block or method of it
    // declaring the variable, whose name a construct in it reports (LRM
    // 21.2.1.5).
    const hir::Expr& value = hir_class.static_init.code.exprs.Get(init.value);
    const WalkFrame named = frame.WithScopeName(
        init.lexical_scope.has_value() ? scopes.Get(*init.lexical_scope).name
                                       : hir_class.fixed_name);
    auto value_or = lowerer.LowerExpr(value, named);
    if (!value_or) return std::unexpected(std::move(value_or.error()));
    const mir::ExprId value_id = block.Add(*std::move(value_or));
    const mir::ExprId target = block.Add(BuildStaticStorageAccess(
        unit, frame, shape.static_property_translation.Get(init.target),
        unit_lowerer.StaticCellTypeOf(
            hir::ClassStaticPropertyTarget{.owner = cls, .prop = init.target}),
        mir::EnclosingHops{}));
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(BuildStoreExpr(
                unit, block, AccessPath{.owner = target, .descent = {}},
                value_id))});
  }
  return {};
}

// Brings up the cells this class owns rather than an object of it (LRM 8.9),
// into the bodies its owner brings its own storage up in (LRM 10.5). Which
// owner that is was settled where the cells were declared; this only writes
// where it was told. The static properties of a class with no run-time class
// are the owner's to bring up; otherwise each run-time class brings up its own
// instead (LRM 8.25). What the class's bodies keep for themselves -- what a
// `disable` or an assertion control acts on -- follows, its cell being the
// owner's for the same reason: an instance's, the class's, or the run-time
// class's whose completion `bring_up` then lowers.
auto LowerStaticStorageInto(
    UnitLowerer& unit_lowerer, const StructuralScopeLowerer* declaring_scope,
    const hir::ClassDecl& hir_class, hir::ClassId cls, const ClassShape& shape,
    const DeclaredScopes& scopes, const KeptHistories& init_histories,
    std::span<const BodyStatics> body_statics, const StorageBringUp& bring_up)
    -> diag::Result<void> {
  const WalkFrame& frame = bring_up.value;
  if (!hir::HasRunTimeClass(unit_lowerer.Hir().classes.Declaration(cls))) {
    InstallStaticProperties(unit_lowerer, cls, shape, bring_up.construct);
    if (auto initialized = InitializeStaticProperties(
            unit_lowerer, declaring_scope, hir_class, cls, shape, scopes,
            init_histories, frame);
        !initialized) {
      return initialized;
    }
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

auto ClassDeclLowerer::DeclareShape(ClassShape* declaring_shape)
    -> diag::Result<void> {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::ClassDecl& hir_class = *hir_class_;
  const diag::FailureContext at_class(hir_class.span);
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
      .has_run_time_class = hir::HasRunTimeClass(declared),
      .declarer = std::nullopt,
      .run_time_class = std::nullopt,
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
  // unit declaring the class lays it out. The run-time class an object was made
  // of (LRM 6.22, 8.25) is a borrow: it is the program's data or made as the
  // design resolves, and outlives every object, so nothing here owns it.
  LayOutClassFields(
      unit_lowerer.ClassFieldsOf(hir_class_id_), shape.fields,
      shape.named_fields);
  if (RecordsRunTimeClass(declared)) {
    shape.run_time_class = unit_lowerer.RunTimeClassMemberOf(hir_class_id_);
  }

  // What the class's bodies keep for themselves rather than per object goes to
  // one pool, chosen by what replicates the class declaration (LRM 6.22, 8.9):
  // one a structural scope declares is replicated with that scope, so its cells
  // are fields of the instance and each instance has its own, and a class a
  // namespace unit declares owns its cells. Static properties -- its methods'
  // static variables among them -- take that pool's answer where the class has
  // no run-time class; otherwise each of its run-time classes is a type of its
  // own (LRM 8.25), so each keeps its own, in the object it holds them in. A
  // namespace replicates nothing, so what the bodies of such a class keep is
  // each run-time class's too, in that same object, made as this unit's
  // extension of the class every unit lays the static properties out in. A
  // class an instance declares has one run-time class in each instance
  // declaring it, so the instance keeps them instead.
  if (hir::HasRunTimeClass(declared)) {
    statics_class_ = declaring_scope_ != nullptr
                         ? unit_lowerer.StaticsClassOf(hir_class_id_)
                         : unit_lowerer.Unit().DeclareClass();
  }
  base::Arena<mir::FieldDecl, mir::FieldId> kept_by_run_time_class;
  const StaticStorageOwner class_storage = [&] -> StaticStorageOwner {
    if (declaring_shape != nullptr) {
      return InstanceStorage{
          .owner = declaring_scope_->ClassId(), .shape = declaring_shape};
    }
    if (RunTimeClassKeepsBodyCells()) {
      return RunTimeClassStorage{
          .owner = *statics_class_, .fields = &kept_by_run_time_class};
    }
    return ClassStorage{.owner = class_id_, .shape = &shape};
  }();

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
    const hir::ClassStaticPropertyTarget property{
        .owner = hir_class_id_, .prop = id};
    const StaticStorageHome home =
        hir::HasRunTimeClass(declared)
            ? StaticStorageHome{RunTimeClassStaticsHome{
                  .field = unit_lowerer.StaticsFieldOf(property)}}
            : DeclareStaticCell(
                  class_storage, unit_lowerer.StaticCellTypeOf(property));
    // The class answers the name the source reaches the cell by only where the
    // class owns the cell. A run-time class's cell is reached through the
    // run-time class, and the class-qualified name a source reference carries
    // is resolved before this layer rather than spelled on the storage.
    std::visit(
        Overloaded{
            [&](const ClassCellHome& cell) {
              shape.named_static_properties.push_back(
                  mir::NamedStaticProperty{
                      .name = sp.name, .slot = cell.property});
            },
            [](const RunTimeClassStaticsHome&) {},
            [](const InstanceFieldHome&) {
              throw InternalError(
                  "DeclareShape: a class property took a field of an instance "
                  "-- please report this as a bug");
            },
            [](const UnitCellHome&) {
              throw InternalError(
                  "DeclareShape: a class property took a cell of a unit's "
                  "namespace -- please report this as a bug");
            }},
        home);
    shape.static_property_translation.Append(home);
  }

  const auto bind_statics = [&](const hir::SubroutineDecl& decl) {
    const diag::FailureContext at(decl.span);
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
  // it; those answering what `randomize()` and a shallow copy ask (LRM 18.6,
  // 8.12) are the bodies the library calls.
  const ClassCallables& callables =
      unit_lowerer.ClassCallablesOf(hir_class_id_);
  if (callables.hooks.has_value()) {
    for (const auto& [id, callback] : callables.hooks->Callbacks()) {
      shape.library_callbacks.emplace(callback, id);
    }
  }
  method_statics_ = {hir_class.methods.size(), std::move(method_statics)};
  ctor_static_bindings_ = bind_statics(hir_class.constructor);
  static_init_histories_ = DeclareScopeHistories(
      unit_lowerer, class_storage, hir_class.static_init.code);

  // A class object is reached by member select rather than by scope name (LRM
  // 23.7), so no hierarchical path reaches a block inside a method through an
  // object. A `disable` written inside a method's block still names the block,
  // and what such a target belongs to is the type: a method is automatic (LRM
  // 8.6), and LRM 9.6.2 disables a block inside an automatic task for every
  // concurrent execution of it, so one cell serves every object of the type,
  // kept in the pool above.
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

  // A covergroup the class embeds is a type wherever the class is (LRM 6.22,
  // 8.25), so what it keeps for its type is kept with what the class's bodies
  // keep.
  for (const hir::CovergroupId embedded :
       hir::EmbeddedCovergroupsOf(declared.methods)) {
    embedded_covergroups_
        .emplace_back(
            unit_lowerer, embedded, hir::CodeOf(*replicating_, embedded),
            declaring_scope_)
        .DeclareShape(class_storage, std::nullopt);
  }

  // Each run-time class holds its static properties in an object of a class
  // this unit defines, which preparing it makes.
  if (statics_class_.has_value()) {
    DefineStaticsClass(unit_lowerer, hir_class_id_);
  }
  if (RunTimeClassKeepsBodyCells()) {
    DefineOwnStaticsClass(
        unit_lowerer, hir_class_id_, *statics_class_,
        std::move(kept_by_run_time_class));
  }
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
                              .WithScopeName(hir_class_->fixed_name)
                              .WithResolvedMembers(hir_class_->resolved);
  // A class a namespace holds counts from no instance. One a scope declares
  // counts from that scope's, the first its run-time class is applied to.
  const WalkFrame based = frame.WithStructuralBase(
      Declared().instance_scope.has_value()
          ? StructuralBase{ScopeThroughRunTimeClass{}}
          : StructuralBase{NoScope{}});
  // An interface class records nothing; what of its code runs is handed its
  // run-time class.
  const std::optional<RunTimeClassThroughMember>& recorded =
      owner_->GetClassShape(class_id_).run_time_class;
  if (!recorded.has_value()) {
    return based;
  }
  return based.WithOwnRunTimeClass(*recorded);
}

// Each hook starts with what the class it extends does -- a source class by
// the body that class gave it, which it calls directly, and the part every
// object starts with by nothing at all -- and then adds what the class
// declares itself.
void ClassDeclLowerer::DefineRandomizationHooks(
    const WalkFrame& declaring_frame, mir::Class& mir_class,
    const ClassObjectHooks& hooks, CompiledClassCode& compiled) const {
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
        {body.Handed()});
  };
  // Each random variable the class declares (LRM 18.4), an instance one
  // through the object and a static one through its cell, visited whole.
  const auto each_random_variable = [&](HookBody& body, const auto& walk) {
    mir::CompilationUnit& unit = body.Unit();
    for (const hir::FieldId id : declared.properties.Ids()) {
      const hir::DeclaredProperty& field = declared.properties.Get(id);
      if (!support::IsRandom(field.random)) {
        continue;
      }
      const mir::FieldId slot{id.value};
      const mir::TypeId type = mir_class.fields.Get(slot).type;
      walk(
          AccessPath{
              .owner =
                  ObjectProperty{
                      .object = body.Self(),
                      .object_is = ObjectIs::kThis,
                      .property =
                          mir::ClassFieldTarget{
                              .owner = class_id_, .slot = slot},
                      .type = type},
              .descent = {}},
          type, field.random);
    }
    for (const hir::StaticPropertyId id : declared.static_properties.Ids()) {
      const hir::DeclaredStatic& property = declared.static_properties.Get(id);
      if (!support::IsRandom(property.random)) {
        continue;
      }
      const mir::TypeId type = unit_lowerer.TranslateType(property.type);
      walk(
          AccessPath{
              .owner = body.Block().Add(BuildStaticStorageAccess(
                  unit, body.Frame(), shape.static_property_translation.Get(id),
                  mir::ObservableCellOf(unit.types, type),
                  mir::EnclosingHops{})),
              .descent = {}},
          type, property.random);
    }
  };

  {
    HookBody body(
        unit_lowerer, hir_class_->span, shape, make_frame, handed, true);
    begin(body, support::LibraryCallback::kClassRandVariables);
    each_random_variable(
        body, [&](const AccessPath& path, mir::TypeId type,
                  support::RandomQualifier random) {
          if (mir::HoldsHandles(body.Unit(), type)) {
            return;
          }
          const NamedReference named = body.Name(path, type);
          if (const std::optional<mir::TypeId> enumeration =
                  EnumerationMadeOf(body.Unit(), type)) {
            body.Run(
                mir::Direct{.target = support::BuiltinFn::kConstraintMembers},
                {body.Problem(), named.Reference(body.Block()),
                 mir::BuildEnumMemberTable(
                     body.Unit(), body.Block(), *enumeration)});
          }
          AppendRandomWalk(
              body.Unit(), body.Block(), [&] { return body.Problem(); },
              RandomWalkCall{
                  .entry = support::IsCyclic(random)
                               ? support::BuiltinFn::kConstraintRandc
                               : support::BuiltinFn::kConstraintRand,
                  .operands = {named.Reference(body.Block())}},
              {}, named);
        });
    finish(body, support::LibraryCallback::kClassRandVariables);
  }

  {
    HookBody body(
        unit_lowerer, hir_class_->span, shape, make_frame, handed, false);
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
                  mir::MakeCallExpr(
                      mir::Virtual{
                          .receiver = BuildObjectDeref(
                              unit, then_block_builder,
                              AsIntroducer(
                                  unit, then_block_builder,
                                  then_block_builder.Add(
                                      MakeSelfRefExpr(body.Frame())),
                                  slot)),
                          .slot = slot},
                      {then_block_builder.ReadLocal(
                          body.HandedLocal(), body.HandedType())},
                      unit.builtins.void_type))});
      block.AppendStmt(
          mir::IfStmt{
              .condition = enabled,
              .then_scope = block.AddScope(std::move(then_block)),
              .else_scope = std::nullopt});
    }
    finish(body, support::LibraryCallback::kClassConstrain);
  }

  {
    HookBody body(
        unit_lowerer, hir_class_->span, shape, make_frame, handed, true);
    begin(body, support::LibraryCallback::kClassRandObjects);
    each_random_variable(
        body, [&](const AccessPath& path, mir::TypeId type,
                  support::RandomQualifier) {
          if (!mir::MayHoldRandomHandle(body.Unit(), type)) {
            return;
          }
          const NamedReference named = body.Name(path, type);
          AppendRandomWalk(
              body.Unit(), body.Block(), [&] { return body.Problem(); },
              RandomWalkCall{
                  .entry = support::BuiltinFn::kRandomizeNested,
                  .operands = {named.Reference(body.Block())}},
              {}, named);
        });
    finish(body, support::LibraryCallback::kClassRandObjects);
  }

  // The `pre_randomize` or `post_randomize` the class declares, called on the
  // object as a call written in the class names it: directly, since neither is
  // virtual, and handing on no report, since no evaluation makes the call.
  const auto calls_own =
      [&](const std::optional<ClassObjectHooks::CallsDeclared>& hook) {
        if (!hook.has_value()) {
          return;
        }
        const hir::MethodId method = hook->method;
        HookBody body(
            unit_lowerer, hir_class_->span, shape, make_frame, std::nullopt,
            false);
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

// The copy assignment assigns each property what it holds in the object
// copied, as an assignment of it copies it (LRM 8.12), after the class extended
// assigns its own, as a construction builds the class extended first. A
// property the copy does not take, such as the variable naming a covergroup
// the class embeds, of which the copy makes no instance, holds the value its
// type starts with. The shallow copy makes an object of the class, with no
// constructor run, and runs the copy assignment on it. What an object records
// of the run-time class it was made of (LRM 6.22, 8.25) is the source's, and
// is recorded as the copy is made, before anything runs on it, since a body of
// a class a scope declares reads it on entry, as `new` records it.
void ClassDeclLowerer::DefineCopy(
    const WalkFrame& declaring_frame, mir::Class& mir_class,
    const ClassObjectHooks& hooks, CompiledClassCode& compiled) const {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::ClassDeclaration& declared = Declared();
  const ClassShape& shape = unit_lowerer.GetClassShape(class_id_);
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const auto make_frame = [&](ScopeChainNode& link) {
    return BodyFrame(declaring_frame, mir_class, link);
  };

  {
    HookBody body(
        unit_lowerer, hir_class_->span, shape, make_frame,
        shape.self_pointer_type, false);
    mir::Builder block = body.Block();
    if (declared.base.has_value()) {
      body.Run(
          mir::Direct{
              .target = BaseCopyAssignment(unit_lowerer, *declared.base),
              .receiver = BuildObjectDeref(unit, block, body.Self())},
          {ObjectAs(
              block, body.Handed(),
              unit_lowerer.SelfPointerTo(
                  unit_lowerer.ClassIdentity(*declared.base)))});
    }
    for (const hir::FieldId id : declared.properties.Ids()) {
      if (!declared.properties.Get(id).copied) {
        continue;
      }
      const mir::FieldId slot{id.value};
      const auto property_of = [&](mir::ExprId object, ObjectIs object_is) {
        return AccessPath{
            .owner =
                ObjectProperty{
                    .object = object,
                    .object_is = object_is,
                    .property =
                        mir::ClassFieldTarget{.owner = class_id_, .slot = slot},
                    .type = mir_class.fields.Get(slot).type},
            .descent = {}};
      };
      const mir::ExprId held = PathValue(
          unit, block, property_of(body.Handed(), ObjectIs::kOperand));
      block.AppendStmt(
          mir::ExprStmt{
              .expr = block.Add(BuildStoreExpr(
                  unit, block, property_of(body.Self(), ObjectIs::kThis),
                  held))});
    }
    compiled.callables.emplace(hooks.copy_assignment, body.Finish());
    mir_class.copy_assignment = hooks.copy_assignment;
  }

  {
    const mir::TypeId held_as = mir::ObjectRootHandle(unit.types);
    HookBody body(
        unit_lowerer, hir_class_->span, shape, make_frame,
        mir::BorrowedPointerTo(
            unit.types, held_as, support::Mutability::kMutable),
        true);
    mir::Builder block = body.Block();
    const mir::TypeId handle = unit.types.Intern(
        mir::Type{mir::ManagedRefType{.pointee = object_type_}});
    const mir::LocalId made = DeclareLocal(
        body.Frame(), block.Add(mir::MakeCreatedObjectExpr(handle)));
    if (shape.run_time_class.has_value()) {
      const mir::ClassFieldTarget& member = shape.run_time_class->member;
      block.AppendStmt(
          mir::ExprStmt{
              .expr = block.Add(
                  mir::MakeAssignExpr(
                      unit.builtins,
                      BuildRunTimeClassMember(
                          unit, block, block.ReadLocal(made, handle), member),
                      block.Read(BuildRunTimeClassMember(
                          unit, block, body.Self(), member))))});
    }
    body.Run(
        mir::Direct{
            .target = mir::CallableTarget{.callable = hooks.copy_assignment},
            .receiver = BuildObjectDeref(
                unit, block,
                BuildObjectPointer(
                    unit, block, block.ReadLocal(made, handle)))},
        {block.Read(body.Self())});
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeAssignExpr(
                    unit.builtins,
                    block.Add(mir::MakeDerefExpr(body.Handed(), held_as)),
                    ConvertToType(
                        unit, block, block.ReadLocal(made, handle),
                        held_as)))});
    compiled.callables.emplace(hooks.clone, body.Finish());
  }
}

// Each property the class's own bodies read the sampled value of, kept as it
// stands; the library calls this body for each class of an object's lineage,
// and the object keeps a property two of them read once.
auto ClassDeclLowerer::SampledKeeping(
    const WalkFrame& declaring_frame, mir::Class& mir_class,
    const SampledProperties& sampled) const -> mir::CallableCode {
  UnitLowerer& unit_lowerer = *owner_;
  const hir::ClassRegistry& classes = unit_lowerer.Hir().classes;
  const ClassShape& shape = unit_lowerer.GetClassShape(class_id_);
  const auto make_frame = [&](ScopeChainNode& link) {
    return BodyFrame(declaring_frame, mir_class, link);
  };
  HookBody body(
      unit_lowerer, hir_class_->span, shape, make_frame, std::nullopt, false);
  mir::CompilationUnit& unit = body.Unit();
  mir::Builder block = body.Block();
  for (const hir::ClassPropertyTarget& property : sampled.Properties()) {
    const mir::TypeId type =
        unit_lowerer.TranslateType(classes.Declaration(property.owner)
                                       .properties.Get(property.field)
                                       .type);
    body.Run(
        mir::Direct{
            .target = support::BuiltinFn::kKeepSampledProperty,
            .type_arguments = {type}},
        {PropertyReference(
            unit, block, body.Self(),
            unit_lowerer.TranslateClassPropertyTarget(property), type)});
  }
  return body.Finish();
}

auto ClassDeclLowerer::DefineRunTimeClassBodies(
    const WalkFrame& declaring_frame, mir::Class& mir_class,
    CompiledClassCode& compiled) const -> diag::Result<void> {
  UnitLowerer& unit_lowerer = *owner_;
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::ClassDeclaration& declared = Declared();
  const ClassShape& shape = unit_lowerer.GetClassShape(class_id_);
  const ClassCallables& callables =
      unit_lowerer.ClassCallablesOf(hir_class_id_);
  const mir::TypeId pointer = mir::RunTimeClassPointer(unit.types);

  // A class whose code is held apart from it is stated with the bodies reading
  // only its own layout; any other is stated with the rest of what it
  // compiled.
  if (!unit_lowerer.HoldsCodeApart(hir_class_id_)) {
    if (DeclaresRunTimeClassMember(unit_lowerer.Hir().classes, declared)) {
      mir_class.run_time_class = shape.run_time_class->member.slot;
    }
    if (hir::HasRunTimeClass(declared)) {
      mir_class.statics = unit_lowerer.StaticsClassOf(hir_class_id_);
    }
    for (const auto& [property, initializer] :
         callables.property_initializers) {
      compiled.callables.emplace(
          initializer,
          PropertyInitializerBody(
              unit_lowerer, declared.properties.Get(property).type));
    }
  }

  // Each is handed the run-time class it acts on, as a static method is (LRM
  // 8.10), and runs on no object.
  const auto compose =
      [&](const auto& write) -> diag::Result<mir::CallableCode> {
    mir::CallableCode code = mir::CallableCode::Defined(hir_class_->span);
    CallableBindings bindings(unit, code);
    ScopeChainNode link{};
    BoundImplicitParameters bound = BindImplicitParameters(
        unit_lowerer,
        BodyFrame(declaring_frame, mir_class, link)
            .WithBlock(&code.Body())
            .WithBindings(&bindings)
            .WithRunsAsFunctionCall(true),
        shape, CallableForm::kTypeAssociated);
    if (diag::Result<void> written = write(bound.frame); !written) {
      return std::unexpected(std::move(written.error()));
    }
    code.params = std::move(bound.params);
    code.result_type = unit.builtins.void_type;
    return code;
  };
  const auto define = [&](mir::CallableId callable,
                          const auto& write) -> diag::Result<void> {
    auto code = compose(write);
    if (!code) return std::unexpected(std::move(code.error()));
    compiled.callables.emplace(callable, *std::move(code));
    return {};
  };

  if (const std::optional<mir::CallableId> link = callables.link) {
    mir_class.link = *link;
    const auto write = [&](const WalkFrame& frame) -> diag::Result<void> {
      mir::Builder block = frame.Builder();
      const hir::RunTimeClassLinkage& linkage =
          hir_class_->run_time_class_linkage;
      const auto reached = [&](const hir::RunTimeClassReach& reach) {
        return std::visit(
            Overloaded{
                [&](const hir::ScopeRunTimeClass& made) -> mir::ExprId {
                  return declaring_scope_->ScopeRunTimeClass(frame, made.slot);
                },
                [](const hir::ClassRunTimeClass&) -> mir::ExprId {
                  throw InternalError(
                      "DefineRunTimeClassBodies: a class an instance declares "
                      "names a run-time class through its own -- please report "
                      "this as a bug");
                },
                [&](const hir::ProgramRunTimeClass& named) -> mir::ExprId {
                  return BuildProgramRunTimeClassRead(unit, block, named);
                }},
            reach);
      };
      const mir::ExprId base =
          linkage.base.has_value()
              ? reached(*linkage.base)
              : block.Add(
                    mir::Expr{.data = mir::NullLiteral{}, .type = pointer});
      std::vector<mir::ExprId> local_interfaces;
      local_interfaces.reserve(linkage.local_interfaces.size());
      for (const hir::RunTimeClassReach& reach : linkage.local_interfaces) {
        local_interfaces.push_back(reached(reach));
      }
      block.AppendStmt(
          mir::ExprStmt{
              .expr = block.Add(
                  mir::MakeBuiltinCall(
                      unit, block.Body(), support::BuiltinFn::kLinkRunTimeClass,
                      std::nullopt,
                      {BuildOwnRunTimeClass(frame, unit), base,
                       mir::BuildMachineArray(
                           unit, block, pointer, std::move(local_interfaces))},
                      unit.builtins.void_type))});
      return {};
    };
    if (auto defined = define(*link, write); !defined) {
      return defined;
    }
  }

  const auto prepares = [&](const WalkFrame& frame) -> diag::Result<void> {
    if (!statics_class_.has_value()) {
      throw InternalError(
          "DefineRunTimeClassBodies: a class that prepares a run-time class "
          "has no class to hold its static properties in -- please report "
          "this as a bug");
    }
    mir::Builder block = frame.Builder();
    const mir::TypeId statics_handle = unit.types.Intern(
        mir::Type{mir::ManagedRefType{
            .pointee = unit.types.Intern(
                mir::Type{mir::ObjectType{.of = *statics_class_}})}});
    const mir::ExprId held = BuildNewObject(
        unit_lowerer, frame, *statics_class_, statics_handle, std::nullopt, {});
    AppendRuntimeEffectStmt(
        unit_lowerer, block, support::BuiltinFn::kKeepRunTimeClassStatics,
        {BuildOwnRunTimeClass(frame, unit), held});
    // Each cell then takes its declared representation and its type's value
    // before any initializer of the design reads it (LRM 10.5), and so does
    // what the class's bodies keep where this run-time class keeps it.
    InstallStaticProperties(unit_lowerer, hir_class_id_, shape, frame);
    if (!RunTimeClassKeepsBodyCells()) return {};
    return LowerStaticStorageInto(
        unit_lowerer, declaring_scope_, *hir_class_, hir_class_id_, shape,
        scopes_, static_init_histories_,
        BodyStaticsOf(*hir_class_, method_statics_, ctor_static_bindings_),
        StorageBringUp{.construct = frame, .resolve = frame, .value = frame});
  };
  switch (declared.run_time_classes) {
    case hir::RunTimeClassMaker::kNone:
      break;
    case hir::RunTimeClassMaker::kProgram: {
      auto code = compose(prepares);
      if (!code) return std::unexpected(std::move(code.error()));
      unit.object_entries.emplace(
          unit.AddNamespaceCallable(*std::move(code)),
          mir::StaticsObject{
              .class_path = unit_lowerer.Hir().classes.PathOf(hir_class_id_)});
      break;
    }
    case hir::RunTimeClassMaker::kInstance:
      mir_class.prepare = callables.prepare.value();
      if (auto defined = define(*mir_class.prepare, prepares); !defined) {
        return defined;
      }
      break;
  }

  if (const std::optional<mir::CallableId> initialize = callables.initialize) {
    mir_class.initialize = *initialize;
    if (auto defined = define(
            *initialize,
            [&](const WalkFrame& frame) -> diag::Result<void> {
              // Each class the initializers here use is initialized ahead of
              // them, outside the extent they run in.
              mir::Builder block = frame.Builder();
              const ExprLowerer reader(
                  unit_lowerer, declaring_scope_, hir_class_->static_init.code,
                  static_init_histories_);
              for (const ClassUse& used : ClassesInitializersUse(*hir_class_)) {
                AppendInitializationOf(unit_lowerer, reader, frame, used);
              }
              mir::Block initializers;
              const WalkFrame in_initializers = frame.WithBlock(&initializers);
              if (auto initialized = InitializeStaticProperties(
                      unit_lowerer, declaring_scope_, *hir_class_,
                      hir_class_id_, shape, scopes_, static_init_histories_,
                      in_initializers);
                  !initialized) {
                return initialized;
              }
              AppendInitializationOfWhatIsUsed(
                  unit_lowerer, block, initializers);
              // The initializers are the class's declaration's, so they run
              // as the declarations of where it is declared do: of the
              // instance declaring it, or of the namespace whose unit it is.
              if (declared.instance_scope.has_value()) {
                WrapInScopeStaticInitExtent(
                    unit_lowerer, in_initializers, initializers);
              } else {
                WrapInNamespaceStaticInitExtent(unit_lowerer, initializers);
              }
              const mir::BlockId extent =
                  block.AddScope(std::move(initializers));
              block.AppendStmt(mir::BlockStmt{.scope = extent});
              return {};
            });
        !defined) {
      return defined;
    }
  }
  return {};
}

void ClassDeclLowerer::PopulateBodies(
    WalkFrame declaring_frame, StorageBringUp owner_bring_up) {
  const diag::FailureContext at_class(hir_class_->span);
  // Every body below states the properties it reads the sampled value of, so
  // what the class's objects keep is known once the last of them is lowered.
  SampledProperties sampled_properties;
  declaring_frame = declaring_frame.WithSampledProperties(sampled_properties);
  // So is the storage they read it of. Where a run-time class keeps what the
  // class's bodies keep, that storage may be reached only through it, so each
  // run-time class arms it rather than what declares the class.
  SampledPlaces sampled_places;
  if (RunTimeClassKeepsBodyCells()) {
    declaring_frame = declaring_frame.WithSampledPlaces(sampled_places);
  }
  UnitLowerer& unit_lowerer = *owner_;
  const hir::ClassDecl& hir_class = *hir_class_;
  const hir::ClassDeclaration& declared = Declared();
  const ClassShape& shape = unit_lowerer.GetClassShape(class_id_);
  // Each part of the class's code is its own text -- what the construction
  // reports, the base's arguments, each initializer, each method, the
  // constructor's body -- so one holding what is not yet supported is reported
  // and the next is still lowered.
  bool refused = false;
  const auto lowered = [&](diag::Result<void> part) {
    if (!part) {
      unit_lowerer.Report(std::move(part.error()));
      refused = true;
    }
  };

  mir::Class mir_class = shape.OpenClass();
  mir_class.conforming = unit_lowerer.ConformanceOf(hir_class_id_);
  CompiledClassCode compiled;

  const hir::SubroutineDecl& ctor = hir_class.constructor;
  mir::CallableCode ctor_code = mir::CallableCode::Defined(ctor.span);
  CallableBindings ctor_bindings(unit_lowerer.Unit(), ctor_code);
  mir::Builder ctor_block(ctor_code.Body(), declaring_frame.span);
  ScopeChainNode scope_link{};
  // The object it builds, which records from its creation the run-time class
  // it was made of, where its class has any.
  BoundImplicitParameters bound = BindImplicitParameters(
      unit_lowerer,
      BodyFrame(declaring_frame, mir_class, scope_link)
          .WithBlock(&ctor_block.Body())
          .WithBindings(&ctor_bindings)
          .WithRunsAsFunctionCall(true),
      shape, CallableForm::kInstanceMember);
  const WalkFrame& frame = bound.frame;
  std::vector<mir::LocalId> ctor_params = std::move(bound.params);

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
      unit_lowerer.Unit().builtins.access_report_ptr);
  ctor_params.push_back(report);
  DeclareCallerLocation(
      unit_lowerer.Unit(), ctor.track_caller, ctor_bindings, ctor_code,
      ctor_params);
  lowered(ctor_lowerer.BuildConstructionReport(ctor, frame, report));
  const WalkFrame reporting =
      frame.WithEvaluationContext(ReportingEvaluation{.report = report});

  // Base construction (LRM 8.7): a derived class always constructs its base,
  // with the arguments the class states for it, as a statement of this
  // constructor before any property is initialized. The object is already of
  // the class it was created as (LRM 8.17 NOTE 2), so the base's constructor
  // runs on it as it is.
  const auto construct_base = [&](hir::ClassId base) -> diag::Result<void> {
    const diag::FailureContext at(hir_class.base_call.span);
    auto actuals = EmitConstructionActuals(
        ctor_lowerer, reporting, ConstructorOf(unit_lowerer, base),
        hir_class.base_call.arguments,
        [&] { return ctor_block.Add(MakeSelfRefExpr(frame)); });
    if (!actuals) return std::unexpected(std::move(actuals.error()));
    std::vector<mir::ExprId> base_args = *std::move(actuals);
    // The base's construction is part of this one, so it reports where this
    // one does.
    base_args.push_back(ctor_block.ReadLocal(
        report, unit_lowerer.Unit().builtins.access_report_ptr));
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
                                    unit_lowerer.ClassIdentity(base))},
                        .receiver = object},
                    std::move(base_args),
                    unit_lowerer.Unit().builtins.void_type))});
    return {};
  };
  if (declared.base.has_value()) lowered(construct_base(*declared.base));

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
        ctor_lowerer.LowerExpr(ctor.body.code.exprs.Get(init.value), reporting);
    if (!value_or) {
      lowered(std::unexpected(std::move(value_or.error())));
      continue;
    }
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
  //
  // A method is automatic (LRM 8.6), so its formals and its result are its
  // body's own already; what it keeps for every call is a static variable it
  // declares, which the class keeps under the method's name. A static property
  // names the method declaring it and a method lists none, so they are gathered
  // by method here.
  std::map<std::string, std::vector<hir::StaticPropertyId>, std::less<>>
      kept_by_method;
  for (const hir::SubroutineDecl& method : hir_class.methods) {
    kept_by_method.try_emplace(method.name);
  }
  for (const hir::StaticPropertyId property :
       declared.static_properties.Ids()) {
    const std::vector<support::DefPathData>& within =
        declared.static_properties.Get(property).name.within.data;
    if (within.empty()) continue;
    if (const auto* method =
            std::get_if<support::SubroutineStep>(&within.front())) {
      kept_by_method[method->name].push_back(property);
    }
  }
  const auto lower_method =
      [&](const hir::SubroutineDecl& method, CallableForm form,
          hir::MethodId method_id,
          const StaticCellBindings& statics) -> diag::Result<void> {
    const diag::FailureContext at(method.span);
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
    std::vector<SubroutineStatic> kept;
    for (const hir::StaticPropertyId property :
         kept_by_method.find(method.name)->second) {
      const hir::DeclaredStatic& variable =
          declared.static_properties.Get(property);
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
        method, callable, form, taken_for(taken.reporting_forms),
        constant_at.transform([&](const TakenForm& at) {
          return ConstantForm{.made_anew = kept, .at = at};
        }));
    if (!method_code_or) {
      return std::unexpected(std::move(method_code_or.error()));
    }
    auto accesses_or = method_lowerer.SubroutineAccessesOf(method, form);
    if (!accesses_or) {
      return std::unexpected(std::move(accesses_or.error()));
    }
    compiled.callables.emplace(callable, *std::move(method_code_or));
    if (accesses_or->has_value()) {
      compiled.accesses.emplace(callable, **std::move(accesses_or));
    }
    return {};
  };
  for (const hir::MethodId method_id : hir_class.methods.Ids()) {
    const hir::SubroutineDecl& method = hir_class.methods.Get(method_id);
    const CallableForm form =
        CallableFormOf(declared.methods.Get(method_id).dispatch);
    const StaticCellBindings& statics = method_statics_.Get(method_id);
    lowered(lower_method(method, form, method_id, statics));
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
    if (!factory) {
      lowered(std::unexpected(std::move(factory.error())));
      continue;
    }
    mir_class.named_callables.push_back(
        mir::NamedCallable{
            .name = hir::CovergroupFactoryName(
                unit_lowerer.Hir().covergroups.PathOf(covergroup)),
            .body = callable});
    compiled.callables.emplace(callable, *std::move(factory));
  }
  // A class whose code is held apart from it is itself stated alike by every
  // body stating it, and its code is one body's: of the scope declaring it, or
  // of the object each run-time class holds its static properties in.
  const std::optional<CodeHolder> holder =
      unit_lowerer.HoldsCodeApart(hir_class_id_)
          ? std::optional{CodeHolder{
                .body = declaring_scope_ != nullptr
                            ? declaring_frame.current_class.id
                            : *statics_class_,
                .introducer =
                    unit_lowerer.ClassCodeIntroducerOf(hir_class_id_)}}
          : std::nullopt;
  // The code of a covergroup the class embeds (LRM 19.4) is held where the
  // class's own is, and reads the class's objects as the class's bodies do.
  for (CovergroupLowerer& covergroup : embedded_covergroups_) {
    covergroup.PopulateBodies(
        declaring_frame.WithResolvedMembers(hir_class.resolved), owner_bring_up,
        holder);
  }
  if (const std::optional<ClassObjectHooks>& hooks =
          unit_lowerer.ClassCallablesOf(hir_class_id_).hooks) {
    DefineRandomizationHooks(declaring_frame, mir_class, *hooks, compiled);
    DefineCopy(declaring_frame, mir_class, *hooks, compiled);
  }
  lowered(DefineRunTimeClassBodies(declaring_frame, mir_class, compiled));

  // The constructor body statements (LRM 8.7) run after base construction
  // and property initialization, so they follow both, already appended to the
  // ctor block. They are the body of `new`, a function the source named (LRM
  // 8.7), so a name reported inside them is that function's.
  lowered(ctor_lowerer.LowerConstructorBodyInto(
      ctor, ctor_lowerer.InRootScope(reporting)));
  // What follows keeps and commits every body above as lowered.
  if (refused) return;

  ctor_code.params = std::move(ctor_params);
  ctor_code.result_type = unit_lowerer.Unit().builtins.void_type;
  if (!declared.is_interface_class) {
    compiled.callables.emplace(
        unit_lowerer.ClassConstructor(class_id_), std::move(ctor_code));
  }

  // What the class's bodies keep for the whole class, and the static properties
  // of a class with no run-time class, are brought up where their owner brings
  // up its own: the declaring instance for a class a structural scope declares,
  // the namespace unit otherwise. What a run-time class keeps -- the static
  // properties, and what the bodies of a class a namespace declares keep --
  // comes up as that run-time class is prepared and initialized. Either way
  // each cell is in place before any initializer of the design runs (LRM 10.5).
  if (!RunTimeClassKeepsBodyCells()) {
    if (auto r = LowerStaticStorageInto(
            unit_lowerer, declaring_scope_, hir_class, hir_class_id_, shape,
            scopes_, static_init_histories_,
            BodyStaticsOf(hir_class, method_statics_, ctor_static_bindings_),
            owner_bring_up);
        !r) {
      unit_lowerer.Report(std::move(r.error()));
      return;
    }
  }

  // Every body is lowered, so the properties they read the sampled value of
  // are all known: the class answers keeping them with a body of its own,
  // which no other unit takes a place for, since what a class's bodies read
  // is no part of what it declares. It needs nothing of the scope declaring
  // the class, so a class whose code a scope's body holds keeps it with the
  // class all the same.
  const auto keep_sampled = [&](mir::Class& into) {
    if (sampled_properties.Properties().empty()) return;
    const mir::CallableId keeping = unit_lowerer.Unit().AddClassCallable(
        class_id_, std::nullopt,
        SampledKeeping(declaring_frame, mir_class, sampled_properties));
    into.library_callbacks.emplace(
        support::LibraryCallback::kClassKeepSampled, keeping);
  };
  // A run-time class that keeps what the bodies keep starts sampling for them.
  if (const std::optional<mir::CallableId> activate =
          unit_lowerer.ClassCallablesOf(hir_class_id_).activate) {
    auto activation = Activation(declaring_frame, mir_class, sampled_places);
    if (!activation) {
      unit_lowerer.Report(std::move(activation.error()));
      return;
    }
    mir_class.activate = *activate;
    compiled.callables.emplace(*activate, *std::move(activation));
  }
  if (holder.has_value()) {
    MoveCodeIntoBody(
        unit_lowerer, class_id_, std::move(compiled), holder->body,
        holder->introducer);
    if (!unit_lowerer.Unit().classes.IsDefined(class_id_)) {
      mir::Class stated =
          StateClassFromDeclaration(unit_lowerer, hir_class_id_);
      keep_sampled(stated);
      unit_lowerer.Unit().DefineClass(class_id_, std::move(stated));
    }
    return;
  }
  if (unit_lowerer.Unit().classes.IsDefined(class_id_)) return;
  keep_sampled(mir_class);
  DefineCompiledClass(
      unit_lowerer, class_id_, std::move(mir_class), std::move(compiled));
}

auto ClassDeclLowerer::KeepSampledHistories(
    const WalkFrame& ctor_frame, ClockingEventProcesses& processes,
    const WalkFrame& activate_frame) const
    -> std::vector<diag::Result<mir::Stmt>> {
  if (RunTimeClassKeepsBodyCells()) return {};
  return KeepHistoriesOfBodies(ctor_frame, processes, activate_frame);
}

auto ClassDeclLowerer::Activation(
    const WalkFrame& declaring_frame, mir::Class& mir_class,
    const SampledPlaces& sampled) const -> diag::Result<mir::CallableCode> {
  UnitLowerer& unit_lowerer = *owner_;
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::CallableCode code = mir::CallableCode::Defined(hir_class_->span);
  CallableBindings bindings(unit, code);
  ScopeChainNode link{};
  BoundImplicitParameters bound = BindImplicitParameters(
      unit_lowerer,
      BodyFrame(declaring_frame, mir_class, link)
          .WithBlock(&code.Body())
          .WithBindings(&bindings),
      unit_lowerer.GetClassShape(class_id_), CallableForm::kTypeAssociated);
  ClockingEventProcesses clocked(unit_lowerer, bound.frame);
  std::vector<mir::Stmt> fills;
  for (diag::Result<mir::Stmt>& fill :
       KeepHistoriesOfBodies(bound.frame, clocked, bound.frame)) {
    if (!fill) return std::unexpected(std::move(fill.error()));
    fills.push_back(*std::move(fill));
  }
  for (ClockingEventProcess& process : clocked.Build()) {
    const mir::CallableId body = unit.AddClassCallable(
        *statics_class_, std::nullopt, std::move(process.code));
    AppendDesignRootProcessRegistration(
        unit_lowerer, bound.frame, body,
        {BuildOwnRunTimeClass(bound.frame, unit)}, process.written_at);
  }
  ExprLowerer reader(
      unit_lowerer, declaring_scope_, hir_class_->static_init.code,
      static_init_histories_);
  ArmSampledPlaces(reader, bound.frame, sampled);
  for (mir::Stmt& fill : fills) {
    bound.frame.Builder().AppendStmt(std::move(fill));
  }
  code.params = std::move(bound.params);
  code.result_type = unit.builtins.void_type;
  return code;
}

auto ClassDeclLowerer::KeepHistoriesOfBodies(
    const WalkFrame& ctor_frame, ClockingEventProcesses& processes,
    const WalkFrame& activate_frame) const
    -> std::vector<diag::Result<mir::Stmt>> {
  std::vector<diag::Result<mir::Stmt>> fills;
  const auto keep = [&](ExprLowerer& reader) {
    std::ranges::move(
        hir_to_mir::KeepSampledHistories(reader, processes, activate_frame),
        std::back_inserter(fills));
  };
  const auto keep_body = [&](const hir::SubroutineDecl& body,
                             const StaticCellBindings& statics) {
    ProcessLowerer reader(
        *owner_, declaring_scope_, body.body, body.root_stmt, ctor_frame,
        scopes_, statics);
    keep(reader);
  };
  ExprLowerer initializers(
      *owner_, declaring_scope_, hir_class_->static_init.code,
      static_init_histories_);
  keep(initializers);
  for (const hir::MethodId id : hir_class_->methods.Ids()) {
    keep_body(hir_class_->methods.Get(id), method_statics_.Get(id));
  }
  keep_body(hir_class_->constructor, ctor_static_bindings_);
  for (const CovergroupLowerer& covergroup : embedded_covergroups_) {
    std::ranges::move(
        covergroup.KeepSampledHistories(ctor_frame, processes, activate_frame),
        std::back_inserter(fills));
  }
  return fills;
}

}  // namespace lyra::lowering::hir_to_mir
