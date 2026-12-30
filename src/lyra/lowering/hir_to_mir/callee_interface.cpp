#include "lyra/lowering/hir_to_mir/callee_interface.hpp"

#include <cstdint>
#include <expected>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/passing.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

auto SubroutineCallType(
    const mir::CompilationUnit& unit, hir::SubroutineKind kind,
    mir::TypeId result_type) -> mir::TypeId {
  return kind == hir::SubroutineKind::kTask
             ? unit.types.Intern(
                   mir::Type{mir::CoroutineType{.payload = result_type}})
             : result_type;
}

auto CompletionPayloadType(
    const mir::CompilationUnit& unit,
    const std::vector<mir::TypeId>& components) -> mir::TypeId {
  if (components.empty()) return unit.builtins.void_type;
  return unit.types.Intern(mir::Type{mir::TupleType{.elements = components}});
}

auto CompletionOf(const mir::CompilationUnit& unit, mir::TypeId call_type)
    -> mir::TypeId {
  const auto* execution = unit.types.Get(call_type).As<mir::CoroutineType>();
  return execution != nullptr ? execution->payload : call_type;
}

auto BuildCompletionLayout(
    const std::vector<CalleeFormal>& formals,
    std::optional<mir::TypeId> result_type) -> CompletionLayout {
  CompletionLayout layout;
  if (result_type.has_value()) {
    layout.components.push_back(*result_type);
  }
  layout.formals.reserve(formals.size());
  for (const CalleeFormal& formal : formals) {
    CompletionLayout::Formal out{
        .direction = formal.direction,
        .type = formal.type,
        .source_type = formal.source_type,
        .component = std::nullopt};
    if (hir::RequiresWriteback(formal.direction)) {
      out.component = base::ComponentIndex{
          static_cast<std::uint32_t>(layout.components.size())};
      layout.components.push_back(formal.type);
    }
    layout.formals.push_back(out);
  }
  return layout;
}

auto PassedTypeOf(
    const mir::CompilationUnit& unit, mir::TypeId value_type, Passing passing)
    -> mir::TypeId {
  switch (passing) {
    case Passing::kByValue:
      return value_type;
    // A reference to a value of any type refers to the value where it lies,
    // whatever its type, rather than to something holding one, as Rust's
    // `&mut dyn Any` and `Box<dyn Any>` hold one unsized type two ways.
    case Passing::kByReference:
    case Passing::kByReadOnlyReference: {
      const support::Mutability mutability =
          passing == Passing::kByReadOnlyReference
              ? support::Mutability::kReadOnly
              : support::Mutability::kMutable;
      if (unit.types.Get(value_type).IsDeclaredBy(support::LibraryDecl::kAny)) {
        return unit.types.Intern(
            mir::Type{mir::LibraryType{
                .decl = support::LibraryDecl::kAnyReference,
                .args = {mutability}}});
      }
      return mir::VariableReferenceTo(
          unit.types, support::LibraryDecl::kVariableReference, value_type,
          mutability);
    }
  }
  throw InternalError("PassedTypeOf: unknown passing");
}

auto ParamTypeOf(
    const mir::CompilationUnit& unit, mir::TypeId value_type,
    hir::ParamDirection direction) -> std::optional<mir::TypeId> {
  return ParamPassingOf(direction).transform(
      [&](Passing passing) { return PassedTypeOf(unit, value_type, passing); });
}

auto ReportParamTypeOf(
    const mir::CompilationUnit& unit, hir::SubroutineKind kind)
    -> std::optional<mir::TypeId> {
  switch (kind) {
    case hir::SubroutineKind::kFunction:
      return unit.builtins.access_report_ptr;
    // A task is no evaluation, and a constraint block is called only by the
    // randomization of its object, which is none either.
    case hir::SubroutineKind::kTask:
    case hir::SubroutineKind::kConstraintBlock:
    case hir::SubroutineKind::kStaticConstraintBlock:
      return std::nullopt;
  }
  throw InternalError("ReportParamTypeOf: unknown subroutine kind");
}

auto ConstructorFormalsOf(UnitLowerer& unit_lowerer, hir::ClassId cls)
    -> std::vector<CalleeFormal> {
  const hir::ClassDeclaration& published =
      unit_lowerer.Hir().classes.Declaration(cls);
  if (!published.constructor.has_value()) {
    throw InternalError(
        "ConstructorFormalsOf: an interface class is never constructed (LRM "
        "8.26.5)");
  }
  return CalleeFormalsOf(unit_lowerer, published.constructor->interface);
}

auto ConstraintProblemParamTypeOf(
    const mir::CompilationUnit& unit, hir::SubroutineKind kind)
    -> std::optional<mir::TypeId> {
  switch (kind) {
    case hir::SubroutineKind::kTask:
    case hir::SubroutineKind::kFunction:
      return std::nullopt;
    case hir::SubroutineKind::kConstraintBlock:
    case hir::SubroutineKind::kStaticConstraintBlock:
      return unit.types.Intern(
          mir::Type{mir::ReferenceType{
              .referent = unit.builtins.constraint_problem,
              .mutability = support::Mutability::kReadOnly}});
  }
  throw InternalError("ConstraintProblemParamTypeOf: unknown subroutine kind");
}

auto CalleeFormalsOf(UnitLowerer& unit_lowerer, const hir::SubroutineDecl& decl)
    -> std::vector<CalleeFormal> {
  std::vector<CalleeFormal> formals;
  formals.reserve(decl.params.size());
  for (const hir::SubroutineParam& param : decl.params) {
    formals.push_back(
        CalleeFormal{
            .direction = param.direction,
            .type = unit_lowerer.TranslateType(param.type),
            .source_type = param.type});
  }
  return formals;
}

auto CalleeFormalsOf(
    UnitLowerer& unit_lowerer, const hir::CalleeInterface& interface)
    -> std::vector<CalleeFormal> {
  std::vector<CalleeFormal> formals;
  formals.reserve(interface.params.size());
  for (const hir::CalleeParam& param : interface.params) {
    formals.push_back(
        CalleeFormal{
            .direction = param.direction,
            .type = unit_lowerer.TranslateType(param.type),
            .source_type = param.type});
  }
  return formals;
}

namespace {

// The type a call yields to a callee of `kind` taking `formals`, whose result
// of `result_type` stands as the actual of a formal of `result_direction`.
auto CallTypeOf(
    UnitLowerer& unit_lowerer, hir::SubroutineKind kind,
    hir::TypeId result_type, hir::ParamDirection result_direction,
    const std::vector<CalleeFormal>& formals) -> mir::TypeId {
  const mir::TypeId result = PassedTypeOf(
      unit_lowerer.Unit(), unit_lowerer.TranslateType(result_type),
      ResultPassingOf(result_direction));
  const CompletionLayout layout = BuildCompletionLayout(
      formals, result == unit_lowerer.Unit().builtins.void_type
                   ? std::nullopt
                   : std::optional<mir::TypeId>{result});
  return SubroutineCallType(
      unit_lowerer.Unit(), kind,
      CompletionPayloadType(unit_lowerer.Unit(), layout.components));
}

}  // namespace

auto SubroutineCallTypeOf(
    UnitLowerer& unit_lowerer, const hir::SubroutineDecl& decl) -> mir::TypeId {
  return CallTypeOf(
      unit_lowerer, decl.kind, decl.result_type, decl.result_direction,
      CalleeFormalsOf(unit_lowerer, decl));
}

auto SubroutineCallTypeOf(
    UnitLowerer& unit_lowerer, const hir::SubroutinePrototype& published)
    -> mir::TypeId {
  return CallTypeOf(
      unit_lowerer, published.interface.kind, published.result_type,
      published.result_direction,
      CalleeFormalsOf(unit_lowerer, published.interface));
}

namespace {

// The variable of a subroutine's body a formal is.
struct BodyVariable {
  hir::ProceduralVarId var;
  std::optional<std::string> name;
};

// One formal as a prototype declares it: its value type and direction, and its
// variable where the prototype is read off a declaration rather than off what
// a unit published and the formal is a variable of the body.
struct PrototypeFormal {
  hir::TypeId type;
  hir::ParamDirection direction;
  std::optional<BodyVariable> declared;
};

// A prototype taking `self`, where it is entered on an object, then each of
// `formals` that is a parameter, then where a call of `kind` reports what it
// reads, and yielding `call_type`.
auto BuildPrototype(
    UnitLowerer& unit_lowerer, std::optional<mir::TypeId> self,
    hir::SubroutineKind kind, std::span<const PrototypeFormal> formals,
    mir::TypeId call_type, bool track_caller) -> mir::CallableCode {
  mir::CallableCode code;
  CallableBindings bindings(unit_lowerer.Unit(), code);
  std::vector<mir::LocalId> params;
  params.reserve(formals.size() + 3);
  if (self.has_value()) {
    params.push_back(bindings.Declare(ReceiverOrigin{}, *self));
  }
  for (const PrototypeFormal& formal : formals) {
    const std::optional<mir::TypeId> type = ParamTypeOf(
        unit_lowerer.Unit(), unit_lowerer.TranslateType(formal.type),
        formal.direction);
    if (!type.has_value()) continue;
    params.push_back(
        formal.declared.has_value()
            ? bindings.DeclareProcedural(
                  ProceduralOrigin{.var = formal.declared->var},
                  formal.declared->name, *type)
            : bindings.DeclareAnonymous(*type));
  }
  if (const std::optional<mir::TypeId> report =
          ReportParamTypeOf(unit_lowerer.Unit(), kind)) {
    params.push_back(bindings.DeclareAnonymous(*report));
  }
  if (const std::optional<mir::TypeId> problem =
          ConstraintProblemParamTypeOf(unit_lowerer.Unit(), kind)) {
    params.push_back(bindings.DeclareAnonymous(*problem));
  }
  DeclareCallerLocation(
      unit_lowerer.Unit(), track_caller, bindings, code, params);
  code.params = std::move(params);
  code.result_type = call_type;
  return code;
}

}  // namespace

void DeclareCallerLocation(
    const mir::CompilationUnit& unit, bool reports_at_caller,
    CallableBindings& bindings, mir::CallableCode& code,
    std::vector<mir::LocalId>& params) {
  if (!reports_at_caller) {
    return;
  }
  code.caller_location =
      bindings.Declare(CallerLocationOrigin{}, unit.builtins.source_location);
  params.push_back(*code.caller_location);
}

auto PrototypeOf(
    UnitLowerer& unit_lowerer, const hir::SubroutineDecl& decl,
    mir::TypeId self) -> mir::CallableCode {
  std::vector<PrototypeFormal> formals;
  formals.reserve(decl.params.size());
  for (const hir::SubroutineParam& param : decl.params) {
    const auto* var = std::get_if<hir::ProceduralVarId>(&param.variable);
    formals.push_back(
        PrototypeFormal{
            .type = param.type,
            .direction = param.direction,
            .declared =
                var == nullptr
                    ? std::nullopt
                    : std::optional{BodyVariable{
                          .var = *var,
                          .name =
                              decl.body.code.procedural_vars.Get(*var).name}}});
  }
  return BuildPrototype(
      unit_lowerer, self, decl.kind, formals,
      SubroutineCallTypeOf(unit_lowerer, decl), decl.track_caller);
}

auto PrototypeOf(
    UnitLowerer& unit_lowerer, const hir::SubroutinePrototype& published,
    std::optional<mir::TypeId> self) -> mir::CallableCode {
  std::vector<PrototypeFormal> formals;
  formals.reserve(published.interface.params.size());
  for (const hir::CalleeParam& param : published.interface.params) {
    formals.push_back(
        PrototypeFormal{
            .type = param.type,
            .direction = param.direction,
            .declared = std::nullopt});
  }
  return BuildPrototype(
      unit_lowerer, self, published.interface.kind, formals,
      SubroutineCallTypeOf(unit_lowerer, published),
      published.interface.track_caller);
}

auto ProjectCompletionComponent(
    mir::Builder block, mir::LocalId completion, mir::TypeId payload_type,
    base::ComponentIndex index, mir::TypeId component_type) -> mir::ExprId {
  const mir::ExprId payload = block.LocalPlace(completion, payload_type);
  return block.Read(block.Add(
      mir::MakeFieldAccessExpr(
          payload, mir::ComponentFieldTarget{.position = index},
          component_type)));
}

auto CompletedValue(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId call)
    -> mir::ExprId {
  const auto* const execution =
      unit.types.Get(block.Get(call).type).As<mir::CoroutineType>();
  if (execution == nullptr) return call;
  return block.Add(
      mir::Expr{
          .data = mir::AwaitExpr{.execution = call},
          .type = execution->payload});
}

auto BoundCompletion::Local() const -> mir::LocalId {
  if (!local.has_value()) {
    throw InternalError(
        "BoundCompletion: a call that completes with nothing is read a value "
        "of -- please report this as a bug");
  }
  return *local;
}

auto BindCompletion(
    ExprLowerer& lowerer, const WalkFrame& frame, mir::Expr call,
    std::span<const CompletionWriteback> writebacks)
    -> diag::Result<BoundCompletion> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder body = frame.Builder();
  const mir::ExprId finished =
      CompletedValue(unit, body, body.Add(std::move(call)));
  const mir::TypeId payload_type = body.Get(finished).type;
  const BoundCompletion completion{
      .local = HoldAnswer(unit, frame, finished), .payload_type = payload_type};

  for (const CompletionWriteback& writeback : writebacks) {
    const mir::ExprId component = ProjectCompletionComponent(
        body, completion.Local(), payload_type, writeback.component,
        writeback.type);
    auto stored = AppendStores(lowerer, frame, writeback.target, component);
    if (!stored) return std::unexpected(std::move(stored.error()));
  }
  return completion;
}

}  // namespace lyra::lowering::hir_to_mir
