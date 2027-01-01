#include "lyra/mir_transform/bound_frames.hpp"

#include <algorithm>
#include <cstddef>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/closure.hpp"
#include "lyra/mir/closure_decl.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/frame_size.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/visit.hpp"
#include "lyra/mir_transform/block_rebuild.hpp"
#include "lyra/mir_transform/evaluation_temporaries.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/value/frame_bound.hpp"

namespace lyra::mir_transform {

namespace {

auto BoxBuiltFrom(
    BlockRebuild& rebuild, mir::TypeId box, std::optional<mir::ExprId> value)
    -> mir::ExprId {
  return rebuild.Add(mir::MakeNewExpr(value, box));
}

// `type` with its large values boxed: the type itself, but for the address of
// code, which takes each parameter of a large type in a box, as every body this
// program compiles does. rustc keeps `fn(T)` and decides how `T` passes by one
// query that every definition and every call asks; here the box is stated in
// MIR, so it is stated wherever a signature is.
auto WithParamsBoxed(const mir::CompilationUnit& unit, mir::TypeId type)
    -> mir::TypeId {
  if (!mir::TakesAValueTooLargeForAFrame(unit, type)) {
    return type;
  }
  mir::MachineFunctionType boxed =
      unit.types.Get(type).Get<mir::MachineFunctionType>();
  for (mir::TypeId& param : boxed.params) {
    if (mir::IsTooLargeForAFrame(unit, param)) {
      param = mir::BoxOf(unit.types, param);
    }
  }
  return unit.types.Intern(mir::Type{std::move(boxed)});
}

// The type a capture holds a value of `type` as: in a box where the value is
// too large for a frame, as itself with its large parameters boxed otherwise.
auto HeldAs(const mir::CompilationUnit& unit, mir::TypeId type) -> mir::TypeId {
  return mir::IsTooLargeForAFrame(unit, type) ? mir::BoxOf(unit.types, type)
                                              : WithParamsBoxed(unit, type);
}

// Whether boxing changes what a value of `type` is or how it is stated.
auto BoxingChanges(const mir::CompilationUnit& unit, mir::TypeId type) -> bool {
  return mir::IsTooLargeForAFrame(unit, type) ||
         mir::TakesAValueTooLargeForAFrame(unit, type);
}

// Whether boxing changes any node of `block`, or of a block nested in it.
auto BoxingChanges(const mir::CompilationUnit& unit, const mir::Block& block)
    -> bool {
  return mir::AnyExpr(
      block, [&](const mir::Block&, mir::ExprId, const mir::Expr& expr) {
        return BoxingChanges(unit, expr.type);
      });
}

// The values `block` and the blocks nested in it make and read that `apart`,
// asked of each in turn, says the frame keeps apart, added to `plan`.
void PlanValues(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const auto& apart, FramePlan& plan) {
  for (const mir::ExprId id : mir::ValuesAFrameKeeps(unit, block)) {
    if (apart(block.exprs.Get(id).type)) {
      plan.values_apart.emplace(&block, id);
    }
  }
  for (const mir::Block& child : block.child_scopes) {
    PlanValues(unit, child, apart, plan);
  }
}

// Which of `code`'s values its frame keeps apart. A value is kept in the frame
// while it fits one and the frame still has room for it beside the values kept
// before it: the body's locals in the order it declares them, then what its
// expressions make and read, block by block. A parameter is kept where the
// signature the source wrote puts it, which no frame chooses, so only one too
// large for a frame is held apart, and it takes none of the room.
auto PlanFrame(const mir::CompilationUnit& unit, const mir::CallableCode& code)
    -> FramePlan {
  FramePlan plan{
      .locals_apart = std::vector<bool>(code.locals.size(), false),
      .values_apart = {}};
  std::size_t kept = 0;
  const auto apart = [&](mir::TypeId type) {
    const std::size_t bytes = mir::FrameBytesOf(unit, type);
    if (mir::IsTooLargeForAFrame(unit, type) ||
        kept + bytes > value::kMaxFrameBytes) {
      return true;
    }
    kept += bytes;
    return false;
  };
  for (const mir::LocalId id : code.locals.Ids()) {
    const mir::TypeId type = code.locals.Get(id).type;
    plan.locals_apart.at(id.value) = std::ranges::contains(code.params, id)
                                         ? mir::IsTooLargeForAFrame(unit, type)
                                         : apart(type);
  }
  if (code.body.has_value()) {
    PlanValues(unit, *code.body, apart, plan);
  }
  return plan;
}

// The rewrite of one body whose values its frame keeps apart are held through a
// box: a local is declared as the box its value is built in, a parameter
// arrives as one, and every name of either reaches the value through the box.
// An argument of a large type is handed to a body this program compiles in a
// box built from it where it is handed, and a capture likewise. It holds what
// it learns of the body once, and has a step for each kind of node and
// statement, each handed the block it builds.
class BodyBoxing {
 public:
  // `locals_apart` is which of `code`'s locals its frame keeps apart.
  BodyBoxing(
      const mir::CompilationUnit& unit, const mir::CallableCode& code,
      const std::vector<bool>& locals_apart)
      : unit_(&unit), code_(&code), local_boxes_(code.locals.size()) {
    for (const mir::LocalId id : code.locals.Ids()) {
      if (locals_apart.at(id.value)) {
        local_boxes_.at(id.value) =
            mir::BoxOf(unit.types, code.locals.Get(id).type);
      }
    }
  }

  // The code rewritten, read where it lies.
  auto Rewritten() -> mir::CallableCode {
    return mir::CallableCode{
        .params = code_->params,
        .receiver = code_->receiver,
        .result_type = WithParamsBoxed(*unit_, code_->result_type),
        .locals = BoxedLocals(),
        .named_locals = code_->named_locals,
        .body = RewrittenBody(),
        .span = code_->span,
        .caller_location = code_->caller_location,
        .supplied_positions = code_->supplied_positions,
        .can_unwind = code_->can_unwind,
        .never_inline = code_->never_inline,
        .is_thunk = code_->is_thunk,
        .is_idempotent = code_->is_idempotent};
  }

  // Whether the rewrite changes the body at all.
  [[nodiscard]] auto ChangesAnything() const -> bool {
    return BoxingChanges(*unit_, code_->result_type) ||
           std::ranges::any_of(
               code_->locals.Ids(),
               [&](mir::LocalId id) {
                 return local_boxes_.at(id.value).has_value() ||
                        BoxingChanges(*unit_, code_->locals.Get(id).type);
               }) ||
           (code_->body.has_value() && BoxingChanges(*unit_, *code_->body));
  }

 private:
  [[nodiscard]] auto BoxedLocals() const
      -> base::Arena<mir::LocalDecl, mir::LocalId> {
    base::Arena<mir::LocalDecl, mir::LocalId> locals;
    for (const mir::LocalId id : code_->locals.Ids()) {
      const std::optional<mir::TypeId>& box = local_boxes_.at(id.value);
      locals.Add(
          mir::LocalDecl{
              .type =
                  box.has_value()
                      ? *box
                      : WithParamsBoxed(*unit_, code_->locals.Get(id).type)});
    }
    return locals;
  }

  auto RewrittenBody() -> std::optional<mir::Block> {
    if (!code_->body.has_value()) {
      return std::nullopt;
    }
    const RebuildRules rules{
        .expr =
            [this](BlockRebuild& rebuild, mir::ExprId id) {
              return Node(rebuild, rebuild.From().exprs.Get(id));
            },
        .stmt = [this](
                    BlockRebuild& rebuild,
                    const mir::Stmt& stmt) { return Statement(rebuild, stmt); },
        .type =
            [this](mir::TypeId type) { return WithParamsBoxed(*unit_, type); }};
    BlockRebuild rebuild(unit_->types, *code_->body, rules, code_->span);
    std::vector<mir::StmtId> stmts = rebuild.Stmts(code_->body->root_stmts);
    return std::move(rebuild).Finish(std::move(stmts));
  }

  // `argument`, carried over to a body this program compiles: in a box built
  // from it where its type is large, which is how that body takes it. The box
  // is the callee's from the call on, so it is built where it is handed over.
  auto Argument(BlockRebuild& rebuild, mir::ExprId argument) -> mir::ExprId {
    const mir::TypeId type = rebuild.From().exprs.Get(argument).type;
    const mir::ExprId carried = rebuild.Expr(argument);
    if (!mir::IsTooLargeForAFrame(*unit_, type)) {
      return carried;
    }
    return BoxBuiltFrom(rebuild, mir::BoxOf(unit_->types, type), carried);
  }

  // A node carried over with what boxing changes in it. A name of a boxed
  // local reaches the value through its box, an argument of a body this
  // program compiles and a capture are taken in a box where they are large,
  // and a field of a closure holding a large value holds it in a box. Every
  // other node is left to the rebuild.
  auto Node(BlockRebuild& rebuild, const mir::Expr& expr)
      -> std::optional<mir::Expr> {
    if (const std::optional<mir::LocalId> local =
            mir::ReferencedLocal(expr.data);
        local.has_value() && local_boxes_.at(local->value).has_value()) {
      const mir::ExprId box = rebuild.Add(
          mir::MakeLocalRefExpr(*local, *local_boxes_.at(local->value)));
      return mir::MakeDerefExpr(box, expr.type);
    }
    if (const auto* call = std::get_if<mir::CallExpr>(&expr.data);
        call != nullptr && mir::EntersACompiledBody(*unit_, *call, expr.type)) {
      mir::CallExpr carried = *call;
      std::visit(
          Overloaded{
              [&](mir::Direct& callee) {
                if (callee.receiver.has_value()) {
                  callee.receiver = rebuild.Expr(*callee.receiver);
                }
              },
              [&](mir::Indirect& callee) {
                callee.code = rebuild.Expr(callee.code);
              },
              [](mir::Construct&) {},
              [&](mir::Virtual& callee) {
                callee.receiver = rebuild.Expr(callee.receiver);
              }},
          carried.callee);
      for (mir::ExprId& argument : carried.arguments) {
        argument = Argument(rebuild, argument);
      }
      return mir::Expr{.data = std::move(carried), .type = expr.type};
    }
    if (const auto* closure = std::get_if<mir::ClosureExpr>(&expr.data)) {
      mir::ClosureExpr carried = *closure;
      for (mir::FieldInit& init : carried.field_inits) {
        init.value = Argument(rebuild, init.value);
      }
      return mir::Expr{.data = std::move(carried), .type = expr.type};
    }
    if (const auto* field = std::get_if<mir::FieldAccessExpr>(&expr.data);
        field != nullptr &&
        std::holds_alternative<mir::ClosureFieldTarget>(field->field) &&
        mir::IsTooLargeForAFrame(*unit_, expr.type)) {
      const mir::ExprId held = rebuild.Add(
          mir::MakeFieldAccessExpr(
              rebuild.Expr(field->receiver), field->field,
              mir::BoxOf(unit_->types, expr.type)));
      return mir::MakeDerefExpr(held, expr.type);
    }
    return std::nullopt;
  }

  // A boxed local is declared as the box its value is built in, and one
  // declared with no value as a box holding none.
  auto Statement(BlockRebuild& rebuild, const mir::Stmt& stmt)
      -> std::optional<mir::StmtData> {
    const auto* decl = std::get_if<mir::LocalDeclStmt>(&stmt.data);
    if (decl == nullptr || !local_boxes_.at(decl->target.value).has_value()) {
      return std::nullopt;
    }
    return mir::LocalDeclStmt{
        .target = decl->target,
        .init = BoxBuiltFrom(
            rebuild, *local_boxes_.at(decl->target.value),
            decl->init.transform(
                [&](mir::ExprId init) { return rebuild.Expr(init); }))};
  }

  const mir::CompilationUnit* unit_;
  const mir::CallableCode* code_;
  // The box each local the frame keeps apart is held through, none for every
  // other.
  std::vector<std::optional<mir::TypeId>> local_boxes_;
};

// `value` with what each pointer it holds names at its boxed type. A
// constant holds machine values and addresses, so the type of code is all that
// boxing changes in one.
auto Boxed(const mir::CompilationUnit& unit, mir::ConstantValue value)
    -> mir::ConstantValue {
  std::visit(
      Overloaded{
          [&](mir::PointerValue& pointer) {
            pointer.type = WithParamsBoxed(unit, pointer.type);
          },
          [&](mir::RecordValue& record) {
            for (mir::ConstantValue& part : record.parts) {
              part = Boxed(unit, std::move(part));
            }
          },
          [&](mir::ArrayValue& array) {
            for (mir::ConstantValue& element : array.elements) {
              element = Boxed(unit, std::move(element));
            }
          },
          [](mir::IntegralValue&) {}, [](mir::MachineIntValue&) {},
          [](mir::FloatingValue&) {}, [](mir::OffsetOfValue&) {},
          [](mir::NullValue&) {}, [](mir::CStringValue&) {},
          [](mir::SpanValue&) {}},
      value.value);
  return value;
}

// The unit's constants, each boxed. A constant names another by its position,
// so each keeps its own: two that boxing made alike would be code of two types
// boxed to one, which no unit holds.
auto BoxedConstants(const mir::CompilationUnit& unit) -> mir::ConstantPool {
  mir::ConstantPool boxed;
  for (const mir::ConstantId id : unit.constants.Ids()) {
    const mir::ConstantDecl& constant = unit.constants.Get(id);
    const mir::ConstantId kept = boxed.Intern(
        mir::ConstantDecl{
            .type = constant.type, .value = Boxed(unit, constant.value)});
    if (kept != id) {
      throw InternalError(
          "mir_transform: boxing made two constants of a unit one -- please "
          "report this as a bug");
    }
  }
  return boxed;
}

}  // namespace

auto BoundFramesOnBody(
    const PassContext& context, const mir::CallableCode& code)
    -> std::optional<mir::CallableCode> {
  const mir::CompilationUnit& unit = *context.unit;
  // A function foreign code defines is entered by the convention its
  // declaration states, which nothing here changes.
  if (mir::IsEnteredForeign(unit, *context.at)) {
    return std::nullopt;
  }
  FramePlan plan = PlanFrame(unit, code);
  const std::optional<mir::CallableCode> given =
      GiveTemporariesToValuesKeptApart(unit, code, plan);
  BodyBoxing boxing(unit, given.has_value() ? *given : code, plan.locals_apart);
  if (!given.has_value() && !boxing.ChangesAnything()) {
    return std::nullopt;
  }
  return boxing.Rewritten();
}

auto BoundFramesOfDeclarations(mir::CompilationUnit unit)
    -> mir::CompilationUnit {
  // A capture of a large value is held through its box, as a local is.
  std::vector<base::Arena<mir::FieldDecl, mir::FieldId>> fields(
      unit.closures.size());
  for (const mir::ClosureId id : unit.closures.Ids()) {
    const mir::ClosureDecl& closure = unit.GetClosure(id);
    for (const mir::FieldDecl& field : closure.fields) {
      fields.at(id.value).Add(mir::FieldDecl{.type = HeldAs(unit, field.type)});
    }
  }
  unit.closures =
      std::move(unit.closures)
          .TransformValues([&](mir::ClosureId id, mir::ClosureDecl closure) {
            closure.fields = std::move(fields.at(id.value));
            return closure;
          });
  unit.constants = BoxedConstants(unit);
  for (auto& [id, value] : unit.static_data_definitions) {
    value = Boxed(unit, std::move(value));
  }
  return unit;
}

}  // namespace lyra::mir_transform
