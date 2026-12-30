#include "lyra/lowering/hir_to_mir/library_entry_body.hpp"

#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The entry calling `callable` of class `cls` on the object, and no other body
// in its place, of the prototype `entry`: handed the object first, it views it
// as the class and passes on what it takes after the object.
auto EntryBody(
    const mir::CompilationUnit& unit, const mir::Class& cls,
    mir::CallableId callable, mir::TypeId entry) -> mir::CallableCode {
  const auto& prototype = unit.types.Get(entry).Get<mir::MachineFunctionType>();
  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  for (const mir::TypeId param : prototype.params) {
    code.params.push_back(code.AddLocal(param));
  }
  code.result_type = prototype.result;
  code.is_thunk = true;
  const mir::LocalId handed = code.params.front();
  // A callable reporting at its caller is entered through an entry that does
  // the same: what the entry was handed is what the callable is handed, which
  // the call it makes states as its own location.
  if (unit.callables.Get(callable).code.caller_location.has_value()) {
    code.caller_location = code.params.back();
  }

  mir::Builder body(code.Body(), source::SpanId{});
  const mir::ExprId self = body.Add(
      mir::Expr{
          .data =
              mir::CastExpr{
                  .operand =
                      body.ReadLocal(handed, code.locals.Get(handed).type)},
          .type = cls.self_pointer_type});
  const mir::ExprId call = body.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target = mir::CallableTarget{.callable = callable},
              .receiver = BuildObjectDeref(unit, body, self)},
          ArgumentsHandedOn(
              unit, body, code, std::span{code.params}.subspan(1)),
          code.result_type));
  AnswerWithCall(unit, body, call, code.result_type);
  return code;
}

}  // namespace

auto ArgumentsHandedOn(
    const mir::CompilationUnit& unit, mir::Builder block,
    const mir::CallableCode& thunk, std::span<const mir::LocalId> params)
    -> std::vector<mir::ExprId> {
  std::vector<mir::ExprId> arguments;
  arguments.reserve(params.size());
  for (const mir::LocalId param : params) {
    if (thunk.caller_location == param) continue;
    const mir::TypeId type = thunk.locals.Get(param).type;
    arguments.push_back(
        unit.types.Get(type).IsReferenceOrPointerLike()
            ? block.ReadLocal(param, type)
            : block.MoveLocal(param, type));
  }
  return arguments;
}

void AnswerWithCall(
    const mir::CompilationUnit& unit, mir::Builder body, mir::ExprId call,
    mir::TypeId result) {
  if (result == unit.builtins.void_type) {
    body.AppendStmt(mir::ExprStmt{.expr = call});
    body.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  } else {
    body.AppendStmt(mir::ReturnStmt{.value = call});
  }
}

auto EntryOf(
    mir::CompilationUnit& unit, const mir::Class& cls, mir::CallableId callable,
    mir::TypeId entry) -> mir::CallableId {
  if (!unit.callables.Get(callable).code.TakesReceiver()) {
    return callable;
  }
  mir::CallableCode code = EntryBody(unit, cls, callable, entry);
  return unit.AddClassCallable(
      mir::DeclaringClassOf(unit, callable), std::nullopt, std::move(code));
}

auto EntryPrototypeOf(
    const mir::CompilationUnit& unit, const mir::CallableCode& target,
    mir::TypeId object) -> mir::TypeId {
  if (!target.TakesReceiver()) {
    throw InternalError(
        "hir_to_mir: an entry is asked for of a body that takes no object -- "
        "please report this as a bug");
  }
  std::vector<mir::TypeId> params{object};
  for (const mir::LocalId formal : target.ParamsAfterReceiver()) {
    params.push_back(target.locals.Get(formal).type);
  }
  return unit.types.Intern(
      mir::Type{mir::MachineFunctionType{
          .params = std::move(params), .result = target.result_type}});
}

}  // namespace lyra::lowering::hir_to_mir
