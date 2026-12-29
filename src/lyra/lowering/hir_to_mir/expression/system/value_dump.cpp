#include "lyra/lowering/hir_to_mir/expression/system/value_dump.hpp"

#include <cstddef>
#include <expected>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/operand.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A call of `entry` on the run, with `operands`.
auto DumpCall(
    ExprLowerer& lowerer, mir::Builder block, support::BuiltinFn entry,
    std::vector<mir::ExprId> operands) -> mir::Expr {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  return mir::MakeRuntimeCall(
      unit, block, mir::Direct{.target = entry}, std::move(operands),
      unit.builtins.void_type);
}

// The file an operand names, as a string, or `otherwise` where the call names
// none.
auto FileNameOperand(
    ExprLowerer& lowerer, const WalkFrame& frame,
    std::optional<hir::ExprId> named, std::string_view otherwise)
    -> diag::Result<mir::ExprId> {
  if (named.has_value()) {
    return BuildStringOperand(lowerer, frame, *named);
  }
  return BuildStringValueExpr(
      lowerer.Owner().Unit(), frame.Builder(), std::string(otherwise));
}

// The storage a wait for a change of the variable `named` names watches, none
// where it names no whole variable: a name a route reaches, one of them a
// name a modport defines for one whole variable (LRM 25.5.4), a variable of a
// namespace or a class, or a variable of the running body.
auto WatchedVariable(const ExprLowerer& lowerer, const hir::Expr& named)
    -> std::optional<hir::PrefixCell> {
  if (std::optional<hir::PrefixCell> storage = CellNamedWhole(named)) {
    return storage;
  }
  if (const std::optional<hir::RoutedValueRef> view_named = WholeRoutedTarget(
          lowerer.Owner(), lowerer.EnclosingScopeLowerer().HirScope(), named)) {
    return hir::ValueTarget{*view_named};
  }
  return std::nullopt;
}

// One item a `$dumpvars` names after its levels (LRM 21.7.1.2): an instance,
// as the pointer to the object it is that the route to it ends at, or a
// variable, as the trigger a wait for a change of it enrols, which says what
// the dump records of it where its own description does. A part of a variable
// is no item (LRM 21.7.2.1).
auto DumpVarsItem(
    ExprLowerer& lowerer, const WalkFrame& frame, mir::ExprId levels,
    hir::ExprId item) -> diag::Result<mir::Expr> {
  const hir::Expr& named = lowerer.HirExprs().Get(item);
  mir::Builder block = frame.Builder();
  if (const hir::RoutedObjectRef* instance = NamedInstance(named)) {
    return DumpCall(
        lowerer, block, support::BuiltinFn::kDumpVarsOf,
        {levels, ScopeAtRouteEnd(lowerer, frame, instance->id)});
  }
  const std::optional<hir::PrefixCell> variable =
      WatchedVariable(lowerer, named);
  if (!variable.has_value()) {
    return diag::Fail(
        named.span, diag::DiagCode::kUnsupportedExpressionForm,
        "a part of a variable cannot be dumped; name the whole variable");
  }
  auto trigger = BuildValueChangeTrigger(block, frame, lowerer, *variable);
  if (!trigger) return std::unexpected(std::move(trigger.error()));
  return DumpCall(
      lowerer, block, support::BuiltinFn::kDumpVarsOfVariable, {*trigger});
}

// LRM 21.7.1.2: levels alone are that many levels of the design from its
// tops, no arguments every level of it, and otherwise the levels and then
// each instance and variable.
auto LowerDumpVars(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  mir::Builder block = frame.Builder();
  const std::vector<hir::ExprId> operands = RequiredOperands(call);
  if (operands.empty()) {
    return DumpCall(
        lowerer, block, support::BuiltinFn::kDumpVarsLevels,
        {mir::BuildMachineIntLiteral(lowerer.Owner().Unit(), block, 0)});
  }
  auto levels = BuildMachineIntOperand(lowerer, frame, operands.front());
  if (!levels) return std::unexpected(std::move(levels.error()));
  if (operands.size() == 1) {
    return DumpCall(
        lowerer, block, support::BuiltinFn::kDumpVarsLevels, {*levels});
  }
  std::optional<mir::Expr> last;
  for (std::size_t i = 1; i < operands.size(); ++i) {
    if (last.has_value()) {
      block.AppendStmt(mir::ExprStmt{.expr = block.Add(*std::move(last))});
    }
    auto item = DumpVarsItem(lowerer, frame, *levels, operands[i]);
    if (!item) return std::unexpected(std::move(item.error()));
    last = *std::move(item);
  }
  return *std::move(last);
}

// A `$dumpports` control task naming no file acts on every file, which the
// runtime is told by the empty name (LRM 21.7.3.7).
constexpr std::string_view kEveryPortFile;

// LRM 21.7.3.1: the instances the call names, or the instance whose code it is
// where it names none, each sending its ports to the file named last, or to
// `dumpports.vcd` where none is. A name standing alone is an instance where it
// reaches one, and is the file otherwise.
auto LowerDumpPorts(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  mir::Builder block = frame.Builder();
  std::vector<mir::ExprId> instances;
  std::optional<hir::ExprId> file;
  for (const std::optional<hir::ExprId>& argument : call.arguments) {
    if (!argument.has_value()) {
      continue;
    }
    const hir::RoutedObjectRef* instance =
        NamedInstance(lowerer.HirExprs().Get(*argument));
    if (instance == nullptr) {
      file = *argument;
      continue;
    }
    instances.push_back(ScopeAtRouteEnd(lowerer, frame, instance->id));
  }
  auto name = FileNameOperand(lowerer, frame, file, "dumpports.vcd");
  if (!name) return std::unexpected(std::move(name.error()));
  if (instances.empty()) {
    instances.push_back(BuildEnclosingScopeReceiver(
        frame, lowerer.Owner().Unit(), frame.HopsToUnitRoot()));
  }
  for (std::size_t i = 0; i + 1 < instances.size(); ++i) {
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(DumpCall(
                lowerer, block, support::BuiltinFn::kDumpPortsOf,
                {instances[i], *name}))});
  }
  return DumpCall(
      lowerer, block, support::BuiltinFn::kDumpPortsOf,
      {instances.back(), *name});
}

// A control task of the extended dumps, on the file its operand at `at`
// names.
auto LowerDumpPortsControl(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call,
    support::BuiltinFn entry, std::size_t at) -> diag::Result<mir::Expr> {
  auto name = FileNameOperand(
      lowerer, frame, OptionalOperand(call, at), kEveryPortFile);
  if (!name) return std::unexpected(std::move(name.error()));
  return DumpCall(lowerer, frame.Builder(), entry, {*name});
}

}  // namespace

auto LowerValueDumpSystemSubroutineCall(
    ExprLowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::ValueDumpSystemSubroutineInfo& info)
    -> diag::Result<mir::Expr> {
  mir::Builder block = frame.Builder();
  switch (info.task) {
    case support::ValueDumpTask::kDumpFile: {
      // LRM 21.7.1.1: the file is `dump.vcd` where the call names none.
      auto name =
          FileNameOperand(lowerer, frame, OptionalOperand(call, 0), "dump.vcd");
      if (!name) return std::unexpected(std::move(name.error()));
      return DumpCall(lowerer, block, support::BuiltinFn::kDumpFile, {*name});
    }
    case support::ValueDumpTask::kDumpVars:
      return LowerDumpVars(lowerer, frame, call);
    case support::ValueDumpTask::kDumpOff:
      return DumpCall(lowerer, block, support::BuiltinFn::kDumpOff, {});
    case support::ValueDumpTask::kDumpOn:
      return DumpCall(lowerer, block, support::BuiltinFn::kDumpOn, {});
    case support::ValueDumpTask::kDumpAll:
      return DumpCall(lowerer, block, support::BuiltinFn::kDumpAll, {});
    case support::ValueDumpTask::kDumpLimit: {
      auto bytes =
          BuildMachineIntOperand(lowerer, frame, RequiredOperands(call, 1)[0]);
      if (!bytes) return std::unexpected(std::move(bytes.error()));
      return DumpCall(lowerer, block, support::BuiltinFn::kDumpLimit, {*bytes});
    }
    case support::ValueDumpTask::kDumpFlush:
      return DumpCall(lowerer, block, support::BuiltinFn::kDumpFlush, {});
    case support::ValueDumpTask::kDumpPorts:
      return LowerDumpPorts(lowerer, frame, call);
    case support::ValueDumpTask::kDumpPortsOff:
      return LowerDumpPortsControl(
          lowerer, frame, call, support::BuiltinFn::kDumpPortsOff, 0);
    case support::ValueDumpTask::kDumpPortsOn:
      return LowerDumpPortsControl(
          lowerer, frame, call, support::BuiltinFn::kDumpPortsOn, 0);
    case support::ValueDumpTask::kDumpPortsAll:
      return LowerDumpPortsControl(
          lowerer, frame, call, support::BuiltinFn::kDumpPortsAll, 0);
    case support::ValueDumpTask::kDumpPortsFlush:
      return LowerDumpPortsControl(
          lowerer, frame, call, support::BuiltinFn::kDumpPortsFlush, 0);
    case support::ValueDumpTask::kDumpPortsLimit: {
      auto bytes = BuildMachineIntOperand(
          lowerer, frame, RequiredLeadingOperands(call, 1)[0]);
      if (!bytes) return std::unexpected(std::move(bytes.error()));
      auto name = FileNameOperand(
          lowerer, frame, OptionalOperand(call, 1), kEveryPortFile);
      if (!name) return std::unexpected(std::move(name.error()));
      return DumpCall(
          lowerer, block, support::BuiltinFn::kDumpPortsLimit, {*bytes, *name});
    }
  }
  throw InternalError("LowerValueDumpSystemSubroutineCall: unknown task");
}

}  // namespace lyra::lowering::hir_to_mir
