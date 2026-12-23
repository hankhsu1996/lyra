#include "lyra/lowering/hir_to_mir/expression/calls.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <format>
#include <optional>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/array_iterator_method.hpp"
#include "lyra/lowering/hir_to_mir/expression/dpi_call.hpp"
#include "lyra/lowering/hir_to_mir/expression/enum_method.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/real_conversion.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/bit_vector.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/control.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/diagnostic.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/file_io.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/host_command.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/plusargs.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/print.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/random.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/sampled_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/scan.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/sformat.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/stacktrace.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/time.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/timescale.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/value_dump.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/sampled_history.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/subroutine_call.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/array_impls.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// LRM 7.9.4 -- 7.9.7 associative traversal (`m.first(idx)` / `last` / `next` /
// `prev`), with the array and the index it is asked of lowered as the first of
// its steps.
template <ExprLowerer Lowerer>
auto LowerAssociativeTraversal(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    const hir::BuiltinMethodRef& b, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  // The index whose neighbour is asked for (LRM 7.9.4); the array it is asked
  // of is the object the entry acts on.
  const std::vector<hir::ExprId> operands = RequiredOperands(c, 1);
  auto& unit_lowerer = lowerer.Owner();
  const auto& hir_exprs = lowerer.HirExprs();
  const hir::ExprId recv_hir = ObjectActedOn(b);
  const hir::ExprId idx_hir = operands[0];
  const mir::TypeId key_type =
      unit_lowerer.TranslateType(hir_exprs.Get(idx_hir).type);

  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const WalkFrame& step_frame = steps.Frame();

  auto map_read_or = lowerer.LowerExpr(hir_exprs.Get(recv_hir), step_frame);
  if (!map_read_or) return std::unexpected(std::move(map_read_or.error()));
  const mir::ExprId map_read_id = body.Add(*std::move(map_read_or));
  auto idx_lhs_or = lowerer.LowerLhsExpr(hir_exprs.Get(idx_hir), step_frame);
  if (!idx_lhs_or) return std::unexpected(std::move(idx_lhs_or.error()));
  return BuildAssociativeTraversal(
      unit_lowerer.Unit(), steps, b.method, map_read_id, *std::move(idx_lhs_or),
      key_type, result_type);
}

// LRM 20.7 `$low` / `$high` over an associative dimension: the least or the
// greatest index the array holds, read at the query's answer type, and that
// type's default -- the `'x` the clause requires -- where it holds none.
template <ExprLowerer Lowerer>
auto LowerAssociativeEdgeQuery(
    Lowerer& lowerer, WalkFrame frame, const hir::BuiltinMethodRef& b,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  auto array_or = lowerer.LowerExpr(
      lowerer.HirExprs().Get(ObjectActedOn(b)), steps.Frame());
  if (!array_or) return std::unexpected(std::move(array_or.error()));
  const mir::ExprId array = body.Add(*std::move(array_or));
  const mir::TypeId index_type =
      unit.types.Get(body.Get(array).type).IndexType().value();
  const mir::TypeId edge_type = mir::BorrowedPointerTo(
      unit.types, index_type, support::Mutability::kReadOnly);
  const mir::LocalId edge = steps.Bindings().DeclareAnonymous(edge_type);
  body.AppendStmt(
      mir::LocalDeclStmt{
          .target = edge,
          .init = body.Add(ContainerOperationCall(
                               unit, body,
                               b.method == support::BuiltinFn::kAssocMinIndex
                                   ? support::BuiltinFn::kAssocFirst
                                   : support::BuiltinFn::kAssocLast,
                               array, {}, edge_type)
                               .value())});
  const mir::LocalId answer = steps.Bindings().DeclareAnonymous(result_type);
  body.AppendStmt(
      mir::LocalDeclStmt{
          .target = answer,
          .init = body.Add(BuildDefaultValueExpr(unit, body, result_type))});
  mir::Block held;
  mir::Builder held_builder = body.Into(held);
  held_builder.AppendStmt(
      mir::ExprStmt{
          .expr = held_builder.Add(
              mir::MakeAssignExpr(
                  unit.builtins, held_builder.LocalPlace(answer, result_type),
                  ConvertToType(
                      unit, held_builder,
                      held_builder.AsValue(
                          unit.types,
                          held_builder.Deref(
                              unit.types,
                              held_builder.ReadLocal(edge, edge_type),
                              index_type)),
                      result_type)))});
  body.AppendIfThen(
      BuildConditionNot(
          unit, body, BuildIsNull(unit, body, body.ReadLocal(edge, edge_type))),
      std::move(held));
  return steps.Build(body.ReadLocal(answer, result_type));
}

// A structural context admits only a pure value query -- one that reads state
// and sequences nothing. Every other family is an effect that needs a process
// body, so it has no structural lowering.
auto RejectStructuralEffect(source::SpanId span) -> diag::Result<mir::Expr> {
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedStructuralExpressionForm,
      "this system subroutine is not yet supported in a continuous assignment");
}

// Fans out a system-subroutine call to the per-family handler. The visit is
// exhaustive over `support::SystemSubroutineSemantic`, so a new family forces
// an arm here and a decision about both contexts. A family that is a pure value
// query (LRM 20.3 time, LRM 21.6 plusargs, LRM 21.3.3 `$sformatf`) needs no
// process body and its one handler serves both pass classes; a family that is
// an effect is procedural-only.
template <ExprLowerer Lowerer>
auto LowerSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const hir::SystemSubroutineRef& ref, source::SpanId span)
    -> diag::Result<mir::Expr> {
  constexpr bool kProcedural = std::same_as<Lowerer, ProcessLowerer>;
  const auto& desc = support::LookupSystemSubroutine(ref.id);
  return std::visit(
      Overloaded{
          [&](const support::PrintSystemSubroutineInfo& print)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerPrintSystemSubroutineCall(
                  lowerer, frame, call, print);
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::TerminationSystemSubroutineInfo& term)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerTerminationSystemSubroutineCall(
                  lowerer, frame, call, term);
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::ProgramControlSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerProgramControlSystemSubroutineCall(
                  lowerer, frame.Builder());
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::DiagnosticSystemSubroutineInfo& diag_info)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerDiagnosticSystemSubroutineCall(
                  lowerer, frame, call, diag_info);
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::FatalSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerFatalSystemSubroutineCall(lowerer, frame, call);
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::FileIOSystemSubroutineInfo& file_io)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerFileIOSystemSubroutineCall(
                  lowerer, frame, call, desc.name, file_io, span);
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::ScanSystemSubroutineInfo& scan_info)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerScanSystemSubroutineCall(
                  lowerer, frame, call, scan_info);
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::SFormatSystemSubroutineInfo& sformat)
              -> diag::Result<mir::Expr> {
            return LowerSFormatSystemSubroutineCall(
                lowerer, frame, call, sformat);
          },
          [&](const support::TimeSystemSubroutineInfo& time_info)
              -> diag::Result<mir::Expr> {
            return LowerTimeSystemSubroutineCall(lowerer, frame, time_info);
          },
          [&](const support::TimeFormatSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerTimeFormatSystemSubroutineCall(
                  lowerer, frame, call, span);
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::PrintTimescaleSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerPrintTimescaleSystemSubroutineCall(
                  lowerer, frame, call);
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::PlusargsSystemSubroutineInfo& plusargs)
              -> diag::Result<mir::Expr> {
            return LowerPlusargsSystemSubroutineCall(
                lowerer, frame, call, plusargs);
          },
          [&](const support::BitVectorSystemSubroutineInfo& bit_vector)
              -> diag::Result<mir::Expr> {
            return LowerBitVectorSystemSubroutineCall(
                lowerer, frame, call, bit_vector, span);
          },
          [&](const support::HostCommandSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerHostCommandSystemSubroutineCall(lowerer, frame, call);
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::StacktraceSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            // The task form is a statement of its own, lowered by the
            // statement-form dispatch, so what reaches here is the function
            // form.
            return LowerStacktraceSystemSubroutineCall(lowerer, frame);
          },
          [&](const support::RandomSystemSubroutineInfo& random_info)
              -> diag::Result<mir::Expr> {
            return LowerRandomSystemSubroutineCall(
                lowerer, frame, call, random_info);
          },
          [&](const support::DistributionSystemSubroutineInfo& distribution)
              -> diag::Result<mir::Expr> {
            return LowerDistributionSystemSubroutineCall(
                lowerer, frame, call, distribution);
          },
          [&](const support::SampledValueSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            // Reads state and sequences nothing, so it is legal wherever a
            // value is and one handler serves both contexts.
            return LowerSampledValueSystemSubroutineCall(lowerer, frame, call);
          },
          [](const support::ValueChangeSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            throw InternalError(
                "LowerSystemSubroutineCall: a call answering across the ticks "
                "of a clocking event names the history it answers from, so it "
                "is planned before this dispatch");
          },
          [](const support::PastValueSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            throw InternalError(
                "LowerSystemSubroutineCall: a call answering across the ticks "
                "of a clocking event names the history it answers from, so it "
                "is planned before this dispatch");
          },
          [&](const support::ValueDumpSystemSubroutineInfo& dump)
              -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerValueDumpSystemSubroutineCall(
                  lowerer, frame, call, dump, span);
            } else {
              return RejectStructuralEffect(span);
            }
          },
          [&](const support::AssertionControlSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            // A task of LRM 20.11 has no value, so the front end refuses it
            // in any value position, and a statement-position call is lowered
            // by the statement-form dispatch.
            throw InternalError(
                "an assertion control task reached expression lowering; a "
                "task only lowers through the statement-form dispatch");
          },
          [&](const support::MemFileSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            // A void task (LRM 21.4 / 21.5) has no value, so the frontend
            // rejects it in any value position; a statement-position call is
            // intercepted by the statement-form dispatch and never falls
            // through here. Reaching this arm is therefore a frontend /
            // lowering invariant violation, not an unsupported source form.
            throw InternalError(
                "$readmem / $writemem reached expression lowering; a void "
                "task only lowers through the statement-form dispatch");
          },
          [](const support::CoverageDatabaseSystemSubroutineInfo&)
              -> diag::Result<mir::Expr> {
            throw InternalError(
                "a coverage database function is the coverage library's, "
                "called before system subroutines are dispatched -- please "
                "report this as a bug");
          },
      },
      desc.semantic);
}

// The element type of the array a method acts on, where it acts on one, and
// its index type where that array is associative.
struct ActedOn {
  std::optional<mir::TypeId> element;
  std::optional<mir::TypeId> index;
};

// An operand as the entry reads it. One read as a position is an ordinal the
// source wrote in a type of its own (LRM 6.16.2, 7.10.2), so it is brought to
// the position type here, where it is written. One the entry holds as an
// element of the array it acts on is passed into that element as an input is
// passed into its formal (LRM 7.10.2, 13.5.1), so it is brought to the element
// type, and an associative array's index to its index type, as the index of
// an element select is (LRM 7.8.4, 7.9.8). Every other operand is stated as it
// stands.
auto StatedAsRead(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::OperandReading reading, const ActedOn& acted_on,
    mir::ExprId operand) -> mir::ExprId {
  switch (reading) {
    case support::OperandReading::kPosition:
      return BuildOrdinalPosition(unit, block, operand);
    case support::OperandReading::kHeld:
      return acted_on.element.has_value()
                 ? AtType(unit, block, operand, *acted_on.element)
                 : operand;
    case support::OperandReading::kKey:
      return acted_on.index.has_value()
                 ? ConvertToType(unit, block, operand, *acted_on.index)
                 : operand;
    case support::OperandReading::kBits:
    case support::OperandReading::kNumber:
    case support::OperandReading::kTyped:
    case support::OperandReading::kElements:
    case support::OperandReading::kMachine:
      return operand;
  }
  throw InternalError("StatedAsRead: unknown operand reading");
}

// Built-in method dispatch (LRM 6.16 / 7.9 / 7.10 / 7.12 / 9.7 / 15.5). The
// call states the object the entry acts on, so every operand here is one the
// callee takes.
template <ExprLowerer Lowerer>
auto LowerBuiltinMethodCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    const hir::BuiltinMethodRef& b, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  // What a triggered state was at an earlier tick is sampled in the Postponed
  // region of that tick (LRM 16.5.1), which no history takes.
  if (b.method == support::BuiltinFn::kTriggered &&
      !frame.prior_ticks.empty()) {
    return diag::Fail(
        frame.span, diag::DiagCode::kUnsupportedExpressionForm,
        "a value at an earlier tick of an event's or a sequence's triggered "
        "state is not yet supported");
  }
  const support::RuntimeEntry entry = support::RuntimeEntryOf(b.method);
  // LRM 7.9.4 -- 7.9.7 traversal answers with two values and has to place one
  // of them, so it is not the plain member call the generic path below builds
  // for every other associative method.
  if (entry.writes_the_index_back) {
    return LowerAssociativeTraversal(lowerer, frame, c, b, result_type);
  }
  // LRM 20.7 `$low` / `$high` over an associative dimension read the array's
  // first or last index where the query is written.
  if (b.method == support::BuiltinFn::kAssocMinIndex ||
      b.method == support::BuiltinFn::kAssocMaxIndex) {
    return LowerAssociativeEdgeQuery(lowerer, frame, b, result_type);
  }
  // LRM 20.5 conversions answer in a machine integer, which the destination's
  // declared representation then has to land, so each is a pair of steps
  // rather than the single call the generic path builds.
  if (b.method == support::BuiltinFn::kTruncate ||
      b.method == support::BuiltinFn::kToBits ||
      b.method == support::BuiltinFn::kFromBits) {
    return LowerRealConversionCall(lowerer, frame, c, b, result_type);
  }
  const auto& unit_lowerer = lowerer.Owner();
  const auto& hir_exprs = lowerer.HirExprs();
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();

  // The entry reads its operands in one order: the object it acts on where it
  // has one, the engine where it reaches it, the report of the evaluation
  // calling it where it states what it reaches there, then these.
  const std::size_t leading = (b.receiver.has_value() ? 1 : 0) +
                              (entry.takes_the_runtime_handle ? 1 : 0);
  // The element type and the index type of the array the method acts on,
  // where it acts on one.
  ActedOn acted_on;
  if (b.receiver.has_value()) {
    const mir::Type& receiver = unit.types.Get(
        unit_lowerer.TranslateType(hir_exprs.Get(*b.receiver).type));
    acted_on = {
        .element = receiver.ContainerElementType(),
        .index = receiver.IndexType()};
  }
  mir::Builder block = frame.Builder();
  const auto lower_operands = [&]() -> diag::Result<std::vector<mir::ExprId>> {
    std::vector<mir::ExprId> args;
    args.reserve(c.arguments.size() + 1);
    if (entry.takes_the_access_report) {
      args.push_back(BuildReportHandedOn(unit, frame));
    }
    for (const hir::ExprId operand : RequiredOperands(c)) {
      auto arg_or = lowerer.LowerExpr(hir_exprs.Get(operand), frame);
      if (!arg_or) return std::unexpected(std::move(arg_or.error()));
      mir::ExprId lowered = block.Add(*std::move(arg_or));
      // An entry acting on an object it is handed as its first operand is
      // handed the value reaching that object, read where a variable holds
      // it, as an access's receiver is.
      if (entry.acts_on_object_as.has_value() && !b.receiver.has_value() &&
          args.empty()) {
        lowered = block.AsValue(unit.types, lowered);
      }
      args.push_back(StatedAsRead(
          unit, block, entry.operands.At(leading + args.size()), acted_on,
          lowered));
    }
    return args;
  };
  const auto call_on = [&](std::optional<mir::ExprId> receiver,
                           std::vector<mir::ExprId> args) -> mir::Expr {
    // An item of a trait the receiver's type implements is asked through
    // that type's own body -- a structure's or a union's method, the body a
    // unit states for an array; any other entry, an operation a container is
    // called by included, is the entry's call, which finds the container's own
    // body.
    if (receiver.has_value()) {
      const std::optional<support::ValueOperation> own =
          mir::OperationNamedByEntry(unit, block.Get(*receiver).type, b.method);
      if (const auto* item =
              own.has_value() ? std::get_if<support::LibraryAnsweredItem>(&*own)
                              : nullptr) {
        return block.Get(BuildValueOperation(
            unit, block, *item, receiver, std::move(args), result_type));
      }
    }
    return BuildBuiltinMethodCall(
        unit_lowerer.Unit(), block, b.method, receiver, std::move(args),
        result_type);
  };

  // A method that changes the object it acts on is entered on the place the
  // change lands in, and what it leaves there is written back where that place
  // is a copy read out of a view; one that does not is entered on the object
  // where it lies, and reads it there if it takes it by value.
  std::optional<mir::ExprId> receiver;
  std::optional<AccessPath> written_back;
  if (b.receiver.has_value()) {
    const hir::Expr& object = hir_exprs.Get(*b.receiver);
    if (entry.mutates_receiver) {
      auto path = lowerer.LowerLhsExpr(object, frame);
      if (!path) return std::unexpected(std::move(path.error()));
      // A view of storage keeps the count its selection fixes (LRM 7.3, 7.4.6,
      // 7.10.1), so of the methods changing an array only an ordering, which
      // keeps it, changes one.
      if (!ChangedInPlace(*path) &&
          !std::ranges::contains(mir::kOrderingMethods, b.method)) {
        return diag::Fail(
            diag::DiagCode::kUnsupportedExpressionForm,
            "a method changing how many elements a slice of an array holds is "
            "not yet supported");
      }
      ChangedObject changed = ChangedAt(unit, frame, *std::move(path));
      receiver = PathPlace(unit, block, changed.changed);
      written_back = std::move(changed.written_back);
    } else {
      auto recv_or = lowerer.LowerAsPlace(object, frame);
      if (!recv_or) return std::unexpected(std::move(recv_or.error()));
      receiver = block.Add(*std::move(recv_or));
    }
  }
  auto args = lower_operands();
  if (!args) return std::unexpected(std::move(args.error()));
  mir::Expr call = call_on(receiver, *std::move(args));
  if (!written_back.has_value()) {
    return call;
  }
  // A view of storage changes only through an ordering, which answers nothing
  // (LRM 7.12.2), so the write back is all the call stands for.
  const mir::Type& answered = unit.types.Get(result_type);
  if (!answered.Is<mir::VoidType>()) {
    throw InternalError(
        "LowerBuiltinMethodCall: a method changing a view of storage answers a "
        "value");
  }
  block.AppendStmt(mir::ExprStmt{.expr = block.Add(std::move(call))});
  return BuildStoreExpr(unit, block, *written_back, block.Read(*receiver));
}

// A call of a hook a class has without declaring it, where no class of its
// lineage declares one either or the class is an interface class -- the calls
// the library runs, where a method of the source runs no other (the plan of a
// method call answers those). An interface class's hook runs what the object's
// own class runs, the reading Lyra takes where LRM 8.26.9 calls it virtual and
// 18.6.2 calls a class's not; a class's runs the built-in one, which does
// nothing (LRM 18.6.2).
template <ExprLowerer Lowerer>
auto LowerLibraryHookCall(
    Lowerer& lowerer, WalkFrame frame, const hir::MethodCallRef& ref,
    const hir::BuiltinHookCallee& hook, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  const UnitLowerer& unit_lowerer = lowerer.Owner();
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const bool runs_objects_hook =
      unit_lowerer.Hir().classes.IsInterfaceClass(hook.cls);
  const support::BuiltinFn fn = [&] {
    switch (hook.hook) {
      case hir::RandomizationHook::kPreRandomize:
        return runs_objects_hook ? support::BuiltinFn::kObjectPreRandomize
                                 : support::BuiltinFn::kBuiltinPreRandomize;
      case hir::RandomizationHook::kPostRandomize:
        return runs_objects_hook ? support::BuiltinFn::kObjectPostRandomize
                                 : support::BuiltinFn::kBuiltinPostRandomize;
    }
    throw InternalError("LowerLibraryHookCall: unknown RandomizationHook");
  }();
  // Which hook runs follows from its class alone, so the invocation mode
  // leaves it as it is.
  const hir::Expr& receiver = lowerer.HirExprs().Get(ref.receiver);
  const auto evaluate_receiver = [&]() -> diag::Result<mir::ExprId> {
    auto lowered = lowerer.LowerExpr(receiver, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return block.AsValue(unit.types, block.Add(*std::move(lowered)));
  };
  // The built-in hook does nothing, but calling it through a handle still
  // opens the handle, which fails the design where it names no object (LRM
  // 8.4); `this` always names one. The hook the object's own class runs is
  // handed the object.
  if (!runs_objects_hook) {
    if (!IsThisHandle(receiver)) {
      auto object = evaluate_receiver();
      if (!object) return std::unexpected(std::move(object.error()));
      const mir::TypeId root =
          mir::LibraryTypeOf(unit.types, support::LibraryDecl::kObjectRoot);
      block.AppendStmt(
          mir::ExprStmt{
              .expr = block.Add(mir::MakeObjectOfCall(unit, *object, root))});
    }
    return BuildBuiltinMethodCall(
        unit_lowerer.Unit(), block, fn, std::nullopt, {}, result_type);
  }
  auto object = evaluate_receiver();
  if (!object) return std::unexpected(std::move(object.error()));
  return BuildBuiltinMethodCall(
      unit_lowerer.Unit(), block, fn, std::nullopt,
      {StatedAsRead(
          unit, block, support::RuntimeEntryOf(fn).operands.At(0), ActedOn{},
          *object)},
      result_type);
}

}  // namespace

auto BuildBuiltinMethodCall(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::BuiltinFn method, std::optional<mir::ExprId> receiver,
    std::vector<mir::ExprId> operands, mir::TypeId result_type) -> mir::Expr {
  const support::RuntimeEntry entry = support::RuntimeEntryOf(method);

  // The entry's operands after the object it acts on, in the order it takes
  // them. The engine rides immediately after that object, and first where
  // there is none.
  std::vector<mir::ExprId> arguments;
  arguments.reserve(operands.size() + 2);
  if (entry.takes_the_runtime_handle) {
    arguments.push_back(block.Add(BuildCurrentRuntimeCallExpr(unit)));
  }
  arguments.insert(arguments.end(), operands.begin(), operands.end());

  // An entry answering a wait answers the wait its caller then stops at, so
  // that is what the call is, whatever the source-level call it came from
  // yields. The source type would say `void` for a task like LRM 9.7's
  // `await`, and nothing could be stopped at.
  const mir::TypeId answered =
      entry.builds_wait.has_value()
          ? mir::LibraryTypeOf(unit.types, *entry.builds_wait)
          : result_type;
  // A container's operation is the body its type has for it.
  if (receiver.has_value()) {
    if (std::optional<mir::Expr> own = ContainerOperationCall(
            unit, block, method, *receiver, arguments, answered)) {
      return *std::move(own);
    }
  }
  return mir::MakeBuiltinCall(
      unit, block.Body(), method, receiver, std::move(arguments), answered);
}

auto BuildAssociativeTraversal(
    const mir::CompilationUnit& unit, BlockBuilder& steps,
    support::BuiltinFn method, mir::ExprId array, AccessPath index,
    mir::TypeId key_type, mir::TypeId result_type) -> mir::Expr {
  mir::Builder body = steps.Body();
  const mir::TypeId array_type = body.Get(array).type;
  const mir::TypeId index_type = unit.types.Get(array_type).IndexType().value();
  // `first` / `last` ignore the index's current value and `next` / `prev` read
  // it as the search bound, at the array's index type (LRM 7.9.8). The index
  // is then written with the one visited, and between the two only the
  // array's own search runs, so it is one access: a `ref` actual, an entry it
  // names made before it is read (LRM 7.9.4, 7.8.7).
  const ReadThenWritten visited_into =
      ReadModifyWrite(unit, steps.Frame(), std::move(index));
  // What the index held is read once, and is both the bound a search starts
  // past and what the index keeps where none is visited.
  const mir::LocalId held = steps.Bindings().DeclareAnonymous(key_type);
  body.AppendStmt(
      mir::LocalDeclStmt{.target = held, .init = visited_into.incoming});
  std::vector<mir::ExprId> operands;
  const mir::CallableCode method_declared =
      mir::OperationDeclarationOf(
          unit, mir::TypeOperationTarget{.type = array_type, .answers = method})
          .value();
  if (method_declared.params.size() > 1) {
    operands.push_back(
        ConvertToType(unit, body, body.ReadLocal(held, key_type), index_type));
  }
  const mir::TypeId visited_type = mir::BorrowedPointerTo(
      unit.types, index_type, support::Mutability::kReadOnly);
  const mir::LocalId visited = steps.Bindings().DeclareAnonymous(visited_type);
  body.AppendStmt(
      mir::LocalDeclStmt{
          .target = visited,
          .init =
              body.Add(ContainerOperationCall(
                           unit, body, method, array, operands, visited_type)
                           .value())});
  const mir::ExprId found = BuildConditionNot(
      unit, body,
      BuildIsNull(unit, body, body.ReadLocal(visited, visited_type)));
  const mir::LocalId visited_one =
      steps.Bindings().DeclareAnonymous(unit.builtins.machine_bool);
  body.AppendStmt(mir::LocalDeclStmt{.target = visited_one, .init = found});

  // Where an index was visited the variable takes it, truncated where it is
  // narrower than the index type (LRM 7.9.8), and where none was it keeps the
  // value it held.
  const mir::ExprId visited_index = ConvertToType(
      unit, body,
      body.AsValue(
          unit.types,
          body.Deref(
              unit.types, body.ReadLocal(visited, visited_type), index_type)),
      key_type);
  body.AppendStmt(
      mir::ExprStmt{
          .expr = body.Add(BuildStoreExpr(
              unit, body, visited_into.place,
              body.Add(
                  mir::Expr{
                      .data =
                          mir::ConditionalExpr{
                              .condition = body.ReadLocal(
                                  visited_one, unit.builtins.machine_bool),
                              .then_value = visited_index,
                              .else_value = body.ReadLocal(held, key_type)},
                      .type = key_type})))});

  // LRM 7.9.4 -- 7.9.8: 1 where an index was visited, 0 where none was, and -1
  // where one was and the variable is an integral one narrower than the index
  // type, which truncated it.
  const mir::Type& key = unit.types.Get(key_type);
  const mir::Type& declared = unit.types.Get(index_type);
  const bool truncates =
      key.IsIntegral() && declared.IsIntegral() &&
      key.Integral().bit_width < declared.Integral().bit_width;
  const auto answer = [&](std::int64_t value) {
    return ConvertToType(
        unit, body, mir::BuildIntLiteral(unit, body, value), result_type);
  };
  return steps.Build(body.Add(
      mir::Expr{
          .data =
              mir::ConditionalExpr{
                  .condition =
                      body.ReadLocal(visited_one, unit.builtins.machine_bool),
                  .then_value = answer(truncates ? -1 : 1),
                  .else_value = answer(0)},
          .type = result_type}));
}

template <ExprLowerer Lowerer>
auto LowerHirCallExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    source::SpanId span, mir::TypeId result_type) -> diag::Result<mir::Expr> {
  // A user subroutine call carries its completion through a payload the caller
  // projects its result and its writebacks out of (LRM 13.4, 13.5). The
  // dispatch below covers the callees that are not user subroutines and have
  // their own boundary.
  if (auto lowered = LowerSubroutineCall(lowerer, frame, c, result_type)) {
    return *std::move(lowered);
  }
  return std::visit(
      Overloaded{
          [&](const hir::SystemSubroutineRef& sys) -> diag::Result<mir::Expr> {
            // A coverage database function is the coverage library's function
            // of the same name (LRM 19.9), called as a user function is.
            if (const auto* database =
                    std::get_if<support::CoverageDatabaseSystemSubroutineInfo>(
                        &support::LookupSystemSubroutine(sys.id).semantic)) {
              return LowerCoverageDatabaseCall(
                  lowerer, frame, database->call, c);
            }
            auto lowered =
                LowerSystemSubroutineCall(lowerer, frame, c, sys, span);
            // Every operator around the call was typed against the type the
            // front end gave it, so a call stated at another type hands them
            // an operand they were not typed for.
            if (lowered && lowered->type != result_type) {
              throw InternalError(
                  std::format(
                      "LowerHirCallExpr: the system subroutine {} is lowered "
                      "at another type than the call has -- please report "
                      "this as a bug",
                      support::LookupSystemSubroutine(sys.id).name));
            }
            return lowered;
          },
          [](const hir::StructuralSubroutineRef&) -> diag::Result<mir::Expr> {
            throw InternalError(
                "LowerHirCallExpr: a user subroutine call is planned before "
                "this dispatch");
          },
          // A method call the source's methods do not answer is a hook the
          // library runs; every other is planned before this dispatch.
          [&](const hir::MethodCallRef& ref) -> diag::Result<mir::Expr> {
            const auto* hook = std::get_if<hir::BuiltinHookCallee>(&ref.callee);
            if (hook == nullptr) {
              throw InternalError(
                  "LowerHirCallExpr: a class method call is planned before "
                  "this dispatch");
            }
            return LowerLibraryHookCall(
                lowerer, frame, ref, *hook, result_type);
          },
          [](const hir::StaticMethodCallRef&) -> diag::Result<mir::Expr> {
            throw InternalError(
                "LowerHirCallExpr: a class method call is planned before this "
                "dispatch");
          },
          [&](const hir::BuiltinMethodRef& b) -> diag::Result<mir::Expr> {
            return LowerBuiltinMethodCall(lowerer, frame, c, b, result_type);
          },
          [&](const hir::EnumMethodRef& e) -> diag::Result<mir::Expr> {
            return LowerEnumMethod(lowerer, frame, c, e, result_type);
          },
          [&](const hir::ArrayIteratorMethodRef& a) -> diag::Result<mir::Expr> {
            return LowerArrayIteratorMethod(lowerer, frame, c, a, result_type);
          },
          [&](const hir::PastValueRef&) -> diag::Result<mir::Expr> {
            return LowerPastValueCall(lowerer, frame, c);
          },
          [&](const hir::ValueChangeRef& v) -> diag::Result<mir::Expr> {
            return LowerValueChangeCall(
                lowerer, frame, c, v, result_type, span);
          },
          [&](const hir::ForeignImportRef& imp) -> diag::Result<mir::Expr> {
            return LowerForeignImportCall(lowerer, frame, c, imp, result_type);
          },
          [](const hir::NamespaceSubroutineRef&) -> diag::Result<mir::Expr> {
            throw InternalError(
                "LowerHirCallExpr: a package subroutine call is planned "
                "before this dispatch");
          },
          [](const hir::PublishedScopeMethodRef&) -> diag::Result<mir::Expr> {
            throw InternalError(
                "LowerHirCallExpr: a call on another unit's object is planned "
                "before this dispatch");
          },
      },
      c.callee);
}

template auto LowerHirCallExpr(
    ProcessLowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    source::SpanId span, mir::TypeId result_type) -> diag::Result<mir::Expr>;
template auto LowerHirCallExpr(
    const StructuralScopeLowerer& lowerer, WalkFrame frame,
    const hir::CallExpr& c, source::SpanId span, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
