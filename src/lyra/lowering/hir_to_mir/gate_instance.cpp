#include "lyra/lowering/hir_to_mir/gate_instance.hpp"

#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/gate_instance.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/continuous_assign.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The logic a gate applies to what it reads (LRM Tables 28-3 to 28-5): `op`
// folded over every input from its identity, inverted where `inverted`. The
// fold reads each input through an operator, so a z read is an x, as a gate's
// output is never z for a z input.
struct GateLogic {
  mir::BinaryOp op;
  value::FourStateBit identity;
  bool inverted;
};

constexpr GateLogic kAndLogic{
    .op = mir::BinaryOp::kBitwiseAnd,
    .identity = value::FourStateBit::kOne,
    .inverted = false};
constexpr GateLogic kNandLogic{
    .op = mir::BinaryOp::kBitwiseAnd,
    .identity = value::FourStateBit::kOne,
    .inverted = true};

auto LogicOf(hir::NInputGateType type) -> GateLogic {
  switch (type) {
    case hir::NInputGateType::kAnd:
      return kAndLogic;
    case hir::NInputGateType::kNand:
      return kNandLogic;
    case hir::NInputGateType::kOr:
      return GateLogic{
          .op = mir::BinaryOp::kBitwiseOr,
          .identity = value::FourStateBit::kZero,
          .inverted = false};
    case hir::NInputGateType::kNor:
      return GateLogic{
          .op = mir::BinaryOp::kBitwiseOr,
          .identity = value::FourStateBit::kZero,
          .inverted = true};
    case hir::NInputGateType::kXor:
      return GateLogic{
          .op = mir::BinaryOp::kBitwiseXor,
          .identity = value::FourStateBit::kZero,
          .inverted = false};
    case hir::NInputGateType::kXnor:
      return GateLogic{
          .op = mir::BinaryOp::kBitwiseXor,
          .identity = value::FourStateBit::kZero,
          .inverted = true};
  }
  throw InternalError("LogicOf: unknown n-input gate type");
}

// A `buf` drives each output with its input, as an `and` of that input alone
// does, and a `not` with the input inverted, as a `nand` of it does (LRM
// Table 28-4).
auto LogicOf(hir::NOutputGateType type) -> GateLogic {
  switch (type) {
    case hir::NOutputGateType::kBuf:
      return kAndLogic;
    case hir::NOutputGateType::kNot:
      return kNandLogic;
  }
  throw InternalError("LogicOf: unknown n-output gate type");
}

// What a three-state driver drives, its data passed or inverted, and what
// enables it, its control at 1 or at 0 (LRM Table 28-5).
struct EnableLogic {
  GateLogic value;
  GateLogic enable;
};

auto LogicOf(hir::EnableGateType type) -> EnableLogic {
  switch (type) {
    case hir::EnableGateType::kBufif0:
      return EnableLogic{.value = kAndLogic, .enable = kNandLogic};
    case hir::EnableGateType::kBufif1:
      return EnableLogic{.value = kAndLogic, .enable = kAndLogic};
    case hir::EnableGateType::kNotif0:
      return EnableLogic{.value = kNandLogic, .enable = kNandLogic};
    case hir::EnableGateType::kNotif1:
      return EnableLogic{.value = kNandLogic, .enable = kAndLogic};
  }
  throw InternalError("LogicOf: unknown enable gate type");
}

// The logic value a pull source places on each bit (LRM 28.10).
auto PulledBit(hir::PullGateType type) -> value::FourStateBit {
  switch (type) {
    case hir::PullGateType::kPullup:
      return value::FourStateBit::kOne;
    case hir::PullGateType::kPulldown:
      return value::FourStateBit::kZero;
  }
  throw InternalError("PulledBit: unknown pull gate type");
}

// The type of a gate's terminal: one 4-state bit (LRM 28.3.6), which each
// input is read as, converted as an assignment converts it. The front end
// converts what an instance alone is connected to, but not each bit an array
// of instances splits from a connection (LRM 28.3.6).
auto TerminalType(const mir::CompilationUnit& unit) -> mir::TypeId {
  return mir::PackedVectorOf(unit.types, 1, mir::IntegralStateKind::kFourState);
}

// `logic` over the values `inputs` read where `frame` stands, as a value of
// the gate's terminal type.
auto BuildGateValue(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    GateLogic logic, std::span<const hir::ExprId> inputs)
    -> diag::Result<mir::ExprId> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::TypeId type = TerminalType(unit);
  mir::ExprId folded = BuildFilledValue(unit, block, type, logic.identity);
  for (const hir::ExprId input : inputs) {
    auto lowered =
        lowerer.LowerExpr(lowerer.HirScope().exprs.Get(input), frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    const mir::ExprId read = ConvertToType(
        unit, block, block.AsValue(unit.types, block.Add(*std::move(lowered))),
        type);
    folded = block.Add(
        mir::MakeBinary(unit, block.Body(), logic.op, folded, read, type));
  }
  if (!logic.inverted) return folded;
  return block.Add(
      mir::MakeUnary(
          unit, block.Body(), mir::UnaryOp::kBitwiseNot, folded, type));
}

// `logic` over `inputs`, built in the body that gives it.
auto LogicOver(
    const StructuralScopeLowerer& lowerer, GateLogic logic,
    std::span<const hir::ExprId> inputs) -> BuiltDriveValue {
  return [&lowerer, logic, inputs](const WalkFrame& frame) {
    return BuildGateValue(lowerer, frame, logic, inputs);
  };
}

// `bit` on every bit of a value of `type`, built in the body that gives it.
auto FilledWith(
    const StructuralScopeLowerer& lowerer, mir::TypeId type,
    value::FourStateBit bit) -> BuiltDriveValue {
  return [&lowerer, type, bit](const WalkFrame& frame) {
    return BuildFilledValue(lowerer.Owner().Unit(), frame.Builder(), type, bit);
  };
}

// An output that drives whatever value it gives, as every gate's but a
// three-state driver's does (LRM 28.4, 28.5, 28.10).
auto ValueOnly(BuiltDriveValue value) -> BuiltDrive {
  return BuiltDrive{.value = std::move(value), .enable = std::nullopt};
}

// An output terminal of a gate and what drives it.
struct DrivenOutput {
  const hir::GateOutput* output;
  BuiltDrive source;
};

// Every output terminal of `gate`, each with what drives it (LRM 28.4 to
// 28.6, 28.10).
auto DrivenOutputsOf(
    const StructuralScopeLowerer& lowerer, const hir::GateInstance& gate)
    -> std::vector<DrivenOutput> {
  return std::visit(
      Overloaded{
          [&](const hir::NInputGate& n) -> std::vector<DrivenOutput> {
            return {DrivenOutput{
                .output = &n.output,
                .source =
                    ValueOnly(LogicOver(lowerer, LogicOf(n.type), n.inputs))}};
          },
          [&](const hir::NOutputGate& n) -> std::vector<DrivenOutput> {
            std::vector<DrivenOutput> outputs;
            for (const hir::GateOutput& output : n.outputs) {
              outputs.push_back(
                  DrivenOutput{
                      .output = &output,
                      .source = ValueOnly(LogicOver(
                          lowerer, LogicOf(n.type), std::span(&n.input, 1)))});
            }
            return outputs;
          },
          [&](const hir::EnableGate& e) -> std::vector<DrivenOutput> {
            const EnableLogic logic = LogicOf(e.type);
            return {DrivenOutput{
                .output = &e.output,
                .source = BuiltDrive{
                    .value =
                        LogicOver(lowerer, logic.value, std::span(&e.data, 1)),
                    .enable = LogicOver(
                        lowerer, logic.enable, std::span(&e.control, 1))}}};
          },
          // A pull source places its value on every bit of what it is
          // connected to (LRM 28.10), as a pull on an unconnected input does
          // (LRM 22.9), so its value is already at its target's type.
          [&](const hir::PullGate& p) -> std::vector<DrivenOutput> {
            const mir::TypeId connected = lowerer.Owner().TranslateType(
                lowerer.HirScope().exprs.Get(p.output.target).type);
            return {DrivenOutput{
                .output = &p.output,
                .source = ValueOnly(
                    FilledWith(lowerer, connected, PulledBit(p.type)))}};
          }},
      gate.kind);
}

}  // namespace

auto LowerGateInstance(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& resolve_frame, const WalkFrame& init_frame,
    const hir::GateInstance& gate) -> diag::Result<std::vector<LoweredDrive>> {
  const diag::FailureContext at(gate.span);
  std::vector<LoweredDrive> drives;
  for (const DrivenOutput& driven : DrivenOutputsOf(lowerer, gate)) {
    const hir::Expr& target =
        lowerer.HirScope().exprs.Get(driven.output->target);
    auto code = LowerContinuousDrive(
        lowerer, ctor_frame.WithSpan(gate.span),
        resolve_frame.WithSpan(gate.span), init_frame.WithSpan(gate.span),
        ContinuousDrive{
            .destination =
                [&](const WalkFrame& frame) {
                  return LowerLvalue(lowerer, target, frame);
                },
            .source = driven.source,
            .strength = gate.strength,
            .transition = TransitionOf::kOutput,
            .delay = gate.delay,
            .sensitivity = gate.sensitivity_list,
            .writes = std::span<const hir::StaticPrefix>(driven.output->writes),
            .evaluated_in =
                hir::ExecutionOf(lowerer.Owner().Hir().definition)});
    if (!code) return std::unexpected(std::move(code.error()));
    drives.push_back(*std::move(code));
  }
  return drives;
}

}  // namespace lyra::lowering::hir_to_mir
