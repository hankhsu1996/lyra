#include "lyra/hir/gate_instance.hpp"

#include <cstddef>
#include <expected>
#include <optional>
#include <span>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/delay3.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/ast_to_hir/accesses.hpp"
#include "lyra/lowering/ast_to_hir/name_in_a_path.hpp"
#include "lyra/lowering/ast_to_hir/sensitivity.hpp"
#include "lyra/lowering/ast_to_hir/strength.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/support/strength_level.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// The gate types of LRM 28.4 to 28.6 and 28.10, by the keyword instantiating
// each (LRM A.3.4).
using BuiltInGateType = std::variant<
    hir::NInputGateType, hir::NOutputGateType, hir::EnableGateType,
    hir::PullGateType>;

auto BuiltInGateTypeOf(std::string_view keyword)
    -> std::optional<BuiltInGateType> {
  if (keyword == "and") return hir::NInputGateType::kAnd;
  if (keyword == "nand") return hir::NInputGateType::kNand;
  if (keyword == "or") return hir::NInputGateType::kOr;
  if (keyword == "nor") return hir::NInputGateType::kNor;
  if (keyword == "xor") return hir::NInputGateType::kXor;
  if (keyword == "xnor") return hir::NInputGateType::kXnor;
  if (keyword == "buf") return hir::NOutputGateType::kBuf;
  if (keyword == "not") return hir::NOutputGateType::kNot;
  if (keyword == "bufif0") return hir::EnableGateType::kBufif0;
  if (keyword == "bufif1") return hir::EnableGateType::kBufif1;
  if (keyword == "notif0") return hir::EnableGateType::kNotif0;
  if (keyword == "notif1") return hir::EnableGateType::kNotif1;
  if (keyword == "pullup") return hir::PullGateType::kPullup;
  if (keyword == "pulldown") return hir::PullGateType::kPulldown;
  return std::nullopt;
}

}  // namespace

auto StructuralScopeLowerer::LowerGateInstance(
    const slang::ast::PrimitiveInstanceSymbol& gate, WalkFrame frame)
    -> diag::Result<hir::GateInstance> {
  const auto span = frontend::PointSpanOf(gate.location);
  const slang::ast::PrimitiveSymbol& primitive = gate.primitiveType;
  if (primitive.primitiveKind == slang::ast::PrimitiveSymbol::UserDefined) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedStructuralMember,
        "a user-defined primitive instance is not yet supported");
  }
  const std::optional<BuiltInGateType> type = BuiltInGateTypeOf(primitive.name);
  if (!type.has_value()) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedStructuralMember,
        "a '{}' switch instance is not yet supported", primitive.name);
  }

  // The front end binds each output terminal as an assignment to it from the
  // gate's output, and each input as the value it reads.
  const std::span<const slang::ast::Expression* const> terminals =
      gate.getPortConnections();
  const auto lower =
      [&](const slang::ast::Expression& expr) -> diag::Result<hir::ExprId> {
    auto lowered = LowerExpr(expr, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return frame.Exprs().Add(*std::move(lowered));
  };
  const auto output = [&](std::size_t index) -> diag::Result<hir::GateOutput> {
    const slang::ast::Expression& terminal = *terminals[index];
    if (terminal.kind != slang::ast::ExpressionKind::Assignment) {
      throw InternalError(
          "LowerGateInstance: the front end binds a gate's output terminal as "
          "an assignment to it");
    }
    const slang::ast::Expression& target =
        terminal.as<slang::ast::AssignmentExpression>().left();
    auto lowered = lower(target);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    auto writes = CellsOfDrivenTarget(*this, frame, target, gate, *lowered);
    if (!writes) return std::unexpected(std::move(writes.error()));
    return hir::GateOutput{.target = *lowered, .writes = *std::move(writes)};
  };
  const auto input = [&](std::size_t index) -> diag::Result<hir::ExprId> {
    return lower(*terminals[index]);
  };

  std::vector<const slang::ast::Expression*> read;
  auto kind = std::visit(
      Overloaded{
          [&](hir::NInputGateType t) -> diag::Result<hir::GateKind> {
            auto out = output(0);
            if (!out) return std::unexpected(std::move(out.error()));
            std::vector<hir::ExprId> inputs;
            for (std::size_t i = 1; i < terminals.size(); ++i) {
              auto in = input(i);
              if (!in) return std::unexpected(std::move(in.error()));
              inputs.push_back(*in);
              read.push_back(terminals[i]);
            }
            return hir::NInputGate{
                .type = t,
                .output = *std::move(out),
                .inputs = std::move(inputs)};
          },
          [&](hir::NOutputGateType t) -> diag::Result<hir::GateKind> {
            std::vector<hir::GateOutput> outputs;
            for (std::size_t i = 0; i + 1 < terminals.size(); ++i) {
              auto out = output(i);
              if (!out) return std::unexpected(std::move(out.error()));
              outputs.push_back(*std::move(out));
            }
            auto in = input(terminals.size() - 1);
            if (!in) return std::unexpected(std::move(in.error()));
            read.push_back(terminals.back());
            return hir::NOutputGate{
                .type = t, .outputs = std::move(outputs), .input = *in};
          },
          [&](hir::EnableGateType t) -> diag::Result<hir::GateKind> {
            auto out = output(0);
            if (!out) return std::unexpected(std::move(out.error()));
            auto data = input(1);
            if (!data) return std::unexpected(std::move(data.error()));
            auto control = input(2);
            if (!control) return std::unexpected(std::move(control.error()));
            read.push_back(terminals[1]);
            read.push_back(terminals[2]);
            return hir::EnableGate{
                .type = t,
                .output = *std::move(out),
                .data = *data,
                .control = *control};
          },
          [&](hir::PullGateType t) -> diag::Result<hir::GateKind> {
            auto out = output(0);
            if (!out) return std::unexpected(std::move(out.error()));
            return hir::PullGate{.type = t, .output = *std::move(out)};
          }},
      *type);
  if (!kind) return std::unexpected(std::move(kind.error()));

  // LRM 28.10: a pull source drives its one value at the strength stated for
  // it, pull by default, and a strength stated for the other value is ignored;
  // every other gate drives at strong where nothing is stated (LRM 28.3.2).
  const auto stated = gate.getDriveStrength();
  const auto* pull = std::get_if<hir::PullGateType>(&*type);
  const support::DriveStrength strength =
      pull == nullptr ? TranslateDriveStrength(stated)
                      : TranslatePullStrength(
                            *pull == hir::PullGateType::kPullup ? stated.second
                                                                : stated.first);

  std::optional<hir::Delay3> delay;
  if (const slang::ast::TimingControl* written = gate.getDelay();
      written != nullptr) {
    auto lowered = LowerDelay3(*written, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    delay = *std::move(lowered);
  }

  // A gate evaluates again whenever an input changes, as a continuous
  // assignment does when an operand of its right-hand side does (LRM 28.3).
  std::vector<AccessedPart> reads;
  for (const slang::ast::Expression* terminal : read) {
    const std::vector<AccessedPart>& of =
        Owner().Sensitivity().AnalyzeReads(*terminal, gate);
    reads.insert(reads.end(), of.begin(), of.end());
  }
  auto sensitivity = Owner().StaticPrefixesOf(*this, reads, frame);
  if (!sensitivity) return std::unexpected(std::move(sensitivity.error()));

  return hir::GateInstance{
      .span = frame.InternSpan(span),
      .name = NameInAPath(gate),
      .kind = *std::move(kind),
      .strength = strength,
      .delay = std::move(delay),
      .sensitivity_list = *std::move(sensitivity)};
}

}  // namespace lyra::lowering::ast_to_hir
