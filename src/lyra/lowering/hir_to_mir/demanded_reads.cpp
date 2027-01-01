#include "lyra/lowering/hir_to_mir/demanded_reads.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/evaluation_effect.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/expression/saved_values.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/read_set.hpp"
#include "lyra/support/waits_on_every_input.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The value of one operand that settles an operator's answer whatever the
// other holds, unknown bits included (LRM 11.4.7, 11.4.8).
enum class SettledAt : std::uint8_t {
  // `&`: every bit 0.
  kEveryBitZero,
  // `|`: every bit 1.
  kEveryBitOne,
  // `&&`: false.
  kFalse,
  // `||`: true.
  kTrue,
};

// None for an operator whose answer needs both operands whatever they hold.
auto SettlingValueOf(hir::BinaryOp op) -> std::optional<SettledAt> {
  switch (op) {
    case hir::BinaryOp::kBitwiseAnd:
      return SettledAt::kEveryBitZero;
    case hir::BinaryOp::kBitwiseOr:
      return SettledAt::kEveryBitOne;
    case hir::BinaryOp::kLogicalAnd:
      return SettledAt::kFalse;
    case hir::BinaryOp::kLogicalOr:
      return SettledAt::kTrue;
    case hir::BinaryOp::kAdd:
    case hir::BinaryOp::kSub:
    case hir::BinaryOp::kMul:
    case hir::BinaryOp::kDiv:
    case hir::BinaryOp::kMod:
    case hir::BinaryOp::kPower:
    case hir::BinaryOp::kBitwiseXor:
    case hir::BinaryOp::kBitwiseXnor:
    case hir::BinaryOp::kEquality:
    case hir::BinaryOp::kInequality:
    case hir::BinaryOp::kCaseEquality:
    case hir::BinaryOp::kCaseInequality:
    case hir::BinaryOp::kWildcardEquality:
    case hir::BinaryOp::kWildcardInequality:
    case hir::BinaryOp::kGreaterEqual:
    case hir::BinaryOp::kGreaterThan:
    case hir::BinaryOp::kLessEqual:
    case hir::BinaryOp::kLessThan:
    case hir::BinaryOp::kLogicalImplication:
    case hir::BinaryOp::kLogicalEquivalence:
    case hir::BinaryOp::kLogicalShiftLeft:
    case hir::BinaryOp::kLogicalShiftRight:
    case hir::BinaryOp::kArithmeticShiftLeft:
    case hir::BinaryOp::kArithmeticShiftRight:
      return std::nullopt;
  }
  std::unreachable();
}

// Whether `value` settles an operator settled at `at`, as a machine boolean.
auto Settles(
    const mir::CompilationUnit& unit, mir::Builder block, SettledAt at,
    mir::ExprId value) -> mir::ExprId {
  const auto every_bit = [&](value::FourStateBit bit) {
    return mir::BuildBitIdentity(
        unit, block, value,
        BuildFilledValue(unit, block, block.Get(value).type, bit));
  };
  switch (at) {
    case SettledAt::kEveryBitZero:
      return every_bit(value::FourStateBit::kZero);
    case SettledAt::kEveryBitOne:
      return every_bit(value::FourStateBit::kOne);
    case SettledAt::kFalse:
      return BuildIsKnownFalse(unit, block, value);
    case SettledAt::kTrue:
      return BuildIsKnownTrue(unit, block, value);
  }
  std::unreachable();
}

// Whether a call reads nothing beside its arguments.
auto ReadsItsArgumentsAlone(const hir::SubroutineRef& callee) -> bool {
  return std::visit(
      Overloaded{
          [](const hir::SystemSubroutineRef&) { return true; },
          [](const hir::EnumMethodRef&) { return true; },
          [](const hir::ArrayIteratorMethodRef&) { return true; },
          [](const hir::BuiltinMethodRef&) { return false; },
          [](const hir::StructuralSubroutineRef&) { return false; },
          [](const hir::MethodCallRef&) { return false; },
          [](const hir::StaticMethodCallRef&) { return false; },
          [](const hir::ResolvedMethodCallRef&) { return false; },
          [](const hir::PastValueRef&) { return false; },
          [](const hir::ValueChangeRef&) { return false; },
          [](const hir::ForeignImportRef&) { return false; },
          [](const hir::NamespaceSubroutineRef&) { return false; },
          [](const hir::PublishedScopeMethodRef&) { return false; }},
      callee);
}

// Whether naming `primary` reads nothing that could change: a literal, or what
// the expression around it binds.
auto NamesNoVariable(const hir::Primary& primary) -> bool {
  return std::visit(
      Overloaded{
          [](const hir::IntegerLiteral&) { return true; },
          [](const hir::StringLiteral&) { return true; },
          [](const hir::RealLiteral&) { return true; },
          [](const hir::NullLiteral&) { return true; },
          [](const hir::QueueLastIndex&) { return true; },
          [](const hir::IterationBindingRef&) { return true; },
          [](const hir::ThisHandle&) { return false; },
          [](const hir::RandomizedObject&) { return false; },
          [](const hir::ProceduralVarRef&) { return false; },
          [](const hir::ClassPropertyRef&) { return false; },
          [](const hir::StaticPropertyRef&) { return false; },
          [](const hir::RoutedValueRef&) { return false; },
          [](const hir::RoutedViewPlaceRef&) { return false; },
          [](const hir::RoutedObjectRef&) { return false; },
          [](const hir::ScopeArgumentRef&) { return false; },
          [](const hir::PatternVarRef&) { return false; },
          [](const hir::NamespaceValueRef&) { return false; },
          [](const hir::OpaqueValueRef&) { return false; }},
      primary);
}

// A set of reads as the number a function answers it by.
auto ReadsAsNumber(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::ReadSet reads) -> mir::ExprId {
  return mir::BuildMachineIntLiteral(unit, block, reads.AsNumber());
}

}  // namespace

auto NumberedInOrder(std::span<const hir::StaticPrefix> cells)
    -> std::vector<ListedRead> {
  std::vector<ListedRead> listed;
  listed.reserve(cells.size());
  for (const hir::StaticPrefix& cell : cells) {
    listed.push_back(
        ListedRead{
            .cell = cell.cell,
            .read = support::ReadSet::Of(listed.size()),
            .whole = hir::MayBeWhole(cell.part)});
  }
  return listed;
}

auto NumberedAsRecorded(std::span<const hir::StaticPrefix> cells)
    -> std::vector<ListedRead> {
  std::vector<ListedRead> listed;
  listed.reserve(cells.size());
  std::size_t told = 0;
  for (const hir::StaticPrefix& cell : cells) {
    const bool numbered = hir::PositionsOf(cell.part).change_told;
    listed.push_back(
        ListedRead{
            .cell = cell.cell,
            .read = numbered ? support::ReadSet::Of(told++)
                             : support::ReadSet::None(),
            .whole = numbered && hir::MayBeWhole(cell.part)});
  }
  return listed;
}

auto BuildDemandedCode(
    UnitLowerer& unit_lowerer, const WalkFrame& root,
    const std::function<diag::Result<void>(const WalkFrame&, mir::LocalId)>&
        body) -> diag::Result<mir::CallableCode> {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::TypeId erased =
      mir::ErasedPointer(unit.types, support::Mutability::kMutable);
  mir::CallableCode code = mir::CallableCode::Defined(root.span);
  CallableBindings bindings(unit, code);
  const mir::LocalId on = code.AddLocal(erased);
  code.params = {on};
  code.result_type = unit.builtins.machine_int64;
  const WalkFrame entered = root.WithBlock(&code.Body())
                                .WithBindings(&bindings)
                                .WithRunsAsFunctionCall(true)
                                .WithMayRunBeforeActivation(false);
  const BoundImplicitParameters restored = RestoreImplicitParameters(
      unit_lowerer, entered, unit_lowerer.GetClassShape(root.current_class.id),
      CallableForm::kInstanceMember, entered.Builder().ReadLocal(on, erased));
  const WalkFrame& frame = restored.frame;
  mir::Builder block = frame.Builder();
  const mir::LocalId demanded =
      DeclareLocal(frame, ReadsAsNumber(unit, block, support::ReadSet::None()));
  if (auto stated = body(frame, demanded); !stated) {
    return std::unexpected(std::move(stated.error()));
  }
  block.AppendStmt(
      mir::ReturnStmt{
          .value = block.ReadLocal(demanded, unit.builtins.machine_int64)});
  return code;
}

auto ReturnUnlessHeld(
    ExprLowerer& lowerer, const WalkFrame& frame, const Lvalue& lvalue,
    mir::ExprId value) -> diag::Result<void> {
  auto shares = Shares(lowerer, frame, lvalue, value);
  if (!shares) return std::unexpected(std::move(shares.error()));
  for (const Share& share : *shares) {
    ReturnUnlessHeld(lowerer.Owner().Unit(), frame.Builder(), share);
  }
  return {};
}

void ReturnUnlessHeld(
    const mir::CompilationUnit& unit, mir::Builder block, const Share& share) {
  const mir::ExprId stored = ConvertToType(
      unit, block, share.value, PathValueType(unit, block.Body(), share.place));
  const mir::ExprId held = mir::BuildBitIdentity(
      unit, block, PathValueAsDeclared(unit, block, share.place), stored);
  mir::Block unsettled;
  mir::Builder returning = block.Into(unsettled);
  returning.AppendStmt(
      mir::ReturnStmt{
          .value = ReadsAsNumber(unit, returning, support::ReadSet::Every())});
  block.AppendIfThen(
      mir::BuildConditionNot(unit, block, held), std::move(unsettled));
}

DemandedReads::DemandedReads(
    ExprLowerer& lowerer, const hir::TreeArenas& trees,
    std::vector<ListedRead> listed, std::vector<hir::PrefixCell> written)
    : lowerer_(&lowerer),
      trees_(trees),
      listed_(std::move(listed)),
      written_(std::move(written)) {
}

void DemandedReads::ForEachOperand(hir::ExprId expr, const auto& visit) const {
  const auto each = [&](hir::ExprId operand) { visit(operand); };
  hir::ForEachOperand(
      lowerer_->HirExprs().Get(expr).data,
      hir::EvaluatedOperands<decltype(each)>{.trees = trees_, .visit = &each});
}

auto DemandedReads::WhyUnread(hir::ExprId expr) const
    -> std::optional<support::WaitsOnEveryInput> {
  using support::WaitsOnEveryInput;
  const hir::Expr& node = lowerer_->HirExprs().Get(expr);
  switch (hir::EffectOf(node.data)) {
    case hir::EvaluationEffect::kNone:
      break;
    case hir::EvaluationEffect::kCalls:
      if (!ReadsItsArgumentsAlone(std::get<hir::CallExpr>(node.data).callee)) {
        return WaitsOnEveryInput::kCallsAFunction;
      }
      break;
    case hir::EvaluationEffect::kWrites:
    case hir::EvaluationEffect::kOther:
      return WaitsOnEveryInput::kHoldsAnUnreadForm;
  }
  if (const auto* primary = std::get_if<hir::PrimaryExpr>(&node.data)) {
    const std::optional<hir::PrefixCell> cell = CellNamedWhole(node);
    const bool known =
        cell.has_value()
            ? std::holds_alternative<hir::ProceduralVarRef>(*cell) ||
                  std::ranges::contains(listed_, *cell, &ListedRead::cell) ||
                  std::ranges::contains(written_, *cell) ||
                  NamesConstant(*lowerer_, node)
            : NamesNoVariable(primary->data);
    if (known) return std::nullopt;
    return WaitsOnEveryInput::kHoldsAnUnreadForm;
  }
  std::optional<WaitsOnEveryInput> why;
  ForEachOperand(expr, [&](hir::ExprId operand) {
    if (!why.has_value()) why = WhyUnread(operand);
  });
  return why;
}

auto DemandedReads::MayLeaveAnyOut(hir::ExprId expr) -> bool {
  found_.clear();
  return Read(expr, Position::kSteps).leaves_out_within;
}

auto DemandedReads::ListsAWhole() const -> bool {
  return std::ranges::any_of(listed_, &ListedRead::whole);
}

auto DemandedReads::AddDemandedBy(
    const WalkFrame& frame, hir::ExprId expr, mir::LocalId into)
    -> diag::Result<void> {
  found_.clear();
  held_.clear();
  held_within_.clear();
  Read(expr, Position::kSteps);
  auto always = Demand(frame, expr, into);
  if (!always) return std::unexpected(std::move(always.error()));
  Add(frame.Builder(), into, *always);
  return {};
}

auto DemandedReads::AddReadBy(
    const WalkFrame& frame, hir::ExprId expr, mir::LocalId into)
    -> diag::Result<void> {
  found_.clear();
  Read(expr, Position::kWhole);
  auto always = Demand(frame, expr, into);
  if (!always) return std::unexpected(std::move(always.error()));
  Add(frame.Builder(), into, *always);
  return {};
}

auto DemandedReads::DeclareSet(const WalkFrame& frame) const -> mir::LocalId {
  return DeclareLocal(
      frame,
      ReadsAsNumber(
          lowerer_->Owner().Unit(), frame.Builder(), support::ReadSet::None()));
}

auto DemandedReads::DeclareVariable(
    const WalkFrame& frame, hir::ProceduralVarId var) -> mir::LocalId {
  const mir::LocalId rests_on = DeclareSet(frame);
  variables_.insert_or_assign(var, rests_on);
  return rests_on;
}

auto DemandedReads::SetOf(hir::ProceduralVarId var) const -> mir::LocalId {
  const auto found = variables_.find(var);
  if (found == variables_.end()) {
    throw InternalError(
        "DemandedReads::SetOf: a body names a variable no statement of it "
        "ahead declared -- please report this as a bug");
  }
  return found->second;
}

auto DemandedReads::ReadsOf(const hir::PrefixCell& cell) const
    -> support::ReadSet {
  support::ReadSet reads = support::ReadSet::None();
  for (const ListedRead& listed : listed_) {
    if (listed.cell == cell) reads |= listed.read;
  }
  return reads;
}

auto DemandedReads::ReadOperands(hir::ExprId expr, Position position)
    -> Reading {
  Reading all;
  ForEachOperand(
      expr, [&](hir::ExprId operand) { all.Include(Read(operand, position)); });
  return all;
}

auto DemandedReads::Read(hir::ExprId expr, Position position) -> Reading {
  const hir::Expr& node = lowerer_->HirExprs().Get(expr);
  // What an operand the body evaluates only on some runs is asked for at,
  // under an operator asked for at `position`.
  const auto on_some_runs = [&](Position in_steps) {
    switch (position) {
      case Position::kSteps:
        return in_steps;
      case Position::kHeld:
      case Position::kWhole:
        return Position::kWhole;
    }
    std::unreachable();
  };
  const auto from_each_operand = [&] { return ReadOperands(expr, position); };
  const auto on_all_it_reads = [&] {
    return ReadOperands(expr, Position::kWhole);
  };
  Reading of_a_constant;
  of_a_constant.reads_a_constant = true;
  const Reading reading = std::visit(
      Overloaded{
          [&](const hir::PrimaryExpr&) {
            Reading of;
            const std::optional<hir::PrefixCell> cell = CellNamedWhole(node);
            if (cell.has_value()) {
              of.reads = ReadsOf(*cell);
              of.names_a_variable =
                  std::holds_alternative<hir::ProceduralVarRef>(*cell);
              of.reads_a_constant = NamesConstant(*lowerer_, node);
            }
            return of;
          },
          [&](const hir::BinaryExpr& binary) {
            const bool settles = SettlingValueOf(binary.op).has_value() &&
                                 position != Position::kWhole;
            const bool skips = hir::SkipsAnOperand(binary.op);
            const Position on_left = settles ? Position::kHeld : position;
            const Reading left = Read(binary.lhs, on_left);
            const Reading right = Read(
                binary.rhs,
                skips
                    ? on_some_runs(settles ? Position::kHeld : Position::kWhole)
                    : on_left);
            Reading both;
            both.Include(left);
            both.Include(right);
            // Nobody writes a literal that settles the answer, so beside one
            // there is nothing to ask.
            both.leaves_out = settles && both.ReadsAnything() &&
                              !left.IsMadeOfLiterals() &&
                              !right.IsMadeOfLiterals();
            both.leaves_out_within = both.leaves_out_within || both.leaves_out;
            return both;
          },
          [&](const hir::ConditionalExpr& conditional) {
            const hir::ConditionClause& first = conditional.conditions.front();
            if (position == Position::kWhole ||
                conditional.conditions.size() != 1 ||
                first.pattern.has_value()) {
              return on_all_it_reads();
            }
            const Reading condition = Read(first.expr, Position::kHeld);
            Reading arms;
            arms.Include(
                Read(conditional.then_value, on_some_runs(Position::kSteps)));
            arms.Include(
                Read(conditional.else_value, on_some_runs(Position::kSteps)));
            Reading all;
            all.Include(condition);
            all.Include(arms);
            all.leaves_out = arms.ReadsAnything();
            all.leaves_out_within = all.leaves_out_within || all.leaves_out;
            return all;
          },
          [&](const hir::UnaryExpr&) { return from_each_operand(); },
          [&](const hir::ConversionExpr&) { return from_each_operand(); },
          [&](const hir::ConstantExpr&) { return of_a_constant; },
          [&](const hir::ElaborationConstantExpr&) { return of_a_constant; },
          [&](const hir::ResolvedValueExpr&) { return of_a_constant; },
          [&](const hir::ValueRangeExpr&) { return from_each_operand(); },
          [&](const hir::ElementSelectExpr&) { return from_each_operand(); },
          [&](const hir::RangeSelectExpr&) { return from_each_operand(); },
          [&](const hir::MemberAccessExpr&) { return from_each_operand(); },
          [&](const hir::StaticMemberAccessExpr&) {
            return from_each_operand();
          },
          [&](const hir::ConcatExpr&) { return from_each_operand(); },
          [&](const hir::StreamingConcatExpr&) { return from_each_operand(); },
          [&](const hir::ReplicationExpr&) { return from_each_operand(); },
          [&](const hir::AssignmentPatternExpr&) {
            return from_each_operand();
          },
          [&](const hir::AssignmentPatternReplicationExpr&) {
            return from_each_operand();
          },
          [&](const hir::AssociativeAssignmentPatternExpr&) {
            return from_each_operand();
          },
          [&](const hir::AssignmentPatternKeyedExpr&) {
            return from_each_operand();
          },
          [&](const hir::TaggedUnionExpr&) { return from_each_operand(); },
          // A clause of a call may name an item the call binds, and the
          // members of a set are compared only until one matches.
          [&](const hir::CallExpr&) { return on_all_it_reads(); },
          [&](const hir::InsideExpr&) { return on_all_it_reads(); },
          // The callee evaluates it (LRM 13.5.3).
          [&](const hir::CalleeDefaultExpr&) { return on_all_it_reads(); },
          // These do more than give a value, so each is evaluated just as the
          // text says.
          [&](const hir::AssignExpr&) { return on_all_it_reads(); },
          [&](const hir::IncDecExpr&) { return on_all_it_reads(); },
          [&](const hir::ClassPropertyAccessExpr&) {
            return on_all_it_reads();
          },
          [&](const hir::InterfaceMemberAccessExpr&) {
            return on_all_it_reads();
          },
          [&](const hir::InterfaceInstanceAccessExpr&) {
            return on_all_it_reads();
          },
          [&](const hir::DynamicArrayNewExpr&) { return on_all_it_reads(); },
          [&](const hir::ClassNewExpr&) { return on_all_it_reads(); },
          [&](const hir::CopyClassExpr&) { return on_all_it_reads(); },
          [&](const hir::DynamicCastExpr&) { return on_all_it_reads(); },
          [&](const hir::CovergroupNewExpr&) { return on_all_it_reads(); },
          [&](const hir::CovergroupMethodCallExpr&) {
            return on_all_it_reads();
          },
          [&](const hir::CovergroupOptionsExpr&) { return on_all_it_reads(); },
          [&](const hir::RandomizeExpr&) { return on_all_it_reads(); },
          [&](const hir::RandModeSetExpr&) { return on_all_it_reads(); },
          [&](const hir::RandModeGetExpr&) { return on_all_it_reads(); },
          [&](const hir::ConstraintModeSetExpr&) { return on_all_it_reads(); },
          [&](const hir::ConstraintModeGetExpr&) { return on_all_it_reads(); }},
      node.data);
  found_.insert_or_assign(expr, reading);
  return reading;
}

auto DemandedReads::ValueOf(const WalkFrame& frame, hir::ExprId expr)
    -> diag::Result<mir::ExprId> {
  auto value = lowerer_->LowerExpr(
      lowerer_->HirExprs().Get(expr), frame.WithBoundExprs(held_));
  if (!value) return std::unexpected(std::move(value.error()));
  mir::Builder block = frame.Builder();
  return block.AsValue(
      lowerer_->Owner().Unit().types, block.Add(*std::move(value)));
}

auto DemandedReads::Hold(const WalkFrame& frame, hir::ExprId expr)
    -> diag::Result<void> {
  if (auto within = HoldWithin(frame, expr); !within) return within;
  const hir::Expr& node = lowerer_->HirExprs().Get(expr);
  // Naming a variable or a constant evaluates nothing.
  if (std::holds_alternative<hir::PrimaryExpr>(node.data) ||
      std::ranges::contains(held_, expr, &BoundExpr::expr)) {
    return {};
  }
  auto origin =
      EvaluatedAtStatement(*lowerer_, node, frame.WithBoundExprs(held_));
  if (!origin) return std::unexpected(std::move(origin.error()));
  held_.push_back(BoundExpr{.expr = expr, .origin = *origin});
  return {};
}

auto DemandedReads::HoldWithin(const WalkFrame& frame, hir::ExprId expr)
    -> diag::Result<void> {
  if (!found_.at(expr).leaves_out_within || !held_within_.insert(expr).second) {
    return {};
  }
  const hir::Expr& node = lowerer_->HirExprs().Get(expr);
  if (found_.at(expr).leaves_out) {
    if (const auto* binary = std::get_if<hir::BinaryExpr>(&node.data)) {
      if (auto left = Hold(frame, binary->lhs); !left) return left;
      return hir::SkipsAnOperand(binary->op) ? diag::Result<void>{}
                                             : Hold(frame, binary->rhs);
    }
    return Hold(
        frame,
        std::get<hir::ConditionalExpr>(node.data).conditions.front().expr);
  }
  diag::Result<void> held;
  ForEachOperand(expr, [&](hir::ExprId operand) {
    if (held) held = HoldWithin(frame, operand);
  });
  return held;
}

auto DemandedReads::Demand(
    const WalkFrame& frame, hir::ExprId expr, mir::LocalId into)
    -> diag::Result<support::ReadSet> {
  const Reading reading = found_.at(expr);
  if (!reading.names_a_variable && !reading.leaves_out_within) {
    return reading.reads;
  }
  const hir::Expr& node = lowerer_->HirExprs().Get(expr);
  if (!reading.leaves_out) {
    if (!std::holds_alternative<hir::PrimaryExpr>(node.data)) {
      return DemandOperands(frame, expr, into);
    }
    const mir::LocalId rests_on =
        SetOf(std::get<hir::ProceduralVarRef>(*CellNamedWhole(node)).var);
    mir::Builder block = frame.Builder();
    Add(block, into,
        block.ReadLocal(
            rests_on, lowerer_->Owner().Unit().builtins.machine_int64));
    return support::ReadSet::None();
  }
  const auto* binary = std::get_if<hir::BinaryExpr>(&node.data);
  return (binary != nullptr
              ? DemandBinary(frame, *binary, into)
              : DemandConditional(
                    frame, std::get<hir::ConditionalExpr>(node.data), into))
      .transform([] { return support::ReadSet::None(); });
}

auto DemandedReads::DemandOperands(
    const WalkFrame& frame, hir::ExprId expr, mir::LocalId into)
    -> diag::Result<support::ReadSet> {
  diag::Result<support::ReadSet> always = support::ReadSet::None();
  ForEachOperand(expr, [&](hir::ExprId operand) {
    if (!always) return;
    auto of = Demand(frame, operand, into);
    if (!of) {
      always = std::unexpected(std::move(of.error()));
      return;
    }
    *always |= *of;
  });
  return always;
}

// The left operand decides alone where it settles the answer, and the right
// one where it does and the left does not; where neither does the answer rests
// on both. The right one is evaluated only where the left does not decide, as
// a `&&` evaluates it (LRM 11.3.5).
auto DemandedReads::DemandBinary(
    const WalkFrame& frame, const hir::BinaryExpr& binary, mir::LocalId into)
    -> diag::Result<void> {
  const mir::CompilationUnit& unit = lowerer_->Owner().Unit();
  const SettledAt at = *SettlingValueOf(binary.op);
  mir::Builder block = frame.Builder();
  if (auto held = Hold(frame, binary.lhs); !held) return held;
  auto left = ValueOf(frame, binary.lhs);
  if (!left) return std::unexpected(std::move(left.error()));
  const mir::ExprId by_left =
      EvaluatedOnce(frame, Settles(unit, block, at, *left));
  const mir::LocalId by_right =
      DeclareLocal(frame, mir::BuildMachineBool(unit, block, false));

  mir::Block right_asked;
  const WalkFrame asked = frame.WithBlock(&right_asked);
  if (auto held = Hold(asked, binary.rhs); !held) return held;
  auto right = ValueOf(asked, binary.rhs);
  if (!right) return std::unexpected(std::move(right.error()));
  AssignLocal(
      unit, asked.Builder(), by_right,
      Settles(unit, asked.Builder(), at, *right));
  auto always = Demand(asked, binary.rhs, into);
  if (!always) return std::unexpected(std::move(always.error()));
  Add(asked.Builder(), into, *always);
  block.AppendIfThen(
      mir::BuildConditionNot(unit, block, by_left), std::move(right_asked));

  return DemandWhere(
      frame,
      mir::BuildConditionNot(
          unit, block, block.ReadLocal(by_right, unit.builtins.machine_bool)),
      binary.lhs, into);
}

// A known condition picks one arm, and an unknown one combines both (LRM
// 11.4.11).
auto DemandedReads::DemandConditional(
    const WalkFrame& frame, const hir::ConditionalExpr& conditional,
    mir::LocalId into) -> diag::Result<void> {
  const mir::CompilationUnit& unit = lowerer_->Owner().Unit();
  const hir::ExprId condition = conditional.conditions.front().expr;
  mir::Builder block = frame.Builder();
  if (auto held = Hold(frame, condition); !held) return held;
  auto always = Demand(frame, condition, into);
  if (!always) return std::unexpected(std::move(always.error()));
  Add(block, into, *always);
  auto value = ValueOf(frame, condition);
  if (!value) return std::unexpected(std::move(value.error()));
  const mir::ExprId truth =
      EvaluatedOnce(frame, BuildTruth(unit, block, *value));
  const mir::ExprId is_true =
      EvaluatedOnce(frame, BuildIsKnownTrue(unit, block, truth));
  const mir::ExprId is_false =
      EvaluatedOnce(frame, BuildIsKnownFalse(unit, block, truth));
  if (auto then_value = DemandWhere(
          frame, mir::BuildConditionNot(unit, block, is_false),
          conditional.then_value, into);
      !then_value) {
    return then_value;
  }
  return DemandWhere(
      frame, mir::BuildConditionNot(unit, block, is_true),
      conditional.else_value, into);
}

auto DemandedReads::DemandWhere(
    const WalkFrame& frame, mir::ExprId condition, hir::ExprId expr,
    mir::LocalId into) -> diag::Result<void> {
  if (!found_.at(expr).ReadsAnything()) return {};
  mir::Block holds;
  const WalkFrame inside = frame.WithBlock(&holds);
  auto always = Demand(inside, expr, into);
  if (!always) return std::unexpected(std::move(always.error()));
  Add(inside.Builder(), into, *always);
  frame.Builder().AppendIfThen(condition, std::move(holds));
  return {};
}

void DemandedReads::Add(
    mir::Builder block, mir::LocalId into, mir::ExprId reads) const {
  const mir::CompilationUnit& unit = lowerer_->Owner().Unit();
  AssignLocal(
      unit, block, into,
      mir::BuildMachineIntBinary(
          unit, block, mir::BinaryOp::kBitwiseOr,
          block.ReadLocal(into, unit.builtins.machine_int64), reads));
}

void DemandedReads::Add(
    mir::Builder block, mir::LocalId into, support::ReadSet reads) const {
  if (reads.IsEmpty()) return;
  Add(block, into, ReadsAsNumber(lowerer_->Owner().Unit(), block, reads));
}

}  // namespace lyra::lowering::hir_to_mir
