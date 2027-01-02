#include "lyra/lowering/hir_to_mir/statement/loops.hpp"

#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <limits>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/loop_preheader.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/real_literal.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/assignment.hpp"
#include "lyra/lowering/hir_to_mir/statement/blocks.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/range_direction.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A loop's condition, as the machine boolean the loop tests, lowered through
// steps of its own. Whatever lowering it binds is then bound each time it is
// evaluated: a statement placed in the block the loop stands in would run once,
// ahead of the loop, however many passes follow.
auto LowerLoopCondition(
    ProcessLowerer& process, const WalkFrame& frame, hir::ExprId condition)
    -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  auto lowered =
      process.LowerExpr(process.HirExprs().Get(condition), steps.Frame());
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  mir::Builder body = steps.Body();
  return steps.Build(ReduceToCondition(
      process.Owner().Unit(), body, body.Add(*std::move(lowered))));
}

// A step of a `for` (LRM 12.7.1), as the statement it makes. `block` holds its
// nodes and what runs ahead of it, so whatever lowering it binds is bound on
// each pass, and it belongs to no other block yet.
struct LoopStep {
  mir::Block block;
  mir::Stmt stmt;
};

auto LowerLoopStep(
    ProcessLowerer& process, const WalkFrame& frame, hir::ExprId step)
    -> diag::Result<LoopStep> {
  mir::Block block;
  auto stmt = LowerExprStmt(
      process, frame.WithBlock(&block), hir::ExprStmt{.expr = step});
  if (!stmt) return std::unexpected(std::move(stmt.error()));
  return LoopStep{.block = std::move(block), .stmt = *std::move(stmt)};
}

// The expression each of `steps` is the whole of, or nothing where one is more
// than an expression. A suspension is more, since it stands only as a
// statement.
auto WholeExprs(std::span<const LoopStep> steps)
    -> std::optional<std::vector<mir::ExprId>> {
  std::vector<mir::ExprId> exprs;
  exprs.reserve(steps.size());
  for (const LoopStep& step : steps) {
    const auto* evaluated = std::get_if<mir::ExprStmt>(&step.stmt.data);
    if (evaluated == nullptr ||
        mir::IsSuspension(step.block.exprs.Get(evaluated->expr).data)) {
      return std::nullopt;
    }
    exprs.push_back(evaluated->expr);
  }
  return exprs;
}

// The body of a loop built as one loop, which a `break` written in it leaves
// by naming `leaves`, the loop itself (LRM 12.8).
auto LowerLoopBody(
    ProcessLowerer& process, const WalkFrame& frame, hir::StmtId body,
    BreakTarget& leaves) -> diag::Result<mir::Block> {
  LoopPreheader preheader(frame.Builder().Body());
  return LowerStmtIntoChildScope(
      process, frame.WithLoop(leaves, preheader), body);
}

// One pass of a `for` whose steps are statements: the body, and then the
// steps, which a `continue` in the body reaches by leaving the body (LRM 12.8).
auto LowerPassWithSteps(
    ProcessLowerer& process, const WalkFrame& frame, hir::StmtId body,
    std::vector<LoopStep> steps, BreakTarget& leaves)
    -> diag::Result<mir::Block> {
  mir::Block pass;
  mir::Builder statements(pass, frame.span);
  BreakTarget body_leaves(*frame.bindings);
  LoopPreheader preheader(frame.Builder().Body());
  auto lowered = LowerStmtIntoChildScope(
      process,
      frame.WithLoop(leaves, preheader).WithContinueLeaving(body_leaves), body);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  statements.AppendStmt(
      mir::BlockStmt{
          .scope = statements.AddScope(*std::move(lowered)),
          .break_label = body_leaves.Label()});
  for (LoopStep& step : steps) {
    mir::Builder(step.block, frame.span).AppendStmt(std::move(step.stmt));
    statements.AppendStmt(
        mir::BlockStmt{.scope = statements.AddScope(std::move(step.block))});
  }
  return pass;
}

}  // namespace

auto LowerForStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::ForStmt& f)
    -> diag::Result<mir::Stmt> {
  const hir::ProceduralBody& hir_proc = process.HirBody();
  mir::Builder block = frame.Builder();

  std::vector<mir::ForInit> mir_init;
  mir_init.reserve(f.init.size());
  for (const hir::ExprId init : f.init) {
    auto expr_or =
        process.LowerIgnoredExpr(hir_proc.code.exprs.Get(init), frame);
    if (!expr_or) return std::unexpected(std::move(expr_or.error()));
    mir_init.emplace_back(
        mir::ForInitExpr{.expr = block.Add(*std::move(expr_or))});
  }

  std::optional<mir::ExprId> cond_id;
  if (f.condition.has_value()) {
    auto cond_or = LowerLoopCondition(process, frame, *f.condition);
    if (!cond_or) {
      return std::unexpected(std::move(cond_or.error()));
    }
    cond_id = block.Add(*std::move(cond_or));
  }

  std::vector<LoopStep> steps;
  steps.reserve(f.step.size());
  for (const hir::ExprId step : f.step) {
    auto lowered = LowerLoopStep(process, frame, step);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    steps.push_back(*std::move(lowered));
  }

  // The loop holds its steps as expressions, as C++'s does, so where one is
  // more than an expression they all run as statements at the end of each pass.
  const std::optional<std::vector<mir::ExprId>> values = WholeExprs(steps);
  std::vector<mir::ExprId> step_ids;
  if (values.has_value()) {
    for (std::size_t i = 0; i < steps.size(); ++i) {
      mir::Block& held = steps[i].block;
      const mir::ExprId value =
          mir::Builder(held, frame.span)
              .AsValue(process.Owner().Unit().types, (*values)[i]);
      const mir::TypeId type = held.exprs.Get(value).type;
      step_ids.push_back(block.Add(
          mir::Expr{
              .data =
                  mir::BlockExpr{
                      .scope = block.AddScope(std::move(held)), .value = value},
              .type = type}));
    }
  }

  BreakTarget leaves(*frame.bindings);
  auto body_or = values.has_value()
                     ? LowerLoopBody(process, frame, f.body, leaves)
                     : LowerPassWithSteps(
                           process, frame, f.body, std::move(steps), leaves);
  if (!body_or) {
    return std::unexpected(std::move(body_or.error()));
  }

  const mir::BlockId body_scope_id =
      frame.Builder().AddScope(std::move(*body_or));

  return mir::Stmt{
      .data = mir::ForStmt{
          .init = std::move(mir_init),
          .condition = cond_id,
          .step = std::move(step_ids),
          .scope = body_scope_id,
          .break_label = leaves.Label()}};
}

auto LowerWhileStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::WhileStmt& w)
    -> diag::Result<mir::Stmt> {
  auto cond_or = LowerLoopCondition(process, frame, w.condition);
  if (!cond_or) {
    return std::unexpected(std::move(cond_or.error()));
  }
  const mir::ExprId cond_id = frame.Builder().Add(*std::move(cond_or));

  BreakTarget leaves(*frame.bindings);
  auto body_or = LowerLoopBody(process, frame, w.body, leaves);
  if (!body_or) {
    return std::unexpected(std::move(body_or.error()));
  }

  const mir::BlockId body_scope_id =
      frame.Builder().AddScope(std::move(*body_or));

  return mir::Stmt{
      .data = mir::WhileStmt{
          .condition = cond_id,
          .scope = body_scope_id,
          .break_label = leaves.Label()}};
}

auto LowerDoWhileStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::DoWhileStmt& d)
    -> diag::Result<mir::Stmt> {
  BreakTarget leaves(*frame.bindings);
  auto body_or = LowerLoopBody(process, frame, d.body, leaves);
  if (!body_or) {
    return std::unexpected(std::move(body_or.error()));
  }

  auto cond_or = LowerLoopCondition(process, frame, d.condition);
  if (!cond_or) {
    return std::unexpected(std::move(cond_or.error()));
  }
  const mir::ExprId cond_id = frame.Builder().Add(*std::move(cond_or));

  const mir::BlockId body_scope_id =
      frame.Builder().AddScope(std::move(*body_or));

  return mir::Stmt{
      .data = mir::DoWhileStmt{
          .condition = cond_id,
          .scope = body_scope_id,
          .break_label = leaves.Label()}};
}

namespace {

// `for (<init>; index <goes_on_while> bound; index = index <advance> 1)` over
// `body_scope`, for an `int` index. `read` answers with a read of the index
// and `write` with the expression that gives it a value, each a fresh node at
// every call, so the one builder serves an index the loop's own header
// declares and one that already stands in storage of its own.
template <typename Read, typename Write>
auto BuildIndexLoopStmt(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ForInit init,
    const Read& read, const Write& write, mir::BinaryOp goes_on_while,
    mir::ExprId bound, mir::BinaryOp advance, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label) -> mir::Stmt {
  const mir::ExprId goes_on = block.Add(
      mir::MakeBinary(
          unit, block.Body(), goes_on_while, read(), bound,
          unit.builtins.bit1));
  const mir::ExprId cond_id = ReduceToCondition(unit, block, goes_on);

  const mir::ExprId lhs = read();
  const mir::ExprId rhs = mir::BuildIntLiteral(unit, block, 1);
  const mir::ExprId next = block.Add(
      mir::MakeBinary(
          unit, block.Body(), advance, lhs, rhs, unit.builtins.int_type));

  std::vector<mir::ForInit> for_init;
  for_init.push_back(std::move(init));
  return mir::Stmt{
      .data = mir::ForStmt{
          .init = std::move(for_init),
          .condition = cond_id,
          .step = {write(next)},
          .scope = body_scope,
          .break_label = break_label}};
}

// The same loop over an index that stands in storage of its own, which the
// loop reaches through `index` and starts at `first`.
auto BuildStoredIndexLoopStmt(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& index, mir::ExprId first, mir::BinaryOp goes_on_while,
    mir::ExprId bound, mir::BinaryOp advance, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label) -> mir::Stmt {
  const auto read = [&] { return PathValue(unit, block, index); };
  const auto write = [&](mir::ExprId value) {
    return block.Add(BuildStoreExpr(unit, block, index, value));
  };
  return BuildIndexLoopStmt(
      unit, block, mir::ForInit{mir::ForInitExpr{.expr = write(first)}}, read,
      write, goes_on_while, bound, advance, body_scope, break_label);
}

// The count a counting loop runs to, read once into a local of `block` ahead
// of the loop.
auto SampledCount(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder block, mir::ExprId count) -> mir::ExprId {
  const mir::TypeId int_type = unit.builtins.int_type;
  return block.ReadLocal(
      DeclareLocal(frame, ConvertToType(unit, block, count, int_type)),
      int_type);
}

// The index loop over `position`, an `int` local the loop's own header
// declares and starts at `first`.
auto BuildDeclaredIndexLoopStmt(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId position,
    mir::ExprId first, mir::BinaryOp goes_on_while, mir::ExprId bound,
    mir::BinaryOp advance, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label) -> mir::Stmt {
  const mir::TypeId int_type = unit.builtins.int_type;
  const auto read = [&] { return block.ReadLocal(position, int_type); };
  const auto write = [&](mir::ExprId value) {
    return block.Add(
        mir::MakeAssignExpr(
            unit.builtins, block.LocalPlace(position, int_type), value));
  };
  return BuildIndexLoopStmt(
      unit, block,
      mir::ForInit{mir::ForInitDecl{.induction_var = position, .init = first}},
      read, write, goes_on_while, bound, advance, body_scope, break_label);
}

}  // namespace

auto BuildCountingLoopStmt(
    const mir::CompilationUnit& unit, WalkFrame frame, mir::Builder block,
    mir::ExprId count, mir::LocalId position, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label) -> mir::Stmt {
  const mir::ExprId bound = SampledCount(unit, frame, block, count);
  return BuildDeclaredIndexLoopStmt(
      unit, block, position, mir::BuildIntLiteral(unit, block, 0),
      mir::BinaryOp::kLessThan, bound, mir::BinaryOp::kAdd, body_scope,
      break_label);
}

auto BuildCountingLoopStmt(
    const mir::CompilationUnit& unit, WalkFrame frame, mir::Builder block,
    mir::ExprId count, const AccessPath& position, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label) -> mir::Stmt {
  const mir::ExprId bound = SampledCount(unit, frame, block, count);
  return BuildStoredIndexLoopStmt(
      unit, block, position, mir::BuildIntLiteral(unit, block, 0),
      mir::BinaryOp::kLessThan, bound, mir::BinaryOp::kAdd, body_scope,
      break_label);
}

auto BuildRangeLoopStmt(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& index, std::int64_t left, std::int64_t right,
    mir::BlockId body_scope, std::optional<mir::LabelId> break_label)
    -> mir::Stmt {
  const bool descends =
      support::IsDescending(support::DeclaredDirection(left, right));
  const mir::ExprId first = mir::BuildIntLiteral(unit, block, left);
  // The loop ends on reaching the index a step past `right`, wrapped as the
  // index's own step wraps. An order comparison with `right` never fails where
  // `right` is the last value an `int` holds the way the range runs.
  const mir::ExprId end = mir::BuildIntLiteral(
      unit, block, static_cast<std::int32_t>(descends ? right - 1 : right + 1));
  return BuildStoredIndexLoopStmt(
      unit, block, index, first, mir::BinaryOp::kInequality, end,
      descends ? mir::BinaryOp::kSub : mir::BinaryOp::kAdd, body_scope,
      break_label);
}

auto BuildTripCount(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId count)
    -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const mir::Type& written = unit.types.Get(block.Get(count).type);
  const mir::TypeId type =
      written.IsIntegral() ? unit.types.Intern(mir::Type{written.Integral()})
                           : block.Get(count).type;
  const mir::LocalId held =
      DeclareLocal(frame, ConvertToType(unit, block, count, type));
  const auto value = [&] { return block.ReadLocal(held, type); };
  const auto holds = [&](mir::BinaryOp op, mir::ExprId bound) {
    const std::array operands{type, block.Get(bound).type};
    return ReduceToCondition(
        unit, block,
        block.Add(
            mir::MakeBinary(
                unit, block.Body(), op, value(), bound,
                mir::OneBitAnswerType(unit, operands))));
  };
  const auto trips = [&](std::int64_t number) {
    return mir::BuildMachineIntLiteral(unit, block, number);
  };

  // A number past the most a machine integer holds is a count no run reaches
  // the end of, so it is that most, as a saturating conversion reads it.
  constexpr std::int64_t kMostTrips = std::numeric_limits<std::int64_t>::max();
  std::vector<mir::SelectedValue> arms;
  if (!written.IsIntegral()) {
    // LRM 6.12.1: a real count is the integer it rounds to. Neither test holds
    // for a NaN, which converts to no trips.
    arms.push_back(
        {.selected = holds(
             mir::BinaryOp::kLessThan, BuildRealLiteral(unit, block, type, 0)),
         .value = trips(0)});
    arms.push_back(
        {.selected = holds(
             mir::BinaryOp::kGreaterEqual,
             BuildRealLiteral(unit, block, type, 0x1p63)),
         .value = trips(kMostTrips)});
    return BuildSelectionChain(
        block, arms,
        BuildToInt64Call(
            unit, block,
            ConvertToType(unit, block, value(), unit.builtins.longint_type)),
        unit.builtins.machine_int64);
  }

  const mir::IntegralType& integral = unit.types.Get(type).Integral();
  const auto count_literal = [&](std::uint64_t number) {
    mir::IntegralConstant constant = mir::BlankIntegralConstant(integral);
    constant.value_words.front() = number;
    return mir::BuildIntegralLiteral(unit, block, type, constant);
  };
  // Each test is reached only where the ones before it left the count known,
  // so a comparison never meets an unknown bit.
  arms.push_back(
      {.selected = BuildValueOperation(
           unit, block, support::UnknownItem::kHasUnknown, value(), {},
           unit.builtins.machine_bool),
       .value = trips(0)});
  const bool is_signed = integral.signedness == mir::Signedness::kSigned;
  if (is_signed) {
    arms.push_back(
        {.selected = holds(mir::BinaryOp::kLessThan, count_literal(0)),
         .value = trips(0)});
  }
  if (integral.bit_width > (is_signed ? 64U : 63U)) {
    arms.push_back(
        {.selected = holds(
             mir::BinaryOp::kGreaterThan,
             count_literal(static_cast<std::uint64_t>(kMostTrips))),
         .value = trips(kMostTrips)});
  }
  return BuildSelectionChain(
      block, arms, BuildToInt64Call(unit, block, value()),
      unit.builtins.machine_int64);
}

auto BuildRepeatLoopStmt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::ExprId trip_count, mir::LocalId pass, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label) -> mir::Stmt {
  mir::Builder block = frame.Builder();
  const mir::TypeId machine = unit.builtins.machine_int64;
  const mir::LocalId bound = DeclareLocal(frame, trip_count);
  const mir::ExprId goes_on = mir::BuildMachineIntComparison(
      unit, block, mir::BinaryOp::kLessThan, block.ReadLocal(pass, machine),
      block.ReadLocal(bound, machine));
  const mir::ExprId next = mir::BuildMachineIntBinary(
      unit, block, mir::BinaryOp::kAdd, block.ReadLocal(pass, machine),
      mir::BuildMachineIntLiteral(unit, block, 1));
  std::vector<mir::ForInit> init;
  init.emplace_back(
      mir::ForInitDecl{
          .induction_var = pass,
          .init = mir::BuildMachineIntLiteral(unit, block, 0)});
  return mir::Stmt{
      .data = mir::ForStmt{
          .init = std::move(init),
          .condition = goes_on,
          .step = {block.Add(
              mir::MakeAssignExpr(
                  unit.builtins, block.LocalPlace(pass, machine), next))},
          .scope = body_scope,
          .break_label = break_label}};
}

auto BuildKeyLoopStmt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const std::function<mir::ExprId(const WalkFrame&)>& array,
    const std::function<AccessPath(const WalkFrame&)>& key,
    mir::TypeId key_type, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label) -> mir::Stmt {
  mir::Builder block = frame.Builder();
  const mir::TypeId int_type = unit.builtins.int_type;
  const mir::LocalId more = frame.bindings->DeclareAnonymous(int_type);

  const auto traversal = [&](support::BuiltinFn method) {
    BlockBuilder steps(frame);
    const mir::ExprId held = array(steps.Frame());
    return block.Add(BuildAssociativeTraversal(
        unit, steps, method, held, key(steps.Frame()), key_type, int_type));
  };
  const mir::ExprId first = traversal(support::BuiltinFn::kAssocFirst);
  const mir::ExprId next = traversal(support::BuiltinFn::kAssocNext);
  const mir::ExprId advance = block.Add(
      mir::MakeAssignExpr(
          unit.builtins, block.LocalPlace(more, int_type), next));

  std::vector<mir::ForInit> init;
  init.emplace_back(mir::ForInitDecl{.induction_var = more, .init = first});
  return mir::Stmt{
      .data = mir::ForStmt{
          .init = std::move(init),
          .condition =
              ReduceToCondition(unit, block, block.ReadLocal(more, int_type)),
          .step = {advance},
          .scope = body_scope,
          .break_label = break_label}};
}

auto LowerRepeatStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::RepeatStmt& r)
    -> diag::Result<mir::Stmt> {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Block wrapper;
  mir::Builder wrapper_builder(wrapper, frame.span);
  const WalkFrame wrapper_frame = frame.WithBlock(&wrapper);

  auto count_or =
      process.LowerExpr(process.HirExprs().Get(r.count), wrapper_frame);
  if (!count_or) {
    return std::unexpected(std::move(count_or.error()));
  }
  const mir::ExprId count_id = wrapper_builder.Add(*std::move(count_or));

  BreakTarget leaves(*frame.bindings);
  auto body_or = LowerLoopBody(process, wrapper_frame, r.body, leaves);
  if (!body_or) {
    return std::unexpected(std::move(body_or.error()));
  }
  const mir::BlockId body_scope_id =
      wrapper_builder.AddScope(std::move(*body_or));

  const mir::ExprId trip_count = BuildTripCount(unit, wrapper_frame, count_id);
  wrapper_builder.AppendStmt(BuildRepeatLoopStmt(
      unit, wrapper_frame, trip_count,
      frame.bindings->DeclareAnonymous(unit.builtins.machine_int64),
      body_scope_id, leaves.Label()));

  const mir::BlockId wrapper_scope_id =
      frame.Builder().AddScope(std::move(wrapper));

  return mir::Stmt{.data = mir::BlockStmt{.scope = wrapper_scope_id}};
}

auto LowerForeverStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::ForeverStmt& f)
    -> diag::Result<mir::Stmt> {
  BreakTarget leaves(*frame.bindings);
  auto body_or = LowerLoopBody(process, frame, f.body, leaves);
  if (!body_or) {
    return std::unexpected(std::move(body_or.error()));
  }

  const mir::BlockId body_scope_id =
      frame.Builder().AddScope(std::move(*body_or));

  return mir::Stmt{
      .data = mir::ForStmt{
          .init = {},
          .condition = std::nullopt,
          .step = {},
          .scope = body_scope_id,
          .break_label = leaves.Label()}};
}

}  // namespace lyra::lowering::hir_to_mir
