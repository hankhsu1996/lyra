#include "lyra/lowering/hir_to_mir/predicate.hpp"

#include <algorithm>
#include <array>
#include <expected>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/pattern.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lowering::hir_to_mir {

// A condition holds only for a known nonzero value (LRM 12.4), so being known
// false is asked of the negation.
auto BuildIsKnownTrue(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value)
    -> mir::ExprId {
  return ReduceToCondition(unit, block, value);
}

auto BuildIsKnownFalse(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value)
    -> mir::ExprId {
  return ReduceToCondition(unit, block, BuildLogicalNot(unit, block, value));
}

namespace {

// LRM 11.4.11 compares the results of two arms neither of which was selected
// and answers the value they share where they are equal. Where they differ, a
// value made of parts that can agree apart from each other is combined part by
// part: an integral bit by bit, a bit both know and agree on surviving and
// every other becoming x (Table 11-20), and an array other than an associative
// one element by element. That combination of two equal values is the value
// itself, so it is the whole answer for those types. Any other value has no
// such parts, and answers the value the two share or else the Table 7-1 value
// of its type. Which of the two a type is follows from the type, so it is
// settled here rather than left for a backend to work out.
auto BuildCombinedArms(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId one,
    mir::LocalId other, mir::TypeId result_type) -> mir::ExprId {
  const mir::Type& type = unit.types.Get(result_type);
  const bool combines_by_part =
      type.IsIntegral() || (type.ContainerElementType().has_value() &&
                            !type.IndexType().has_value());
  if (combines_by_part) {
    const mir::ExprId one_value = block.ReadLocal(one, result_type);
    const mir::ExprId other_value = block.ReadLocal(other, result_type);
    return BuildValueOperation(
        unit, block, support::UnknownItem::kMergeConditional, one_value,
        {other_value}, result_type);
  }
  const std::array compared{result_type, result_type};
  const mir::ExprId lhs = block.LocalPlace(one, result_type);
  const mir::ExprId rhs = block.LocalPlace(other, result_type);
  const mir::TypeId answer_type = mir::OneBitAnswerType(unit, compared);
  const mir::ExprId equal = block.Add(BuildMirBinaryExpr(
      unit, block, hir::BinaryOp::kEquality, lhs, rhs, answer_type));
  const std::array shared{mir::SelectedValue{
      .selected = ReduceToCondition(unit, block, equal),
      .value = block.ReadLocal(one, result_type)}};
  const mir::ExprId otherwise =
      block.Add(BuildDefaultValueExpr(unit, block, result_type));
  return BuildSelectionChain(block, shared, otherwise, result_type);
}

// The selection where no predicate can be unknown, which is the chain of its
// arms: each predicate after the first, and every value, is evaluated only
// where the chain reaches it.
auto BuildDecidedSelection(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    std::span<const SelectionArm> arms, const Evaluation& otherwise,
    mir::TypeId result_type) -> diag::Result<mir::ExprId> {
  mir::Builder block = frame.Builder();
  std::vector<mir::SelectedValue> reached;
  reached.reserve(arms.size());
  for (const SelectionArm& arm : arms) {
    // The first predicate is evaluated wherever the selection is; each one
    // after it only where the arms before it were not selected.
    auto predicate_or =
        reached.empty() ? arm.predicate.evaluate(frame)
                        : ConditionallyEvaluated(frame, arm.predicate.evaluate);
    if (!predicate_or) return std::unexpected(std::move(predicate_or.error()));
    auto value_or = ConditionallyEvaluated(frame, arm.value);
    if (!value_or) return std::unexpected(std::move(value_or.error()));
    reached.push_back(
        {.selected = ReduceToCondition(unit, block, *predicate_or),
         .value = *value_or});
  }
  auto rest_or = ConditionallyEvaluated(frame, otherwise);
  if (!rest_or) return std::unexpected(std::move(rest_or.error()));
  return BuildSelectionChain(block, reached, *rest_or, result_type);
}

// The selection where a predicate can be unknown. The arms are tried one after
// another, each contributing to one answer:
//
//   answer = default; answered = false; ended = false
//   for each arm, and then for `otherwise` as an arm that is always selected:
//     if (!ended) {
//       p = predicate
//       if (p is not known false) {
//         v = value
//         answer = answered ? combined(answer, v) : v
//         answered = true
//         ended = p is known true
//       }
//     }
//
// An arm whose predicate is unknown leaves its value in the answer and the
// selection open, so what a later arm contributes is combined with it; the
// combination is the same whichever two are combined first, which is what lets
// one answer accumulate. An arm is a step beside the one before it, so the
// steps are as deep for three hundred arms as for one.
auto BuildMergingSelection(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    std::span<const SelectionArm> arms, const Evaluation& otherwise,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const mir::TypeId boolean = unit.builtins.machine_bool;
  const mir::LocalId answer = DeclareLocal(
      steps.Frame(), body.Add(BuildDefaultValueExpr(unit, body, result_type)));
  const mir::LocalId answered =
      DeclareLocal(steps.Frame(), BuildMachineBool(unit, body, false));
  const mir::LocalId ended =
      DeclareLocal(steps.Frame(), BuildMachineBool(unit, body, false));

  // `value`, evaluated into `block`, becomes the answer or is combined into it.
  const auto contribute = [&](mir::Builder block,
                              const Evaluation& value) -> diag::Result<void> {
    const WalkFrame at = steps.Frame().WithBlock(&block.Body());
    auto value_or = value(at);
    if (!value_or) return std::unexpected(std::move(value_or.error()));
    const mir::LocalId held = DeclareLocal(at, *value_or);
    const mir::ExprId combined =
        BuildCombinedArms(unit, block, answer, held, result_type);
    const std::array merged{mir::SelectedValue{
        .selected = block.ReadLocal(answered, boolean), .value = combined}};
    const mir::ExprId held_value = block.ReadLocal(held, result_type);
    AssignLocal(
        unit, block, answer,
        BuildSelectionChain(block, merged, held_value, result_type));
    AssignLocal(unit, block, answered, BuildMachineBool(unit, block, true));
    return {};
  };
  const auto append_unless_ended = [&](mir::Block step) {
    const mir::ExprId not_ended =
        BuildConditionNot(unit, body, body.ReadLocal(ended, boolean));
    body.AppendIfThen(not_ended, std::move(step));
  };

  for (const SelectionArm& arm : arms) {
    mir::Block reached;
    mir::Builder reached_builder = body.Into(reached);
    const WalkFrame at = steps.Frame().WithBlock(&reached);
    auto predicate_or = arm.predicate.evaluate(at);
    if (!predicate_or) return std::unexpected(std::move(predicate_or.error()));
    const mir::TypeId predicate_type = reached.exprs.Get(*predicate_or).type;
    const mir::LocalId predicate = DeclareLocal(at, *predicate_or);

    mir::Block taken;
    mir::Builder taken_builder = reached_builder.Into(taken);
    auto contributed = contribute(taken_builder, arm.value);
    if (!contributed) return std::unexpected(std::move(contributed.error()));
    AssignLocal(
        unit, taken_builder, ended,
        BuildIsKnownTrue(
            unit, taken_builder,
            taken_builder.ReadLocal(predicate, predicate_type)));
    const mir::ExprId not_known_false = BuildConditionNot(
        unit, reached_builder,
        BuildIsKnownFalse(
            unit, reached_builder,
            reached_builder.ReadLocal(predicate, predicate_type)));
    reached_builder.AppendIfThen(not_known_false, std::move(taken));
    append_unless_ended(std::move(reached));
  }
  mir::Block last;
  auto contributed = contribute(body.Into(last), otherwise);
  if (!contributed) return std::unexpected(std::move(contributed.error()));
  append_unless_ended(std::move(last));
  return steps.Build(body.ReadLocal(answer, result_type));
}

// One clause as a predicate: its expression, or, where it matches a pattern,
// the match of that expression's value, taken once and compared exactly, as
// no case form governs it (LRM 12.6.2, 12.6.3).
template <ExprLowerer Lowerer>
auto ClausePredicate(
    Lowerer& lowerer, const WalkFrame& declared_in,
    const hir::ConditionClause& clause) -> Predicate {
  Predicate written = ExpressionPredicate(lowerer, clause.expr);
  if (!clause.pattern.has_value()) {
    return written;
  }
  return Predicate{
      .type = lowerer.Owner().Unit().builtins.bit1,
      .evaluate = [&lowerer, declared_in, pattern = *clause.pattern,
                   subject_value = std::move(written)](
                      const WalkFrame& at) -> diag::Result<mir::ExprId> {
        BlockBuilder steps(at);
        auto subject_or = subject_value.evaluate(steps.Frame());
        if (!subject_or) return std::unexpected(std::move(subject_or.error()));
        const mir::LocalId subject = DeclareLocal(steps.Frame(), *subject_or);
        auto matched = PatternPredicate(
                           lowerer, declared_in, subject, subject_value.type,
                           pattern, hir::CaseKeyword::kCase)
                           .evaluate(steps.Frame());
        if (!matched) return std::unexpected(std::move(matched.error()));
        return at.Builder().Add(steps.Build(*matched));
      }};
}

// The search where no term can be unknown, so each term either settles the
// answer or passes it on. That is a selection: every term but the last is an
// arm, selected where the term settles and answering what it settles the
// search as, and the last term's truth is what none of them settling leaves.
//
//   ||:  t0 ? 1 : t1 ? 1 : ... : truth(last)
//   &&:  !t0 ? 0 : !t1 ? 0 : ... : truth(last)
auto BuildDecidedSearch(
    const mir::CompilationUnit& unit, const WalkFrame& frame, SettledBy rule,
    std::span<const Predicate> terms, mir::TypeId type)
    -> diag::Result<mir::ExprId> {
  const auto settled_as = [&unit, type](bool answer) -> Evaluation {
    return [&unit, type,
            answer](const WalkFrame& at) -> diag::Result<mir::ExprId> {
      mir::Builder block = at.Builder();
      return ConvertToType(
          unit, block, mir::BuildBit1Literal(unit, block, answer), type);
    };
  };
  const auto is_false = [&unit](const Predicate& term) {
    return Predicate{
        .type = unit.builtins.machine_bool,
        .evaluate = [&unit,
                     &term](const WalkFrame& at) -> diag::Result<mir::ExprId> {
          auto value_or = term.evaluate(at);
          if (!value_or) return value_or;
          mir::Builder block = at.Builder();
          return BuildConditionNot(
              unit, block, ReduceToCondition(unit, block, *value_or));
        }};
  };
  const auto arm_for = [&](const Predicate& term) {
    switch (rule) {
      case SettledBy::kTrueTerm:
        return SelectionArm{.predicate = term, .value = settled_as(true)};
      case SettledBy::kFalseTerm:
      case SettledBy::kTermNotTrue:
        return SelectionArm{
            .predicate = is_false(term), .value = settled_as(false)};
    }
    throw InternalError("BuildDecidedSearch: unknown SettledBy");
  };

  std::vector<SelectionArm> arms;
  arms.reserve(terms.size() - 1);
  for (const Predicate& term : terms.first(terms.size() - 1)) {
    arms.push_back(arm_for(term));
  }
  const Evaluation last_truth =
      [&](const WalkFrame& at) -> diag::Result<mir::ExprId> {
    auto value_or = terms.back().evaluate(at);
    if (!value_or) return value_or;
    mir::Builder block = at.Builder();
    return ConvertToType(unit, block, BuildTruth(unit, block, *value_or), type);
  };
  return BuildDecidedSelection(unit, frame, arms, last_truth, type);
}

// The search as steps beside each other, however many terms there are. The
// answer starts as the first term's truth, and each later term is a step that
// runs only while the answer is open and folds its own truth in:
//
//   answer = truth(first)
//   if (answer is open) answer = answer folded with truth(next)
//   ...
//
// Folding by the operator's own table is what makes an unknown term leave the
// answer to the ones after it: x || 1 is 1 and x && 0 is 0 (LRM 11.4.7). Where
// no term can be unknown, the answer is open exactly until a term settles it.
auto BuildSearchSteps(
    const mir::CompilationUnit& unit, const WalkFrame& frame, SettledBy rule,
    std::span<const Predicate> terms, mir::TypeId type)
    -> diag::Result<mir::ExprId> {
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const auto truth = [&](mir::Builder block, mir::ExprId value) {
    return ConvertToType(unit, block, BuildTruth(unit, block, value), type);
  };
  const auto is_open = [&](mir::ExprId answer) {
    switch (rule) {
      case SettledBy::kTrueTerm:
        return BuildConditionNot(
            unit, body, BuildIsKnownTrue(unit, body, answer));
      case SettledBy::kFalseTerm:
        return BuildConditionNot(
            unit, body, BuildIsKnownFalse(unit, body, answer));
      case SettledBy::kTermNotTrue:
        return BuildIsKnownTrue(unit, body, answer);
    }
    throw InternalError("BuildSearchSteps: unknown SettledBy");
  };
  const auto folded = [&](mir::Builder block, mir::ExprId answer,
                          mir::ExprId term) {
    switch (rule) {
      case SettledBy::kTrueTerm:
        return BuildMirLogicalOr(unit, block, type, std::array{answer, term});
      case SettledBy::kFalseTerm:
        return BuildMirLogicalAnd(unit, block, type, std::array{answer, term});
      // A term is reached only while every term before it was true, so its
      // own truth is the answer so far.
      case SettledBy::kTermNotTrue:
        return term;
    }
    throw InternalError("BuildSearchSteps: unknown SettledBy");
  };

  auto first_or = terms.front().evaluate(steps.Frame());
  if (!first_or) return std::unexpected(std::move(first_or.error()));
  const mir::LocalId answer =
      DeclareLocal(steps.Frame(), truth(body, *first_or));
  for (const Predicate& term : terms.subspan(1)) {
    mir::Block step;
    mir::Builder step_builder = body.Into(step);
    auto term_or = term.evaluate(steps.Frame().WithBlock(&step));
    if (!term_or) return std::unexpected(std::move(term_or.error()));
    const mir::ExprId so_far = step_builder.ReadLocal(answer, type);
    const mir::ExprId term_truth = truth(step_builder, *term_or);
    AssignLocal(
        unit, step_builder, answer, folded(step_builder, so_far, term_truth));
    const mir::ExprId open = is_open(body.ReadLocal(answer, type));
    body.AppendIfThen(open, std::move(step));
  }
  return frame.Builder().Add(steps.Build(body.ReadLocal(answer, type)));
}

// Assigns `held` the answer the conditions settle, one step per condition, each
// step run only while `held` still reads as the answer no condition has settled
// yet: false where a condition that holds settles it, true where one that fails
// does. Taking a condition's answer is that condition's work, so it stands
// where the condition is written.
auto AssignInOrder(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::LocalId held,
    std::span<const Evaluation> conditions, bool holding_settles)
    -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  const mir::TypeId boolean = unit.builtins.machine_bool;
  for (const Evaluation& condition : conditions) {
    mir::Block tried;
    auto tested = condition(frame.WithBlock(&tried));
    if (!tested) return std::unexpected(std::move(tested.error()));
    mir::Builder tried_builder =
        block.Into(tried).At(tried.exprs.Get(*tested).span);
    AssignLocal(
        unit, tried_builder, held,
        ReduceToCondition(unit, tried_builder, *tested));
    const mir::ExprId read = block.ReadLocal(held, boolean);
    const mir::ExprId unsettled =
        holding_settles ? BuildConditionNot(unit, block, read) : read;
    block.AppendIfThen(unsettled, std::move(tried));
  }
  return {};
}

}  // namespace

auto AssignAnyHoldsInOrder(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::LocalId held,
    std::span<const Evaluation> conditions) -> diag::Result<void> {
  return AssignInOrder(unit, frame, held, conditions, true);
}

auto AssignAllHoldInOrder(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::LocalId held,
    std::span<const Evaluation> conditions) -> diag::Result<void> {
  return AssignInOrder(unit, frame, held, conditions, false);
}

auto BuildSearch(
    const mir::CompilationUnit& unit, const WalkFrame& frame, SettledBy rule,
    std::span<const Predicate> terms, mir::TypeId type)
    -> diag::Result<mir::ExprId> {
  if (terms.size() < 2) {
    throw InternalError("BuildSearch: a search has fewer than two terms");
  }
  if (mir::CarriesUnknowns(unit, type)) {
    return BuildSearchSteps(unit, frame, rule, terms, type);
  }
  return BuildDecidedSearch(unit, frame, rule, terms, type);
}

auto ConditionallyEvaluated(const WalkFrame& frame, const Evaluation& operand)
    -> diag::Result<mir::ExprId> {
  BlockBuilder point(frame);
  auto value_or = operand(point.Frame());
  if (!value_or) return std::unexpected(std::move(value_or.error()));
  return frame.Builder().Add(point.Build(*value_or));
}

auto BuildLogicalNot(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value)
    -> mir::ExprId {
  const mir::TypeId type = block.Get(value).type;
  return block.Add(
      mir::MakeUnary(
          unit, block.Body(), mir::UnaryOp::kLogicalNot, value,
          mir::OneBitAnswerType(unit, {&type, 1})));
}

auto BuildTruth(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value)
    -> mir::ExprId {
  const mir::TypeId type_id = block.Get(value).type;
  const mir::Type& type = unit.types.Get(type_id);
  if (!type.IsIntegral()) {
    return ConditionAsBit(unit, block, value);
  }
  // A one-bit value that can hold no x or z already is its own truth. One that
  // can is not: a truth is 1, 0 or x and never z (LRM 11.4.7), which is what
  // reducing it by OR answers.
  if (type.Integral().bit_width == 1 && !mir::CarriesUnknowns(unit, type_id)) {
    return value;
  }
  return block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kReductionOr, value, {},
          mir::OneBitAnswerType(unit, {&type_id, 1})));
}

template <ExprLowerer Lowerer>
auto ExpressionPredicate(Lowerer& lowerer, hir::ExprId id) -> Predicate {
  return Predicate{
      .type = lowerer.Owner().TranslateType(lowerer.HirExprs().Get(id).type),
      .evaluate = [&lowerer,
                   id](const WalkFrame& at) -> diag::Result<mir::ExprId> {
        auto lowered = lowerer.LowerExpr(lowerer.HirExprs().Get(id), at);
        if (!lowered) return std::unexpected(std::move(lowered.error()));
        return at.Builder().Add(*std::move(lowered));
      }};
}

auto Negated(const mir::CompilationUnit& unit, Predicate predicate)
    -> Predicate {
  const mir::TypeId type = mir::OneBitAnswerType(unit, {&predicate.type, 1});
  return Predicate{
      .type = type,
      .evaluate = [&unit, operand = std::move(predicate)](
                      const WalkFrame& at) -> diag::Result<mir::ExprId> {
        auto value_or = operand.evaluate(at);
        if (!value_or) return value_or;
        mir::Builder block = at.Builder();
        return BuildLogicalNot(unit, block, BuildTruth(unit, block, *value_or));
      }};
}

auto SeriesPredicate(
    const mir::CompilationUnit& unit, std::vector<Predicate> terms)
    -> Predicate {
  if (terms.empty()) {
    throw InternalError("SeriesPredicate: a predicate has no terms");
  }
  if (terms.size() == 1) {
    return std::move(terms.front());
  }
  std::vector<mir::TypeId> term_types;
  term_types.reserve(terms.size());
  for (const Predicate& term : terms) {
    term_types.push_back(term.type);
  }
  const mir::TypeId type = mir::OneBitAnswerType(unit, term_types);
  return Predicate{
      .type = type,
      .evaluate = [&unit, type, terms = std::move(terms)](
                      const WalkFrame& at) -> diag::Result<mir::ExprId> {
        return BuildSearchSteps(unit, at, SettledBy::kTermNotTrue, terms, type);
      }};
}

template <ExprLowerer Lowerer>
auto ClauseSeriesPredicate(
    Lowerer& lowerer, const WalkFrame& declared_in,
    std::span<const hir::ConditionClause> clauses) -> Predicate {
  std::vector<Predicate> terms;
  terms.reserve(clauses.size());
  for (const hir::ConditionClause& clause : clauses) {
    terms.push_back(ClausePredicate(lowerer, declared_in, clause));
  }
  return lowerer.DomainAt(declared_in).Series(std::move(terms));
}

auto BuildSelection(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    std::span<const SelectionArm> arms, const Evaluation& otherwise,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  if (arms.empty()) {
    throw InternalError("BuildSelection: a selection has no arms");
  }
  const bool can_be_unknown =
      std::ranges::any_of(arms, [&](const SelectionArm& arm) {
        return mir::CarriesUnknowns(unit, arm.predicate.type);
      });
  if (can_be_unknown) {
    return BuildMergingSelection(unit, frame, arms, otherwise, result_type);
  }
  auto selection_or =
      BuildDecidedSelection(unit, frame, arms, otherwise, result_type);
  if (!selection_or) return std::unexpected(std::move(selection_or.error()));
  return frame.current_block->exprs.Get(*selection_or);
}

template auto ExpressionPredicate(ProcessLowerer&, hir::ExprId) -> Predicate;
template auto ExpressionPredicate(const StructuralScopeLowerer&, hir::ExprId)
    -> Predicate;
template auto ClauseSeriesPredicate(
    ProcessLowerer&, const WalkFrame&, std::span<const hir::ConditionClause>)
    -> Predicate;
template auto ClauseSeriesPredicate(
    const StructuralScopeLowerer&, const WalkFrame&,
    std::span<const hir::ConditionClause>) -> Predicate;

}  // namespace lyra::lowering::hir_to_mir
