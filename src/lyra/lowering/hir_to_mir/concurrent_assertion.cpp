#include "lyra/lowering/hir_to_mir/concurrent_assertion.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <iterator>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/assertion_control.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/operand_walk.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/property_compiler.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/assertions.hpp"
#include "lyra/lowering/hir_to_mir/statement/assignment.hpp"
#include "lyra/lowering/hir_to_mir/statement/blocks.hpp"
#include "lyra/lowering/hir_to_mir/statement/flow.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_bring_up.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/switch_stmt.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/property_answer.hpp"
#include "lyra/support/property_program.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Visits every expression the statement `id` evaluates, its own and its
// children's, a variable's declaration assignment included.
void WalkStmt(const OperandWalk& walk, hir::StmtId id) {
  const hir::Stmt& stmt = walk.body->stmts.Get(id);
  if (const auto* declared = std::get_if<hir::VarDeclStmt>(&stmt.data)) {
    const std::optional<hir::ExprId> init =
        walk.body->procedural_vars.Get(declared->var).init;
    if (init.has_value()) walk(*init);
  }
  hir::ForEachExpr(stmt.data, walk.Evaluated());
  hir::ForEachChildStmt(
      stmt.data, [&](hir::StmtId child) { WalkStmt(walk, child); });
}

auto Word(mir::Builder block, mir::TypeId type, std::uint64_t value)
    -> mir::ExprId {
  return block.Add(
      mir::Expr{
          .data =
              mir::MachineIntLiteral{.value = static_cast<std::int64_t>(value)},
          .type = type});
}

// The two dispositions a concurrent assertion carries, read as what this
// lowering needs of them: an assert or assume owes the tool's own report where
// the source wrote no fail statement, and a coverage goal owes none (LRM
// 16.14.1, 16.14.3).
struct AssertionDispositions {
  const hir::PropertySpec* spec = nullptr;
  std::optional<hir::ActionStatement> pass_stmt;
  std::optional<hir::ActionStatement> fail_stmt;
  std::optional<hir::AssertionDirective> reports_as;
  hir::ControlledAssertionId control;
};

auto DispositionsOf(const hir::ConcurrentAssertion& assertion)
    -> AssertionDispositions {
  return std::visit(
      Overloaded{
          [](const hir::ConcurrentAssertStmt& check) {
            return AssertionDispositions{
                .spec = &check.spec,
                .pass_stmt = check.pass_stmt,
                .fail_stmt = check.fail_stmt,
                .reports_as = check.directive,
                .control = check.control};
          },
          [](const hir::ConcurrentCoverStmt& cover) {
            return AssertionDispositions{
                .spec = &cover.spec,
                .pass_stmt = cover.pass_stmt,
                .fail_stmt = std::nullopt,
                .reports_as = std::nullopt,
                .control = cover.control};
          }},
      assertion);
}

// What one outcome selects (LRM 16.14.1): the statements the source wrote for
// it, the tool's own report where a false result reached none, or nothing.
struct RunsStatements {
  hir::ActionStatement action;
};
struct RunsDefaultReport {
  hir::AssertionDirective directive;
};
struct RunsNothing {};
using ActionArm = std::variant<RunsStatements, RunsDefaultReport, RunsNothing>;

// A pass statement is what a true result selects, and nothing stands in for it.
auto PassArmOf(
    const hir::ProceduralBody& body, const AssertionDispositions& dispositions)
    -> ActionArm {
  if (HasRealArm(body, dispositions.pass_stmt)) {
    return RunsStatements{.action = *dispositions.pass_stmt};
  }
  return RunsNothing{};
}

// A fail statement takes the place of the tool's own report, which is what a
// false result selects where the source wrote no else clause (LRM 16.14.1); a
// null one runs nothing. A coverage goal has neither, because an attempt that
// does not succeed is not a failure (LRM 16.14.3).
auto FailArmOf(
    const hir::ProceduralBody& body, const AssertionDispositions& dispositions)
    -> ActionArm {
  if (dispositions.fail_stmt.has_value()) {
    if (HasRealArm(body, dispositions.fail_stmt)) {
      return RunsStatements{.action = *dispositions.fail_stmt};
    }
    return RunsNothing{};
  }
  if (dispositions.reports_as.has_value()) {
    return RunsDefaultReport{.directive = *dispositions.reports_as};
  }
  return RunsNothing{};
}

// Whether an outcome selecting `arm` runs anything.
auto Acts(const ActionArm& arm) -> bool {
  return std::visit(
      Overloaded{
          [](const RunsStatements&) { return true; },
          [](const RunsDefaultReport&) { return true; },
          [](const RunsNothing&) { return false; }},
      arm);
}

// Whether what an outcome selecting `arm` runs can stop before it ends. The
// tool's own report is a severity task, which never waits (LRM 20.10).
auto CanStop(const ActionArm& arm) -> bool {
  return std::visit(
      Overloaded{
          [](const RunsStatements& statements) {
            return statements.action.can_stop;
          },
          [](const RunsDefaultReport&) { return false; },
          [](const RunsNothing&) { return false; }},
      arm);
}

// What a call on the storage holding an assertion's attempts, or on one of
// them, acts through, built in whichever block the call is made in.
using ReceiverBuilder = std::function<mir::ExprId(mir::Builder)>;

// Where an assertion's attempts lie, reached from `frame`'s object.
auto AttemptsAt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const StaticCellBinding& attempts) -> ReceiverBuilder {
  return [&unit, &frame, &attempts](mir::Builder block) {
    const WalkFrame in = frame.WithBlock(&block.Body());
    return block.Add(BuildStaticStorageAccess(
        unit, in, attempts.home, attempts.cell_type, mir::EnclosingHops{}));
  };
}

// `numbers` as the array of machine integers an entry reads them from: a
// property's program, or the clock each leaf of an expect's wait is of.
auto MachineIntArray(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::span<const std::int64_t> numbers) -> mir::ExprId {
  std::vector<mir::ExprId> literals;
  literals.reserve(numbers.size());
  for (const std::int64_t number : numbers) {
    literals.push_back(mir::BuildMachineIntLiteral(unit, block, number));
  }
  return mir::BuildMachineIntArray(unit, block, std::move(literals));
}

// A machine boolean local of `frame`'s block holding whether `condition`
// holds, every expression it reads lowered into that frame. A Boolean holds
// where its value is true; a case item where its subject matches one of its
// labels as a case statement compares them (LRM 12.5), each label tried only
// where the ones before it did not match.
auto DeclareWhetherHolds(
    ProcessLowerer& action, const WalkFrame& frame,
    const PropertyCondition& condition) -> diag::Result<mir::LocalId> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto lowered = [&action](hir::ExprId expr) -> Evaluation {
    return [&action, expr](const WalkFrame& at) -> diag::Result<mir::ExprId> {
      auto value = action.LowerExpr(action.HirBody().exprs.Get(expr), at);
      if (!value) return std::unexpected(std::move(value.error()));
      return at.Builder().Add(*std::move(value));
    };
  };
  return std::visit(
      Overloaded{
          [&](const BooleanCondition& boolean) -> diag::Result<mir::LocalId> {
            const mir::LocalId held =
                DeclareLocal(frame, BuildMachineBool(unit, block, true));
            const std::array<Evaluation, 1> terms{lowered(boolean.expr)};
            auto assigned = AssignAllHoldInOrder(unit, frame, held, terms);
            if (!assigned) return std::unexpected(std::move(assigned.error()));
            return held;
          },
          [&](const CaseItemCondition& item) -> diag::Result<mir::LocalId> {
            auto subject = lowered(item.subject)(frame);
            if (!subject) return std::unexpected(std::move(subject.error()));
            const mir::TypeId subject_type = block.Get(*subject).type;
            const mir::LocalId subject_local = DeclareLocal(frame, *subject);
            std::vector<Evaluation> labels;
            labels.reserve(item.labels.size());
            for (const hir::ExprId label : item.labels) {
              labels.emplace_back(
                  [&,
                   label](const WalkFrame& tried) -> diag::Result<mir::ExprId> {
                    auto written = lowered(label)(tried);
                    if (!written) return written;
                    mir::Builder at = tried.Builder();
                    const mir::ExprId held_subject =
                        at.LocalPlace(subject_local, subject_type);
                    const mir::ExprId label_value =
                        OperandAtHandleType(unit, at, *written, subject_type);
                    return BuildCaseComparison(
                        unit, at, hir::CaseKeyword::kCase, held_subject,
                        label_value);
                  });
            }
            const mir::LocalId held =
                DeclareLocal(frame, BuildMachineBool(unit, block, false));
            auto assigned = AssignAnyHoldsInOrder(unit, frame, held, labels);
            if (!assigned) return std::unexpected(std::move(assigned.error()));
            return held;
          }},
      condition);
}

// Whether a one-tick property holds at the tick it starts, and whether it does
// so nonvacuously, as the two machine boolean locals the code deciding it
// assigns. A failure is vacuous or not too, which decides the answer of a
// negation over it (LRM 16.14.8).
struct OneTickAnswer {
  mir::LocalId holds;
  mir::LocalId nonvacuous;
};

// The code deciding a one-tick property at the tick an attempt starts
// (`support::IsOneTickProperty`): the property's own test, as an
// immediate assertion's expression is (LRM 16.3), each Boolean read as of the
// Preponed region (LRM 16.5.1) and only where the operators reaching it call
// for its value -- a consequent where its antecedent matched, the operand an
// `if` selects. Each operator answers as LRM 16.12 and its vacuity as LRM
// 16.14.8 define them, on a trace that ends at the tick.
class OneTickTest {
 public:
  OneTickTest(ProcessLowerer& action, const CompiledProperty& compiled)
      : action_(&action), compiled_(&compiled) {
  }

  auto Property(const WalkFrame& at, support::PropertyNodeId node)
      -> diag::Result<OneTickAnswer> {
    const support::PropertyNode& property =
        compiled_->program.properties.at(node.value);
    return std::visit(
        Overloaded{
            [&](const support::SequenceProperty& sequence)
                -> diag::Result<OneTickAnswer> {
              auto matched = Evaluate(at, Matches(sequence.start));
              if (!matched) return std::unexpected(std::move(matched.error()));
              return OneTickAnswer{
                  .holds = DeclareLocal(at, *matched),
                  .nonvacuous = Flag(at, true)};
            },
            [&](const support::NotProperty& negated)
                -> diag::Result<OneTickAnswer> {
              auto operand = Property(at, negated.operand);
              if (!operand) return operand;
              mir::Builder block = at.Builder();
              return OneTickAnswer{
                  .holds = DeclareLocal(
                      at, BuildConditionNot(
                              Unit(), block, Read(block, operand->holds))),
                  .nonvacuous = operand->nonvacuous};
            },
            [&](const support::ConnectiveProperty& connective)
                -> diag::Result<OneTickAnswer> {
              return Connective(at, connective);
            },
            [&](const support::ImplicationProperty& implication)
                -> diag::Result<OneTickAnswer> {
              auto matched = Evaluate(at, Matches(implication.antecedent));
              if (!matched) return std::unexpected(std::move(matched.error()));
              return Selected(
                  at, *matched, implication.consequent, std::nullopt);
            },
            [&](const support::IfProperty& selection)
                -> diag::Result<OneTickAnswer> {
              auto held = DeclareWhetherHolds(
                  *action_, Sampled(at),
                  compiled_->conditions.Get(selection.condition).test);
              if (!held) return std::unexpected(std::move(held.error()));
              return Selected(
                  at, Read(at.Builder(), *held), selection.then,
                  selection.otherwise);
            },
            [](const support::NextTimeProperty&)
                -> diag::Result<OneTickAnswer> { return Unsettled(); },
            [](const support::RangeProperty&) -> diag::Result<OneTickAnswer> {
              return Unsettled();
            },
            [](const support::UntilProperty&) -> diag::Result<OneTickAnswer> {
              return Unsettled();
            },
            [](const support::AbortProperty&) -> diag::Result<OneTickAnswer> {
              return Unsettled();
            },
            [](const support::ActionProperty&) -> diag::Result<OneTickAnswer> {
              return Unsettled();
            }},
        property);
  }

 private:
  [[noreturn]] static auto Unsettled() -> diag::Result<OneTickAnswer> {
    throw InternalError(
        "OneTickTest: a property reaching past the tick it starts at, which "
        "support::IsOneTickProperty answers no for");
  }

  [[nodiscard]] auto Unit() const -> mir::CompilationUnit& {
    return action_->Owner().Unit();
  }

  [[nodiscard]] static auto Sampled(const WalkFrame& at) -> WalkFrame {
    return at.WithReadsAsOf(ReadsAsOf::kPreponed);
  }

  [[nodiscard]] auto Read(mir::Builder block, mir::LocalId local) const
      -> mir::ExprId {
    return block.ReadLocal(local, Unit().builtins.machine_bool);
  }

  auto Flag(const WalkFrame& at, bool value) -> mir::LocalId {
    return DeclareLocal(at, BuildMachineBool(Unit(), at.Builder(), value));
  }

  void Assign(mir::Builder block, mir::LocalId local, mir::ExprId value) {
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeAssignExpr(
                    Unit().builtins,
                    block.LocalPlace(local, Unit().builtins.machine_bool),
                    value))});
  }

  // A property whose operand is decided only where `selected` holds -- an
  // implication's consequent where its antecedent matched, an `if`'s operand
  // where its condition holds -- and `otherwise`, if any, where it does not.
  // An operand not reached leaves a vacuous success (LRM 16.12.6, 16.12.7,
  // 16.14.8).
  auto Selected(
      const WalkFrame& at, mir::ExprId selected, support::PropertyNodeId then,
      std::optional<support::PropertyNodeId> otherwise)
      -> diag::Result<OneTickAnswer> {
    const OneTickAnswer settled{
        .holds = Flag(at, true), .nonvacuous = Flag(at, false)};
    const auto branch =
        [&](support::PropertyNodeId operand) -> diag::Result<mir::Block> {
      mir::Block block;
      const WalkFrame inside = at.WithBlock(&block);
      auto decided = Property(inside, operand);
      if (!decided) return std::unexpected(std::move(decided.error()));
      mir::Builder builder = inside.Builder();
      Assign(builder, settled.holds, Read(builder, decided->holds));
      Assign(builder, settled.nonvacuous, Read(builder, decided->nonvacuous));
      return block;
    };
    auto then_block = branch(then);
    if (!then_block) return std::unexpected(std::move(then_block.error()));
    mir::Builder block = at.Builder();
    std::optional<mir::BlockId> else_scope;
    if (otherwise.has_value()) {
      auto else_block = branch(*otherwise);
      if (!else_block) return std::unexpected(std::move(else_block.error()));
      else_scope = block.AddScope(*std::move(else_block));
    }
    block.AppendStmt(
        mir::IfStmt{
            .condition = selected,
            .then_scope = block.AddScope(*std::move(then_block)),
            .else_scope = else_scope});
    return settled;
  }

  // LRM 16.12.4, 16.12.5, 16.12.8, each operand decided at the tick; LRM
  // 16.14.8 e, f, z, aa for their vacuity.
  auto Connective(
      const WalkFrame& at, const support::ConnectiveProperty& connective)
      -> diag::Result<OneTickAnswer> {
    auto lhs = Property(at, connective.lhs);
    if (!lhs) return lhs;
    auto rhs = Property(at, connective.rhs);
    if (!rhs) return rhs;
    mir::CompilationUnit& unit = Unit();
    mir::Builder block = at.Builder();
    const mir::ExprId lhs_holds = Read(block, lhs->holds);
    const mir::ExprId rhs_holds = Read(block, rhs->holds);
    const std::array either_nonvacuous{
        Read(block, lhs->nonvacuous), Read(block, rhs->nonvacuous)};
    switch (connective.connective) {
      case support::Connective::kAnd:
        return OneTickAnswer{
            .holds = DeclareLocal(
                at, AllHold(unit, block, std::array{lhs_holds, rhs_holds})),
            .nonvacuous =
                DeclareLocal(at, AnyHolds(unit, block, either_nonvacuous))};
      case support::Connective::kOr:
        return OneTickAnswer{
            .holds = DeclareLocal(
                at, AnyHolds(unit, block, std::array{lhs_holds, rhs_holds})),
            .nonvacuous =
                DeclareLocal(at, AnyHolds(unit, block, either_nonvacuous))};
      case support::Connective::kImplies:
        return OneTickAnswer{
            .holds = DeclareLocal(
                at,
                AnyHolds(
                    unit, block,
                    std::array{
                        BuildConditionNot(unit, block, lhs_holds), rhs_holds})),
            .nonvacuous = DeclareLocal(
                at, AllHold(
                        unit, block,
                        std::array{
                            lhs_holds, Read(block, lhs->nonvacuous),
                            Read(block, rhs->nonvacuous)}))};
      case support::Connective::kIff: {
        const mir::ExprId both =
            AllHold(unit, block, std::array{lhs_holds, rhs_holds});
        const mir::ExprId neither = AllHold(
            unit, block,
            std::array{
                BuildConditionNot(unit, block, Read(block, lhs->holds)),
                BuildConditionNot(unit, block, Read(block, rhs->holds))});
        return OneTickAnswer{
            .holds = DeclareLocal(
                at, AnyHolds(unit, block, std::array{both, neither})),
            .nonvacuous =
                DeclareLocal(at, AnyHolds(unit, block, either_nonvacuous))};
      }
    }
    throw InternalError("OneTickTest: a connective there is none of");
  }

  // Whether every one of `terms` holds, where `all`, or any does, before the
  // code reading them is written. A term that is itself the same kind of
  // question joins this one's terms rather than standing as one term, as
  // `a && b && c` is one chain of tests, so a sequence's depth of nesting
  // leaves the code it decides at one depth.
  struct InOrderTerms {
    bool all = true;
    std::vector<Evaluation> terms;
  };

  auto Joined(bool all, std::vector<InOrderTerms> parts) -> InOrderTerms {
    InOrderTerms joined{.all = all, .terms = {}};
    for (InOrderTerms& part : parts) {
      // One term asks the same whichever kind it stands in.
      if (part.all == all || part.terms.size() == 1) {
        std::ranges::move(part.terms, std::back_inserter(joined.terms));
      } else if (part.terms.empty()) {
        // No terms of the other kind is the one constant that settles this
        // kind -- true among any, false among all -- whatever the rest say.
        return std::move(part);
      } else {
        joined.terms.emplace_back(
            [this, part = std::move(part)](const WalkFrame& at) {
              return Evaluate(at, part);
            });
      }
    }
    return joined;
  }

  auto Evaluate(const WalkFrame& at, const InOrderTerms& question)
      -> diag::Result<mir::ExprId> {
    return InOrder(at, question.all, question.terms);
  }

  // Whether a thread entering `node` matches at this tick, each Boolean read
  // only where the ones before it on its way left the match open.
  auto Matches(support::SequenceNodeId node) -> InOrderTerms {
    return std::visit(
        Overloaded{
            [&](const support::TestNode& test) {
              return Joined(
                  true, {InOrderTerms{
                             .all = true, .terms = {Condition(test.condition)}},
                         AnyNext(test.then)});
            },
            [&](const support::ForkNode& fork) { return AnyNext(fork.then); },
            [](const support::MatchNode&) {
              return InOrderTerms{.all = true, .terms = {}};
            },
            [&](const support::IntersectNode& intersect) {
              return Joined(
                  true, {Matches(intersect.left), Matches(intersect.right),
                         AnyNext(intersect.then)});
            },
            // An operand admitting an empty match stands matched from the
            // tick the thread arrives (LRM 16.9.5).
            [&](const support::AndNode& both) {
              std::vector<InOrderTerms> parts;
              if (!both.left_matches_empty) parts.push_back(Matches(both.left));
              if (!both.right_matches_empty) {
                parts.push_back(Matches(both.right));
              }
              parts.push_back(AnyNext(both.then));
              return Joined(true, std::move(parts));
            },
            [&](const support::FirstMatchNode& first) {
              return Joined(
                  true, {Matches(first.operand), AnyNext(first.then)});
            },
            [](const support::DelayNode&) -> InOrderTerms {
              return Unmatched();
            },
            [](const support::CountNode&) -> InOrderTerms {
              return Unmatched();
            },
            [](const support::RepeatStartNode&) -> InOrderTerms {
              return Unmatched();
            },
            [](const support::RepeatEndNode&) -> InOrderTerms {
              return Unmatched();
            },
            [](const support::ActionNode&) -> InOrderTerms {
              return Unmatched();
            }},
        compiled_->program.sequences.at(node.value));
  }

  [[noreturn]] static auto Unmatched() -> InOrderTerms {
    throw InternalError(
        "OneTickTest: a sequence reaching past the tick it is entered at, "
        "which support::IsOneTickProperty answers no for");
  }

  // Whether any way on from a node matches at this tick.
  auto AnyNext(const std::vector<support::SequenceEdge>& edges)
      -> InOrderTerms {
    std::vector<InOrderTerms> parts;
    parts.reserve(edges.size());
    for (const support::SequenceEdge& edge : edges) {
      parts.push_back(Matches(edge.to));
    }
    return Joined(false, std::move(parts));
  }

  auto Condition(support::ConditionId condition) -> Evaluation {
    return [this, condition](const WalkFrame& at) -> diag::Result<mir::ExprId> {
      auto held = DeclareWhetherHolds(
          *action_, Sampled(at), compiled_->conditions.Get(condition).test);
      if (!held) return std::unexpected(std::move(held.error()));
      return Read(at.Builder(), *held);
    };
  }

  // Whether every one of `terms` holds, where `all`, or any does, each
  // evaluated only where the ones before it left the answer open.
  auto InOrder(const WalkFrame& at, bool all, std::span<const Evaluation> terms)
      -> diag::Result<mir::ExprId> {
    const mir::LocalId held = Flag(at, all);
    auto assigned = all ? AssignAllHoldInOrder(Unit(), at, held, terms)
                        : AssignAnyHoldsInOrder(Unit(), at, held, terms);
    if (!assigned) return std::unexpected(std::move(assigned.error()));
    return Read(at.Builder(), held);
  }

  ProcessLowerer* action_;
  const CompiledProperty* compiled_;
};

// The closure an action's body is built as: one that can stop is handed over
// to the coroutine it runs as, one that cannot is lent for a call.
auto ActionClosureKind(bool can_stop) -> support::ClosureKind {
  return can_stop ? support::ClosureKind::kFnOnce : support::ClosureKind::kFn;
}

// Runs `body`, an action's closure built as its kind says, as an execution of
// its own from where `frame` stands: started where it can stop, called to its
// end where it cannot. It is the assertion's, written at `written_at` as
// `described` says.
void AppendActionRun(
    ProcessLowerer& action, const WalkFrame& frame, ClosureBuilder& body,
    bool can_stop, source::SpanId written_at,
    const ProcedureDescription& described) {
  mir::Builder block = frame.Builder();
  if (can_stop) {
    const mir::ExprId started = block.Add(body.BuildCallOnce());
    block.AppendStmt(
        mir::ExprStmt{
            .expr = BuildAssertionActionStart(
                action.Owner(), frame, started, written_at, described)});
    return;
  }
  const mir::ExprId lent = BuildBorrowedClosure(
      action.Owner().Unit(), block,
      MaterializedTemporary(frame, block.Add(body.BuildVoid())));
  block.AppendStmt(
      mir::ExprStmt{
          .expr = BuildAssertionActionCall(
              action.Owner(), frame, lent, written_at, described)});
}

// Runs the statement `arm` an attempt's answer selects, as an execution of its
// own (LRM 16.3, 16.14.1), from the attempt's closure being lowered into
// `frame`: a closure of it, which reads what the attempt saved as that closure
// does (LRM 16.14.6.1).
auto LowerActionInto(
    ProcessLowerer& action, const WalkFrame& frame, const ActionArm& arm,
    source::SpanId written_at, const ProcedureDescription& described)
    -> diag::Result<void> {
  if (!Acts(arm)) return {};
  const bool can_stop = CanStop(arm);
  ClosureBuilder body(
      action.Owner().Unit(), frame, ActionClosureKind(can_stop));
  const WalkFrame body_frame = body.Frame().WithRunsAsFunctionCall(false);
  auto appended = std::visit(
      Overloaded{
          [&](const RunsStatements& statements) -> diag::Result<void> {
            auto lowered = action.LowerStmt(
                action.HirBody().stmts.Get(statements.action.stmt), body_frame);
            if (!lowered) return std::unexpected(std::move(lowered.error()));
            body.Body().AppendStmt(*std::move(lowered));
            return {};
          },
          [&](const RunsDefaultReport& report) -> diag::Result<void> {
            AppendDefaultReport(action, body_frame, report.directive);
            return {};
          },
          [](const RunsNothing&) -> diag::Result<void> { return {}; }},
      arm);
  if (!appended) return std::unexpected(std::move(appended.error()));
  AppendActionRun(action, frame, body, can_stop, written_at, described);
  return {};
}

// What one attempt's closure answers where its assertion is evaluated against
// it (LRM 16.14.6): the property's compiled conditions, and the statements
// each outcome selects where the storage starts them -- an expect statement's
// process runs its own -- with where and as what the source writes the
// assertion, which each of those executions is.
struct AttemptCode {
  const hir::PropertySpec* spec = nullptr;
  const CompiledProperty* compiled = nullptr;
  ActionArm pass;
  ActionArm fail;
  source::SpanId written_at;
  ProcedureDescription described;
};

// Keeps what `lower` writes for the Reactive region of the time step `frame`'s
// code runs in, where it runs as an execution of its own (LRM 16.14.1).
auto KeepForReactive(
    ProcessLowerer& action, const WalkFrame& frame,
    const std::function<diag::Result<void>(const WalkFrame&)>& lower)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  ClosureBuilder reactive(unit, frame, support::ClosureKind::kFn);
  RunDeferredBodyOnNoThread(action.Owner(), frame, reactive);
  auto lowered = lower(reactive.Frame());
  if (!lowered) return lowered;
  mir::Builder block = frame.Builder();
  mir::Expr keeper = BuildRegionEffectsCallExpr(
      action.Owner(), block, support::BuiltinFn::kReactiveEffects);
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(BuildEmplacedClosure(
              unit, frame, std::move(keeper), reactive.BuildVoid()))});
  return {};
}

// One item attached to a sequence's match, run where `frame` stands as the
// match ends (LRM 16.10, 16.11): an assignment or an increment of a local
// variable made there, or a subroutine call, what it is passed by value
// evaluated there, kept for the Reactive region of the slot and made there as
// an execution of its own, as an action block's statement is.
auto LowerMatchItemInto(
    ProcessLowerer& action, const WalkFrame& frame, const hir::MatchItem& item,
    source::SpanId written_at, const ProcedureDescription& described)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  const hir::ProceduralBody& body = action.HirBody();
  const auto* call = std::get_if<hir::CallExpr>(
      &hir::IgnoreStaticMemberBase(body.exprs, item.expr).data);
  if (call == nullptr) {
    auto made = LowerExprStmt(
        action, frame, std::nullopt, hir::ExprStmt{.expr = item.expr});
    if (!made) return std::unexpected(std::move(made.error()));
    frame.Builder().AppendStmt(*std::move(made));
    return {};
  }
  std::vector<hir::ExprId> operands;
  for (const std::optional<hir::ExprId>& argument : call->arguments) {
    if (argument.has_value()) operands.push_back(*argument);
  }
  const ArgumentsEvaluatedEarlier arguments{
      .operands = operands, .statement = &frame};
  return KeepForReactive(
      action, frame, [&](const WalkFrame& reactive) -> diag::Result<void> {
        ClosureBuilder execution(
            unit, reactive, ActionClosureKind(item.can_stop));
        auto made = LowerExprStmt(
            action,
            execution.Frame()
                .WithRunsAsFunctionCall(false)
                .WithReadsAsOf(ReadsAsOf::kNow)
                .WithArgumentsEvaluatedEarlier(&arguments),
            std::nullopt, hir::ExprStmt{.expr = item.expr});
        if (!made) return std::unexpected(std::move(made.error()));
        execution.Body().AppendStmt(*std::move(made));
        AppendActionRun(
            action, reactive, execution, item.can_stop, written_at, described);
        return {};
      });
}

// One local variable of the property (LRM 16.10) as an attempt's closure
// reaches it: the variable its code reads and writes, and the cell of the body
// keeping the value each context gives it from one call to the next, a dynamic
// array indexed by the context's number.
struct ContextLocal {
  hir::ProceduralVarId var;
  mir::TypeId type;
  const StaticCellBinding* by_context;
};

// The closure of one attempt, made where `frame` stands: the code of the
// attempt bound to what it was made with, called for each event its storage
// tells it of (`support::AttemptEvent`). A condition the engine asks of
// answers 1 where it holds, read as of the Preponed region of the time step
// (LRM 16.5.1); a disable test answers whether the disable condition holds
// (LRM 16.12); an outcome starts the statement it selects (LRM 16.14.1).
// `saved` is what a procedural assertion saved where its instance was queued
// (LRM 16.14.6.1), read where the source wrote it.
//
// Each thread and each instance of a property declaring local variables holds
// a copy of them of its own, a context the engine numbers (LRM 16.10). The
// body the statement stands in keeps each context's values, by number, as a
// class keeps the state every call of its members shares; the closure holds
// none of it. Before a condition or an action runs, the variables it reads
// take their values in the context the event names, and after an action the
// context keeps those it reads or sets, which hold whatever it wrote.
auto BuildAttemptClosure(
    ProcessLowerer& action, const WalkFrame& frame, const AttemptCode& code,
    std::span<const BoundExpr> saved) -> diag::Result<mir::Expr> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  const mir::TypeId word_type = unit.builtins.machine_word;
  const std::vector<hir::ProceduralVarId>& locals = code.compiled->locals;

  ClosureBuilder closure(unit, frame, support::ClosureKind::kFn);
  // The event, the condition or action it asks of, the context that acts on,
  // and the second context a copy, a comparison or a join names.
  const mir::LocalId event = closure.AddParam(word_type);
  const mir::LocalId asked_param = closure.AddParam(word_type);
  const mir::LocalId context_param = closure.AddParam(word_type);
  const mir::LocalId other_param = closure.AddParam(word_type);
  const WalkFrame body_frame = closure.Frame().WithBoundExprs(saved);
  mir::Builder body = body_frame.Builder();
  const mir::LocalId answer =
      DeclareLocal(body_frame, Word(body, word_type, 0));
  const auto asked = [&](mir::Builder block) {
    return block.ReadLocal(asked_param, word_type);
  };

  std::vector<ContextLocal> context_locals;
  context_locals.reserve(locals.size());
  for (const hir::ProceduralVarId var : locals) {
    auto declared = LowerVarDeclaration(action, body_frame, var);
    if (!declared) return std::unexpected(std::move(declared.error()));
    body.AppendStmt(*std::move(declared));
    context_locals.push_back(
        ContextLocal{
            .var = var,
            .type = action.Owner().TranslateType(
                action.HirBody().procedural_vars.Get(var).type),
            .by_context = &action.PropertyLocalCellOf(var)});
  }
  // The values `local` has in every context, as a place reached from `at`.
  const auto every_context = [&](const WalkFrame& at,
                                 const ContextLocal& local) {
    return AccessPath{
        .owner = at.Builder().Add(BuildStaticStorageAccess(
            unit, at, local.by_context->home, local.by_context->cell_type,
            mir::EnclosingHops{})),
        .descent = {}};
  };
  // The value `local` has in the context the parameter `which` names.
  const auto in_context = [&](const WalkFrame& at, const ContextLocal& local,
                              mir::LocalId which) {
    mir::Builder block = at.Builder();
    const mir::ExprId position = block.Add(
        mir::MakeBuiltinCall(
            unit, block.Body(), support::BuiltinFn::kIntegralFromInt,
            std::nullopt, {block.ReadLocal(which, word_type)},
            mir::PositionType(unit.types)));
    AccessPath path = every_context(at, local);
    path.descent.Append(
        DescentStep{
            .to = StepToElement{.position = position},
            .part_type = local.type});
    return path;
  };
  const auto variable = [&](mir::Builder block, const WalkFrame& at,
                            hir::ProceduralVarId var) {
    return AccessPath{
        .owner = block.Add(LowerProceduralVarRefExpr(action, at, var)),
        .descent = {}};
  };
  const auto store = [&](mir::Builder block, const AccessPath& to,
                         mir::ExprId value) {
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(BuildStoreExpr(unit, block, to, value))});
  };
  // Every variable has a value at the context number `which` names, the
  // engine having just given that number out. The arrays grow to twice the
  // number, so they are made again only as often as the count of contexts
  // live at once doubles, and never shrink, so a body whose contexts have once
  // reached a count makes none of them again.
  const auto make_room = [&](const WalkFrame& at, mir::LocalId which) {
    mir::Builder block = at.Builder();
    const mir::LocalId number = DeclareLocal(
        at,
        block.Add(
            mir::Expr{
                .data =
                    mir::CastExpr{.operand = block.ReadLocal(which, word_type)},
                .type = unit.builtins.machine_int64}));
    for (const ContextLocal& local : context_locals) {
      const mir::TypeId by_context_type = local.by_context->cell_type;
      const mir::ExprId held = ElementCount(
          unit, block, by_context_type, OwnerPlace(every_context(at, local)));
      mir::Block grow;
      const WalkFrame growing_at = at.WithBlock(&grow);
      mir::Builder growing = growing_at.Builder();
      const mir::ExprId twice = mir::BuildMachineIntBinary(
          unit, growing, mir::BinaryOp::kAdd,
          mir::BuildMachineIntBinary(
              unit, growing, mir::BinaryOp::kMul,
              growing.ReadLocal(number, unit.builtins.machine_int64),
              mir::BuildMachineIntLiteral(unit, growing, 2)),
          mir::BuildMachineIntLiteral(unit, growing, 1));
      store(
          growing, every_context(growing_at, local),
          growing.Add(BuildDynamicArrayNew(
              unit, growing, by_context_type, twice,
              PathValue(unit, growing, every_context(growing_at, local)))));
      block.AppendIfThen(
          mir::BuildMachineIntComparison(
              unit, block, mir::BinaryOp::kGreaterEqual,
              block.ReadLocal(number, unit.builtins.machine_int64), held),
          std::move(grow));
    }
  };
  const auto context_local =
      [&](hir::ProceduralVarId var) -> const ContextLocal& {
    const auto local =
        std::ranges::find(context_locals, var, &ContextLocal::var);
    if (local == context_locals.end()) {
      throw InternalError(
          "BuildAttemptClosure: a local variable no context holds");
    }
    return *local;
  };
  // The variables `vars` take their values in the context `which` names.
  const auto take_context = [&](const WalkFrame& at, mir::LocalId which,
                                std::span<const hir::ProceduralVarId> vars) {
    mir::Builder block = at.Builder();
    for (const hir::ProceduralVarId var : vars) {
      const ContextLocal& local = context_local(var);
      store(
          block, variable(block, at, local.var),
          PathValue(unit, block, in_context(at, local, which)));
    }
  };
  // The context `which` names keeps the values of the variables `vars`.
  const auto keep_context = [&](const WalkFrame& at, mir::LocalId which,
                                std::span<const hir::ProceduralVarId> vars) {
    mir::Builder block = at.Builder();
    for (const hir::ProceduralVarId var : vars) {
      const ContextLocal& local = context_local(var);
      store(
          block, in_context(at, local, which),
          PathValue(unit, block, variable(block, at, local.var)));
    }
  };
  const auto answer_one = [&](mir::Builder block) {
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeAssignExpr(
                    unit.builtins, block.LocalPlace(answer, word_type),
                    Word(block, word_type, 1)))});
  };

  // The storage answers a one-tick property by asking the closure for its
  // outcome alone, and any other by asking for each Boolean as its evaluation
  // reaches it, so each closure holds the code of the one way it is asked.
  const bool one_tick = support::IsOneTickProperty(code.compiled->program);
  const ArmBody condition_asked =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    if (one_tick) return block;
    const WalkFrame at = in.WithBlock(&block);
    const auto& conditions = code.compiled->conditions;
    std::vector<ValueArm> arms;
    arms.reserve(conditions.size());
    for (const support::ConditionId condition : conditions.Ids()) {
      arms.push_back(
          ValueArm{
              .values = {condition.value},
              .body = [&, condition](
                          const WalkFrame& arm) -> diag::Result<mir::Block> {
                mir::Block read;
                const WalkFrame sampled =
                    arm.WithBlock(&read).WithReadsAsOf(ReadsAsOf::kPreponed);
                const CompiledCondition& asked_condition =
                    conditions.Get(condition);
                take_context(sampled, context_param, asked_condition.reads);
                auto held =
                    DeclareWhetherHolds(action, sampled, asked_condition.test);
                if (!held) return std::unexpected(std::move(held.error()));
                mir::Builder read_builder = sampled.Builder();
                mir::Block holds;
                answer_one(read_builder.Into(holds));
                read_builder.AppendIfThen(
                    read_builder.ReadLocal(*held, unit.builtins.machine_bool),
                    std::move(holds));
                return read;
              }});
    }
    auto dispatched =
        BuildValueSwitch(at, asked(at.Builder()), arms, std::nullopt);
    if (!dispatched) return std::unexpected(std::move(dispatched.error()));
    at.Builder().AppendStmt(*std::move(dispatched));
    return block;
  };
  const ArmBody disable_test =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    if (!code.spec->disable.has_value()) return block;
    const WalkFrame at = in.WithBlock(&block);
    auto condition = action.LowerExpr(
        action.HirBody().exprs.Get(code.spec->disable->condition), at);
    if (!condition) return std::unexpected(std::move(condition.error()));
    const mir::ExprId holds = ReduceToCondition(
        unit, at.Builder(), at.Builder().Add(*std::move(condition)));
    mir::Block held;
    answer_one(at.Builder().Into(held));
    at.Builder().AppendIfThen(holds, std::move(held));
    return block;
  };
  const auto outcome = [&](const ActionArm& arm) -> ArmBody {
    return [&](const WalkFrame& in) -> diag::Result<mir::Block> {
      mir::Block block;
      auto ran = LowerActionInto(
          action, in.WithBlock(&block), arm, code.written_at, code.described);
      if (!ran) return std::unexpected(std::move(ran.error()));
      return block;
    };
  };
  const ArmBody action_asked =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    const WalkFrame at = in.WithBlock(&block);
    const auto& actions = code.compiled->actions;
    std::vector<ValueArm> arms;
    arms.reserve(actions.size());
    for (const support::ActionId asked_action : actions.Ids()) {
      arms.push_back(
          ValueArm{
              .values = {asked_action.value},
              .body = [&, asked_action](
                          const WalkFrame& arm) -> diag::Result<mir::Block> {
                mir::Block run;
                const WalkFrame sampled =
                    arm.WithBlock(&run).WithReadsAsOf(ReadsAsOf::kPreponed);
                const CompiledAction& asked_run = actions.Get(asked_action);
                // What the action writes is among what it reads or sets.
                std::vector<hir::ProceduralVarId> used;
                std::ranges::set_union(
                    asked_run.reads, asked_run.sets, std::back_inserter(used));
                auto ran = std::visit(
                    Overloaded{
                        // Every actual is read before any formal is set, so
                        // an actual reading a formal reads the value it had.
                        [&](const BindsArguments& bound) -> diag::Result<void> {
                          take_context(sampled, context_param, asked_run.reads);
                          mir::Builder binding = sampled.Builder();
                          std::vector<mir::LocalId> values;
                          values.reserve(bound.arguments.size());
                          for (const hir::LocalArgument& argument :
                               bound.arguments) {
                            auto value = action.LowerExpr(
                                action.HirBody().exprs.Get(argument.actual),
                                sampled);
                            if (!value) {
                              return std::unexpected(std::move(value.error()));
                            }
                            values.push_back(DeclareLocal(
                                sampled, binding.Add(*std::move(value))));
                          }
                          for (std::size_t i = 0; i < values.size(); ++i) {
                            const hir::ProceduralVarId formal =
                                bound.arguments[i].formal;
                            store(
                                binding, variable(binding, sampled, formal),
                                binding.ReadLocal(
                                    values[i],
                                    action.Owner().TranslateType(
                                        action.HirBody()
                                            .procedural_vars.Get(formal)
                                            .type)));
                          }
                          keep_context(sampled, context_param, used);
                          return {};
                        },
                        [&](const RunsItems& items) -> diag::Result<void> {
                          take_context(sampled, context_param, asked_run.reads);
                          for (const hir::MatchItem& item : items.items) {
                            auto item_ran = LowerMatchItemInto(
                                action, sampled, item, code.written_at,
                                code.described);
                            if (!item_ran) return item_ran;
                          }
                          keep_context(sampled, context_param, used);
                          return {};
                        },
                        [&](const JoinsLocals& join) -> diag::Result<void> {
                          mir::Builder joined = sampled.Builder();
                          for (const hir::ProceduralVarId var : join.locals) {
                            const ContextLocal& local = context_local(var);
                            store(
                                joined,
                                in_context(sampled, local, context_param),
                                PathValue(
                                    unit, joined,
                                    in_context(sampled, local, other_param)));
                          }
                          return {};
                        }},
                    asked_run.run);
                if (!ran) return std::unexpected(std::move(ran.error()));
                return run;
              }});
    }
    auto dispatched =
        BuildValueSwitch(at, asked(at.Builder()), arms, std::nullopt);
    if (!dispatched) return std::unexpected(std::move(dispatched.error()));
    at.Builder().AppendStmt(*std::move(dispatched));
    return block;
  };
  // A context starts with each variable at its default (LRM 16.10), which is
  // what each call of the closure starts them at.
  const ArmBody context_start =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    const WalkFrame at = in.WithBlock(&block);
    make_room(at, context_param);
    keep_context(at, context_param, locals);
    return block;
  };
  const ArmBody context_copy =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    const WalkFrame at = in.WithBlock(&block);
    make_room(at, context_param);
    take_context(at, other_param, locals);
    keep_context(at, context_param, locals);
    return block;
  };
  // Two contexts are one where each variable of the set of live ones the
  // engine names holds the same bits in both.
  const ArmBody context_same =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    const WalkFrame at = in.WithBlock(&block);
    const auto& live_sets = code.compiled->live_sets;
    std::vector<ValueArm> arms;
    arms.reserve(live_sets.size());
    for (const support::LiveLocalsId live : live_sets.Ids()) {
      arms.push_back(
          ValueArm{
              .values = {live.value},
              .body = [&,
                       live](const WalkFrame& arm) -> diag::Result<mir::Block> {
                mir::Block compared;
                const WalkFrame within = arm.WithBlock(&compared);
                mir::Builder same = within.Builder();
                const mir::LocalId held =
                    DeclareLocal(within, BuildMachineBool(unit, same, true));
                std::vector<Evaluation> terms;
                const std::vector<hir::ProceduralVarId>& vars =
                    live_sets.Get(live);
                terms.reserve(vars.size());
                for (const hir::ProceduralVarId var : vars) {
                  const ContextLocal* local = &context_local(var);
                  terms.emplace_back(
                      [&, local](
                          const WalkFrame& term) -> diag::Result<mir::ExprId> {
                        mir::Builder b = term.Builder();
                        return BuildBitIdentity(
                            unit, b,
                            PathValue(
                                unit, b,
                                in_context(term, *local, context_param)),
                            PathValue(
                                unit, b,
                                in_context(term, *local, other_param)));
                      });
                }
                auto assigned = AssignAllHoldInOrder(unit, within, held, terms);
                if (!assigned) {
                  return std::unexpected(std::move(assigned.error()));
                }
                mir::Block holds;
                answer_one(same.Into(holds));
                same.AppendIfThen(
                    same.ReadLocal(held, unit.builtins.machine_bool),
                    std::move(holds));
                return compared;
              }});
    }
    auto dispatched =
        BuildValueSwitch(at, asked(at.Builder()), arms, std::nullopt);
    if (!dispatched) return std::unexpected(std::move(dispatched.error()));
    at.Builder().AppendStmt(*std::move(dispatched));
    return block;
  };
  // A failure leaves the answer at 0, which is `kFails`.
  const ArmBody one_tick_outcome =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    if (!one_tick) return block;
    const WalkFrame at = in.WithBlock(&block);
    OneTickTest test(action, *code.compiled);
    auto settled = test.Property(at, code.compiled->program.root);
    if (!settled) return std::unexpected(std::move(settled.error()));
    mir::Builder builder = at.Builder();
    const auto answer_is = [&](mir::Builder in_block,
                               support::OneTickOutcome outcome) {
      in_block.AppendStmt(
          mir::ExprStmt{
              .expr = in_block.Add(
                  mir::MakeAssignExpr(
                      unit.builtins, in_block.LocalPlace(answer, word_type),
                      Word(
                          in_block, word_type,
                          static_cast<std::uint64_t>(outcome))))});
    };
    mir::Block holds;
    mir::Builder holding = builder.Into(holds);
    mir::Block nonvacuously;
    answer_is(
        holding.Into(nonvacuously),
        support::OneTickOutcome::kHoldsNonvacuously);
    mir::Block vacuously;
    answer_is(
        holding.Into(vacuously), support::OneTickOutcome::kHoldsVacuously);
    holding.AppendStmt(
        mir::IfStmt{
            .condition = holding.ReadLocal(
                settled->nonvacuous, unit.builtins.machine_bool),
            .then_scope = holding.AddScope(std::move(nonvacuously)),
            .else_scope = holding.AddScope(std::move(vacuously))});
    builder.AppendIfThen(
        builder.ReadLocal(settled->holds, unit.builtins.machine_bool),
        std::move(holds));
    return block;
  };
  // What each event the storage calls the closure for runs.
  const auto body_for = [&](support::AttemptEvent called) -> ArmBody {
    switch (called) {
      case support::AttemptEvent::kOneTickOutcome:
        return one_tick_outcome;
      case support::AttemptEvent::kDisableTest:
        return disable_test;
      case support::AttemptEvent::kSucceeded:
        return outcome(code.pass);
      case support::AttemptEvent::kFailed:
        return outcome(code.fail);
      case support::AttemptEvent::kCondition:
        return condition_asked;
      case support::AttemptEvent::kAction:
        return action_asked;
      case support::AttemptEvent::kContextStart:
        return context_start;
      case support::AttemptEvent::kContextCopy:
        return context_copy;
      case support::AttemptEvent::kContextSame:
        return context_same;
    }
    throw InternalError("BuildAttemptClosure: unknown support::AttemptEvent");
  };
  std::vector<ValueArm> arms;
  for (const support::AttemptEvent called :
       {support::AttemptEvent::kDisableTest, support::AttemptEvent::kSucceeded,
        support::AttemptEvent::kFailed, support::AttemptEvent::kCondition,
        support::AttemptEvent::kAction, support::AttemptEvent::kContextStart,
        support::AttemptEvent::kContextCopy,
        support::AttemptEvent::kContextSame,
        support::AttemptEvent::kOneTickOutcome}) {
    arms.push_back(
        ValueArm{
            .values = {static_cast<std::int64_t>(called)},
            .body = body_for(called)});
  }
  auto dispatched = BuildValueSwitch(
      body_frame, body.ReadLocal(event, word_type), arms, std::nullopt);
  if (!dispatched) return std::unexpected(std::move(dispatched.error()));
  body.AppendStmt(*std::move(dispatched));
  return closure.Build(body.ReadLocal(answer, word_type));
}

// An attempt of `code` becoming due (LRM 16.14.6), as a statement of
// `frame`'s block: its closure, reading `saved`, made in the attempts, which
// open it now or at the next tick of its leading clock.
auto AppendAttemptBecomingDue(
    ProcessLowerer& action, const WalkFrame& frame, const AttemptCode& code,
    std::span<const BoundExpr> saved, const StaticCellBinding& attempts)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  auto made = BuildAttemptClosure(action, frame, code, saved);
  if (!made) return std::unexpected(std::move(made.error()));
  mir::Builder block = frame.Builder();
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(BuildEmplacedClosure(
              unit, frame,
              BuildStaticStorageAddress(unit, block, frame, attempts),
              *std::move(made)))});
  return {};
}

// What the conditions an attempt tests between its ticks read: the disable
// condition, which LRM 16.12 tests at any time between the start of an attempt
// and its end, and each asynchronous abort condition, which LRM 16.12.14 tests
// at every time step. Neither is made of ticks, so what they read is watched
// for change rather than read at the clock: a reset that rises and falls
// between two ticks is low at every tick an attempt reads, and still preempts
// every attempt it spans.
auto ReadBetweenTicks(
    const hir::PropertySpec& spec,
    std::span<const hir::StaticPrefix> abort_sensitivity)
    -> std::vector<hir::StaticPrefix> {
  std::vector<hir::StaticPrefix> read;
  if (spec.disable.has_value()) {
    std::ranges::copy(spec.disable->sensitivity, std::back_inserter(read));
  }
  std::ranges::copy(abort_sensitivity, std::back_inserter(read));
  return read;
}

// The process watching what the conditions an attempt tests between its ticks
// read. An attempt's closure tests the disable condition, since it may read
// what the attempt saved; an abort condition is read from sampled values (LRM
// 16.12.14), so a change is first seen at the next time step.
auto LowerBetweenTicksWatcher(
    ProcessLowerer& action, const WalkFrame& ctor_frame,
    const StaticCellBinding& attempts, const hir::PropertySpec& spec,
    std::span<const hir::StaticPrefix> abort_sensitivity,
    std::span<const hir::ExprId> saved) -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  const mir::TypeId void_type = unit.builtins.void_type;

  mir::CallableCode code = mir::CallableCode::Defined(ctor_frame.span);
  CallableBindings bindings(unit, code);
  const mir::LocalId self_id = bindings.Declare(
      ReceiverOrigin{}, ctor_frame.current_class.cls->self_pointer_type);

  mir::Block body_block;
  const WalkFrame body_frame =
      ctor_frame.WithBindings(&bindings).WithBlock(&body_block);
  mir::Builder body_block_builder = body_frame.Builder();
  // An attempt reads its own saved copy of each variable it saved (LRM
  // 16.14.6.1), so a later change to the variable reaches no attempt; only the
  // rest of what the conditions read is watched.
  std::vector<hir::StaticPrefix> watched;
  for (const hir::StaticPrefix& static_prefix :
       ReadBetweenTicks(spec, abort_sensitivity)) {
    const auto* var = std::get_if<hir::ProceduralVarRef>(&static_prefix.cell);
    const bool is_saved =
        var != nullptr && std::ranges::any_of(saved, [&](hir::ExprId id) {
          return ProceduralVarRead(action.HirBody().exprs.Get(id)) == var->var;
        });
    if (!is_saved) watched.push_back(static_prefix);
  }
  auto waited =
      BuildValueChangeWaitStmt(body_block_builder, body_frame, action, watched);
  if (!waited) return std::unexpected(std::move(waited.error()));
  body_block_builder.AppendStmt(*std::move(waited));
  const auto tell = [&](support::BuiltinFn told) {
    body_block_builder.AppendStmt(
        mir::ExprStmt{
            .expr = body_block_builder.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target = told,
                        .receiver = AttemptsAt(
                            unit, body_frame, attempts)(body_block_builder)},
                    {}, void_type))});
  };
  if (spec.disable.has_value()) {
    tell(support::BuiltinFn::kEvaluationAttemptsTestDisable);
  }
  if (!abort_sensitivity.empty()) {
    tell(support::BuiltinFn::kEvaluationAttemptsAbortConditionChanged);
  }

  mir::Builder entry_builder(code.Body(), body_frame.span);
  const mir::BlockId body_scope_id =
      entry_builder.AddScope(std::move(body_block));
  entry_builder.AppendStmt(
      mir::ForStmt{
          .init = {},
          .condition = std::nullopt,
          .step = {},
          .scope = body_scope_id});
  entry_builder.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  code.params = {self_id};
  code.result_type = unit.builtins.coroutine_void;
  return code;
}

// The function deciding a static assertion of `code` at one tick of its clock,
// where every attempt ends at the tick it begins: nothing of an attempt is
// left once the answer is known, so it is a test and the statement the answer
// selects, as an immediate assertion's is. An attempt begins where the
// assertion's control allows checking, and its statement runs where the
// control, as it stood then, allows the outcome one (LRM 20.11). The disable
// condition is tested as it is now (LRM 16.12), which is the whole of the time
// between the attempt's start and its end.
auto LowerOneTickCheck(
    ProcessLowerer& action, const WalkFrame& ctor_frame,
    hir::ControlledAssertionId control, const AttemptCode& code)
    -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  const mir::TypeId bool_type = unit.builtins.machine_bool;
  mir::CallableCode check = mir::CallableCode::Defined(ctor_frame.span);
  CallableBindings bindings(unit, check);
  check.params = {bindings.Declare(
      ReceiverOrigin{}, ctor_frame.current_class.cls->self_pointer_type)};
  check.result_type = unit.builtins.void_type;
  const WalkFrame frame =
      ctor_frame.WithBindings(&bindings).WithBlock(&check.Body());
  mir::Builder block = frame.Builder();
  const auto return_where = [&](mir::ExprId condition) {
    mir::Block ends;
    block.Into(ends).AppendStmt(mir::ReturnStmt{.value = std::nullopt});
    block.AppendIfThen(condition, std::move(ends));
  };

  const mir::LocalId allowed = ReadAllowed(action, frame, control);
  return_where(BuildConditionNot(
      unit, block, Allows(unit, block, allowed, support::kAssertionChecks)));
  if (code.spec->disable.has_value()) {
    auto disabled = action.LowerExpr(
        action.HirBody().exprs.Get(code.spec->disable->condition), frame);
    if (!disabled) return std::unexpected(std::move(disabled.error()));
    return_where(
        ReduceToCondition(unit, block, block.Add(*std::move(disabled))));
  }
  auto answer = OneTickTest(action, *code.compiled)
                    .Property(frame, code.compiled->program.root);
  if (!answer) return std::unexpected(std::move(answer.error()));

  const auto run_where = [&](mir::ExprId selected,
                             const ActionArm& arm) -> diag::Result<void> {
    mir::Block runs;
    auto kept = KeepForReactive(
        action, frame.WithBlock(&runs), [&](const WalkFrame& reactive) {
          return LowerActionInto(
              action, reactive, arm, code.written_at, code.described);
        });
    if (!kept) return kept;
    block.AppendIfThen(selected, std::move(runs));
    return {};
  };
  if (Acts(code.fail)) {
    const std::array fails{
        BuildConditionNot(
            unit, block, block.ReadLocal(answer->holds, bool_type)),
        Allows(unit, block, allowed, support::kAssertionFails)};
    auto kept = run_where(AllHold(unit, block, fails), code.fail);
    if (!kept) return std::unexpected(std::move(kept.error()));
  }
  if (Acts(code.pass)) {
    const std::array nonvacuously{
        block.ReadLocal(answer->nonvacuous, bool_type),
        Allows(unit, block, allowed, support::kAssertionPassesNonvacuously)};
    const std::array vacuously{
        BuildConditionNot(
            unit, block, block.ReadLocal(answer->nonvacuous, bool_type)),
        Allows(unit, block, allowed, support::kAssertionPassesVacuously)};
    const std::array either{
        AllHold(unit, block, nonvacuously), AllHold(unit, block, vacuously)};
    const std::array passes{
        block.ReadLocal(answer->holds, bool_type),
        AnyHolds(unit, block, either)};
    auto kept = run_where(AllHold(unit, block, passes), code.pass);
    if (!kept) return std::unexpected(std::move(kept.error()));
  }
  block.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  return check;
}

// LRM 16.14.6.1: what a procedural concurrent assertion saves where its
// statement is reached -- each read of an automatic variable of the procedure
// that its property, its disable condition or its action block makes, and
// each constant cast in any of them, as the value it makes rather than the
// variables under it. The attempt reads them as they were, every tick and in
// its action block, as a lambda's by-value captures are read.
//
// What it saves of is each automatic variable the scopes around the statement
// declare, from the body's root down to the scope declaring the statement's
// control, which is where the statement stands. A variable its action block
// declares lies in a scope below that and is its own.
auto SavedOperands(
    const ProcessLowerer& process, const hir::ConcurrentAssertion& assertion)
    -> std::vector<hir::ExprId> {
  const hir::ProceduralBody& body = process.HirBody();
  const AssertionDispositions dispositions = DispositionsOf(assertion);
  const auto& control = std::get<AssertionControlCell>(
      process.ControlCellOf(dispositions.control).of);
  const auto& scopes =
      process.EnclosingScopeLowerer().HirScope().procedural_scopes;
  std::vector<hir::ProceduralVarId> around;
  for (const hir::ProceduralScopeId id : control.within) {
    std::ranges::copy(scopes.Get(id).declarations, std::back_inserter(around));
  }
  std::vector<hir::ExprId> saved;
  const std::function<bool(hir::ExprId)> visit = [&](hir::ExprId id) {
    if (const auto* conversion =
            std::get_if<hir::ConversionExpr>(&body.exprs.Get(id).data);
        conversion != nullptr && IsConstCast(conversion->kind)) {
      saved.push_back(id);
      return false;
    }
    const std::optional<hir::ProceduralVarId> var =
        ProceduralVarRead(body.exprs.Get(id));
    if (var.has_value() && std::ranges::find(around, *var) != around.end()) {
      saved.push_back(id);
      return false;
    }
    return true;
  };
  const OperandWalk walk{.body = &body, .visit = &visit};
  walk.Evaluated().ThroughProperty(dispositions.spec->body);
  if (dispositions.spec->disable.has_value()) {
    walk(dispositions.spec->disable->condition);
  }
  for (const std::optional<hir::ActionStatement>& arm :
       {dispositions.pass_stmt, dispositions.fail_stmt}) {
    if (arm.has_value()) WalkStmt(walk, arm->stmt);
  }
  return saved;
}

// What every lowering of one assertion statement reads of it: the property
// compiled, and what a procedural one saves.
struct AnalyzedAssertion {
  AssertionDispositions dispositions;
  std::vector<hir::ExprId> saved;
  CompiledProperty compiled;
};

auto AnalyzeAssertion(
    const hir::ProceduralBody& body, const hir::ConcurrentAssertion& assertion,
    std::vector<hir::ExprId> saved) -> AnalyzedAssertion {
  const AssertionDispositions dispositions = DispositionsOf(assertion);
  CompiledProperty compiled = CompileProperty(body, *dispositions.spec, saved);
  return AnalyzedAssertion{
      .dispositions = dispositions,
      .saved = std::move(saved),
      .compiled = std::move(compiled)};
}

// The same for an assertion a procedure holds as a statement, which saves what
// it reads of the procedure's automatics and its constant casts (LRM
// 16.14.6.1). It is a function of the statement alone, so the scope's
// machinery and the statement, which each ask, are given one answer.
auto AnalyzeProceduralAssertion(
    const ProcessLowerer& process, const hir::ConcurrentAssertion& assertion)
    -> AnalyzedAssertion {
  return AnalyzeAssertion(
      process.HirBody(), assertion, SavedOperands(process, assertion));
}

// The code of each attempt of an assertion, which starts the statement its
// outcome selects.
auto AssertionAttemptCode(
    const hir::ProceduralBody& body, const AnalyzedAssertion& analyzed,
    source::SpanId written_at) -> AttemptCode {
  return AttemptCode{
      .spec = analyzed.dispositions.spec,
      .compiled = &analyzed.compiled,
      .pass = PassArmOf(body, analyzed.dispositions),
      .fail = FailArmOf(body, analyzed.dispositions),
      .written_at = written_at,
      .described = DescriptionOf(
          body.controlled_assertions.Get(analyzed.dispositions.control))};
}

// Fills the storage `attempts` of an assertion in the block of
// `activate_frame`, the code the design activates by: the property's program,
// the assertion's control, which outcomes run a statement, and the numbering
// of its local variable contexts. A static assertion saves nothing, so every
// attempt it begins asks one closure, of `begun_at_each_tick`, which the
// storage is handed here and which reports from the scope the frame names.
auto InstallAttempts(
    ProcessLowerer& action, const WalkFrame& activate_frame,
    const AnalyzedAssertion& analyzed, const StaticCellBinding& attempts,
    const std::optional<AttemptCode>& begun_at_each_tick)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  mir::Builder block = activate_frame.Builder();
  const AssertionDispositions& dispositions = analyzed.dispositions;
  std::uint64_t acting_outcomes = 0;
  if (Acts(PassArmOf(action.HirBody(), dispositions))) {
    acting_outcomes |= support::kAssertionPasses;
  }
  if (Acts(FailArmOf(action.HirBody(), dispositions))) {
    acting_outcomes |= support::kAssertionFails;
  }
  const auto call = [&](support::BuiltinFn entry,
                        std::vector<mir::ExprId> arguments) {
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target = entry,
                        .receiver =
                            AttemptsAt(unit, activate_frame, attempts)(block)},
                    std::move(arguments), unit.builtins.void_type))});
  };
  const auto address_of = [&](const StaticCellBinding& cell) {
    return block.Add(
        BuildStaticStorageAddress(unit, block, activate_frame, cell));
  };
  call(
      support::BuiltinFn::kEvaluationAttemptsInstall,
      {block.Add(BuildCurrentRuntimeCallExpr(unit)),
       MachineIntArray(
           unit, block,
           support::EncodePropertyProgram(analyzed.compiled.program)),
       address_of(action.ControlCellOf(dispositions.control)),
       Word(block, unit.builtins.machine_word, acting_outcomes),
       address_of(action.ContextsCell())});
  if (begun_at_each_tick.has_value()) {
    auto made =
        BuildAttemptClosure(action, activate_frame, *begun_at_each_tick, {});
    if (!made) return std::unexpected(std::move(made.error()));
    call(
        support::BuiltinFn::kEvaluationAttemptsBind,
        {BuildKeptClosure(unit, block, *std::move(made))});
  }
  return {};
}

// Has the attempts of one assertion advanced, from the body its expressions
// are written in: at each tick of each clock its property reads, the leading
// one first, in that clock's process among `processes` (LRM 16.5); and, where
// the source wrote `disable iff` or an asynchronous abort, by a process
// watching what those conditions read, which is the answer. The storage the
// attempts lie in is filled as the design activates. The watching process
// stands in the scope `ctor_frame` names.
auto AdvanceAttempts(
    ProcessLowerer& action, const WalkFrame& ctor_frame,
    const WalkFrame& activate_frame, ClockingEventProcesses& processes,
    const AnalyzedAssertion& analyzed,
    const std::optional<AttemptCode>& begun_at_each_tick)
    -> diag::Result<std::optional<mir::CallableCode>> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  const AssertionDispositions& dispositions = analyzed.dispositions;
  const StaticCellBinding& attempts =
      action.AttemptsCellOf(dispositions.control);
  auto installed = InstallAttempts(
      action, activate_frame, analyzed, attempts, begun_at_each_tick);
  if (!installed) return std::unexpected(std::move(installed.error()));

  std::uint32_t number = support::kLeadingClock.value;
  for (const hir::AssertionClockId clock : analyzed.compiled.clocks) {
    auto tick_or =
        processes.AtTick(action, dispositions.spec->clocks.Get(clock));
    if (!tick_or) return std::unexpected(std::move(tick_or.error()));
    const WalkFrame tick = tick_or->WithSpan(ctor_frame.span);
    mir::Builder block = tick.Builder();
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target = support::BuiltinFn::kEvaluationAttemptsTick,
                        .receiver = AttemptsAt(unit, tick, attempts)(block)},
                    {Word(block, unit.builtins.machine_word, number)},
                    unit.builtins.void_type))});
    ++number;
  }

  if (!dispositions.spec->disable.has_value() &&
      analyzed.compiled.abort_sensitivity.empty()) {
    return std::nullopt;
  }
  return LowerBetweenTicksWatcher(
      action, ctor_frame, attempts, *dispositions.spec,
      analyzed.compiled.abort_sensitivity, analyzed.saved);
}

// Has a static assertion of `code`, whose every attempt ends at the tick it
// begins, decided at each tick of its one clock, in that clock's process among
// `processes`. A function of its own holds the check, so the process stays as
// small as the count of its assertions however large each one is.
auto CheckAtEachTick(
    ProcessLowerer& action, const WalkFrame& ctor_frame,
    ClockingEventProcesses& processes, const AnalyzedAssertion& analyzed,
    const AttemptCode& code) -> diag::Result<void> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  auto check = LowerOneTickCheck(
      action, ctor_frame, analyzed.dispositions.control, code);
  if (!check) return std::unexpected(std::move(check.error()));
  auto tick_or = processes.AtTick(
      action, code.spec->clocks.Get(analyzed.compiled.clocks.front()));
  if (!tick_or) return std::unexpected(std::move(tick_or.error()));
  const WalkFrame tick = tick_or->WithSpan(ctor_frame.span);
  tick.Builder().AppendStmt(
      mir::ExprStmt{
          .expr = BuildOwnCallExpr(
              unit, tick,
              unit.AddClassCallable(
                  ctor_frame.current_class.id, std::nullopt, *std::move(check)),
              unit.builtins.void_type)});
  return {};
}

}  // namespace

auto LowerConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& activate_frame, ClockingEventProcesses& processes,
    const StorageBringUp& bring_up, const DeclaredScopes& scopes,
    const StaticCellBindings& statics, const hir::ConcurrentAssertionDecl& decl)
    -> diag::Result<std::optional<mir::CallableCode>> {
  const diag::FailureContext at(decl.span);
  ProcessLowerer action(
      lowerer.Owner(), &lowerer, decl.action, std::nullopt, ctor_frame, scopes,
      statics);
  // A static assertion is the statement reached at every tick of its leading
  // clock (LRM 16.14.5), and saves nothing, since nothing it reads is
  // automatic and it is queued nowhere.
  const AnalyzedAssertion analyzed =
      AnalyzeAssertion(decl.action, decl.assertion, {});
  // The statement stands in the block its label makes (LRM 9.3.5), so what it
  // reports and prints names that block (LRM 20.10, 21.2.1.5).
  const hir::FixedName& stands_in =
      action.Scopes().Get(decl.standing_scope).name;
  const WalkFrame standing = ctor_frame.WithScopeName(stands_in);
  const AttemptCode code =
      AssertionAttemptCode(decl.action, analyzed, decl.span);
  for (const StaticCellBinding& binding : statics) {
    BringUpStaticCell(action, decl.action, bring_up, binding);
  }
  const bool keeps_attempts =
      std::ranges::any_of(statics, [](const StaticCellBinding& binding) {
        return std::holds_alternative<ConcurrentAttemptsCell>(binding.of);
      });
  if (keeps_attempts) {
    return AdvanceAttempts(
        action, standing, activate_frame.WithScopeName(stands_in), processes,
        analyzed, code);
  }
  auto checked = CheckAtEachTick(action, standing, processes, analyzed, code);
  if (!checked) return std::unexpected(std::move(checked.error()));
  return std::nullopt;
}

auto LowerProceduralConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& activate_frame, ClockingEventProcesses& processes,
    const DeclaredScopes& scopes, const StaticCellBindings& statics,
    const hir::ProceduralBody& body, const hir::ConcurrentAssertion& assertion)
    -> diag::Result<std::optional<mir::CallableCode>> {
  ProcessLowerer action(
      lowerer.Owner(), &lowerer, body, std::nullopt, ctor_frame, scopes,
      statics);
  const AnalyzedAssertion analyzed =
      AnalyzeProceduralAssertion(action, assertion);
  return AdvanceAttempts(
      action, action.InRootScope(ctor_frame), activate_frame, processes,
      analyzed, std::nullopt);
}

auto LowerExpectStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ExpectStmt& expect, source::SpanId span)
    -> diag::Result<mir::Stmt> {
  mir::CompilationUnit& unit = process.Owner().Unit();
  const mir::TypeId word_type = unit.builtins.machine_word;
  // An expect reads the process's automatic variables at their values as of
  // the Observed region (LRM 16.5.1, 16.17), so it saves nothing.
  const CompiledProperty compiled =
      CompileProperty(process.HirBody(), expect.spec, {});

  // The wait decides each tick of a clock where it happens, so a clock whose
  // occurrence only the waiting process could decide has nothing to watch it.
  for (const hir::AssertionClockId clock : compiled.clocks) {
    if (!ChangeDecides(
            process.HirBody().exprs, expect.spec.clocks.Get(clock).control)) {
      return diag::Fail(
          span, diag::DiagCode::kUnsupportedStatementForm,
          "an 'expect' whose clocking event calls a function or reads through "
          "a handle is not yet supported");
    }
  }

  // The wait watches the clocks and what the conditions tested between ticks
  // read, and holds the one attempt in an evaluation the statement keeps, so
  // the evaluation is given back as the scope the wait is a local of ends,
  // however the process leaves it (LRM 16.17).
  mir::Block scope;
  const WalkFrame inner = frame.WithBlock(&scope);
  mir::Builder scope_builder = inner.Builder();
  // The leaves of every clock's event, and the number of the clock each is of.
  std::vector<ObservedLeaf> clock_leaves;
  std::vector<std::int64_t> clock_of_leaf;
  std::int64_t number = 0;
  for (const hir::AssertionClockId clock : compiled.clocks) {
    auto leaves =
        BuildEventLeaves(process, inner, expect.spec.clocks.Get(clock).control);
    if (!leaves) return std::unexpected(std::move(leaves.error()));
    std::ranges::move(*leaves, std::back_inserter(clock_leaves));
    clock_of_leaf.resize(clock_leaves.size(), number++);
  }
  auto clocks = BuildTriggerArray(scope_builder, inner, process, clock_leaves);
  if (!clocks) return std::unexpected(std::move(clocks.error()));
  auto between_ticks = BuildTriggerArray(
      scope_builder, inner, process,
      BuildValueChangeLeaves(
          unit, inner, scope_builder,
          ReadBetweenTicks(expect.spec, compiled.abort_sensitivity)));
  if (!between_ticks) return std::unexpected(std::move(between_ticks.error()));
  const mir::TypeId wait_type = mir::WaitBuiltBy(
      unit.types, support::BuiltinFn::kWaitOnPropertyEvaluation);
  const HeldWait wait{
      .local = DeclareLocal(
          inner,
          scope_builder.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kWaitOnPropertyEvaluation},
                  {scope_builder.Add(
                       BuildCurrentRuntimeCallExpr(process.Owner().Unit())),
                   *clocks, MachineIntArray(unit, scope_builder, clock_of_leaf),
                   *between_ticks,
                   scope_builder.Add(BuildStaticStorageAddress(
                       unit, scope_builder, inner,
                       process.EvaluationsCellOf(expect.control))),
                   MachineIntArray(
                       unit, scope_builder,
                       support::EncodePropertyProgram(compiled.program)),
                   scope_builder.Add(BuildStaticStorageAddress(
                       unit, scope_builder, inner,
                       process.ControlCellOf(expect.control))),
                   scope_builder.Add(BuildStaticStorageAddress(
                       unit, scope_builder, inner, process.ContextsCell()))},
                  wait_type))),
      .type = wait_type};

  const mir::TypeId attempts_type =
      mir::LibraryTypeOf(unit.types, support::LibraryDecl::kEvaluationAttempts);
  const mir::TypeId attempts_pointer = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = attempts_type,
          .ownership = mir::PointerOwnership::kBorrowed}});
  // The attempts the wait holds, which stay where they are for as long as the
  // wait does, so they are looked up once.
  const mir::LocalId attempts_held = DeclareLocal(
      inner,
      scope_builder.Add(
          mir::MakeCallExpr(
              mir::Direct{
                  .target = support::BuiltinFn::kAttemptsOf,
                  .receiver = scope_builder.LocalPlace(wait.local, wait.type)},
              {}, attempts_pointer)));
  const ReceiverBuilder attempts = [&unit, attempts_type, attempts_pointer,
                                    attempts_held](mir::Builder block) {
    return block.Deref(
        unit.types, block.ReadLocal(attempts_held, attempts_pointer),
        attempts_type);
  };

  // The attempt's closure is code of this body and reads its frame -- what an
  // automatic variable or a `ref` formal holds when the Observed region
  // evaluates is what the property reads (LRM 16.5.1). It is made in the wait,
  // a local of the frame it reads, so it never runs once what it reads is
  // gone, and its first evaluation is at the next tick of the leading clock
  // (LRM 16.17), which only the wait just made hears.
  auto made = BuildAttemptClosure(
      process, inner,
      AttemptCode{
          .spec = &expect.spec,
          .compiled = &compiled,
          .pass = RunsNothing{},
          .fail = RunsNothing{},
          .written_at = span,
          .described = DescriptionOf(
              process.HirBody().controlled_assertions.Get(expect.control))},
      {});
  if (!made) return std::unexpected(std::move(made.error()));
  scope_builder.AppendStmt(
      mir::ExprStmt{
          .expr = scope_builder.Add(BuildEmplacedClosure(
              unit, inner,
              mir::MakeAddressOfExpr(
                  scope_builder.LocalPlace(wait.local, wait.type),
                  unit.types.Intern(
                      mir::Type{mir::PointerType{
                          .pointee = wait.type,
                          .ownership = mir::PointerOwnership::kBorrowed,
                          .mutability = support::Mutability::kMutable}})),
              *std::move(made)))});
  scope_builder.AppendStmt(BuildParkStmt(process.Owner(), scope_builder, wait));

  const auto answer_is = [&](mir::Builder block,
                             support::AttemptAnswer answer) {
    const mir::ExprId lhs = block.Add(
        mir::MakeCallExpr(
            mir::Direct{
                .target = support::BuiltinFn::kEvaluationAttemptsAnswer,
                .receiver = attempts(block)},
            {}, word_type));
    const mir::ExprId rhs =
        Word(block, word_type, static_cast<std::uint64_t>(answer));
    return block.Add(
        mir::MakeBinary(
            unit, block.Body(), mir::BinaryOp::kEquality, lhs, rhs,
            unit.builtins.machine_bool));
  };
  auto pass =
      HasRealArm(process.HirBody(), expect.pass_stmt)
          ? LowerStmtIntoChildScope(process, inner, expect.pass_stmt->stmt)
          : diag::Result<mir::Block>{mir::Block{}};
  if (!pass) return std::unexpected(std::move(pass.error()));
  diag::Result<mir::Block> fail = mir::Block{};
  if (!expect.fail_stmt.has_value()) {
    AppendSeverityTaskStmt(
        process.Owner().Unit(), inner.WithBlock(&*fail), support::kErrorReport,
        base::DiagMessage("expect failed"));
  } else if (HasRealArm(process.HirBody(), expect.fail_stmt)) {
    fail = LowerStmtIntoChildScope(process, inner, expect.fail_stmt->stmt);
  }
  if (!fail) return std::unexpected(std::move(fail.error()));
  // The process goes on whatever arm runs, and the arm runs where the control
  // allowed it when the expect began (LRM 20.11).
  mir::Block answered;
  mir::Builder answered_builder = scope_builder.Into(answered);
  answered_builder.AppendStmt(
      mir::IfStmt{
          .condition =
              answer_is(answered_builder, support::AttemptAnswer::kFails),
          .then_scope = answered_builder.AddScope(*std::move(fail)),
          .else_scope = answered_builder.AddScope(*std::move(pass))});
  scope_builder.AppendStmt(
      mir::IfStmt{
          .condition = scope_builder.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target =
                          support::BuiltinFn::kEvaluationAttemptsActionRuns,
                      .receiver = attempts(scope_builder)},
                  {}, unit.builtins.machine_bool)),
          .then_scope = scope_builder.AddScope(std::move(answered)),
          .else_scope = std::nullopt});

  return mir::Stmt{
      .label = std::move(label),
      .data =
          mir::BlockStmt{.scope = frame.Builder().AddScope(std::move(scope))}};
}

auto LowerProceduralConcurrentAssertionStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ConcurrentAssertion& assertion, source::SpanId span)
    -> diag::Result<mir::Stmt> {
  mir::CompilationUnit& unit = process.Owner().Unit();
  const hir::ProceduralBody& body = process.HirBody();
  const AnalyzedAssertion analyzed =
      AnalyzeProceduralAssertion(process, assertion);
  const AssertionDispositions& dispositions = analyzed.dispositions;

  // A pending instance that matures begins an attempt (LRM 16.14.6): its
  // closure, made in the attempts, reading the values saved here.
  mir::Block scope;
  const WalkFrame scope_frame = frame.WithBlock(&scope);
  mir::Builder scope_builder = scope_frame.Builder();
  auto saved = process.SaveValues(analyzed.saved, scope_frame);
  if (!saved) return std::unexpected(std::move(saved.error()));
  ClosureBuilder instance(unit, scope_frame, support::ClosureKind::kFn);
  // It matures in the Observed region, where no process runs it.
  RunDeferredBodyOnNoThread(process.Owner(), scope_frame, instance);
  if (auto due = AppendAttemptBecomingDue(
          process, instance.Frame(), AssertionAttemptCode(body, analyzed, span),
          *saved, process.AttemptsCellOf(dispositions.control));
      !due) {
    return std::unexpected(std::move(due.error()));
  }

  // The control keeps it in the Observed region, on the condition that no
  // flush point, `disable` of its label or of the process, or Kill reaches it
  // first (LRM 16.14.6.2, 16.14.6.4, 20.11).
  mir::Expr keeper = BuildStaticStorageAddress(
      unit, scope_builder, scope_frame,
      process.ControlCellOf(dispositions.control));
  scope_builder.AppendStmt(
      mir::ExprStmt{
          .expr = scope_builder.Add(BuildEmplacedClosure(
              unit, scope_frame, std::move(keeper), instance.BuildVoid()))});

  return mir::Stmt{
      .label = std::move(label),
      .data =
          mir::BlockStmt{.scope = frame.Builder().AddScope(std::move(scope))}};
}

}  // namespace lyra::lowering::hir_to_mir
