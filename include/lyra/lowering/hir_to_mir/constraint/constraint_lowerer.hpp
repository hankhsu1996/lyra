#pragma once

#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/lowering/hir_to_mir/expression/bit_values.hpp"
#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/value_range.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::hir_to_mir {

class ConstraintWriter;
class UnitLowerer;

// A value as a constraint's solver reads it: the term the problem holds for
// it, and the type it has, which says how wide it is and whether an operation
// on it is signed (LRM 18.3).
struct SymbolicValue {
  mir::ExprId term;
  mir::TypeId type;
};

// How a constraint carries out the operations an expression means, beside the
// domain that builds what a program computes: each is a term of the problem,
// so the solver reads an operator as a running program computes it (LRM 18.3).
// A term is a call on the problem, made where `frame` stands, and an operand
// evaluated only where the standard calls for it is a term made in a block of
// its own, as a running program evaluates it (LRM 11.3.5, 18.5.12).
class SymbolicDomain {
 public:
  using Value = SymbolicValue;
  using Operand = SymbolicValue;

  SymbolicDomain(const ConstraintWriter& writer, const WalkFrame& frame)
      : writer_(&writer), frame_(frame) {
  }

  [[nodiscard]] static auto Add(Value value) -> Operand;
  [[nodiscard]] static auto Evaluated(Operand operand) -> mir::ExprId;
  [[nodiscard]] static auto Get(Operand operand) -> Value;
  [[nodiscard]] static auto TypeOf(Operand operand) -> mir::TypeId;

  [[nodiscard]] auto Unary(hir::UnaryOp op, Value operand, mir::TypeId type)
      const -> diag::Result<Value>;
  [[nodiscard]] auto Binary(
      hir::BinaryOp op, Operand lhs, Operand rhs, mir::TypeId type) const
      -> diag::Result<Value>;

  [[nodiscard]] auto Negated(Predicate predicate) const -> Predicate;
  [[nodiscard]] auto Series(std::vector<Predicate> terms) const -> Predicate;
  [[nodiscard]] auto Search(
      SettledBy rule, std::span<const Predicate> terms, mir::TypeId type) const
      -> diag::Result<Value>;
  [[nodiscard]] auto Select(
      std::span<const SelectionArm> arms, const Evaluation& otherwise,
      mir::TypeId type) const -> diag::Result<Value>;

  [[nodiscard]] auto Block(
      const std::function<diag::Result<Operand>(const WalkFrame&)>& steps) const
      -> diag::Result<Value>;
  [[nodiscard]] auto Held(Operand operand) const -> Operand;
  [[nodiscard]] auto Condition(Operand operand) const -> Operand;
  [[nodiscard]] auto Chosen(
      Operand condition, Operand if_true, Operand otherwise) const -> Operand;
  [[nodiscard]] auto AnyOf(
      std::span<const Operand> tests, mir::TypeId type) const -> Operand;
  [[nodiscard]] auto AllOf(
      std::span<const Operand> tests, mir::TypeId type) const -> Operand;

  [[nodiscard]] auto AtType(Operand operand, mir::TypeId type) const
      -> diag::Result<Operand>;
  [[nodiscard]] auto Convert(
      hir::ConversionKind kind, Operand operand, mir::TypeId type,
      source::SpanId span) const -> diag::Result<Value>;
  [[nodiscard]] auto ValueConversion(Operand operand, mir::TypeId type) const
      -> diag::Result<Value>;

  [[nodiscard]] auto JoinBits(std::span<const Operand> parts) const
      -> diag::Result<Operand>;
  [[nodiscard]] auto ReplicateBits(Operand run, mir::TypeId type) const
      -> diag::Result<Value>;
  [[nodiscard]] auto ReversedBlocks(
      Operand stream, std::uint64_t block_bits) const -> Value;
  [[nodiscard]] auto Constant(
      const mir::IntegralConstant& value, mir::TypeId type) const -> Value;
  [[nodiscard]] auto Integer(std::int64_t value) const -> Operand;
  [[nodiscard]] auto CountBits(Operand value, BitValues counted) const
      -> Operand;
  [[nodiscard]] auto AnyUnknown(Operand value) const -> Operand;
  [[nodiscard]] static auto MemberName(Operand value, mir::TypeId enumeration)
      -> Value;
  [[nodiscard]] auto SteppedMember(
      StepDirection step, Operand value, Operand count,
      mir::TypeId enumeration) const -> Value;
  [[nodiscard]] static auto Null(mir::TypeId type) -> diag::Result<Value>;

 private:
  const ConstraintWriter* writer_;
  WalkFrame frame_;
};

// The pass that lowers an expression of a constraint into the terms of the
// problem the call of `randomize()` it belongs to holds. An expression means
// what it means wherever it is written, so every form an operator, a
// concatenation, a pattern, a set membership, a bit vector function or a method
// of an enumeration makes is lowered by the one handler the program's own
// lowering uses, carried out by the symbolic domain (LRM 18.3). A name and a
// select reach their storage by the path the program's lowering gives them;
// what only a constraint reads differently is whether that storage is a
// variable the solver chooses and which positions on the way the call chooses,
// and beside storage, the elements of an array, the bounds of a range a random
// variable decides, the bits a stream joins, and the element a keyed pattern
// writes into a value that has no storage. A value the solver does not hold --
// characters, a handle, an unpacked aggregate -- is computed by the program
// before any operation here reads it, so only integral forms are lowered here.
class ConstraintLowerer {
 public:
  using Domain = SymbolicDomain;

  explicit ConstraintLowerer(const ConstraintWriter& writer)
      : writer_(&writer) {
  }

  [[nodiscard]] auto DomainAt(const WalkFrame& frame) const -> SymbolicDomain {
    return {*writer_, frame};
  }
  // The operand `id` as a term written where `frame` stands. What a constraint
  // reads of storage is its value, so an operand is the same term named.
  [[nodiscard]] auto LowerOperand(hir::ExprId id, WalkFrame frame) const
      -> diag::Result<SymbolicValue>;
  [[nodiscard]] auto LowerNamedOperand(hir::ExprId id, WalkFrame frame) const
      -> diag::Result<SymbolicValue>;
  [[nodiscard]] auto HirExprs() const
      -> const base::Arena<hir::Expr, hir::ExprId>&;
  [[nodiscard]] auto Owner() const -> UnitLowerer&;

 private:
  friend auto ValueRangeBoundsOf(
      const ConstraintLowerer& lowerer, const WalkFrame& frame,
      hir::ExprId range) -> diag::Result<ValueRangeBounds<SymbolicValue>>;
  friend auto AnyElementMatches(
      const ConstraintLowerer& lowerer, const WalkFrame& frame,
      SymbolicValue left, hir::ExprId array) -> diag::Result<SymbolicValue>;
  friend auto ElementsInserted(
      const ConstraintLowerer& lowerer, const WalkFrame& frame,
      std::optional<SymbolicValue> fill, hir::TypeId array_type,
      mir::TypeId result_type,
      std::span<const std::pair<SymbolicValue, SymbolicValue>> inserts)
      -> diag::Result<SymbolicValue>;
  friend auto ExpressionPredicate(
      const ConstraintLowerer& lowerer, hir::ExprId id) -> Predicate;

  const ConstraintWriter* writer_;
};

// An expression read as a condition in a constraint: its term, where the
// solver holds its value, and otherwise the truth the program computes of it,
// after the random variables it reads are chosen (LRM 18.3, 18.5.11).
[[nodiscard]] auto ExpressionPredicate(
    const ConstraintLowerer& lowerer, hir::ExprId id) -> Predicate;

// Clauses joined by `&&&` in a constraint: the series of their expressions as
// conditions (LRM 12.6). A clause that matches a pattern binds the identifiers
// it introduces to parts of the value it matches, which only a body a program
// runs has storage for, so a constraint refuses one.
[[nodiscard]] auto ClauseSeriesPredicate(
    const ConstraintLowerer& lowerer, const WalkFrame& declared_in,
    std::span<const hir::ConditionClause> clauses) -> Predicate;

// What a constraint reads of a set member that the problem decides (LRM
// 11.4.13, 18.3): the bounds of the value range `range`, a range no random
// variable decides evaluated where the constraint is and one a random variable
// decides stated as terms, and whether `left` matches any single value the
// unpacked array `array` holds, each element the problem holds where it is
// stated.
[[nodiscard]] auto ValueRangeBoundsOf(
    const ConstraintLowerer& lowerer, const WalkFrame& frame, hir::ExprId range)
    -> diag::Result<ValueRangeBounds<SymbolicValue>>;
[[nodiscard]] auto AnyElementMatches(
    const ConstraintLowerer& lowerer, const WalkFrame& frame,
    SymbolicValue left, hir::ExprId array) -> diag::Result<SymbolicValue>;

// The packed array of `result_type` a keyed pattern makes in a constraint (LRM
// 10.9.1, 18.3): `fill`, or zero where the pattern wrote no default, with each
// insert's element written over the element its index names, in order. The
// array's elements are numbered as `array_type` declares them.
[[nodiscard]] auto ElementsInserted(
    const ConstraintLowerer& lowerer, const WalkFrame& frame,
    std::optional<SymbolicValue> fill, hir::TypeId array_type,
    mir::TypeId result_type,
    std::span<const std::pair<SymbolicValue, SymbolicValue>> inserts)
    -> diag::Result<SymbolicValue>;

// Where an evaluation a constraint has the program carry out before the solve
// keeps the error it met (LRM 18.5.12): whether it met one, and that error's
// term, each held in a local of the body where the evaluation began.
struct EvaluationFailure {
  mir::LocalId failed;
  mir::LocalId error;
};

// How a value a constraint has the program compute before the solve is carried
// out: every operation as the program carries it out, except that an
// evaluation may meet an error, which a search through `&&` or `||` decides as
// Figure 18-3 does (LRM 18.5.12). An operand that met one decides nothing, and
// one that decides the search decides it whatever error another met. A
// selection evaluates nothing past a predicate that met one, which leaves the
// selection that error. An operand that met an error holds its type's default,
// which every other operation reads harmlessly, so only the search and the
// selection have anything of their own to decide.
class GuardedDomain : public ConcreteDomain {
 public:
  GuardedDomain(
      const ConstraintWriter& writer, const mir::CompilationUnit& unit,
      const WalkFrame& frame, EvaluationFailure failure)
      : ConcreteDomain(unit, frame), writer_(&writer), failure_(failure) {
  }

  [[nodiscard]] auto Search(
      SettledBy rule, std::span<const Predicate> terms, mir::TypeId type) const
      -> diag::Result<Value>;
  [[nodiscard]] auto Select(
      std::span<const SelectionArm> arms, const Evaluation& otherwise,
      mir::TypeId type) const -> diag::Result<Value>;

 private:
  const ConstraintWriter* writer_;
  EvaluationFailure failure_;
};

// The pass that evaluates a value a constraint has the program compute before
// the solve (LRM 18.5.11, 18.5.12), where reading a member or calling a method
// through a handle that names no object (LRM 8.4), and reading a member of a
// tagged union whose tag names another (LRM 11.9), is an error the evaluation
// meets rather than a failure of the run. An expression that can meet no such
// error is the program's own; an operator is the shared handler carried out by
// the guarded domain; any other form has its operands evaluated here first,
// and is evaluated itself only where none of them met an error.
class GuardedLowerer {
 public:
  using Domain = GuardedDomain;

  GuardedLowerer(const ConstraintWriter& writer, EvaluationFailure failure)
      : writer_(&writer), failure_(failure) {
  }

  [[nodiscard]] auto DomainAt(const WalkFrame& frame) const -> GuardedDomain;
  [[nodiscard]] auto LowerOperand(hir::ExprId id, WalkFrame frame) const
      -> diag::Result<mir::Expr>;
  [[nodiscard]] auto LowerNamedOperand(hir::ExprId id, WalkFrame frame) const
      -> diag::Result<mir::Expr>;
  [[nodiscard]] auto HirExprs() const
      -> const base::Arena<hir::Expr, hir::ExprId>&;
  [[nodiscard]] auto Owner() const -> UnitLowerer&;

 private:
  friend auto ExpressionPredicate(const GuardedLowerer& lowerer, hir::ExprId id)
      -> Predicate;

  const ConstraintWriter* writer_;
  EvaluationFailure failure_;
};

// An expression read as a condition in a value computed before the solve: its
// own value, evaluated as the guarded pass evaluates it.
[[nodiscard]] auto ExpressionPredicate(
    const GuardedLowerer& lowerer, hir::ExprId id) -> Predicate;

// Clauses joined by `&&&` in such a value: the series of their expressions. A
// clause that matches a pattern is refused there, as in the constraint around
// it.
[[nodiscard]] auto ClauseSeriesPredicate(
    const GuardedLowerer& lowerer, const WalkFrame& declared_in,
    std::span<const hir::ConditionClause> clauses) -> Predicate;

}  // namespace lyra::lowering::hir_to_mir
