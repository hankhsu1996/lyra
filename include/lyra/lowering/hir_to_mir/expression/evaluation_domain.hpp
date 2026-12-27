#pragma once

#include <cstdint>
#include <functional>
#include <span>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/lowering/hir_to_mir/expression/bit_values.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::hir_to_mir {

// Which way a step through an enumeration's members goes.
enum class StepDirection : std::uint8_t { kNext, kPrev };

// How the operations an expression means are carried out, once the expression
// lowering has decided which they are, as LLVM's `IRBuilder` hands each
// instruction to its folder before it emits one: the lowering of a form states
// its operations and the order its operands are evaluated in, once, and a
// domain realizes each. This one builds what a program computes when it runs.
//
// A value is the expression built for it, not yet added, so an operation that
// leaves its operand as it is answers with the operand itself. An operand is a
// value added to the block where it is evaluated, as it stands, a place or a
// value: an operation that compares a structure borrows the place, and every
// other reads it.
class ConcreteDomain {
 public:
  using Value = mir::Expr;
  using Operand = mir::ExprId;

  ConcreteDomain(const mir::CompilationUnit& unit, const WalkFrame& frame)
      : unit_(&unit), frame_(frame) {
  }

  [[nodiscard]] auto Add(Value value) const -> Operand;
  // The expression an evaluation hands on for `operand`.
  [[nodiscard]] static auto Evaluated(Operand operand) -> mir::ExprId;
  // `operand` as the value of the expression it was evaluated for.
  [[nodiscard]] auto Get(Operand operand) const -> Value;
  [[nodiscard]] auto TypeOf(Operand operand) const -> mir::TypeId;

  // A source unary operator (LRM 11.4.3, 11.4.7, 11.4.8, 11.4.9).
  [[nodiscard]] auto Unary(hir::UnaryOp op, Value operand, mir::TypeId type)
      const -> diag::Result<Value>;
  // A source binary operator over two operands that are both evaluated.
  [[nodiscard]] auto Binary(
      hir::BinaryOp op, Operand lhs, Operand rhs, mir::TypeId type) const
      -> diag::Result<Value>;

  // The predicate true where `predicate` is false (LRM 11.4.7), and the
  // series of `terms` joined by `&&&` (LRM 12.6.2).
  [[nodiscard]] auto Negated(Predicate predicate) const -> Predicate;
  [[nodiscard]] auto Series(std::vector<Predicate> terms) const -> Predicate;
  // The search `&&`, `||` and `->` make through their operands, and the
  // selection `?:` makes among its arms, each operand evaluated only where the
  // standard calls for it (LRM 11.3.5, 11.4.7, 11.4.11).
  [[nodiscard]] auto Search(
      SettledBy rule, std::span<const Predicate> terms, mir::TypeId type) const
      -> diag::Result<Value>;
  [[nodiscard]] auto Select(
      std::span<const SelectionArm> arms, const Evaluation& otherwise,
      mir::TypeId type) const -> diag::Result<Value>;

  // The value an expression made of steps of its own yields, where `steps`
  // states them through the frame it is handed and answers with the last: what
  // a step declares ends with the steps, as in a C++ statement expression or a
  // Rust block.
  [[nodiscard]] auto Block(
      const std::function<diag::Result<Operand>(const WalkFrame&)>& steps) const
      -> diag::Result<Value>;
  // `operand` evaluated once, here, for each later use to read.
  [[nodiscard]] auto Held(Operand operand) const -> Operand;
  // Whether `operand` is true, as a condition: false where it is unknown (LRM
  // 12.4).
  [[nodiscard]] auto Condition(Operand operand) const -> Operand;
  // `if_true` where the condition `condition` holds and `otherwise` where it
  // does not, both already evaluated and of one type.
  [[nodiscard]] auto Chosen(
      Operand condition, Operand if_true, Operand otherwise) const -> Operand;
  // The answers `tests`, each already evaluated, joined by `||` or by `&&`
  // (LRM 11.4.7), the operator's identity where there are none.
  [[nodiscard]] auto AnyOf(
      std::span<const Operand> tests, mir::TypeId type) const -> Operand;
  [[nodiscard]] auto AllOf(
      std::span<const Operand> tests, mir::TypeId type) const -> Operand;

  // `operand` at `type`: itself where it is of `type`, and its value converted
  // otherwise.
  [[nodiscard]] auto AtType(Operand operand, mir::TypeId type) const
      -> diag::Result<Operand>;
  // `null` taken as a value of `type` (LRM 6.14, 8.4).
  [[nodiscard]] static auto Null(mir::TypeId type) -> diag::Result<Value>;
  // The conversion of `kind` of `operand` to `type` (LRM 6.24, 11.8.2).
  [[nodiscard]] auto Convert(
      hir::ConversionKind kind, Operand operand, mir::TypeId type,
      source::SpanId span) const -> diag::Result<Value>;
  // `operand` converted to `type` as an assignment converts it (LRM 10.7).
  [[nodiscard]] auto ValueConversion(Operand operand, mir::TypeId type) const
      -> diag::Result<Value>;

  // The bits of `parts`, the first most significant (LRM 11.4.12), as wide as
  // they are together.
  [[nodiscard]] auto JoinBits(std::span<const Operand> parts) const
      -> diag::Result<Operand>;
  // The bits of `run` repeated as many times as fill `type` (LRM 11.4.12.1).
  [[nodiscard]] auto ReplicateBits(Operand run, mir::TypeId type) const
      -> diag::Result<Value>;
  // The stream `stream` sliced into blocks of `block_bits` from its right end
  // and the blocks put in reverse order, each keeping its bits; a block size of
  // zero leaves it as it is (LRM 11.4.14.2).
  [[nodiscard]] auto ReversedBlocks(
      Operand stream, std::uint64_t block_bits) const -> Value;

  // The constant `value` of the integral type `type`, and the `int` `value`.
  [[nodiscard]] auto Constant(
      const mir::IntegralConstant& value, mir::TypeId type) const -> Value;
  [[nodiscard]] auto Integer(std::int64_t value) const -> Operand;
  // How many bits of `value` hold one of `counted`, an `int`, and whether any
  // holds x or z, a `bit` (LRM 20.9).
  [[nodiscard]] auto CountBits(Operand value, BitValues counted) const
      -> Operand;
  [[nodiscard]] auto AnyUnknown(Operand value) const -> Operand;
  // The name `enumeration` declares for `value`, a string, empty where it is no
  // member (LRM 6.19.5.6).
  [[nodiscard]] auto MemberName(Operand value, mir::TypeId enumeration) const
      -> Value;
  // The member of `enumeration` that `count` places on from `value`, or back
  // from it, in declared order and wrapping at the end, or the type's default
  // where `value` is no member (LRM 6.19.5.3, 6.19.5.4).
  [[nodiscard]] auto SteppedMember(
      StepDirection step, Operand value, Operand count,
      mir::TypeId enumeration) const -> Value;

 protected:
  // Where each operation is written, for a domain that carries out some of
  // them differently and writes steps of its own beside them.
  [[nodiscard]] auto Frame() const -> const WalkFrame& {
    return frame_;
  }

 private:
  const mir::CompilationUnit* unit_;
  WalkFrame frame_;
};

}  // namespace lyra::lowering::hir_to_mir
