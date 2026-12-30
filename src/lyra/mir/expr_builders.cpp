#include "lyra/mir/expr_builders.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/frame_size.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/integral_constant_folding.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/static_data_id.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/mir/verify.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/integral_operation.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/range_direction.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::mir {

auto CanonicalIntegralConstant(
    const IntegralType& integral, const IntegralConstant& value)
    -> IntegralConstant {
  // A caller may have written too few words, or left the sign bits above the
  // width set.
  const auto held_as = [&](std::span<const std::uint64_t> written,
                           std::span<std::uint64_t> plane) {
    std::ranges::copy(
        written.first(std::min(written.size(), plane.size())), plane.begin());
    lyra::value::ClearAboveWidth(plane, integral.bit_width);
  };
  IntegralConstant canonical = BlankIntegralConstant(integral);
  const bool has_unknown = std::ranges::any_of(
      value.state_words, [](std::uint64_t word) { return word != 0U; });
  if (has_unknown && canonical.state_words.empty()) {
    throw InternalError(
        "CanonicalIntegralConstant: a 2-state type cannot carry an X or Z bit");
  }
  held_as(value.value_words, canonical.value_words);
  held_as(value.state_words, canonical.state_words);
  return canonical;
}

auto MakeMachineIntLiteral(const CompilationUnit& unit, std::int64_t value)
    -> Expr {
  return Expr{
      .data = MachineIntLiteral{.value = value},
      .type = unit.builtins.machine_int64};
}

auto BuildMachineIntLiteral(
    const CompilationUnit& unit, Builder block, std::int64_t value) -> ExprId {
  return block.Add(MakeMachineIntLiteral(unit, value));
}

auto BuildMachineCount(
    const CompilationUnit& unit, Builder block, std::uint64_t count) -> ExprId {
  return BuildMachineIntLiteral(unit, block, static_cast<std::int64_t>(count));
}

auto BuildMachineWord(
    const CompilationUnit& unit, Builder block, std::uint64_t bits) -> ExprId {
  return block.Add(
      Expr{
          .data = MachineIntLiteral{.value = static_cast<std::int64_t>(bits)},
          .type = unit.builtins.machine_word});
}

auto MakeConstantRef(
    const CompilationUnit& unit, TypeId type, ConstantValue value) -> Expr {
  const ConstantId constant = unit.constants.Intern(
      ConstantDecl{.type = type, .value = std::move(value)});
  return Expr{
      .data = ReferenceExpr{.target = ConstantRef{.constant = constant}},
      .type = type};
}

auto MakeIntegralLiteral(
    const CompilationUnit& unit, TypeId type, const IntegralConstant& value)
    -> Expr {
  return MakeConstantRef(
      unit, type,
      ConstantValue{IntegralValue{
          .planes = CanonicalIntegralConstant(
              unit.types.Get(type).Integral(), value)}});
}

auto StaticDataTypeOf(const CompilationUnit& unit, const StaticDataKey& key)
    -> TypeId {
  return std::visit(
      Overloaded{
          [&](const SourceLocation&) {
            return unit.builtins.source_location_record;
          },
          [&](const CallableAccesses&) {
            return LibraryTypeOf(
                unit.types, support::LibraryDecl::kAccessSummary);
          },
          [&](const MethodAccesses&) {
            return LibraryTypeOf(
                unit.types, support::LibraryDecl::kAccessSummary);
          },
          [&](const ClassDefinition&) {
            return LibraryTypeOf(
                unit.types, support::LibraryDecl::kObjectDefinition);
          },
          [&](const ProgramRunTimeClass&) {
            return LibraryTypeOf(
                unit.types, support::LibraryDecl::kRunTimeClass);
          },
          [&](const RunTimeClassPattern&) {
            return LibraryTypeOf(
                unit.types, support::LibraryDecl::kRunTimeClassPattern);
          },
          [&](const TypedefTypespec&) {
            return LibraryTypeOf(unit.types, support::LibraryDecl::kTypespec);
          },
          [&](const NamespaceDeclarations&) {
            return LibraryTypeOf(
                unit.types, support::LibraryDecl::kScopeDeclarations);
          }},
      key);
}

auto StaticDataAddress(const CompilationUnit& unit, const StaticDataKey& key)
    -> PointerValue {
  return PointerValue{
      .to = StaticDataRef{.data = unit.static_data.Intern(key)},
      .type = StaticDataTypeOf(unit, key)};
}

auto SourceLocationAddress(const CompilationUnit& unit, source::SpanId piece)
    -> PointerValue {
  if (!piece.IsValid()) {
    throw InternalError(
        "mir: an operation a program reports at names no piece of the source "
        "-- please report this as a bug");
  }
  return StaticDataAddress(unit, SourceLocation{.piece = piece});
}

auto SuppliedPositionIndex(const CompilationUnit& unit, source::SpanId piece)
    -> std::optional<std::size_t> {
  const std::optional<SuppliedPositions>& supplied = unit.supplied_positions;
  return supplied.has_value() ? supplied->IndexOf(piece) : std::nullopt;
}

auto SourceLocationPieces(const CompilationUnit& unit)
    -> std::vector<source::SpanId> {
  std::vector<source::SpanId> pieces;
  for (const StaticDataId id : unit.static_data.Ids()) {
    // Every other datum is defined by the unit defining what requires it.
    std::visit(
        Overloaded{
            [&](const SourceLocation& at) { pieces.push_back(at.piece); },
            [](const CallableAccesses&) {}, [](const MethodAccesses&) {},
            [](const ClassDefinition&) {}, [](const ProgramRunTimeClass&) {},
            [](const RunTimeClassPattern&) {}, [](const TypedefTypespec&) {},
            [](const NamespaceDeclarations&) {}},
        unit.static_data.Get(id));
  }
  return pieces;
}

auto SourceLocationUnit(
    std::string unit_name, std::string body_name,
    std::span<const source::SpanId> pieces,
    const source::PresumedLocs& positions) -> CompilationUnit {
  using Record = base::SourceLocation::Impl;
  CompilationUnit data;
  data.name = std::move(unit_name);
  data.body_name = std::move(body_name);
  for (const source::SpanId piece : pieces) {
    std::optional<source::PresumedLoc> at = positions.PresumedLocOf(piece);
    if (!at.has_value()) {
      throw InternalError(
          "mir: a piece of source a program reports at lies nowhere the front "
          "end read -- please report this as a bug");
    }
    LibraryRecordBuilder<Record> record(data);
    record.Set(
        &Record::file,
        ConstantValue{CStringValue{.text = std::move(at->file)}});
    record.Set(&Record::line, NumberConstant(at->line));
    record.Set(&Record::column, NumberConstant(at->column));
    data.DefineStaticData(
        SourceLocation{.piece = piece}, std::move(record).Build());
  }
  return data;
}

namespace {

// The narrowest integral type a value of `integral` extends from: the bits up
// to the highest one that differs from the value's top bit, read unsigned where
// every position above them holds 0 and signed, with one more bit to carry the
// sign, where they hold 1, x or z (LRM 11.6.1). `canonical` is the value's
// planes at `integral`.
auto MinimalExtendingType(
    const IntegralType& integral, const IntegralConstant& canonical)
    -> IntegralType {
  const std::span<const std::uint64_t> value(canonical.value_words);
  const std::span<const std::uint64_t> unknown(canonical.state_words);
  const std::uint64_t top = integral.bit_width - 1U;
  const bool value_above = lyra::value::BitAt(value, top);
  const bool unknown_above = lyra::value::BitAt(unknown, top);
  std::uint64_t differing = 0;
  for (std::uint64_t position = integral.bit_width; position-- > 0U;) {
    if (lyra::value::BitAt(value, position) != value_above ||
        lyra::value::BitAt(unknown, position) != unknown_above) {
      differing = position + 1U;
      break;
    }
  }
  const bool extends_zero = !value_above && !unknown_above;
  return IntegralType{
      .bit_width = std::min(
          integral.bit_width, extends_zero
                                  ? std::max<std::uint64_t>(differing, 1U)
                                  : differing + 1U),
      .signedness = extends_zero ? Signedness::kUnsigned : Signedness::kSigned,
      .state_kind = integral.state_kind};
}

}  // namespace

auto BuildIntegralLiteral(
    const CompilationUnit& unit, Builder block, TypeId type,
    const IntegralConstant& value) -> ExprId {
  // A constant of a type too large for a frame is as large as the type,
  // however little it says: a fill, a default and a small number widened are
  // one scalar above a few bits. So it is stated as the extension of those
  // bits, and what the unit holds as data is as long as what differs.
  if (const auto* integral = unit.types.Get(type).As<IntegralType>();
      integral != nullptr && IsTooLargeForAFrame(unit, type)) {
    const IntegralConstant canonical =
        CanonicalIntegralConstant(*integral, value);
    const IntegralType narrowest = MinimalExtendingType(*integral, canonical);
    if (lyra::value::WordCountForBits(narrowest.bit_width) <
        lyra::value::WordCountForBits(integral->bit_width)) {
      const ExprId extended_from = block.Add(MakeIntegralLiteral(
          unit, unit.types.Intern(Type{narrowest}), canonical));
      return block.Add(MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kIntegralConvert,
          std::nullopt, {extended_from}, type));
    }
  }
  return block.Add(MakeIntegralLiteral(unit, type, value));
}

namespace {

auto IsIntegral(const CompilationUnit& unit, const Block& block, ExprId id)
    -> bool {
  return unit.types.Get(block.exprs.Get(id).type).IsIntegral();
}

// `unfolded`, which states `op` over `operands`, or the constant that
// operation evaluates to where every operand is fixed before the program runs.
auto FoldedOr(
    const CompilationUnit& unit, const Block& block, support::IntegralOp op,
    std::span<const ExprId> operands, Expr unfolded) -> Expr {
  const TypeId type = unfolded.type;
  std::optional<FoldedIntegral> folded =
      FoldIntegral(unit, block, op, operands, type);
  if (!folded) {
    return unfolded;
  }
  return std::visit(
      Overloaded{
          [&](const IntegralConstant& constant) {
            return MakeIntegralLiteral(unit, type, constant);
          },
          [&](bool predicate) {
            return Expr{
                .data = MachineBoolLiteral{.value = predicate}, .type = type};
          },
          [&](std::int64_t number) {
            return Expr{
                .data = MachineIntLiteral{.value = number}, .type = type};
          }},
      *folded);
}

}  // namespace

auto MakeBinary(
    const CompilationUnit& unit, const Block& block, BinaryOp op, ExprId lhs,
    ExprId rhs, TypeId result_type) -> Expr {
  Expr binary{
      .data = BinaryExpr{.op = op, .lhs = lhs, .rhs = rhs},
      .type = result_type};
  if (!IsIntegral(unit, block, lhs)) {
    return binary;
  }
  return FoldedOr(
      unit, block, IntegralOpOf(op), std::array{lhs, rhs}, std::move(binary));
}

namespace {

// What a machine integer is where a literal fixes it before the program runs.
// A machine word compares by its own signedness, so only a signed machine
// integer is folded as one.
auto MachineIntConstant(
    const CompilationUnit& unit, const Block& block, ExprId id)
    -> std::optional<std::int64_t> {
  const Expr& expr = block.exprs.Get(id);
  const auto* literal = std::get_if<MachineIntLiteral>(&expr.data);
  if (literal == nullptr || expr.type != unit.builtins.machine_int64) {
    return std::nullopt;
  }
  return literal->value;
}

// What the arithmetic `op` makes of two machine integers, wrapping as the
// machine's does; none for a quotient or a remainder, whose divisor may be
// zero, and for every operator that is no sum, difference or product.
auto FoldedMachineArithmetic(BinaryOp op, std::int64_t lhs, std::int64_t rhs)
    -> std::optional<std::int64_t> {
  const auto wrapped = [](std::uint64_t value) {
    return static_cast<std::int64_t>(value);
  };
  const auto l = static_cast<std::uint64_t>(lhs);
  const auto r = static_cast<std::uint64_t>(rhs);
  switch (op) {
    case BinaryOp::kAdd:
      return wrapped(l + r);
    case BinaryOp::kSub:
      return wrapped(l - r);
    case BinaryOp::kMul:
      return wrapped(l * r);
    case BinaryOp::kDiv:
    case BinaryOp::kMod:
    case BinaryOp::kBitwiseAnd:
    case BinaryOp::kBitwiseOr:
    case BinaryOp::kBitwiseXor:
    case BinaryOp::kEquality:
    case BinaryOp::kInequality:
    case BinaryOp::kGreaterEqual:
    case BinaryOp::kGreaterThan:
    case BinaryOp::kLessEqual:
    case BinaryOp::kLessThan:
    case BinaryOp::kLogicalAnd:
    case BinaryOp::kLogicalOr:
    case BinaryOp::kShl:
    case BinaryOp::kShr:
      return std::nullopt;
  }
  throw InternalError("BuildMachineIntBinary: unknown binary operator");
}

// Whether the comparison `op` holds of two machine integers; none for an
// operator that compares nothing.
auto FoldedMachineComparison(BinaryOp op, std::int64_t lhs, std::int64_t rhs)
    -> std::optional<bool> {
  switch (op) {
    case BinaryOp::kEquality:
      return lhs == rhs;
    case BinaryOp::kInequality:
      return lhs != rhs;
    case BinaryOp::kGreaterEqual:
      return lhs >= rhs;
    case BinaryOp::kGreaterThan:
      return lhs > rhs;
    case BinaryOp::kLessEqual:
      return lhs <= rhs;
    case BinaryOp::kLessThan:
      return lhs < rhs;
    case BinaryOp::kAdd:
    case BinaryOp::kSub:
    case BinaryOp::kMul:
    case BinaryOp::kDiv:
    case BinaryOp::kMod:
    case BinaryOp::kBitwiseAnd:
    case BinaryOp::kBitwiseOr:
    case BinaryOp::kBitwiseXor:
    case BinaryOp::kLogicalAnd:
    case BinaryOp::kLogicalOr:
    case BinaryOp::kShl:
    case BinaryOp::kShr:
      return std::nullopt;
  }
  throw InternalError("BuildMachineIntComparison: unknown binary operator");
}

// `lhs` where `lhs keeps rhs` holds and `rhs` otherwise: the greater under
// `>`, the lesser under `<`.
auto BuildMachineIntChosen(
    const CompilationUnit& unit, Builder block, BinaryOp keeps, ExprId lhs,
    ExprId rhs) -> ExprId {
  if (!EvaluatesNothing(unit, block.Body(), lhs) ||
      !EvaluatesNothing(unit, block.Body(), rhs)) {
    throw InternalError(
        "BuildMachineIntMax/Min: each operand is read where it is compared and "
        "where it is the answer, so each evaluates nothing, and one computes");
  }
  return BuildMachineIntConditional(
      unit, block, BuildMachineIntComparison(unit, block, keeps, lhs, rhs), lhs,
      rhs);
}

}  // namespace

auto BuildMachineIntBinary(
    const CompilationUnit& unit, Builder block, BinaryOp op, ExprId lhs,
    ExprId rhs) -> ExprId {
  const std::optional<std::int64_t> l =
      MachineIntConstant(unit, block.Body(), lhs);
  const std::optional<std::int64_t> r =
      MachineIntConstant(unit, block.Body(), rhs);
  if (l.has_value() && r.has_value()) {
    if (const std::optional<std::int64_t> folded =
            FoldedMachineArithmetic(op, *l, *r)) {
      return BuildMachineIntLiteral(unit, block, *folded);
    }
  }
  return block.Add(MakeBinary(
      unit, block.Body(), op, lhs, rhs, unit.builtins.machine_int64));
}

void AppendRunTimeCheck(
    const CompilationUnit& unit, Builder block, ExprId holds,
    std::string message) {
  const ExprId text = block.Add(MakeStringLiteral(unit, std::move(message)));
  block.AppendStmt(
      ExprStmt{
          .expr =
              block.Add(MakeAssertExpr(holds, text, unit.builtins.void_type))});
}

auto BuildMachineIntComparison(
    const CompilationUnit& unit, Builder block, BinaryOp op, ExprId lhs,
    ExprId rhs) -> ExprId {
  const std::optional<std::int64_t> l =
      MachineIntConstant(unit, block.Body(), lhs);
  const std::optional<std::int64_t> r =
      MachineIntConstant(unit, block.Body(), rhs);
  if (l.has_value() && r.has_value()) {
    if (const std::optional<bool> folded =
            FoldedMachineComparison(op, *l, *r)) {
      return block.Add(
          Expr{
              .data = MachineBoolLiteral{.value = *folded},
              .type = unit.builtins.machine_bool});
    }
  }
  return block.Add(
      MakeBinary(unit, block.Body(), op, lhs, rhs, unit.builtins.machine_bool));
}

auto BuildMachineIntMax(
    const CompilationUnit& unit, Builder block, ExprId lhs, ExprId rhs)
    -> ExprId {
  return BuildMachineIntChosen(unit, block, BinaryOp::kGreaterThan, lhs, rhs);
}

auto BuildMachineIntMin(
    const CompilationUnit& unit, Builder block, ExprId lhs, ExprId rhs)
    -> ExprId {
  return BuildMachineIntChosen(unit, block, BinaryOp::kLessThan, lhs, rhs);
}

auto BuildMachineArray(
    const CompilationUnit& unit, Builder block, TypeId element,
    std::vector<ExprId> parts) -> ExprId {
  const TypeId type = MachineArrayOf(unit.types, element, parts.size());
  return block.Add(
      Expr{.data = CompositeExpr{.parts = std::move(parts)}, .type = type});
}

auto BuildMachineIntArray(
    const CompilationUnit& unit, Builder block, std::vector<ExprId> numbers)
    -> ExprId {
  return BuildMachineArray(
      unit, block, unit.builtins.machine_int64, std::move(numbers));
}

auto BuildDimensionRanges(
    const CompilationUnit& unit, Builder block,
    std::span<const DimensionRange> dimensions) -> ExprId {
  std::vector<ExprId> numbers;
  numbers.reserve(3 * dimensions.size());
  for (const DimensionRange& dimension : dimensions) {
    numbers.push_back(dimension.left);
    numbers.push_back(dimension.right);
    numbers.push_back(BuildMachineIntLiteral(
        unit, block, support::IncrementOf(dimension.direction)));
  }
  return BuildMachineIntArray(unit, block, std::move(numbers));
}

auto BuildMachineIntConditional(
    const CompilationUnit& unit, Builder block, ExprId condition,
    ExprId then_value, ExprId else_value) -> ExprId {
  if (const auto* fixed =
          std::get_if<MachineBoolLiteral>(&block.Get(condition).data)) {
    return fixed->value ? then_value : else_value;
  }
  return block.Add(
      Expr{
          .data =
              ConditionalExpr{
                  .condition = condition,
                  .then_value = then_value,
                  .else_value = else_value},
          .type = unit.builtins.machine_int64});
}

auto MakeUnary(
    const CompilationUnit& unit, const Block& block, UnaryOp op, ExprId operand,
    TypeId result_type) -> Expr {
  Expr unary{
      .data = UnaryExpr{.op = op, .operand = operand}, .type = result_type};
  if (!IsIntegral(unit, block, operand)) {
    return unary;
  }
  return FoldedOr(
      unit, block, IntegralOpOf(op), std::array{operand}, std::move(unary));
}

auto MakeObjectOfCall(
    const CompilationUnit& unit, ExprId handle, TypeId viewed_as) -> Expr {
  return MakeCallExpr(
      Direct{
          .target = support::BuiltinFn::kObjectOf,
          .receiver = handle,
          .type_arguments = {viewed_as}},
      {},
      unit.types.Intern(
          Type{PointerType{
              .pointee = viewed_as,
              .ownership = PointerOwnership::kBorrowed,
              .mutability = support::Mutability::kMutable}}));
}

auto EntryOver(
    const CompilationUnit& unit, support::BuiltinFn entry, TypeId over)
    -> support::BuiltinFn {
  const support::RuntimeEntry declared = support::RuntimeEntryOf(entry);
  const Type& type = unit.types.Get(over);
  if (declared.over_integral_values.has_value() && type.IsIntegral()) {
    return *declared.over_integral_values;
  }
  // A step within a write is over the value its designation names, and one
  // taken on a reference over what the reference names.
  const std::optional<TypeId> stood_for = type.FindValueType();
  const Type& value = stood_for.has_value() ? unit.types.Get(*stood_for) : type;
  if (declared.over_queues.has_value() &&
      value.IsDeclaredBy(support::LibraryDecl::kQueue)) {
    return *declared.over_queues;
  }
  if (declared.over_dynamic_arrays.has_value() &&
      value.IsDeclaredBy(support::LibraryDecl::kDynamicArray)) {
    return *declared.over_dynamic_arrays;
  }
  return entry;
}

namespace {

// The entry a call on `stated` names, given the operands it is called with.
auto EntryCalled(
    const CompilationUnit& unit, const Block& block, support::BuiltinFn stated,
    std::span<const ExprId> operands) -> support::BuiltinFn {
  if (operands.empty()) {
    return stated;
  }
  return EntryOver(unit, stated, block.exprs.Get(operands.front()).type);
}

}  // namespace

auto MakeBuiltinCall(
    const CompilationUnit& unit, const Block& block, support::BuiltinFn stated,
    std::optional<ExprId> receiver, std::vector<ExprId> arguments,
    TypeId result_type) -> Expr {
  const support::BuiltinFn called = EntryCalled(
      unit, block, stated,
      receiver.has_value() ? std::span<const ExprId>(&*receiver, 1)
                           : std::span<const ExprId>(arguments));
  return MakeBuiltinCall(
      unit, block, called, receiver, std::nullopt,
      BuiltinCalleeAnswering(called, receiver, result_type).type_arguments,
      std::move(arguments), result_type);
}

auto MakeBuiltinCall(
    const CompilationUnit& unit, const Block& block, support::BuiltinFn stated,
    std::optional<ExprId> receiver, std::optional<CallPart> part,
    std::vector<TypeId> type_arguments, std::vector<ExprId> arguments,
    TypeId result_type) -> Expr {
  std::vector<ExprId> operands;
  if (receiver) {
    operands.push_back(*receiver);
  }
  operands.insert(operands.end(), arguments.begin(), arguments.end());
  const support::BuiltinFn entry = EntryCalled(unit, block, stated, operands);
  const support::RuntimeEntry declared = support::RuntimeEntryOf(entry);
  Expr call = MakeCallExpr(
      Direct{
          .target = entry,
          .receiver = receiver,
          .part = part,
          .type_arguments = std::move(type_arguments)},
      std::move(arguments), result_type);
  // An entry that is not an operation over integral values has no value this
  // evaluates.
  if (!declared.integral.has_value()) {
    return call;
  }
  return FoldedOr(unit, block, *declared.integral, operands, std::move(call));
}

void HandRuntime(
    const CompilationUnit& unit, Builder block, Direct& callee,
    std::vector<ExprId>& arguments) {
  const support::RuntimeEntry entry =
      support::RuntimeEntryOf(std::get<support::BuiltinFn>(callee.target));
  if (!entry.takes_the_runtime_handle) {
    return;
  }
  const ExprId runtime =
      block.Add(MakeCurrentRuntimeCallExpr(unit.builtins.effects));
  const bool acts_on_an_operand = entry.acts_on_object_as.has_value();
  if (!callee.receiver.has_value() && !acts_on_an_operand &&
      std::holds_alternative<support::Method>(entry.declaration)) {
    callee.receiver = runtime;
    return;
  }
  const bool after_an_operand =
      !callee.receiver.has_value() && acts_on_an_operand;
  arguments.insert(
      std::next(arguments.begin(), after_an_operand ? 1 : 0), runtime);
}

auto MakeRuntimeCall(
    const CompilationUnit& unit, Builder block, Direct callee,
    std::vector<ExprId> arguments, TypeId type) -> Expr {
  HandRuntime(unit, block, callee, arguments);
  return MakeCallExpr(std::move(callee), std::move(arguments), type);
}

auto MakeSameRepresentationCast(
    const CompilationUnit& unit, const Block& block, ExprId operand,
    TypeId type) -> Expr {
  Expr cast{.data = CastExpr{.operand = operand}, .type = type};
  // Only an integral value is one a constant of the unit spells.
  if (!unit.types.Get(type).IsIntegral()) {
    return cast;
  }
  return FoldedOr(
      unit, block, support::IntegralOp::kConvert, std::array{operand},
      std::move(cast));
}

auto MakeIntegralConversion(
    const CompilationUnit& unit, const Block& block, ExprId operand,
    TypeId type) -> Expr {
  const IntegralType& from =
      unit.types.Get(block.exprs.Get(operand).type).Integral();
  if (from != unit.types.Get(type).Integral()) {
    return MakeBuiltinCall(
        unit, block, support::BuiltinFn::kIntegralConvert, std::nullopt,
        {operand}, type);
  }
  return MakeSameRepresentationCast(unit, block, operand, type);
}

auto BuildIntLiteral(
    const CompilationUnit& unit, Builder block, std::int64_t value) -> ExprId {
  return BuildIntegralLiteral(
      unit, block, unit.builtins.int_type,
      IntegralConstant{
          .value_words = {static_cast<std::uint64_t>(value)},
          .state_words = {}});
}

auto BuildIntegerLiteral(
    const CompilationUnit& unit, Builder block, std::int64_t value) -> ExprId {
  return BuildIntegralLiteral(
      unit, block, unit.builtins.integer,
      IntegralConstant{
          .value_words = {static_cast<std::uint64_t>(value)},
          .state_words = {}});
}

auto BuildBit1Literal(const CompilationUnit& unit, Builder block, bool value)
    -> ExprId {
  return BuildIntegralLiteral(
      unit, block, unit.builtins.bit1,
      IntegralConstant{
          .value_words = {value ? 1ULL : 0ULL}, .state_words = {}});
}

auto BuildTagNamesMember(
    const CompilationUnit& unit, Builder block, ExprId tagged,
    const TagRequirement& required, support::BuiltinFn compare) -> ExprId {
  return std::visit(
      Overloaded{
          [&](const TagInDiscriminant& discriminant) {
            return BuildMachineIntComparison(
                unit, block, BinaryOp::kEquality,
                block.Add(
                    MakeDiscriminantExpr(tagged, unit.builtins.machine_int64)),
                BuildMachineIntLiteral(
                    unit, block,
                    static_cast<std::int64_t>(discriminant.member.value)));
          },
          [&](const TagInBits& bits) {
            const IntegralType& whole =
                unit.types.Get(block.Get(tagged).type).Integral();
            const TypeId tag_type =
                PackedVectorOf(unit.types, bits.tag_bits, whole.state_kind);
            const ExprId tag_start = BuildIntegralLiteral(
                unit, block, PositionType(unit.types),
                IntegralConstant{
                    .value_words = {whole.bit_width - bits.tag_bits},
                    .state_words = {}});
            const ExprId tag = block.Add(block.AsValue(
                unit.types, block.SliceOf(tagged, tag_start, tag_type)));
            const ExprId named = BuildIntegralLiteral(
                unit, block, tag_type,
                IntegralConstant{
                    .value_words = {bits.member.value}, .state_words = {}});
            const ExprId same = block.Add(MakeBuiltinCall(
                unit, block.Body(), compare, tag, {named}, unit.builtins.bit1));
            return block.Add(
                Expr{
                    .data = CastExpr{.operand = same},
                    .type = unit.builtins.machine_bool});
          }},
      required);
}

}  // namespace lyra::mir
