#include "lyra/lowering/hir_to_mir/attempts_table.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <initializer_list>
#include <iterator>
#include <optional>
#include <set>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/assertion_control.hpp"
#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"
#include "lyra/lowering/hir_to_mir/attempts_values.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/declared_initial_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/kept_regions.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/property_condition.hpp"
#include "lyra/lowering/hir_to_mir/saved_operands.hpp"
#include "lyra/lowering/hir_to_mir/sequence_matches.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/flow.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/evaluation_words.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

using mir::BinaryOp;
using support::BuiltinFn;

namespace {

// Whether an evaluation of `table` can go on as another of it.
auto GoesOnAsAnother(const LaidTable& table) -> bool {
  const auto* property = std::get_if<EvaluatesProperty>(&table.evaluates);
  return property != nullptr && property->begins_its_own;
}

// Whether an evaluation can stand under `aborts` past the tick it begins at.
auto OutlastsItsTick(const Aborts& aborts) -> bool {
  return aborts.over_needs || aborts.waiting.has_value();
}

}  // namespace

AttemptsTable::AttemptsTable(
    ProcessLowerer& action, const AttemptsLayout& layout,
    const AttemptsCells& cells, WritesItem item)
    : action_(&action),
      unit_(&action.Owner().Unit()),
      layout_(&layout),
      cell_(cells.table),
      values_(cells.values),
      values_before_(cells.values_before),
      item_(std::move(item)) {
}

auto AttemptsTable::Laid(LaidTableId id) const -> const LaidTable& {
  return layout_->tables[id.value];
}

auto AttemptsTable::WordType() const -> mir::TypeId {
  return unit_->builtins.machine_word;
}

auto AttemptsTable::Number(mir::Builder block, std::uint64_t value) const
    -> mir::ExprId {
  return mir::BuildMachineWord(*unit_, block, value);
}

auto AttemptsTable::Of(mir::Builder block, mir::LocalId local) const
    -> mir::ExprId {
  return block.ReadLocal(local, WordType());
}

auto AttemptsTable::WordOf(mir::Builder block, Rows rows) const -> mir::ExprId {
  return rows.has_value() ? Of(block, *rows) : Number(block, 0);
}

auto AttemptsTable::Apply(
    mir::Builder block, BinaryOp op, mir::ExprId lhs, mir::ExprId rhs) const
    -> mir::ExprId {
  return block.Add(
      mir::MakeBinary(*unit_, block.Body(), op, lhs, rhs, WordType()));
}

auto AttemptsTable::And(
    mir::Builder block, mir::ExprId lhs, mir::ExprId rhs) const -> mir::ExprId {
  return Apply(block, BinaryOp::kBitwiseAnd, lhs, rhs);
}

auto AttemptsTable::Without(
    mir::Builder block, mir::ExprId word, mir::ExprId other) const
    -> mir::ExprId {
  return And(
      block, word,
      block.Add(
          mir::MakeUnary(
              *unit_, block.Body(), mir::UnaryOp::kBitwiseNot, other,
              WordType())));
}

// Joined half with half, since a host compiler limits how deep an expression
// nests.
auto AttemptsTable::Union(
    mir::Builder block, std::span<const mir::ExprId> words) const
    -> mir::ExprId {
  if (words.empty()) return Number(block, 0);
  if (words.size() == 1) return words.front();
  const std::size_t half = words.size() / 2;
  const mir::ExprId left = Union(block, words.first(half));
  return Apply(
      block, BinaryOp::kBitwiseOr, left, Union(block, words.subspan(half)));
}

auto AttemptsTable::LowestOf(mir::Builder block, mir::LocalId rows) const
    -> mir::ExprId {
  return And(
      block, Of(block, rows),
      Apply(block, BinaryOp::kSub, Number(block, 0), Of(block, rows)));
}

auto AttemptsTable::IsAny(mir::Builder block, mir::ExprId word) const
    -> mir::ExprId {
  return block.Add(
      mir::MakeBinary(
          *unit_, block.Body(), BinaryOp::kInequality, word, Number(block, 0),
          unit_->builtins.machine_bool));
}

auto AttemptsTable::DeclareUnion(
    const WalkFrame& frame, std::span<const mir::ExprId> words) const -> Rows {
  if (words.empty()) return std::nullopt;
  return DeclareLocal(frame, Union(frame.Builder(), words));
}

auto AttemptsTable::DeclareNobody(const WalkFrame& frame) const
    -> mir::LocalId {
  return DeclareLocal(frame, Number(frame.Builder(), 0));
}

auto AttemptsTable::AnyOf(
    const WalkFrame& frame, std::initializer_list<Rows> parts) const -> Rows {
  return AnyOf(frame, std::span<const Rows>(parts.begin(), parts.size()));
}

auto AttemptsTable::AnyOf(
    const WalkFrame& frame, std::span<const Rows> parts) const -> Rows {
  std::vector<mir::LocalId> present;
  for (const Rows& part : parts) {
    if (part.has_value()) present.push_back(*part);
  }
  if (present.size() == 1) return present.front();
  std::vector<mir::ExprId> words;
  words.reserve(present.size());
  for (const mir::LocalId part : present) {
    words.push_back(Of(frame.Builder(), part));
  }
  return DeclareUnion(frame, words);
}

auto AttemptsTable::InBoth(const WalkFrame& frame, Rows lhs, Rows rhs) const
    -> Rows {
  if (!lhs.has_value() || !rhs.has_value()) return std::nullopt;
  mir::Builder block = frame.Builder();
  return DeclareLocal(frame, And(block, Of(block, *lhs), Of(block, *rhs)));
}

auto AttemptsTable::Except(
    const WalkFrame& frame, Rows rows, std::initializer_list<Rows> others) const
    -> Rows {
  if (!rows.has_value()) return std::nullopt;
  mir::Builder block = frame.Builder();
  std::vector<mir::ExprId> out;
  for (const Rows& other : others) {
    if (other.has_value()) out.push_back(Of(block, *other));
  }
  if (out.empty()) return rows;
  return DeclareLocal(
      frame, Without(block, Of(block, *rows), Union(block, out)));
}

void AttemptsTable::Assign(
    mir::Builder block, mir::LocalId local, mir::ExprId value) const {
  AssignLocal(*unit_, block, local, value);
}

void AttemptsTable::AddTo(
    mir::Builder block, mir::LocalId local, mir::ExprId rows) const {
  const std::array both{Of(block, local), rows};
  Assign(block, local, Union(block, both));
}

auto AttemptsTable::IsEvaluation(mir::Builder block, mir::LocalId number) const
    -> mir::ExprId {
  return block.Add(
      mir::MakeBinary(
          *unit_, block.Body(), BinaryOp::kInequality, Of(block, number),
          Number(block, support::kNoEvaluation), unit_->builtins.machine_bool));
}

auto AttemptsTable::TablePointer() const -> mir::TypeId {
  return mir::BorrowedPointerTo(
      unit_->types, cell_->type, support::Mutability::kMutable);
}

auto AttemptsTable::TablePlace(const WalkFrame& frame, LaidTableId id) const
    -> mir::ExprId {
  if (id == kAttemptsTable) return AttemptsCellPlace(*unit_, frame, *cell_);
  mir::Builder block = frame.Builder();
  return block.Add(
      mir::MakeDerefExpr(
          block.ReadLocal(inner_.at(id), TablePointer()), cell_->type));
}

auto AttemptsTable::TableAddress(const WalkFrame& frame, LaidTableId id) const
    -> mir::ExprId {
  return frame.Builder().Add(
      mir::MakeAddressOfExpr(TablePlace(frame, id), TablePointer()));
}

auto AttemptsTable::Call(
    const WalkFrame& frame, LaidTableId table, BuiltinFn entry,
    std::vector<mir::ExprId> arguments, mir::TypeId type) const -> mir::ExprId {
  const mir::ExprId place = TablePlace(frame, table);
  return frame.Builder().Add(
      mir::MakeCallExpr(
          mir::Direct{.target = entry, .receiver = place}, std::move(arguments),
          type));
}

void AttemptsTable::Do(
    const WalkFrame& frame, LaidTableId table, BuiltinFn entry,
    std::vector<mir::ExprId> arguments) const {
  const mir::ExprId call = Call(
      frame, table, entry, std::move(arguments), unit_->builtins.void_type);
  frame.Builder().AppendStmt(mir::ExprStmt{.expr = call});
}

void AttemptsTable::ReachInner(const WalkFrame& frame, LaidTableId id) {
  std::uint64_t at = 0;
  for (const LaidTableId inner : Laid(id).inner) {
    const mir::ExprId pointer = Call(
        frame, id, BuiltinFn::kEvaluationTableInner,
        {Number(frame.Builder(), at++)}, TablePointer());
    inner_.insert_or_assign(inner, DeclareLocal(frame, pointer));
    ReachInner(frame, inner);
  }
}

auto AttemptsTable::Askers(
    const WalkFrame& frame, LaidTableId inner, KeptWordId word) const
    -> mir::ExprId {
  mir::Builder block = frame.Builder();
  return Taken(
      block, Call(
                 frame, inner, BuiltinFn::kEvaluationTableAskers,
                 {Of(block, written_->number), Number(block, word.value)},
                 WordType()));
}

void AttemptsTable::KeepAskersStillWaiting(
    const WalkFrame& frame, LaidTableId inner, mir::ExprId changed,
    KeptWordId waiting, KeptWordId waits) const {
  mir::Block fewer;
  const WalkFrame at = frame.WithBlock(&fewer);
  Keep(at.Builder(), waiting, Askers(at, inner, waits));
  mir::Builder block = frame.Builder();
  block.AppendIfThen(IsAny(block, changed), std::move(fewer));
}

auto AttemptsTable::OnQueue(
    const WalkFrame& frame, BuiltinFn entry, WaitQueueId queue,
    std::vector<mir::ExprId> arguments, mir::TypeId type) const -> mir::ExprId {
  mir::Builder block = frame.Builder();
  std::vector<mir::ExprId> all{
      Of(block, written_->number), Number(block, queue.value)};
  std::ranges::copy(arguments, std::back_inserter(all));
  return Call(frame, written_->table, entry, std::move(all), type);
}

auto AttemptsTable::Taken(mir::Builder block, mir::ExprId word) const
    -> mir::ExprId {
  if (!written_->first.has_value()) return word;
  return And(block, word, Of(block, *written_->first));
}

auto AttemptsTable::Place(mir::Builder block, KeptWordId word) const
    -> mir::ExprId {
  const mir::ExprId words = block.Add(
      mir::MakeDerefExpr(
          block.ReadLocal(written_->words, written_->words_pointer),
          written_->words_type));
  return block.Add(
      mir::MakeIndexExpr(
          words, mir::BuildMachineIntLiteral(*unit_, block, word.value),
          WordType()));
}

auto AttemptsTable::Kept(mir::Builder block, KeptWordId word) const
    -> mir::ExprId {
  return Taken(block, block.Read(Place(block, word)));
}

void AttemptsTable::Keep(
    mir::Builder block, KeptWordId word, mir::ExprId value) const {
  if (!written_->first.has_value()) {
    Store(block, word, value);
    return;
  }
  const std::array both{
      Without(
          block, block.Read(Place(block, word)), Of(block, *written_->first)),
      value};
  Store(block, word, Union(block, both));
}

void AttemptsTable::Store(
    mir::Builder block, KeptWordId word, mir::ExprId value) const {
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeAssignExpr(
                  unit_->builtins, Place(block, word), value))});
}

void AttemptsTable::Join(mir::Builder block, KeptWordId word, Rows rows) const {
  if (!rows.has_value()) return;
  const std::array both{block.Read(Place(block, word)), Of(block, *rows)};
  Store(block, word, Union(block, both));
}

void AttemptsTable::Drop(mir::Builder block, KeptWordId word, Rows rows) const {
  if (!rows.has_value()) return;
  Store(
      block, word,
      Without(block, block.Read(Place(block, word)), Of(block, *rows)));
}

void AttemptsTable::EndRows(const WalkFrame& frame, mir::ExprId rows) const {
  Do(frame, kAttemptsTable, BuiltinFn::kEvaluationTableSettle,
     {Of(frame.Builder(), written_->number), rows});
}

auto AttemptsTable::HasTablesInside() const -> bool {
  return !Laid(kAttemptsTable).inner.empty();
}

void AttemptsTable::EndAnswered(
    const WalkFrame& frame, const Answers& answers) const {
  // Nothing of them is kept.
  if (layout_->answered_as_begun) return;
  const Rows rows = AnyOf(frame, {answers.fails, answers.holds});
  if (!rows.has_value()) return;
  mir::Block leaves;
  const WalkFrame at = frame.WithBlock(&leaves);
  if (HasTablesInside()) {
    EndRows(at, Of(at.Builder(), *rows));
  } else {
    mir::Builder block = at.Builder();
    const LaidTable& table = Laid(kAttemptsTable);
    for (std::uint32_t queue = 0; queue < table.queues; ++queue) {
      const mir::ExprId waiting = OnQueue(
          at, BuiltinFn::kEvaluationTableWaiting, WaitQueueId{queue}, {},
          WordType());
      Join(
          block, KeptWordId{support::kLeavingEvaluationsWord},
          DeclareLocal(at, And(block, waiting, Of(block, *rows))));
    }
    Drop(block, KeptWordId{support::kLiveEvaluationsWord}, rows);
    Drop(block, KeptWordId{support::kSharedEvaluationsWord}, rows);
    for (std::uint32_t word = support::kFixedEvaluationWords;
         word < table.words; ++word) {
      Drop(block, KeptWordId{word}, rows);
    }
  }
  mir::Builder block = frame.Builder();
  block.AppendIfThen(IsAny(block, Of(block, *rows)), std::move(leaves));
}

auto AttemptsTable::DeclareCountOf(
    const WalkFrame& frame, mir::LocalId acting) const -> mir::LocalId {
  mir::Builder block = frame.Builder();
  // One attempt begins at a tick, in the first row.
  if (layout_->answered_as_begun) return DeclareLocal(frame, Of(block, acting));
  return DeclareLocal(
      frame, Call(
                 frame, kAttemptsTable, BuiltinFn::kEvaluationTableEvaluations,
                 {Of(block, written_->number), Of(block, acting)}, WordType()));
}

auto AttemptsTable::DeclareStarted(
    const WalkFrame& frame, std::optional<mir::LocalId> begins) const
    -> mir::LocalId {
  mir::Builder block = frame.Builder();
  const mir::LocalId live = DeclareLocal(
      frame, Kept(block, KeptWordId{support::kLiveEvaluationsWord}));
  if (!layout_->matured.has_value()) return live;
  mir::Block without;
  mir::Builder in = block.Into(without);
  Assign(
      in, live, Without(in, Of(in, live), Kept(in, layout_->matured->waiting)));
  if (begins.has_value()) {
    block.AppendIfThen(
        BuildConditionNot(
            *unit_, block,
            block.ReadLocal(*begins, unit_->builtins.machine_bool)),
        std::move(without));
  } else {
    block.AppendStmt(
        mir::BlockStmt{.scope = block.AddScope(std::move(without))});
  }
  return live;
}

void AttemptsTable::End(
    const WalkFrame& frame, std::optional<mir::LocalId> begins) {
  if (layout_->answered_as_begun) return;
  InEachBlock(frame, kAttemptsTable, [&](const WalkFrame& at) {
    EndRows(at, Of(at.Builder(), DeclareStarted(at, begins)));
  });
}

auto AttemptsTable::EndWhere(
    const WalkFrame& frame, std::optional<mir::LocalId> begins,
    const WritesTest& test) -> diag::Result<void> {
  diag::Result<void> wrote;
  InEachBlock(frame, kAttemptsTable, [&](const WalkFrame& at) {
    ForEachRow(
        at, DeclareStarted(at, begins),
        [&](const WalkFrame& each, mir::LocalId row) {
          TakeValues(
              each, layout_->read_by_disable, row, DeclareRowNumber(each, row));
          auto holds = test(each);
          if (!holds) {
            wrote = std::unexpected(std::move(holds.error()));
            return;
          }
          mir::Builder block = each.Builder();
          mir::Block ends;
          const WalkFrame ending = each.WithBlock(&ends);
          EndRows(ending, Of(ending.Builder(), row));
          block.AppendIfThen(*holds, std::move(ends));
        });
  });
  return wrote;
}

auto AttemptsTable::DeclareInFlight(const WalkFrame& frame) -> mir::LocalId {
  const mir::LocalId in_flight = DeclareNobody(frame);
  if (layout_->answered_as_begun) return in_flight;
  InEachBlock(frame, kAttemptsTable, [&](const WalkFrame& at) {
    const mir::LocalId started = DeclareStarted(at, std::nullopt);
    AddTo(at.Builder(), in_flight, Of(at.Builder(), started));
  });
  return in_flight;
}

auto AttemptsTable::TestAborts(
    const WalkFrame& frame, const WritesAbortTest& test) -> diag::Result<void> {
  ReachInner(frame, kAttemptsTable);
  return TestAbortsIn(frame, kAttemptsTable, test);
}

auto AttemptsTable::TestAbortsIn(
    const WalkFrame& frame, LaidTableId id, const WritesAbortTest& test)
    -> diag::Result<void> {
  for (const LaidPropertyId property : Laid(id).aborts) {
    const auto& aborts = std::get<Aborts>(layout_->properties.Get(property));
    if (aborts.only_at.has_value() || !OutlastsItsTick(aborts)) continue;
    // What an abort tests is an expression (LRM 16.12.14).
    const hir::ExprId condition =
        std::get<BooleanCondition>(
            std::get<PropertyCondition>(aborts.condition.test))
            .expr;
    diag::Result<void> wrote;
    InEachBlock(frame, id, [&](const WalkFrame& at) {
      mir::Builder block = at.Builder();
      const mir::LocalId rows = DeclareStandingUnder(at, aborts);
      if (!aborts.condition.reads.empty()) {
        ForEachRow(at, rows, [&](const WalkFrame& each, mir::LocalId row) {
          TakeValues(
              each, aborts.condition.reads, row, DeclareRowNumber(each, row));
          wrote = test(each, condition);
        });
        return;
      }
      mir::Block tested;
      wrote = test(at.WithBlock(&tested), condition);
      block.AppendIfThen(IsAny(block, Of(block, rows)), std::move(tested));
    });
    if (!wrote) return wrote;
  }
  for (const LaidTableId inner : Laid(id).inner) {
    auto wrote = TestAbortsIn(frame, inner, test);
    if (!wrote) return wrote;
  }
  return {};
}

void AttemptsTable::EndMatured(const WalkFrame& frame) {
  InEachBlock(frame, kAttemptsTable, [&](const WalkFrame& at) {
    EndRows(at, Kept(at.Builder(), layout_->matured->waiting));
  });
}

void AttemptsTable::Mature(
    const WalkFrame& frame, std::span<const mir::LocalId> saved) {
  mir::Builder block = frame.Builder();
  const mir::LocalId number =
      DeclareAsIndex(frame, StandAttempt(frame, layout_->matured->waiting));
  const EvaluatedFrom& from =
      layout_->PropertyOf(kAttemptsTable).places.front();
  for (const ValueDefId set : from.place.parameters) {
    const KeptValueId value = layout_->sets[set.value].value;
    const auto operand =
        std::get<SavedOperandId>(layout_->values[value.value].source);
    const AttemptsCell& cell = CellOf(value, false);
    MakeRoomIn(frame, cell, number);
    StoreValue(
        frame, value, cell, number,
        block.ReadLocal(saved[operand.value], ValueType(value)));
  }
}

auto AttemptsTable::WordsType(LaidTableId table) const -> mir::TypeId {
  return mir::MachineArrayOf(unit_->types, WordType(), Laid(table).words);
}

auto AttemptsTable::DeclareOwnBlock(
    const WalkFrame& frame, mir::LocalId begins) const -> WrittenBlock {
  mir::Builder block = frame.Builder();
  std::vector<mir::ExprId> words;
  for (std::uint32_t word = 0; word < Laid(kAttemptsTable).words; ++word) {
    words.push_back(
        word == support::kLiveEvaluationsWord || word == kBeginsWord.value
            ? Of(block, begins)
            : Number(block, 0));
  }
  const mir::TypeId words_type = WordsType(kAttemptsTable);
  const mir::TypeId words_pointer = mir::BorrowedPointerTo(
      unit_->types, words_type, support::Mutability::kMutable);
  const mir::LocalId kept = DeclareLocal(
      frame, mir::BuildMachineArray(*unit_, block, WordType(), words));
  return WrittenBlock{
      .table = kAttemptsTable,
      .number = DeclareLocal(frame, Number(block, 0)),
      .words = DeclareLocal(
          frame, block.Add(
                     mir::MakeAddressOfExpr(
                         block.LocalPlace(kept, words_type), words_pointer))),
      .words_type = words_type,
      .words_pointer = words_pointer,
      .first = std::nullopt,
      .set_anew = {}};
}

auto AttemptsTable::DeclareBlock(
    const WalkFrame& frame, LaidTableId table, mir::LocalId number) const
    -> WrittenBlock {
  mir::Builder block = frame.Builder();
  const mir::TypeId words_type = WordsType(table);
  const mir::TypeId words_pointer = mir::BorrowedPointerTo(
      unit_->types, words_type, support::Mutability::kMutable);
  const mir::ExprId words = Call(
      frame, table, BuiltinFn::kEvaluationTableBlock, {Of(block, number)},
      mir::BorrowedPointerTo(
          unit_->types, WordType(), support::Mutability::kMutable));
  return WrittenBlock{
      .table = table,
      .number = number,
      .words = DeclareLocal(
          frame, block.Add(
                     mir::Expr{
                         .data = mir::CastExpr{.operand = words},
                         .type = words_pointer})),
      .words_type = words_type,
      .words_pointer = words_pointer,
      .first = std::nullopt,
      .set_anew = {}};
}

auto AttemptsTable::InBlock(
    const WalkFrame& frame, LaidTableId table, mir::LocalId number, Rows first,
    const WritesBlock& write) -> diag::Result<void> {
  const std::optional<WrittenBlock> around = written_;
  written_ = DeclareBlock(frame, table, number);
  written_->first = first;
  for (const auto& [value, cell] : values_before_) {
    if (layout_->values[value.value].table != table) continue;
    written_->set_anew.emplace(value, DeclareNobody(frame));
  }
  auto wrote = write(frame);
  written_ = around;
  return wrote;
}

auto AttemptsTable::ForEachBlock(
    const WalkFrame& frame, LaidTableId table, mir::LocalId count,
    const WritesBlock& write) -> diag::Result<void> {
  diag::Result<void> wrote;
  ForEachNumber(frame, count, [&](const WalkFrame& at, mir::LocalId number) {
    wrote = InBlock(at, table, number, std::nullopt, write);
  });
  return wrote;
}

void AttemptsTable::InEachBlock(
    const WalkFrame& frame, LaidTableId table,
    const std::function<void(const WalkFrame&)>& write) {
  ForEachNumber(
      frame, DeclareBlocks(frame, table),
      [&](const WalkFrame& at, mir::LocalId number) {
        const std::optional<WrittenBlock> around = written_;
        written_ = DeclareBlock(at, table, number);
        write(at);
        written_ = around;
      });
}

void AttemptsTable::InEachBlockAskedBy(
    const WalkFrame& frame, LaidTableId table, mir::LocalId row,
    const std::function<void(const WalkFrame&, mir::LocalId evaluations)>&
        write) {
  const WrittenBlock around = *written_;
  ForEachNumber(
      frame, DeclareBlocks(frame, table),
      [&](const WalkFrame& at, mir::LocalId number) {
        mir::Builder block = at.Builder();
        const mir::LocalId evaluations = DeclareLocal(
            at,
            Call(
                at, table, BuiltinFn::kEvaluationTableAsked,
                {Of(block, around.number), Of(block, row), Of(block, number)},
                WordType()));
        written_ = DeclareBlock(at, table, number);
        write(at, evaluations);
        written_ = around;
      });
}

void AttemptsTable::ForEachNumber(
    const WalkFrame& frame, mir::LocalId count,
    const std::function<void(const WalkFrame&, mir::LocalId number)>& write)
    const {
  mir::Builder block = frame.Builder();
  const mir::LocalId number = DeclareLocal(frame, Number(block, 0));

  mir::Block one;
  const WalkFrame at = frame.WithBlock(&one);
  write(at, number);
  mir::Builder in = at.Builder();
  Assign(in, number, Apply(in, BinaryOp::kAdd, Of(in, number), Number(in, 1)));

  const mir::ExprId any_left = block.Add(
      mir::MakeBinary(
          *unit_, block.Body(), BinaryOp::kLessThan, Of(block, number),
          Of(block, count), unit_->builtins.machine_bool));
  block.AppendStmt(
      mir::WhileStmt{
          .condition = any_left, .scope = block.AddScope(std::move(one))});
}

void AttemptsTable::ForEachRow(
    const WalkFrame& frame, mir::LocalId rows,
    const std::function<void(const WalkFrame&, mir::LocalId row)>& write)
    const {
  mir::Builder block = frame.Builder();
  const mir::LocalId left = DeclareLocal(frame, Of(block, rows));

  mir::Block one;
  const WalkFrame at = frame.WithBlock(&one);
  mir::Builder in = at.Builder();
  const mir::LocalId row = DeclareLocal(at, LowestOf(in, left));
  Assign(in, left, Without(in, Of(in, left), Of(in, row)));
  write(at, row);

  const mir::ExprId any_left = IsAny(block, Of(block, left));
  block.AppendStmt(
      mir::WhileStmt{
          .condition = any_left, .scope = block.AddScope(std::move(one))});
}

auto AttemptsTable::DeclareBlocks(const WalkFrame& frame, LaidTableId id) const
    -> mir::LocalId {
  return DeclareLocal(
      frame,
      Call(frame, id, BuiltinFn::kEvaluationTableBlocks, {}, WordType()));
}

auto AttemptsTable::DeclareBegun(const WalkFrame& frame) const -> mir::LocalId {
  return DeclareLocal(frame, Kept(frame.Builder(), kBeginsWord));
}

auto AttemptsTable::BeginAttempts(const WalkFrame& frame, mir::LocalId begins)
    -> mir::LocalId {
  mir::Builder block = frame.Builder();
  const bool stood = layout_->matured.has_value();
  mir::Block begun;
  const WalkFrame at = frame.WithBlock(&begun);
  if (HasTablesInside()) {
    ShareInside(frame, kAttemptsTable);
    if (!stood) ShareWhereAlike(frame, kAttemptsTable);
    const mir::LocalId count = DeclareLocal(
        frame, Call(
                   frame, kAttemptsTable, BuiltinFn::kEvaluationTableBeginTick,
                   {stood ? Number(block, 0) : Of(block, begins)}, WordType()));
    if (stood) {
      Do(at, kAttemptsTable, BuiltinFn::kEvaluationTableBeginStanding,
         {Number(at.Builder(), layout_->matured->waiting.value)});
      block.AppendIfThen(IsAny(block, Of(block, begins)), std::move(begun));
    }
    return count;
  }
  if (stood) {
    InEachBlock(at, kAttemptsTable, [&](const WalkFrame& each) {
      mir::Builder in = each.Builder();
      Store(in, kBeginsWord, Kept(in, layout_->matured->waiting));
      Store(in, layout_->matured->waiting, Number(in, 0));
    });
  } else {
    BeginInVacantRow(at);
  }
  block.AppendIfThen(IsAny(block, Of(block, begins)), std::move(begun));
  return DeclareBlocks(frame, kAttemptsTable);
}

void AttemptsTable::BeginInVacantRow(const WalkFrame& frame) {
  mir::Builder block = frame.Builder();
  const mir::LocalId first = DeclareLocal(frame, Number(block, 0));
  written_ = DeclareBlock(frame, kAttemptsTable, first);
  const KeptWordId live{support::kLiveEvaluationsWord};
  const mir::LocalId vacant = DeclareLocal(
      frame,
      Without(
          block,
          Without(block, Number(block, ~std::uint64_t{0}), Kept(block, live)),
          Kept(block, KeptWordId{support::kLeavingEvaluationsWord})));
  const mir::LocalId row = DeclareLocal(frame, LowestOf(block, vacant));
  Join(block, live, row);
  Store(block, kBeginsWord, Of(block, row));
  written_.reset();

  mir::Block full;
  const WalkFrame at = frame.WithBlock(&full);
  at.Builder().AppendStmt(mir::ExprStmt{.expr = StandAttempt(at, kBeginsWord)});
  block.AppendIfThen(
      BuildConditionNot(*unit_, block, IsAny(block, Of(block, vacant))),
      std::move(full));
}

auto AttemptsTable::StandAttempt(const WalkFrame& frame, KeptWordId word)
    -> mir::ExprId {
  ShareWhereAlike(frame, kAttemptsTable);
  return Call(
      frame, kAttemptsTable, BuiltinFn::kEvaluationTableStand,
      {Number(frame.Builder(), word.value)}, WordType());
}

auto AttemptsTable::Step(
    const WalkFrame& frame, const AttemptsStep& step, mir::LocalId begins,
    mir::LocalId allowed, const WritesOutcome& run) -> diag::Result<void> {
  step_ = step;
  auto declared = DeclareVariables(frame);
  if (!declared) return declared;
  const auto take = [&](const WalkFrame& at) {
    return TakeAttempts(at, allowed, run);
  };
  if (layout_->answered_as_begun) {
    written_ = DeclareOwnBlock(frame, begins);
    auto took = take(frame);
    written_.reset();
    return took;
  }
  ReachInner(frame, kAttemptsTable);
  const mir::LocalId count = BeginAttempts(frame, begins);
  auto took = TakeInner(frame, kAttemptsTable);
  if (!took) return took;
  return ForEachBlock(frame, kAttemptsTable, count, take);
}

auto AttemptsTable::TakeAttempts(
    const WalkFrame& frame, mir::LocalId allowed, const WritesOutcome& run)
    -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  const mir::LocalId begin = DeclareBegun(frame);
  if (!layout_->answered_as_begun && !HasTablesInside()) {
    Store(block, kBeginsWord, Number(block, 0));
  }
  for (const AllowedAttempts& kept : layout_->allowed) {
    mir::Block allows;
    Join(block.Into(allows), kept.word, begin);
    block.AppendIfThen(
        Allows(*unit_, block, allowed, kept.outcome), std::move(allows));
  }
  const EvaluatesProperty& property = layout_->PropertyOf(kAttemptsTable);
  auto answers = Answer(
      frame, property.places.front().property, begin, Answered::kLeavesTable);
  if (!answers) return std::unexpected(std::move(answers.error()));
  if (const auto& vacuity = layout_->vacuity; vacuity.has_value()) {
    auto vacuous = Answer(frame, vacuity->vacuous, begin, Answered::kGoesOn);
    if (!vacuous) return std::unexpected(std::move(vacuous.error()));
    Join(block, vacuity->nonvacuous, vacuous->fails);
  }
  auto ran = RunLists(frame, Laid(kAttemptsTable).lists);
  if (!ran) return ran;
  return Settle(frame, *answers, run);
}

auto AttemptsTable::Abort(const WalkFrame& frame, LaidTableId id)
    -> diag::Result<void> {
  for (const LaidPropertyId property : Laid(id).aborts) {
    const auto& aborts = std::get<Aborts>(layout_->properties.Get(property));
    if (!OutlastsItsTick(aborts)) continue;
    const auto end = [&](const WalkFrame& at) -> diag::Result<void> {
      diag::Result<void> wrote;
      InEachBlock(at, id, [&](const WalkFrame& each) {
        wrote = WhereHolds(
            each, DeclareStandingUnder(each, aborts), aborts.condition,
            [&](const WalkFrame& ends,
                mir::LocalId holding) -> diag::Result<void> {
              mir::Builder block = ends.Builder();
              if (aborts.over_needs) {
                Do(ends, id, BuiltinFn::kEvaluationTableEndUnder,
                   {Of(block, written_->number), Of(block, holding),
                    Number(block, aborts.aborted.value)});
                return {};
              }
              Withdraw(ends, layout_->RegionOf(aborts.operand), holding);
              Drop(block, *aborts.waiting, holding);
              Join(block, aborts.aborted, holding);
              return {};
            },
            nullptr);
      });
      return wrote;
    };
    auto ended = aborts.only_at.has_value()
                     ? AtTickOf(
                           frame, *aborts.only_at, std::nullopt, end,
                           [](mir::Builder) {})
                     : end(frame);
    if (!ended) return ended;
  }
  return {};
}

auto AttemptsTable::TakeInner(const WalkFrame& frame, LaidTableId id)
    -> diag::Result<void> {
  auto aborted = Abort(frame, id);
  if (!aborted) return aborted;
  for (const LaidTableId inner : Laid(id).inner) {
    // One that runs a list begins and does so in one tick, after what it runs
    // it for has taken that tick.
    if (std::holds_alternative<RunsList>(Laid(inner).evaluates)) continue;
    auto took = TakeInner(frame, inner);
    if (!took) return took;
    took = ForEachBlock(
        frame, inner, DeclareBlocks(frame, inner),
        [&](const WalkFrame& at) { return TakeEvaluations(at, inner); });
    if (!took) return took;
    took = GoesOnAsAnother(Laid(inner)) ? TakeBegun(frame, inner)
                                        : RunLists(frame, ListsWithin(inner));
    if (!took) return took;
    Resolve(frame, inner);
  }
  return {};
}

auto AttemptsTable::RunLists(
    const WalkFrame& frame, const std::set<LaidTableId>& lists)
    -> diag::Result<void> {
  for (const LaidTableId list : lists) {
    auto ran = ForEachBlock(
        frame, list, DeclareBlocks(frame, list),
        [&](const WalkFrame& at) { return TakeEvaluations(at, list); });
    if (!ran) return ran;
  }
  return {};
}

auto AttemptsTable::ListsWithin(LaidTableId id) const -> std::set<LaidTableId> {
  std::set<LaidTableId> lists = Laid(id).lists;
  for (const LaidTableId inner : Laid(id).inner) {
    lists.merge(ListsWithin(inner));
  }
  return lists;
}

auto AttemptsTable::TakeEvaluations(const WalkFrame& frame, LaidTableId id)
    -> diag::Result<void> {
  return std::visit(
      [&](const auto& evaluates) { return TakeEvaluations(frame, evaluates); },
      Laid(id).evaluates);
}

auto AttemptsTable::TakeEvaluations(
    const WalkFrame& frame, const EvaluatesProperty& property)
    -> diag::Result<void> {
  // One whose own part is answered stays while what it needs is not.
  const Answered answered =
      property.needs ? Answered::kGoesOn : Answered::kLeavesTable;
  if (!written_->first.has_value()) {
    std::vector<Answers> parts;
    parts.reserve(property.places.size());
    for (const EvaluatedFrom& place : property.places) {
      auto part = Answer(frame, place.property, std::nullopt, answered);
      if (!part) return std::unexpected(std::move(part.error()));
      parts.push_back(*part);
    }
    Tell(frame, property, Merge(frame, parts));
    return {};
  }
  mir::Builder block = frame.Builder();
  for (const EvaluatedFrom& from : property.places) {
    mir::Block takes;
    const WalkFrame at = frame.WithBlock(&takes);
    auto answers = Answer(at, from.property, written_->first, answered);
    if (!answers) return std::unexpected(std::move(answers.error()));
    Tell(at, property, *answers);
    block.AppendIfThen(
        IsAny(block, Kept(block, from.place.begins)), std::move(takes));
  }
  return {};
}

auto AttemptsTable::TakeEvaluations(
    const WalkFrame& frame, const EvaluatesSequence& sequence)
    -> diag::Result<void> {
  return AtTickOf(
      frame, sequence.clock, std::nullopt,
      [&](const WalkFrame& at) -> diag::Result<void> {
        mir::Builder block = at.Builder();
        const Rows begin = written_->first;
        std::vector<mir::ExprId> arrived;
        if (begin.has_value()) arrived.push_back(Of(block, *begin));
        auto matched = Matched(at, sequence.root, begin, arrived);
        if (!matched) return std::unexpected(std::move(matched.error()));
        const Rows waits = WaitingIn(at, sequence.root);
        const Rows came = AnyOf(at, {DeclareUnion(at, arrived), *matched});
        const Rows ended = Except(at, came, {waits});
        Keep(block, sequence.matched, WordOf(block, *matched));
        Keep(block, sequence.waits, WordOf(block, waits));
        Keep(block, sequence.ended, WordOf(block, ended));
        Leave(at, ended);
        return {};
      },
      [&](mir::Builder block) {
        Keep(block, sequence.matched, Number(block, 0));
        Keep(block, sequence.ended, Number(block, 0));
      });
}

auto AttemptsTable::TakeEvaluations(
    const WalkFrame& frame, const RunsList& list) -> diag::Result<void> {
  const mir::LocalId live = DeclareLocal(
      frame, Kept(frame.Builder(), KeptWordId{support::kLiveEvaluationsWord}));
  diag::Result<void> ran;
  ForEachRow(frame, live, [&](const WalkFrame& each, mir::LocalId row) {
    mir::Builder block = each.Builder();
    const mir::LocalId attempts = DeclareLocal(
        each,
        Call(
            each, written_->table, BuiltinFn::kEvaluationTableAttemptsYetToRun,
            {Of(block, written_->number), Of(block, row)}, WordType()));
    mir::Block runs;
    const WalkFrame at = each.WithBlock(&runs);
    TakeValues(at, list.reads, row, DeclareRowNumber(at, row));
    ran = RunItems(at, list.items, attempts);
    block.AppendIfThen(IsAny(block, Of(block, attempts)), std::move(runs));
  });
  Leave(frame, live);
  return ran;
}

void AttemptsTable::Tell(
    const WalkFrame& frame, const EvaluatesProperty& evaluates,
    const Answers& answers) const {
  mir::Builder block = frame.Builder();
  const ToldWords& told = *evaluates.told;
  Keep(block, told.holds, WordOf(block, answers.holds));
  Keep(block, told.fails, WordOf(block, answers.fails));
  Keep(block, told.waits, WordOf(block, answers.waits));
  if (evaluates.needs) return;
  Leave(frame, AnyOf(frame, {answers.holds, answers.fails}));
}

void AttemptsTable::Leave(const WalkFrame& frame, Rows rows) const {
  if (!rows.has_value()) return;
  mir::Builder block = frame.Builder();
  mir::Block leaves;
  const WalkFrame at = frame.WithBlock(&leaves);
  Do(at, written_->table, BuiltinFn::kEvaluationTableAnswer,
     {Of(at.Builder(), written_->number), Of(at.Builder(), *rows)});
  block.AppendIfThen(IsAny(block, Of(block, *rows)), std::move(leaves));
}

auto AttemptsTable::Begin(
    const WalkFrame& frame, const BeginsEvaluation& begins, Rows rows) const
    -> diag::Result<void> {
  if (!rows.has_value()) return {};
  const LaidPlace& place = layout_->PlaceOf(begins.table, begins.place);
  const std::optional<KeptWordId> waiting = Laid(begins.table).waiting;
  if (!place.parameters.empty() || !begins.runs.empty() ||
      !waiting.has_value()) {
    diag::Result<void> began;
    ForEachRow(frame, *rows, [&](const WalkFrame& each, mir::LocalId row) {
      began = BeginWithValues(each, begins, place, row);
    });
    if (!began) return began;
  } else {
    mir::Builder block = frame.Builder();
    mir::Block asks;
    const WalkFrame asking = frame.WithBlock(&asks);
    mir::Builder in = asking.Builder();
    if (begins.needs.has_value()) {
      Do(asking, begins.table, BuiltinFn::kEvaluationTableNeedFrom,
         {Of(in, written_->number), Of(in, *rows),
          Number(in, place.begins.value),
          BuildMachineBool(*unit_, in, begins.needs->holds)});
    } else {
      Do(asking, begins.table, BuiltinFn::kEvaluationTableAsk,
         {TableAddress(asking, written_->table), Of(in, written_->number),
          Of(in, *rows), Number(in, place.begins.value)});
    }
    block.AppendIfThen(IsAny(block, Of(block, *rows)), std::move(asks));
  }
  // One of the same table is waited for by whoever waits for the one it is
  // begun from.
  if (begins.table != written_->table && waiting.has_value()) {
    Join(frame.Builder(), *waiting, rows);
  }
  return {};
}

// The values are in the variables they are of from here on, for each evaluation
// begun before to be compared with.
auto AttemptsTable::BeginWithValues(
    const WalkFrame& frame, const BeginsEvaluation& begins,
    const LaidPlace& at_place, mir::LocalId row) const -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  TakeValues(frame, begins.reads, row, DeclareRowNumber(frame, row));
  for (const LaidRun& run : begins.runs) {
    auto ran = Run(frame, run, row);
    if (!ran) return ran;
  }
  const auto asking = [&](const WalkFrame& at) {
    mir::Builder in = at.Builder();
    return std::vector<mir::ExprId>{
        TableAddress(at, written_->table), Of(in, written_->number),
        Of(in, row)};
  };
  const auto place = [&](mir::Builder in) {
    return Number(in, at_place.begins.value);
  };
  const mir::LocalId begun =
      DeclareLocal(frame, Number(block, support::kNoEvaluation));
  const auto next = [&](const WalkFrame& at) {
    mir::Builder in = at.Builder();
    std::vector<mir::ExprId> arguments;
    if (begins.needs.has_value()) {
      arguments = {
          Of(in, written_->number), Of(in, row), place(in),
          BuildMachineBool(*unit_, in, begins.needs->holds), Of(in, begun)};
    } else {
      arguments = asking(at);
      arguments.push_back(place(in));
      arguments.push_back(Of(in, begun));
    }
    Assign(
        in, begun,
        Call(
            at, begins.table,
            begins.needs.has_value() ? BuiltinFn::kEvaluationTableBegunToNeed
                                     : BuiltinFn::kEvaluationTableBegunFor,
            std::move(arguments), WordType()));
  };
  const mir::TypeId bool_type = unit_->builtins.machine_bool;
  const mir::LocalId looks =
      DeclareLocal(frame, BuildMachineBool(*unit_, block, true));
  mir::Block one;
  const WalkFrame at = frame.WithBlock(&one);
  mir::Builder in = at.Builder();
  next(at);
  mir::Block compares;
  const WalkFrame compared = at.WithBlock(&compares);
  mir::Builder differs = compared.Builder();
  const mir::LocalId number = DeclareAsIndex(compared, Of(differs, begun));
  const mir::LocalId alike =
      DeclareLocal(compared, BuildMachineBool(*unit_, differs, true));
  for (const ValueDefId id : at_place.parameters) {
    const KeptValueId value = layout_->sets[id.value].value;
    mir::Block tests;
    const WalkFrame tested = compared.WithBlock(&tests);
    mir::Builder same = tested.Builder();
    AssignLocal(
        *unit_, same, alike,
        BuildBitIdentity(
            *unit_, same, PathValue(*unit_, same, VariableOf(tested, value)),
            PathValue(
                *unit_, same,
                ValueAt(
                    tested, CellOf(value, values_before_.contains(value)),
                    value, number, support::Mutability::kReadOnly))));
    differs.AppendIfThen(differs.ReadLocal(alike, bool_type), std::move(tests));
  }
  AssignLocal(
      *unit_, differs, looks,
      BuildConditionNot(*unit_, differs, differs.ReadLocal(alike, bool_type)));
  AssignLocal(*unit_, in, looks, IsEvaluation(in, begun));
  in.AppendIfThen(IsEvaluation(in, begun), std::move(compares));
  block.AppendStmt(
      mir::WhileStmt{
          .condition = block.ReadLocal(looks, bool_type),
          .scope = block.AddScope(std::move(one))});

  mir::Block starts;
  const WalkFrame starting = frame.WithBlock(&starts);
  mir::Builder start = starting.Builder();
  // One that is needed, or that nothing waits for, is asked for by no row.
  const bool is_waited_for = Laid(begins.table).waiting.has_value();
  const bool is_asked_for = is_waited_for && !begins.needs.has_value();
  std::vector<mir::ExprId> started{
      TableAddress(starting, written_->table), Of(start, written_->number),
      is_asked_for ? Of(start, row) : Number(start, 0), place(start)};
  Assign(
      starting.Builder(), begun,
      Call(
          starting, begins.table, BuiltinFn::kEvaluationTableBegin,
          std::move(started), WordType()));
  const mir::LocalId into =
      DeclareAsIndex(starting, Of(starting.Builder(), begun));
  for (const ValueDefId id : at_place.parameters) {
    const ValueDef& set = layout_->sets[id.value];
    SetValue(starting, set, row, into);
    if (!values_before_.contains(set.value)) continue;
    const AttemptsCell& given = CellOf(set.value, true);
    MakeRoomIn(starting, given, into);
    StoreValue(
        starting, set.value, given, into,
        PathValue(*unit_, start, VariableOf(starting, set.value)));
  }
  if (!is_asked_for) {
    const mir::ExprId is_none =
        BuildConditionNot(*unit_, block, IsEvaluation(block, begun));
    block.AppendIfThen(is_none, std::move(starts));
    if (!is_waited_for) {
      std::vector<mir::ExprId> runs = asking(frame);
      runs.push_back(Of(block, begun));
      Do(frame, begins.table, BuiltinFn::kEvaluationTableRunFor,
         std::move(runs));
      return {};
    }
    Do(frame, begins.table, BuiltinFn::kEvaluationTableNeed,
       {Of(block, written_->number), Of(block, row), Of(block, begun),
        BuildMachineBool(*unit_, block, begins.needs->holds)});
    return {};
  }
  mir::Block joins;
  const WalkFrame joining = frame.WithBlock(&joins);
  std::vector<mir::ExprId> joined = asking(joining);
  joined.push_back(Of(joining.Builder(), begun));
  Do(joining, begins.table, BuiltinFn::kEvaluationTableJoin, std::move(joined));
  block.AppendStmt(
      mir::IfStmt{
          .condition = IsEvaluation(block, begun),
          .then_scope = block.AddScope(std::move(joins)),
          .else_scope = block.AddScope(std::move(starts))});
  return {};
}

auto AttemptsTable::TakeBegun(const WalkFrame& frame, LaidTableId id)
    -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  const auto next = [&](const WalkFrame& at) {
    return Call(at, id, BuiltinFn::kEvaluationTableNextBegun, {}, WordType());
  };
  const mir::LocalId begun = DeclareLocal(frame, next(frame));
  mir::Block takes;
  const WalkFrame at = frame.WithBlock(&takes);
  mir::Builder in = at.Builder();
  const auto rows = [&] { return Number(in, support::kEvaluationsOfABlock); };
  const mir::LocalId number =
      DeclareLocal(at, Apply(in, BinaryOp::kDiv, Of(in, begun), rows()));
  const mir::LocalId row = DeclareLocal(
      at, Apply(
              in, BinaryOp::kShl, Number(in, 1),
              Apply(in, BinaryOp::kMod, Of(in, begun), rows())));
  auto took = InBlock(at, id, number, row, [&](const WalkFrame& taking) {
    return TakeEvaluations(taking, id);
  });
  if (!took) return took;
  Assign(in, begun, next(at));
  block.AppendStmt(
      mir::WhileStmt{
          .condition = IsEvaluation(block, begun),
          .scope = block.AddScope(std::move(takes))});
  return RunLists(frame, ListsWithin(id));
}

void AttemptsTable::Resolve(const WalkFrame& frame, LaidTableId id) const {
  const auto* property = std::get_if<EvaluatesProperty>(&Laid(id).evaluates);
  if (property == nullptr || !property->needs) return;
  mir::Builder block = frame.Builder();
  const ToldWords& told = *property->told;
  Do(frame, id, BuiltinFn::kEvaluationTableResolve,
     {Number(block, told.holds.value), Number(block, told.fails.value),
      Number(block, told.waits.value)});
}

void AttemptsTable::ResolveAsItStands(
    const WalkFrame& frame, LaidTableId id) const {
  mir::Builder block = frame.Builder();
  const ToldWords& told = *layout_->PropertyOf(id).told;
  Do(frame, id, BuiltinFn::kEvaluationTableResolveAsItStands,
     {Number(block, told.holds.value), Number(block, told.would_hold.value),
      Number(block, told.would_fail.value)});
}

auto AttemptsTable::TraceEnd(const WalkFrame& frame, const WritesOutcome& run)
    -> diag::Result<void> {
  ReachInner(frame, kAttemptsTable);
  const mir::LocalId count =
      HasTablesInside()
          ? DeclareLocal(
                frame,
                Call(
                    frame, kAttemptsTable, BuiltinFn::kEvaluationTableBeginTick,
                    {Number(frame.Builder(), 0)}, WordType()))
          : DeclareBlocks(frame, kAttemptsTable);
  return TakeTraceEnd(
      frame, kAttemptsTable, count,
      [&](const WalkFrame& at, const Answers& answers) {
        if (const auto& vacuity = layout_->vacuity; vacuity.has_value()) {
          Join(
              at.Builder(), vacuity->nonvacuous,
              AnswerAsItStands(at, vacuity->vacuous).fails);
        }
        return Settle(at, answers, run);
      });
}

// A table evaluating a sequence has nothing to say: no match ends past the last
// tick, and who still waits for one is known around it.
auto AttemptsTable::TakeTraceEnd(
    const WalkFrame& frame, LaidTableId id, mir::LocalId count,
    const WritesAnswers& answers) -> diag::Result<void> {
  for (const LaidTableId inner : EvaluatedInside(id)) {
    const EvaluatesProperty& evaluated = layout_->PropertyOf(inner);
    auto took = TakeTraceEnd(
        frame, inner, DeclareBlocks(frame, inner),
        [&](const WalkFrame& at, const Answers& would) -> diag::Result<void> {
          mir::Builder block = at.Builder();
          const ToldWords& told = *evaluated.told;
          Keep(block, told.would_hold, WordOf(block, would.holds));
          Keep(block, told.would_fail, WordOf(block, would.fails));
          return {};
        });
    if (!took) return took;
    if (evaluated.needs) ResolveAsItStands(frame, inner);
  }
  return ForEachBlock(frame, id, count, [&](const WalkFrame& at) {
    return answers(at, AnswerAsItStands(at, layout_->PropertyOf(id).places));
  });
}

auto AttemptsTable::EvaluatedInside(LaidTableId id) const
    -> std::vector<LaidTableId> {
  std::vector<LaidTableId> evaluated;
  std::ranges::copy_if(
      Laid(id).inner, std::back_inserter(evaluated), [&](LaidTableId inner) {
        return std::holds_alternative<EvaluatesProperty>(Laid(inner).evaluates);
      });
  return evaluated;
}

auto AttemptsTable::AnswerAsItStands(
    const WalkFrame& frame, std::span<const EvaluatedFrom> places) const
    -> Answers {
  std::vector<Answers> parts;
  parts.reserve(places.size());
  for (const EvaluatedFrom& place : places) {
    parts.push_back(AnswerAsItStands(frame, place.property));
  }
  return Merge(frame, parts);
}

void AttemptsTable::ShareInside(const WalkFrame& frame, LaidTableId id) {
  for (const LaidTableId inner : Laid(id).inner) {
    ShareInside(frame, inner);
    ShareWhereAlike(frame, inner);
  }
}

void AttemptsTable::ShareWhereAlike(const WalkFrame& frame, LaidTableId id) {
  std::vector<KeptValueId> values;
  for (const auto& [value, cell] : values_) {
    if (layout_->values[value.value].table == id) values.push_back(value);
  }
  if (values.empty()) return;
  mir::Builder block = frame.Builder();
  mir::Block shares;
  const WalkFrame at = frame.WithBlock(&shares);
  InEachBlock(
      at, id, [&](const WalkFrame& each) { ShareAlikeInBlock(each, values); });
  Do(at, id, BuiltinFn::kEvaluationTableMakeRoom, {});
  block.AppendIfThen(
      Call(
          frame, id, BuiltinFn::kEvaluationTableLacksRoom, {},
          unit_->builtins.machine_bool),
      std::move(shares));
}

void AttemptsTable::ShareAlikeInBlock(
    const WalkFrame& frame, std::span<const KeptValueId> values) {
  mir::Builder block = frame.Builder();
  std::vector<std::pair<KeptValueId, mir::LocalId>> read_by;
  for (const KeptValueId value : values) {
    const KeptValue& kept = layout_->values[value.value];
    std::vector<mir::ExprId> rows;
    for (const KeptWordId word : kept.live_in)
      rows.push_back(Kept(block, word));
    for (const WaitQueueId queue : kept.live_in_queues) {
      rows.push_back(OnQueue(
          frame, BuiltinFn::kEvaluationTableWaiting, queue, {}, WordType()));
    }
    if (rows.empty()) continue;
    read_by.emplace_back(value, DeclareLocal(frame, Union(block, rows)));
  }
  const mir::TypeId bool_type = unit_->builtins.machine_bool;
  const mir::LocalId live = DeclareLocal(
      frame, Kept(block, KeptWordId{support::kLiveEvaluationsWord}));
  ForEachRow(frame, live, [&](const WalkFrame& each, mir::LocalId row) {
    mir::Builder of_row = each.Builder();
    const mir::LocalId alike = DeclareLocal(
        each, Call(
                  each, written_->table, BuiltinFn::kEvaluationTableStandingAs,
                  {Of(of_row, written_->number), Of(of_row, row)}, WordType()));
    ForEachRow(each, alike, [&](const WalkFrame& pair, mir::LocalId other) {
      mir::Builder both = pair.Builder();
      const mir::LocalId same =
          DeclareLocal(pair, BuildMachineBool(*unit_, both, true));
      for (const auto& [value, reading] : read_by) {
        mir::Block compares;
        const WalkFrame compared = pair.WithBlock(&compares);
        mir::Builder in = compared.Builder();
        const auto of = [&](mir::LocalId which) {
          return PathValue(
              *unit_, in,
              ValueAt(
                  compared, CellOf(value, false), value,
                  DeclareRowNumber(compared, which),
                  support::Mutability::kReadOnly));
        };
        const mir::ExprId left = of(row);
        AssignLocal(
            *unit_, in, same, BuildBitIdentity(*unit_, in, left, of(other)));
        const std::array asks{
            both.ReadLocal(same, bool_type),
            IsAny(both, And(both, Of(both, reading), Of(both, row)))};
        both.AppendIfThen(AllHold(*unit_, both, asks), std::move(compares));
      }
      mir::Block shares;
      const WalkFrame shared = pair.WithBlock(&shares);
      mir::Builder in = shared.Builder();
      Do(shared, written_->table, BuiltinFn::kEvaluationTableShare,
         {Of(in, written_->number), Of(in, row), Of(in, other)});
      both.AppendIfThen(both.ReadLocal(same, bool_type), std::move(shares));
    });
  });
}

auto AttemptsTable::CellOf(KeptValueId value, bool as_before) const
    -> const AttemptsCell& {
  return (as_before ? values_before_ : values_).at(value);
}

auto AttemptsTable::ValueType(KeptValueId value) const -> mir::TypeId {
  return KeptValueType(action_->Owner(), action_->HirBody(), *layout_, value);
}

auto AttemptsTable::DeclareRowNumber(
    const WalkFrame& frame, mir::LocalId row) const -> mir::LocalId {
  mir::Builder block = frame.Builder();
  const mir::ExprId number = block.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target = BuiltinFn::kEvaluationRowNumber,
              .receiver = std::nullopt},
          {Of(block, written_->number), Of(block, row)}, WordType()));
  return DeclareAsIndex(frame, number);
}

auto AttemptsTable::DeclareAsIndex(
    const WalkFrame& frame, mir::ExprId number) const -> mir::LocalId {
  return DeclareLocal(
      frame, frame.Builder().Add(
                 mir::Expr{
                     .data = mir::CastExpr{.operand = number},
                     .type = unit_->builtins.machine_int64}));
}

auto AttemptsTable::VariableOf(
    const WalkFrame& frame, const ValueSource& source) const -> AccessPath {
  mir::Builder block = frame.Builder();
  return AccessPath{
      .owner = std::visit(
          Overloaded{
              [&](hir::ProceduralVarId var) {
                return block.Add(
                    LowerProceduralVarRefExpr(*action_, frame, var));
              },
              [&](RepetitionCountId count) {
                return block.LocalPlace(
                    counts_.at(count), unit_->builtins.int_type);
              },
              [&](SavedOperandId saved) {
                return block.Add(frame.bindings->MakeBindingPlace(
                    frame.bindings->EnsureCarrier(saved_.at(saved.value)),
                    block));
              }},
          source),
      .descent = {}};
}
auto AttemptsTable::VariableOf(const WalkFrame& frame, KeptValueId value) const
    -> AccessPath {
  return VariableOf(frame, layout_->values[value.value].source);
}

auto AttemptsTable::ValueAt(
    const WalkFrame& frame, const AttemptsCell& cell, KeptValueId value,
    mir::LocalId number, support::Mutability mutability) const -> AccessPath {
  mir::Builder block = frame.Builder();
  const mir::ExprId array = AttemptsCellPlace(*unit_, frame, cell);
  return AccessPath{
      .owner = UncheckedElement(
          *unit_, block, array,
          block.ReadLocal(number, unit_->builtins.machine_int64),
          ValueType(value), mutability),
      .descent = {}};
}

// Grown to twice the number, so the cells are made again only as often as the
// count of rows doubles.
void AttemptsTable::MakeRoomIn(
    const WalkFrame& frame, const AttemptsCell& cell,
    mir::LocalId number) const {
  mir::Builder block = frame.Builder();
  const mir::TypeId int_type = unit_->builtins.machine_int64;
  const auto array = [&](const WalkFrame& at) {
    return AccessPath{
        .owner = AttemptsCellPlace(*unit_, at, cell), .descent = {}};
  };
  mir::Block grows;
  const WalkFrame at = frame.WithBlock(&grows);
  mir::Builder in = at.Builder();
  const mir::ExprId count = mir::BuildMachineIntBinary(
      *unit_, in, BinaryOp::kAdd,
      mir::BuildMachineIntBinary(
          *unit_, in, BinaryOp::kMul, in.ReadLocal(number, int_type),
          mir::BuildMachineIntLiteral(*unit_, in, 2)),
      mir::BuildMachineIntLiteral(*unit_, in, 1));
  const mir::ExprId grown = in.Add(BuildDynamicArrayNew(
      *unit_, in, cell.type, count, PathValue(*unit_, in, array(at))));
  in.AppendStmt(
      mir::ExprStmt{
          .expr = in.Add(BuildStoreExpr(*unit_, in, array(at), grown))});
  block.AppendIfThen(
      mir::BuildMachineIntComparison(
          *unit_, block, BinaryOp::kGreaterEqual,
          block.ReadLocal(number, int_type),
          ElementCount(*unit_, block, cell.type, OwnerPlace(array(frame)))),
      std::move(grows));
}

auto AttemptsTable::DeclareSaved(const WalkFrame& frame) -> WalkFrame {
  bound_.clear();
  saved_.clear();
  if (!layout_->matured.has_value()) return frame;
  for (const SavedOperand& operand : layout_->matured->saved) {
    const BindingOriginId origin = DeclareSynthesizedLocal(
        action_->Owner(), frame,
        BuildDeclaredInitialValue(
            action_->Owner(), frame,
            action_->HirBody().exprs.Get(operand.reads.front()).type));
    saved_.push_back(origin);
    for (const hir::ExprId read : operand.reads) {
      bound_.push_back(BoundExpr{.expr = read, .origin = origin});
    }
  }
  return frame.WithBoundExprs(bound_);
}

auto AttemptsTable::DeclareVariables(const WalkFrame& frame)
    -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  for (const ValueSource& source : layout_->variables) {
    auto declared = std::visit(
        Overloaded{
            [&](hir::ProceduralVarId var) -> diag::Result<void> {
              auto declares = LowerVarDeclaration(*action_, frame, var);
              if (!declares) {
                return std::unexpected(std::move(declares.error()));
              }
              block.AppendStmt(*std::move(declares));
              return {};
            },
            [&](RepetitionCountId count) -> diag::Result<void> {
              counts_.insert_or_assign(
                  count,
                  DeclareLocal(frame, mir::BuildIntLiteral(*unit_, block, 0)));
              return {};
            },
            [](SavedOperandId) -> diag::Result<void> { return {}; }},
        source);
    if (!declared) return declared;
  }
  return {};
}

void AttemptsTable::AssignVariable(
    const WalkFrame& frame, const ValueSource& source,
    mir::ExprId value) const {
  mir::Builder block = frame.Builder();
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(BuildStoreExpr(
              *unit_, block, VariableOf(frame, source), value))});
}

void AttemptsTable::TakeValues(
    const WalkFrame& frame, std::span<const ValueUseId> reads, mir::LocalId row,
    mir::LocalId number) const {
  mir::Builder block = frame.Builder();
  for (const ValueUseId id : reads) {
    const ValueUse& read = layout_->reads[id.value];
    const ValueSource& var = layout_->values[read.value.value].source;
    const auto value = [&](const WalkFrame& at, bool as_before) {
      return PathValue(
          *unit_, at.Builder(),
          ValueAt(
              at, CellOf(read.value, as_before), read.value, number,
              support::Mutability::kReadOnly));
    };
    AssignVariable(frame, var, value(frame, false));
    if (!read.as_before) continue;
    mir::Block older;
    const WalkFrame at = frame.WithBlock(&older);
    AssignVariable(at, var, value(at, true));
    const mir::LocalId anew = written_->set_anew.at(read.value);
    block.AppendIfThen(
        IsAny(block, And(block, Of(block, anew), Of(block, row))),
        std::move(older));
  }
}

void AttemptsTable::StoreValue(
    const WalkFrame& frame, KeptValueId value, const AttemptsCell& cell,
    mir::LocalId number, mir::ExprId stored) const {
  mir::Builder block = frame.Builder();
  const AccessPath place =
      ValueAt(frame, cell, value, number, support::Mutability::kMutable);
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(BuildStoreExpr(*unit_, block, place, stored))});
}

void AttemptsTable::SetValue(
    const WalkFrame& frame, const ValueDef& set, mir::LocalId row,
    mir::LocalId number) const {
  mir::Builder block = frame.Builder();
  const AttemptsCell& cell = CellOf(set.value, false);
  MakeRoomIn(frame, cell, number);
  const auto anew = written_->set_anew.find(set.value);
  if (anew != written_->set_anew.end() && !set.first) {
    const AttemptsCell& before = CellOf(set.value, true);
    MakeRoomIn(frame, before, number);
    mir::Block keeps;
    const WalkFrame at = frame.WithBlock(&keeps);
    mir::Builder in = at.Builder();
    StoreValue(
        at, set.value, before, number,
        PathValue(
            *unit_, in,
            ValueAt(
                at, cell, set.value, number, support::Mutability::kReadOnly)));
    AddTo(in, anew->second, Of(in, row));
    block.AppendIfThen(
        IsAny(block, Without(block, Of(block, row), Of(block, anew->second))),
        std::move(keeps));
  }
  StoreValue(
      frame, set.value, cell, number,
      PathValue(*unit_, block, VariableOf(frame, set.value)));
}

auto AttemptsTable::RunAction(
    const WalkFrame& frame, const LaidAction& action, mir::LocalId row)
    -> diag::Result<void> {
  const mir::LocalId number = DeclareRowNumber(frame, row);
  TakeValues(frame, action.reads, row, number);
  auto ran = Run(frame, action.run, row);
  if (!ran) return ran;
  for (const ValueDefId set : action.sets) {
    SetValue(frame, layout_->sets[set.value], row, number);
  }
  return {};
}

auto AttemptsTable::Run(
    const WalkFrame& frame, const LaidRun& run, mir::LocalId row) const
    -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const EntersInstance& enters) {
            return Enter(frame.WithReadsAsOf(ReadsAsOf::kPreponed), enters);
          },
          [&](const RunsMatchItems& list) -> diag::Result<void> {
            if (list.caller.has_value()) {
              // It takes the values as they are ahead of what is assigned here.
              auto began =
                  Begin(frame, layout_->begins[list.caller->value], row);
              if (!began) return began;
            }
            return RunItems(frame, list.items, std::nullopt);
          },
          [&](const StartsCount& starts) -> diag::Result<void> {
            AssignVariable(
                frame, starts.count, mir::BuildIntLiteral(*unit_, block, 0));
            return {};
          },
          [&](const CountsRepetition& counts) -> diag::Result<void> {
            mir::Block more;
            const WalkFrame at = frame.WithBlock(&more);
            mir::Builder in = at.Builder();
            const mir::TypeId int_type = unit_->builtins.int_type;
            const mir::ExprId done = PathValue(
                *unit_, in, VariableOf(at, ValueSource{counts.count}));
            AssignVariable(
                at, counts.count,
                in.Add(
                    mir::MakeBinary(
                        *unit_, in.Body(), BinaryOp::kAdd, done,
                        mir::BuildIntLiteral(*unit_, in, 1), int_type)));
            block.AppendIfThen(
                CompareCount(
                    frame, BinaryOp::kLessThan, counts.count, counts.most),
                std::move(more));
            return {};
          }},
      run);
}

auto AttemptsTable::CompareCount(
    const WalkFrame& frame, BinaryOp op, RepetitionCountId count,
    std::uint32_t with) const -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const mir::ExprId done =
      PathValue(*unit_, block, VariableOf(frame, ValueSource{count}));
  return ReduceToCondition(
      *unit_, block,
      block.Add(
          mir::MakeBinary(
              *unit_, block.Body(), op, done,
              mir::BuildIntLiteral(*unit_, block, with),
              unit_->builtins.bit1)));
}

auto AttemptsTable::DeclareWhether(const WalkFrame& frame, const LaidTest& test)
    const -> diag::Result<mir::LocalId> {
  return std::visit(
      Overloaded{
          [&](const PropertyCondition& condition) {
            return DeclareWhetherHolds(
                *action_, frame.WithReadsAsOf(ReadsAsOf::kPreponed), condition);
          },
          [&](const CountReaches& reaches) -> diag::Result<mir::LocalId> {
            return DeclareLocal(
                frame, CompareCount(
                           frame, BinaryOp::kGreaterEqual, reaches.count,
                           reaches.least));
          }},
      test);
}

auto AttemptsTable::Enter(const WalkFrame& frame, const EntersInstance& enters)
    const -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  std::vector<mir::LocalId> actuals;
  actuals.reserve(enters.arguments.size());
  for (const hir::LocalArgument& argument : enters.arguments) {
    auto actual = action_->LowerExpr(
        action_->HirBody().exprs.Get(argument.actual), frame);
    if (!actual) return std::unexpected(std::move(actual.error()));
    actuals.push_back(DeclareLocal(frame, block.Add(*std::move(actual))));
  }
  const auto type_of = [&](hir::ProceduralVarId var) {
    return action_->HirBody().procedural_vars.Get(var).type;
  };
  for (std::size_t at = 0; at < actuals.size(); ++at) {
    const hir::ProceduralVarId formal = enters.arguments[at].formal;
    AssignVariable(
        frame, formal,
        block.ReadLocal(
            actuals[at], action_->Owner().TranslateType(type_of(formal))));
  }
  for (const hir::ProceduralVarId var : enters.at_default) {
    AssignVariable(
        frame, var,
        BuildDeclaredInitialValue(action_->Owner(), frame, type_of(var)));
  }
  return {};
}

auto AttemptsTable::RunItems(
    const WalkFrame& frame, std::span<const hir::MatchItem> items,
    std::optional<mir::LocalId> attempts) const -> diag::Result<void> {
  // An item reads sampled values, that of a local variable being the one it has
  // (LRM 16.5.1, 16.11).
  const WalkFrame sampled = frame.WithReadsAsOf(ReadsAsOf::kPreponed);
  for (const hir::MatchItem& item : items) {
    diag::Result<void> wrote;
    if (!CallsSubroutine(action_->HirBody(), item)) {
      wrote = item_(sampled, item);
    } else if (attempts.has_value()) {
      ForEachNumber(
          sampled, *attempts, [&](const WalkFrame& each, mir::LocalId) {
            wrote = item_(each, item);
          });
    }
    if (!wrote) return wrote;
  }
  return {};
}

auto AttemptsTable::WhereHolds(
    const WalkFrame& frame, mir::LocalId asking, const LaidCondition& condition,
    const WritesRows& holds, const WritesRows& otherwise)
    -> diag::Result<void> {
  if (condition.reads.empty()) {
    const auto of_all = [&](const WritesRows& write) -> WritesBlock {
      if (!write) return nullptr;
      return
          [&write, asking](const WalkFrame& at) { return write(at, asking); };
    };
    return WhereHolds(
        frame, asking, condition.test, of_all(holds), of_all(otherwise));
  }
  mir::Builder block = frame.Builder();
  mir::Block evaluated;
  const WalkFrame at = frame.WithBlock(&evaluated);
  mir::Builder in = at.Builder();
  const mir::LocalId holding = DeclareNobody(at);
  diag::Result<void> wrote;
  ForEachRow(at, asking, [&](const WalkFrame& each, mir::LocalId row) {
    TakeValues(each, condition.reads, row, DeclareRowNumber(each, row));
    auto held = DeclareWhether(each, condition.test);
    if (!held) {
      wrote = std::unexpected(std::move(held.error()));
      return;
    }
    mir::Builder tested = each.Builder();
    mir::Block joins;
    mir::Builder joining = tested.Into(joins);
    AddTo(joining, holding, Of(joining, row));
    tested.AppendIfThen(
        tested.ReadLocal(*held, unit_->builtins.machine_bool),
        std::move(joins));
  });
  if (!wrote) return wrote;
  const auto write_for = [&](mir::LocalId rows,
                             const WritesRows& write) -> diag::Result<void> {
    mir::Block written;
    auto done = write(at.WithBlock(&written), rows);
    if (!done) return done;
    in.AppendIfThen(IsAny(in, Of(in, rows)), std::move(written));
    return {};
  };
  if (otherwise) {
    wrote = write_for(
        DeclareLocal(at, Without(in, Of(in, asking), Of(in, holding))),
        otherwise);
    if (!wrote) return wrote;
  }
  wrote = write_for(holding, holds);
  if (!wrote) return wrote;
  block.AppendIfThen(IsAny(block, Of(block, asking)), std::move(evaluated));
  return {};
}

auto AttemptsTable::WhereHolds(
    const WalkFrame& frame, mir::LocalId asking, const LaidTest& test,
    const WritesBlock& holds, const WritesBlock& otherwise)
    -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  mir::Block evaluated;
  const WalkFrame at = frame.WithBlock(&evaluated);
  auto held = DeclareWhether(at, test);
  if (!held) return std::unexpected(std::move(held.error()));

  mir::Builder tested = at.Builder();
  const auto scope =
      [&](const WritesBlock& write) -> diag::Result<mir::BlockId> {
    mir::Block written;
    auto wrote = write(frame.WithBlock(&written));
    if (!wrote) return std::unexpected(std::move(wrote.error()));
    return tested.AddScope(std::move(written));
  };
  auto then_scope = scope(holds);
  if (!then_scope) return std::unexpected(std::move(then_scope.error()));
  std::optional<mir::BlockId> else_scope;
  if (otherwise) {
    auto written = scope(otherwise);
    if (!written) return std::unexpected(std::move(written.error()));
    else_scope = *written;
  }
  tested.AppendStmt(
      mir::IfStmt{
          .condition = tested.ReadLocal(*held, unit_->builtins.machine_bool),
          .then_scope = *then_scope,
          .else_scope = else_scope});
  block.AppendIfThen(IsAny(block, Of(block, asking)), std::move(evaluated));
  return {};
}

auto AttemptsTable::InProgressAt(
    const WalkFrame& frame, Rows begin, const AddsRows& waiting) const -> Rows {
  std::vector<mir::ExprId> rows;
  if (begin.has_value()) rows.push_back(Of(frame.Builder(), *begin));
  // One at its first tick waited for nothing before it.
  if (!written_->first.has_value()) waiting(rows);
  return DeclareUnion(frame, rows);
}

auto AttemptsTable::InProgressAt(
    const WalkFrame& frame, Rows begin, std::optional<KeptWordId> waiting) const
    -> Rows {
  return InProgressAt(frame, begin, [&](std::vector<mir::ExprId>& rows) {
    if (waiting.has_value()) rows.push_back(Kept(frame.Builder(), *waiting));
  });
}

auto AttemptsTable::DoneWaiting(const WalkFrame& frame, const Wait& wait) const
    -> Rows {
  if (written_->first.has_value()) return std::nullopt;
  mir::Builder block = frame.Builder();
  const auto released = [&](WaitQueueId queue, std::uint32_t least,
                            std::uint32_t most) {
    return DeclareLocal(
        frame, OnQueue(
                   frame, BuiltinFn::kEvaluationTableRelease, queue,
                   {Number(block, least), Number(block, most)}, WordType()));
  };
  return std::visit(
      Overloaded{
          [&](const WaitForNext& next) {
            const mir::LocalId over =
                DeclareLocal(frame, Kept(block, next.word));
            Keep(block, next.word, Number(block, 0));
            return over;
          },
          [&](const WaitFromNext& next) {
            return DeclareLocal(frame, Kept(block, next.word));
          },
          [&](const WaitFrom& from) {
            Join(
                block, from.released,
                released(from.queue, from.least, from.least));
            return DeclareLocal(frame, Kept(block, from.released));
          },
          [&](const WaitWindow& window) {
            return released(window.queue, window.least, window.most);
          }},
      wait);
}

void AttemptsTable::BeginWait(
    const WalkFrame& frame, const Wait& wait, Rows rows,
    std::uint32_t seen) const {
  if (!rows.has_value()) return;
  mir::Builder block = frame.Builder();
  const auto in_queue = [&](WaitQueueId queue) {
    mir::Block joins;
    const WalkFrame at = frame.WithBlock(&joins);
    mir::Builder in = at.Builder();
    in.AppendStmt(
        mir::ExprStmt{
            .expr = OnQueue(
                at, BuiltinFn::kEvaluationTableWait, queue,
                {Of(in, *rows), Number(in, seen)}, unit_->builtins.void_type)});
    block.AppendIfThen(IsAny(block, Of(block, *rows)), std::move(joins));
  };
  std::visit(
      Overloaded{
          [&](const WaitForNext& next) {
            if (seen < 1) Join(block, next.word, rows);
          },
          [&](const WaitFromNext& next) { Join(block, next.word, rows); },
          [&](const WaitFrom& from) { in_queue(from.queue); },
          [&](const WaitWindow& window) {
            if (seen < window.most) in_queue(window.queue);
          }},
      wait);
}

auto AttemptsTable::TakingWays(
    const WalkFrame& frame, std::span<const Way> ways, Rows began, Rows matched,
    std::vector<mir::ExprId>& arrived) const -> Rows {
  mir::Builder block = frame.Builder();
  std::vector<mir::ExprId> took;
  for (const Way& way : ways) {
    const Rows from = way.from_start ? began : matched;
    if (way.at_once && from.has_value()) took.push_back(Of(block, *from));
    if (way.wait.has_value()) {
      // A wait beginning at this tick is not over at it.
      const Rows over = DoneWaiting(frame, *way.wait);
      BeginWait(frame, *way.wait, from, 0);
      if (over.has_value()) {
        took.push_back(Of(block, *over));
        arrived.push_back(Of(block, *over));
      }
    }
  }
  return DeclareUnion(frame, took);
}

auto AttemptsTable::MatchedWhere(
    const WalkFrame& frame, const LaidCondition& condition, Rows begin)
    -> diag::Result<Rows> {
  if (!begin.has_value()) return std::nullopt;
  const mir::LocalId matched = DeclareNobody(frame);
  auto wrote = WhereHolds(
      frame, *begin, condition,
      [&](const WalkFrame& at, mir::LocalId rows) -> diag::Result<void> {
        Assign(at.Builder(), matched, Of(at.Builder(), rows));
        return {};
      },
      nullptr);
  if (!wrote) return std::unexpected(std::move(wrote.error()));
  return matched;
}

auto AttemptsTable::MatchedConcatenation(
    const WalkFrame& frame, const Concatenates& parts, Rows begin,
    std::vector<mir::ExprId>& arrived) -> diag::Result<Rows> {
  Rows head;
  if (parts.head.has_value()) {
    auto matched = Matched(frame, *parts.head, begin, arrived);
    if (!matched) return matched;
    head = *matched;
  }
  Rows ends;
  if (parts.tail.has_value()) {
    const Rows begins = TakingWays(frame, parts.to_tail, begin, head, arrived);
    auto matched = Matched(frame, *parts.tail, begins, arrived);
    if (!matched) return matched;
    ends = *matched;
  }
  return AnyOf(
      frame, {ends, TakingWays(frame, parts.to_end, begin, head, arrived)});
}

auto AttemptsTable::MatchedThroughout(
    const WalkFrame& frame, const MatchesThroughout& throughout, Rows begin,
    std::vector<mir::ExprId>& arrived) -> diag::Result<Rows> {
  const Rows asking = InProgressAt(frame, begin, throughout.waiting);
  if (!asking.has_value()) return std::nullopt;
  mir::Builder block = frame.Builder();
  arrived.push_back(Of(block, *asking));
  const KeptRegion& part = layout_->RegionOf(throughout.sequence);
  const auto keep_waiting = [&] {
    if (!throughout.waiting.has_value()) return;
    Keep(
        block, *throughout.waiting,
        WordOf(block, WaitingIn(frame, throughout.sequence)));
  };
  // The condition is read ahead of what the sequence sets at this tick.
  if (CallsSubroutine(*layout_, throughout.sequence)) {
    auto holds = MatchedWhere(frame, throughout.condition, asking);
    if (!holds) return holds;
    std::vector<mir::ExprId> among_asking;
    auto ends = Matched(frame, throughout.sequence, begin, among_asking);
    if (!ends) return ends;
    const Rows over = Except(frame, asking, {*holds});
    if (over.has_value()) Withdraw(frame, part, *over);
    keep_waiting();
    return InBoth(frame, *holds, *ends);
  }
  const mir::LocalId matched = DeclareNobody(frame);
  auto wrote = WhereHolds(
      frame, *asking, throughout.condition,
      [&](const WalkFrame& at, mir::LocalId rows) -> diag::Result<void> {
        const Rows begins = rows == *asking ? begin : InBoth(at, begin, rows);
        std::vector<mir::ExprId> among_asking;
        auto ends = Matched(at, throughout.sequence, begins, among_asking);
        if (!ends) return std::unexpected(std::move(ends.error()));
        Assign(at.Builder(), matched, WordOf(at.Builder(), *ends));
        return {};
      },
      [&](const WalkFrame& at, mir::LocalId rows) -> diag::Result<void> {
        Withdraw(at, part, rows);
        return {};
      });
  if (!wrote) return std::unexpected(std::move(wrote.error()));
  keep_waiting();
  return matched;
}

auto AttemptsTable::MatchedAtCount(
    const WalkFrame& frame, const MatchesAtCount& at_count, Rows begin,
    std::vector<mir::ExprId>& arrived) -> diag::Result<Rows> {
  mir::Builder block = frame.Builder();
  const std::optional<Wait>& counted = at_count.counted;
  const std::optional<KeptWordId>& between = at_count.between;
  const Rows asking =
      InProgressAt(frame, begin, [&](std::vector<mir::ExprId>& waiting) {
        if (counted.has_value()) AddWaiting(frame, *counted, waiting);
        if (between.has_value()) waiting.push_back(Kept(block, *between));
      });
  if (!asking.has_value()) return std::nullopt;
  arrived.push_back(Of(block, *asking));

  const mir::LocalId matched = DeclareNobody(frame);
  const bool of_each = !at_count.condition.reads.empty();
  const auto joins_matched = [&](mir::Builder in, mir::ExprId rows) {
    AddTo(in, matched, rows);
  };
  // The tick it begins at is counted where the condition holds at it.
  const WritesRows counts = [&](const WalkFrame& at,
                                mir::LocalId rows) -> diag::Result<void> {
    mir::Builder in = at.Builder();
    if (counted.has_value()) {
      const Rows began = InBoth(at, begin, rows);
      Rows over = DoneWaiting(at, *counted);
      if (of_each) {
        BeginWait(at, *counted, Except(at, over, {rows}), 0);
        over = InBoth(at, over, rows);
      }
      const Rows at_first = SpanOf(*counted).first == 1 ? began : std::nullopt;
      joins_matched(in, WordOf(in, AnyOf(at, {over, at_first})));
      BeginWait(at, *counted, began, 1);
    }
    if (between.has_value()) {
      Drop(in, *between, rows);
      Join(in, *between, InBoth(at, matched, rows));
    }
    return {};
  };
  WritesRows stays;
  if (begin.has_value() || between.has_value()) {
    stays = [&](const WalkFrame& at, mir::LocalId rows) -> diag::Result<void> {
      mir::Builder in = at.Builder();
      const Rows began = InBoth(at, begin, rows);
      if (counted.has_value()) BeginWait(at, *counted, began, 0);
      if (between.has_value()) {
        if (at_count.none_is_enough) Join(in, *between, began);
        joins_matched(in, And(in, Kept(in, *between), Of(in, rows)));
      }
      return {};
    };
  }
  auto wrote = WhereHolds(frame, *asking, at_count.condition, counts, stays);
  if (!wrote) return std::unexpected(std::move(wrote.error()));
  return matched;
}

auto AttemptsTable::MatchedTogether(
    const WalkFrame& frame, LaidSequenceId id, const MatchesTogether& together,
    Rows begin, std::vector<mir::ExprId>& arrived) -> diag::Result<Rows> {
  if (EndsAtOnce(*layout_, together.lhs) &&
      EndsAtOnce(*layout_, together.rhs)) {
    auto lhs = Matched(frame, together.lhs, begin, arrived);
    if (!lhs) return lhs;
    if (CallsSubroutine(*layout_, together.rhs)) {
      auto rhs = Matched(frame, together.rhs, begin, arrived);
      if (!rhs) return rhs;
      return InBoth(frame, *lhs, *rhs);
    }
    // The right side is read only where the left one matches.
    return Matched(frame, together.rhs, *lhs, arrived);
  }
  mir::Builder block = frame.Builder();
  const Rows came = InProgressAt(frame, begin, together.waiting);
  if (came.has_value()) arrived.push_back(Of(block, *came));
  std::vector<mir::ExprId> among_came;
  auto lhs = Matched(frame, together.lhs, begin, among_came);
  if (!lhs) return lhs;
  auto rhs = Matched(frame, together.rhs, begin, among_came);
  if (!rhs) return rhs;

  const Rows left = WaitingIn(frame, together.lhs);
  const Rows right = WaitingIn(frame, together.rhs);
  const Rows both = InBoth(frame, left, right);
  const mir::LocalId over = DeclareLocal(
      frame, WordOf(block, Except(frame, AnyOf(frame, {left, right}), {both})));
  if (both.has_value() && layout_->compared.contains(id)) {
    AddWithNoSharedEnd(
        frame, *both, over,
        [&](Comparison& comparison, const WalkFrame& each, mir::LocalId row) {
          const mir::LocalId ends_left =
              DeclareEnds(comparison, each, row, together.lhs);
          const mir::LocalId ends_right =
              DeclareEnds(comparison, each, row, together.rhs);
          const mir::Builder at = each.Builder();
          return OnSets(
              each, comparison.sets, BuiltinFn::kTickSetsShareAny,
              {Of(at, ends_left), Of(at, ends_right)},
              unit_->builtins.machine_bool);
        });
  }
  mir::Block leaves;
  const WalkFrame at = frame.WithBlock(&leaves);
  Withdraw(at, layout_->RegionOf(together.lhs), over);
  Withdraw(at, layout_->RegionOf(together.rhs), over);
  block.AppendIfThen(IsAny(block, Of(block, over)), std::move(leaves));
  if (together.waiting.has_value()) {
    Keep(block, *together.waiting, WordOf(block, Except(frame, both, {over})));
  }
  return InBoth(frame, *lhs, *rhs);
}

auto AttemptsTable::SetsType() const -> mir::TypeId {
  return mir::LibraryTypeOf(unit_->types, support::LibraryDecl::kTickSets);
}

auto AttemptsTable::SetsPointer() const -> mir::TypeId {
  return mir::BorrowedPointerTo(
      unit_->types, SetsType(), support::Mutability::kMutable);
}

auto AttemptsTable::OnSets(
    const WalkFrame& frame, mir::LocalId sets, BuiltinFn entry,
    std::vector<mir::ExprId> arguments, mir::TypeId type) const -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const mir::ExprId place = block.Add(
      mir::MakeDerefExpr(block.ReadLocal(sets, SetsPointer()), SetsType()));
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = entry, .receiver = place}, std::move(arguments),
          type));
}

auto AttemptsTable::DeclareTicks(
    const WalkFrame& frame, mir::LocalId sets, std::uint64_t first,
    std::uint64_t last) const -> mir::LocalId {
  mir::Builder block = frame.Builder();
  return DeclareLocal(
      frame, OnSets(
                 frame, sets, BuiltinFn::kTickSetsBetween,
                 {Number(block, first), Number(block, last)}, WordType()));
}

auto AttemptsTable::DeclareSet(
    const WalkFrame& frame, const Comparison& comparison, BuiltinFn entry,
    std::initializer_list<mir::LocalId> of) const -> mir::LocalId {
  std::vector<mir::ExprId> sets;
  sets.reserve(of.size());
  for (const mir::LocalId set : of) sets.push_back(Of(frame.Builder(), set));
  return DeclareLocal(
      frame,
      OnSets(frame, comparison.sets, entry, std::move(sets), WordType()));
}

auto AttemptsTable::DeclareSum(
    const WalkFrame& frame, const Comparison& comparison, mir::LocalId from,
    mir::LocalId after) const -> mir::LocalId {
  if (from == comparison.now) return after;
  if (after == comparison.now) return from;
  return DeclareSet(frame, comparison, BuiltinFn::kTickSetsSum, {from, after});
}

auto AttemptsTable::DeclareBothSets(
    const Comparison& comparison, std::optional<mir::LocalId> into,
    mir::LocalId set) const -> mir::LocalId {
  if (!into.has_value()) return set;
  return DeclareSet(
      comparison.once, comparison, BuiltinFn::kTickSetsUnion, {*into, set});
}

auto AttemptsTable::DeclareAlong(
    const Comparison& comparison, const Way& way, mir::LocalId after) const
    -> mir::LocalId {
  if (!way.wait.has_value()) return after;
  const TickSpan span = SpanOf(*way.wait);
  return DeclareSum(
      comparison.once, comparison,
      DeclareTicks(
          comparison.once, comparison.sets, way.at_once ? 0 : span.first,
          span.last.value_or(support::kNoLastTick)),
      after);
}

void AttemptsTable::AddWithNoSharedEnd(
    const WalkFrame& frame, mir::LocalId rows, mir::LocalId over,
    const WritesShared& shared) {
  mir::Builder block = frame.Builder();
  mir::Block compares;
  const WalkFrame once = frame.WithBlock(&compares);
  mir::Builder in = once.Builder();
  const mir::LocalId sets = DeclareLocal(
      once, Call(
                once, kAttemptsTable, BuiltinFn::kEvaluationTableSets, {},
                SetsPointer()));
  in.AppendStmt(
      mir::ExprStmt{
          .expr = OnSets(
              once, sets, BuiltinFn::kTickSetsClear, {},
              unit_->builtins.void_type)});
  Comparison comparison{
      .once = once,
      .sets = sets,
      .none = DeclareTicks(once, sets, 1, 0),
      .now = DeclareTicks(once, sets, 0, 0),
      .lengths = {},
      .begun_lengths = {}};
  ForEachRow(once, rows, [&](const WalkFrame& each, mir::LocalId row) {
    const mir::ExprId shares = shared(comparison, each, row);
    mir::Builder at = each.Builder();
    mir::Block apart;
    const mir::Builder joins = at.Into(apart);
    AddTo(joins, over, Of(joins, row));
    at.AppendIfThen(BuildConditionNot(*unit_, at, shares), std::move(apart));
  });
  block.AppendIfThen(IsAny(block, Of(block, rows)), std::move(compares));
}

auto AttemptsTable::LengthOf(Comparison& comparison, LaidSequenceId id)
    -> mir::LocalId {
  const auto known = comparison.lengths.find(id);
  if (known != comparison.lengths.end()) return known->second;
  const auto set = [&](BuiltinFn entry,
                       std::initializer_list<mir::LocalId> of) {
    return DeclareSet(comparison.once, comparison, entry, of);
  };
  const auto ticks = [&](std::uint64_t first, std::uint64_t last) {
    return DeclareTicks(comparison.once, comparison.sets, first, last);
  };
  const auto together = [&](LaidSequenceId lhs, LaidSequenceId rhs,
                            BuiltinFn entry) {
    const mir::LocalId left = LengthOf(comparison, lhs);
    return set(entry, {left, LengthOf(comparison, rhs)});
  };
  const mir::LocalId length = std::visit(
      Overloaded{
          [&](const MatchesWhere&) { return comparison.now; },
          [&](const Concatenates& parts) {
            std::optional<mir::LocalId> whole;
            const auto along = [&](const Way& way, mir::LocalId after) {
              mir::LocalId from = DeclareAlong(comparison, way, after);
              if (!way.from_start) {
                from = DeclareSum(
                    comparison.once, comparison,
                    LengthOf(comparison, *parts.head), from);
              }
              whole = DeclareBothSets(comparison, whole, from);
            };
            for (const Way& way : parts.to_tail) {
              along(way, LengthOf(comparison, *parts.tail));
            }
            for (const Way& way : parts.to_end) along(way, comparison.now);
            return whole.value_or(comparison.none);
          },
          [&](const MatchesThroughout& throughout) {
            return LengthOf(comparison, throughout.sequence);
          },
          // It begins at a tick the condition can hold at already.
          [&](const MatchesAtCount& at_count) {
            const bool at_first =
                at_count.none_is_enough || !at_count.counted.has_value();
            return ticks(
                at_first ? 0 : SpanOf(*at_count.counted).first - 1,
                support::kNoLastTick);
          },
          [&](const MatchesEither& either) {
            return together(either.lhs, either.rhs, BuiltinFn::kTickSetsUnion);
          },
          [&](const MatchesTogether& pair) {
            return together(pair.lhs, pair.rhs, BuiltinFn::kTickSetsShared);
          },
          [&](const MatchesBoth& both) {
            const mir::LocalId left = LengthOf(comparison, both.lhs.sequence);
            const mir::LocalId right = LengthOf(comparison, both.rhs.sequence);
            mir::LocalId whole = set(BuiltinFn::kTickSetsLater, {left, right});
            if (both.lhs.empty) {
              whole = DeclareBothSets(comparison, whole, right);
            }
            if (both.rhs.empty) {
              whole = DeclareBothSets(comparison, whole, left);
            }
            return whole;
          },
          [&](const MatchesFirst& first) {
            return LengthOf(comparison, first.sequence);
          },
          [&](const MatchesRepeatedly& repeats) {
            return DeclareSum(
                comparison.once, comparison, LengthOf(comparison, repeats.body),
                DeclareRepetitions(comparison, repeats));
          },
          [&](const MatchesEvaluated& evaluated) {
            return LengthOf(
                comparison,
                layout_->SequenceOf(layout_->TableOf(evaluated.begins)).root);
          },
          [&](const MatchesRunning& running) {
            return LengthOf(comparison, running.sequence);
          }},
      layout_->sequences.Get(id));
  comparison.lengths.emplace(id, length);
  return length;
}

auto AttemptsTable::DeclareRepetitions(
    const WalkFrame& frame, const Comparison& comparison, mir::LocalId body,
    mir::ExprId done, std::uint64_t least, std::uint64_t most) const
    -> mir::LocalId {
  const mir::LocalId one = DeclareSum(
      frame, comparison, body, DeclareTicks(frame, comparison.sets, 1, 1));
  mir::Builder block = frame.Builder();
  return DeclareLocal(
      frame,
      OnSets(
          frame, comparison.sets, BuiltinFn::kTickSetsRepeated,
          {Of(block, one), done, Number(block, least), Number(block, most)},
          WordType()));
}

auto AttemptsTable::DeclareRepetitions(
    Comparison& comparison, const MatchesRepeatedly& repeats) -> mir::LocalId {
  const mir::LocalId body = LengthOf(comparison, repeats.body);
  return DeclareRepetitions(
      comparison.once, comparison, body, Number(comparison.once.Builder(), 0),
      0, support::kNoLastTick);
}

auto AttemptsTable::DeclareRepetitions(
    const WalkFrame& frame, Comparison& comparison,
    const LaidRepetition& repetition, mir::ExprId done) -> mir::LocalId {
  const EvaluatedFrom& body =
      layout_->PropertyOf(repetition.table).places[repetition.body.value];
  return DeclareRepetitions(
      frame, comparison, LengthOf(comparison, body.property, body.repetition),
      done, repetition.least,
      repetition.most.has_value() ? *repetition.most : support::kNoLastTick);
}

auto AttemptsTable::LengthOf(
    Comparison& comparison, BeginsId id, std::optional<LaidRepetitionId> in)
    -> mir::LocalId {
  const BeginsEvaluation& begins = layout_->begins[id.value];
  const EvaluatedFrom& from =
      layout_->PropertyOf(begins.table).places[begins.place.value];
  if (from.repetition == in) {
    const bool is_end =
        in.has_value() && layout_->repetitions[in->value].ended == begins.place;
    return is_end ? comparison.now : LengthOf(comparison, from.property, in);
  }
  // It is where the first of a repetition begins.
  const LaidRepetition& repetition =
      layout_->repetitions[from.repetition->value];
  const mir::LocalId first =
      LengthOf(comparison, from.property, from.repetition);
  const mir::LocalId others = DeclareRepetitions(
      comparison.once, comparison, repetition,
      Number(comparison.once.Builder(), 1));
  return DeclareSum(
      comparison.once, comparison,
      DeclareSum(comparison.once, comparison, first, others),
      LengthOf(comparison, repetition.follows, in));
}

auto AttemptsTable::LengthOf(
    Comparison& comparison, LaidPropertyId id,
    std::optional<LaidRepetitionId> in) -> mir::LocalId {
  const auto known = comparison.begun_lengths.find({id, in});
  if (known != comparison.begun_lengths.end()) return known->second;
  const LaidProperty& property = layout_->properties.Get(id);
  const auto then = [&](mir::LocalId made, BeginsId begins) {
    return DeclareSum(
        comparison.once, comparison, made, LengthOf(comparison, begins, in));
  };
  const auto any_operand = [&](const auto&) {
    std::optional<mir::LocalId> any;
    for (const LaidPropertyId operand : OperandsOf(property)) {
      any = DeclareBothSets(comparison, any, LengthOf(comparison, operand, in));
    }
    return any.value_or(comparison.none);
  };
  const auto is_no_match = [](const auto&) -> mir::LocalId {
    throw InternalError(
        "LengthOf: a property that is not what a match goes on to");
  };
  const mir::LocalId length = std::visit(
      Overloaded{
          [&](const Implies& implies) {
            const mir::LocalId matches =
                LengthOf(comparison, implies.antecedent.sequence);
            return DeclareSum(
                comparison.once, comparison, matches,
                LengthOf(comparison, implies.consequent, in));
          },
          [&](const BothHold& both) { return any_operand(both); },
          [&](const Selects& selects) { return any_operand(selects); },
          [&](const Begins& begins) {
            return LengthOf(comparison, begins.begins, in);
          },
          [&](const EndsMatch&) { return comparison.now; },
          [&](const PairsMatches& pairs) {
            const SideTicks lhs = LengthOf(comparison, pairs.lhs);
            const SideTicks rhs = LengthOf(comparison, pairs.rhs);
            return then(
                DeclareMade(comparison.once, comparison, pairs, lhs, rhs),
                pairs.begins);
          },
          [&](const TakesFirst& first) {
            return then(LengthOf(comparison, first.of).ends, first.begins);
          },
          [&](const SequenceMatches& other) { return is_no_match(other); },
          [&](const AtNextStep& other) { return is_no_match(other); },
          [&](const Negates& other) { return is_no_match(other); },
          [&](const EitherHolds& other) { return is_no_match(other); },
          [&](const BothAgree& other) { return is_no_match(other); },
          [&](const Until& other) { return is_no_match(other); },
          [&](const Aborts& other) { return is_no_match(other); },
          [&](const Evaluated& other) { return is_no_match(other); }},
      property);
  comparison.begun_lengths.emplace(std::pair{id, in}, length);
  return length;
}

auto AttemptsTable::LengthOf(Comparison& comparison, const MatchesApart& side)
    -> SideTicks {
  const mir::LocalId ends = LengthOf(comparison, side.leads, std::nullopt);
  SideTicks ticks{.ends = ends, .goes_with = ends};
  for (const MatchEndId id : side.ends) {
    const MatchEnd& end = layout_->ends[id.value];
    if (!end.kept.has_value()) continue;
    const mir::LocalId from_then_on =
        DeclareTicks(comparison.once, comparison.sets, 0, support::kNoLastTick);
    if (end.is_empty) {
      ticks.goes_with = from_then_on;
      break;
    }
    ticks.goes_with =
        DeclareSum(comparison.once, comparison, ends, from_then_on);
  }
  return ticks;
}

auto AttemptsTable::DeclareMade(
    const WalkFrame& frame, const Comparison& comparison,
    const PairsMatches& pairs, const SideTicks& lhs, const SideTicks& rhs) const
    -> mir::LocalId {
  const auto with = [&](const SideTicks& side, const SideTicks& other) {
    return DeclareSet(
        frame, comparison, BuiltinFn::kTickSetsShared,
        {side.ends, other.goes_with});
  };
  const mir::LocalId ends_left = with(lhs, rhs);
  const auto is_kept = [&](const MatchesApart& side) {
    return std::ranges::any_of(side.ends, [&](MatchEndId id) {
      return layout_->ends[id.value].kept.has_value();
    });
  };
  // With neither side kept both end at the one tick.
  if (!is_kept(pairs.lhs) && !is_kept(pairs.rhs)) return ends_left;
  return DeclareSet(
      frame, comparison, BuiltinFn::kTickSetsUnion,
      {ends_left, with(rhs, lhs)});
}

void AttemptsTable::AddSet(
    const WalkFrame& frame, const Comparison& comparison, mir::LocalId into,
    mir::LocalId set) const {
  mir::Builder block = frame.Builder();
  Assign(
      block, into,
      OnSets(
          frame, comparison.sets, BuiltinFn::kTickSetsUnion,
          {Of(block, into), Of(block, set)}, WordType()));
}

void AttemptsTable::AddSetWhereIn(
    const Comparison& comparison, const ComparedRow& row, KeptWordId word,
    mir::LocalId set) const {
  mir::Builder block = row.frame.Builder();
  mir::Block adds;
  AddSet(row.frame.WithBlock(&adds), comparison, row.into, set);
  block.AppendIfThen(
      IsAny(block, And(block, Kept(block, word), Of(block, row.row))),
      std::move(adds));
}

auto AttemptsTable::DeclareEnds(
    Comparison& comparison, const WalkFrame& frame, mir::LocalId row,
    LaidSequenceId id) -> mir::LocalId {
  const mir::LocalId into =
      DeclareLocal(frame, Of(frame.Builder(), comparison.none));
  AddEnds(
      comparison, ComparedRow{.frame = frame, .row = row, .into = into}, id,
      comparison.now);
  return into;
}

void AttemptsTable::AddEnds(
    const Comparison& comparison, const ComparedRow& row, const Wait& wait,
    mir::LocalId rest) const {
  const auto after = [&](std::uint64_t first, std::uint64_t last) {
    return DeclareSum(
        comparison.once, comparison,
        DeclareTicks(comparison.once, comparison.sets, first, last), rest);
  };
  const auto in_queue = [&](WaitQueueId queue) {
    mir::Builder block = row.frame.Builder();
    const TickSpan span = SpanOf(wait);
    const mir::LocalId remaining = DeclareLocal(
        row.frame,
        Call(
            row.frame, written_->table, BuiltinFn::kEvaluationTableRemaining,
            {block.ReadLocal(comparison.sets, SetsPointer()),
             Of(block, written_->number), Number(block, queue.value),
             Of(block, row.row), Number(block, span.first),
             Number(block, span.last.value_or(support::kNoLastTick))},
            WordType()));
    AddSet(
        row.frame, comparison, row.into,
        DeclareSum(row.frame, comparison, remaining, rest));
  };
  std::visit(
      Overloaded{
          [&](const WaitForNext& next) {
            AddSetWhereIn(comparison, row, next.word, after(1, 1));
          },
          [&](const WaitFromNext& next) {
            AddSetWhereIn(
                comparison, row, next.word, after(1, support::kNoLastTick));
          },
          [&](const WaitFrom& from) {
            in_queue(from.queue);
            AddSetWhereIn(
                comparison, row, from.released, after(1, support::kNoLastTick));
          },
          [&](const WaitWindow& window) { in_queue(window.queue); }},
      wait);
}

void AttemptsTable::AddEndsOfConcatenation(
    Comparison& comparison, const ComparedRow& row, const Concatenates& parts,
    mir::LocalId rest) {
  const bool head_waits =
      parts.head.has_value() && !EndsAtOnce(*layout_, *parts.head);
  std::optional<mir::LocalId> after_head;
  const auto add = [&](std::span<const Way> ways, mir::LocalId after) {
    for (const Way& way : ways) {
      if (way.wait.has_value()) AddEnds(comparison, row, *way.wait, after);
      if (way.from_start || !head_waits) continue;
      after_head = DeclareBothSets(
          comparison, after_head, DeclareAlong(comparison, way, after));
    }
  };
  if (parts.tail.has_value()) {
    add(parts.to_tail, DeclareSum(
                           comparison.once, comparison,
                           LengthOf(comparison, *parts.tail), rest));
    AddEnds(comparison, row, *parts.tail, rest);
  }
  add(parts.to_end, rest);
  if (after_head.has_value()) {
    AddEnds(comparison, row, *parts.head, *after_head);
  }
}

void AttemptsTable::AddEndsOfBoth(
    Comparison& comparison, const ComparedRow& row, const MatchesBoth& both,
    mir::LocalId rest) {
  const auto then_rest = [&](mir::LocalId ends) {
    return DeclareSum(row.frame, comparison, ends, rest);
  };
  const mir::LocalId left =
      DeclareEnds(comparison, row.frame, row.row, both.lhs.sequence);
  const mir::LocalId right =
      DeclareEnds(comparison, row.frame, row.row, both.rhs.sequence);
  AddSet(
      row.frame, comparison, row.into,
      then_rest(DeclareSet(
          row.frame, comparison, BuiltinFn::kTickSetsLater, {left, right})));
  AddSetWhereIn(comparison, row, both.lhs.matched, then_rest(right));
  AddSetWhereIn(comparison, row, both.rhs.matched, then_rest(left));
}

// Each evaluation the row asks for can end the whole by itself.
void AttemptsTable::AddEndsOfEvaluated(
    Comparison& comparison, const ComparedRow& row,
    const MatchesEvaluated& evaluated, mir::LocalId rest) {
  const LaidTableId inner = layout_->TableOf(evaluated.begins);
  InEachBlockAskedBy(
      row.frame, inner, row.row,
      [&](const WalkFrame& at, mir::LocalId evaluations) {
        ForEachRow(
            at, evaluations, [&](const WalkFrame& each, mir::LocalId one) {
              AddEnds(
                  comparison,
                  ComparedRow{.frame = each, .row = one, .into = row.into},
                  layout_->SequenceOf(inner).root, rest);
            });
      });
}

void AttemptsTable::AddEnds(
    Comparison& comparison, const ComparedRow& row, LaidSequenceId id,
    mir::LocalId rest) {
  if (EndsAtOnce(*layout_, id)) return;
  const auto part = [&](LaidSequenceId of) {
    AddEnds(comparison, row, of, rest);
  };
  const auto from_next = [&](mir::LocalId after) {
    return DeclareSum(
        comparison.once, comparison,
        DeclareTicks(comparison.once, comparison.sets, 1, support::kNoLastTick),
        after);
  };
  std::visit(
      Overloaded{
          [](const MatchesWhere&) {},
          [&](const Concatenates& parts) {
            AddEndsOfConcatenation(comparison, row, parts, rest);
          },
          [&](const MatchesThroughout& throughout) {
            part(throughout.sequence);
          },
          // The condition may hold at any tick, so what is left to count comes
          // by that many ticks or by any more.
          [&](const MatchesAtCount& at_count) {
            if (at_count.counted.has_value()) {
              AddEnds(
                  comparison, row, *at_count.counted,
                  DeclareSum(
                      comparison.once, comparison,
                      DeclareTicks(
                          comparison.once, comparison.sets, 0,
                          support::kNoLastTick),
                      rest));
            }
            if (at_count.between.has_value()) {
              AddSetWhereIn(
                  comparison, row, *at_count.between, from_next(rest));
            }
          },
          [&](const MatchesEither& either) {
            part(either.lhs);
            part(either.rhs);
          },
          [&](const MatchesTogether& together) {
            const mir::LocalId left =
                DeclareEnds(comparison, row.frame, row.row, together.lhs);
            const mir::LocalId right =
                DeclareEnds(comparison, row.frame, row.row, together.rhs);
            const mir::LocalId shared = DeclareSet(
                row.frame, comparison, BuiltinFn::kTickSetsShared,
                {left, right});
            AddSet(
                row.frame, comparison, row.into,
                DeclareSum(row.frame, comparison, shared, rest));
          },
          [&](const MatchesBoth& both) {
            AddEndsOfBoth(comparison, row, both, rest);
          },
          [&](const MatchesFirst& first) { part(first.sequence); },
          [&](const MatchesRepeatedly& repeats) {
            const mir::LocalId more = DeclareSum(
                comparison.once, comparison,
                DeclareRepetitions(comparison, repeats), rest);
            AddEnds(comparison, row, repeats.body, more);
            const mir::LocalId again = DeclareSum(
                comparison.once, comparison, LengthOf(comparison, repeats.body),
                more);
            AddSetWhereIn(
                comparison, row, repeats.again,
                DeclareSum(
                    comparison.once, comparison,
                    DeclareTicks(comparison.once, comparison.sets, 1, 1),
                    again));
          },
          [&](const MatchesEvaluated& evaluated) {
            AddEndsOfEvaluated(comparison, row, evaluated, rest);
          },
          [&](const MatchesRunning& running) { part(running.sequence); }},
      layout_->sequences.Get(id));
}

auto AttemptsTable::DoneBy(
    const WalkFrame& frame, const EvaluatedFrom& from,
    LaidRepetitionId repetition, mir::LocalId row) const -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const auto done = from.done.find(repetition);
  if (done == from.done.end()) return Number(block, 1);
  const mir::ExprId count = PathValue(
      *unit_, block,
      ValueAt(
          frame, CellOf(done->second, false), done->second,
          DeclareRowNumber(frame, row), support::Mutability::kReadOnly));
  return block.Add(
      mir::Expr{
          .data =
              mir::CastExpr{.operand = BuildToInt64Call(*unit_, block, count)},
          .type = WordType()});
}

void AttemptsTable::AddEnds(
    Comparison& comparison, const ComparedRow& row, LaidPropertyId id,
    std::optional<LaidRepetitionId> in) {
  if (in.has_value() && layout_->repetitions[in->value].follows == id) return;
  const LaidProperty& property = layout_->properties.Get(id);
  const auto add_made = [&](mir::LocalId made, BeginsId begins) {
    AddSet(
        row.frame, comparison, row.into,
        DeclareSum(
            row.frame, comparison, made, LengthOf(comparison, begins, in)));
  };
  if (const auto* implies = std::get_if<Implies>(&property)) {
    const ClockedSequence& antecedent = implies->antecedent;
    if (!EndsAtOnce(*layout_, antecedent.sequence)) {
      AddEnds(
          comparison, row, antecedent.sequence,
          LengthOf(comparison, implies->consequent, in));
    }
    if (antecedent.before.has_value()) {
      AddSetWhereIn(
          comparison, row, *antecedent.before,
          DeclareSum(
              comparison.once, comparison,
              DeclareTicks(comparison.once, comparison.sets, 1, 1),
              LengthOf(comparison, id, in)));
    }
  } else if (const auto* pairs = std::get_if<PairsMatches>(&property)) {
    const SideTicks lhs =
        DeclareEnds(comparison, row.frame, row.row, pairs->lhs);
    const SideTicks rhs =
        DeclareEnds(comparison, row.frame, row.row, pairs->rhs);
    add_made(
        DeclareMade(row.frame, comparison, *pairs, lhs, rhs), pairs->begins);
    return;
  } else if (const auto* first = std::get_if<TakesFirst>(&property)) {
    add_made(
        DeclareEnds(comparison, row.frame, row.row, first->of).ends,
        first->begins);
    return;
  }
  for (const LaidPropertyId operand : OperandsOf(property)) {
    AddEnds(comparison, row, operand, in);
  }
}

// Outward, from the innermost repetition the row is in the body of.
void AttemptsTable::AddEnds(
    Comparison& comparison, const ComparedRow& row, LaidPlaceId place,
    const EvaluatedFrom& from) {
  const auto declare = [&](mir::LocalId ends) {
    return DeclareLocal(row.frame, Of(row.frame.Builder(), ends));
  };
  std::optional<LaidRepetitionId> in = from.repetition;
  mir::LocalId ends = declare(comparison.none);
  AddEnds(
      comparison, ComparedRow{.frame = row.frame, .row = row.row, .into = ends},
      from.property, in);
  while (in.has_value()) {
    const LaidRepetition& repetition = layout_->repetitions[in->value];
    mir::Builder block = row.frame.Builder();
    const mir::ExprId done = Apply(
        block, BinaryOp::kAdd, DoneBy(row.frame, from, *in, row.row),
        Number(block, 1));
    const mir::LocalId others =
        DeclareRepetitions(row.frame, comparison, repetition, done);
    ends = declare(DeclareSum(
        row.frame, comparison, DeclareSum(row.frame, comparison, ends, others),
        LengthOf(comparison, repetition.follows, repetition.around)));
    if (in == from.repetition && place == repetition.ended) {
      AddEnds(
          comparison,
          ComparedRow{.frame = row.frame, .row = row.row, .into = ends},
          repetition.follows, repetition.around);
    }
    in = repetition.around;
  }
  AddSet(row.frame, comparison, row.into, ends);
}

auto AttemptsTable::DeclareEnds(
    Comparison& comparison, const WalkFrame& frame, mir::LocalId row,
    const MatchesApart& side) -> SideTicks {
  const mir::LocalId into =
      DeclareLocal(frame, Of(frame.Builder(), comparison.none));
  AddEnds(
      comparison, ComparedRow{.frame = frame, .row = row, .into = into},
      side.leads, std::nullopt);
  std::vector<KeptWordId> kept;
  for (const MatchEndId id : side.ends) {
    const MatchEnd& end = layout_->ends[id.value];
    if (end.kept.has_value()) kept.push_back(*end.kept);
  }
  const mir::LocalId any_kept = DeclareNobody(frame);

  InEachBlockAskedBy(
      frame, side.table, row,
      [&](const WalkFrame& at, mir::LocalId evaluations) {
        mir::Builder block = at.Builder();
        if (!kept.empty()) {
          std::vector<mir::ExprId> rows{Of(block, any_kept)};
          for (const KeptWordId word : kept) {
            rows.push_back(
                And(block, Kept(block, word), Of(block, evaluations)));
          }
          Assign(block, any_kept, Union(block, rows));
        }
        const EvaluatesProperty& property = layout_->PropertyOf(side.table);
        for (const LaidPlaceId place : property.PlaceIds()) {
          const EvaluatedFrom& from = property.places[place.value];
          std::vector<mir::ExprId> waiting;
          AddWaiting(at, from.property, waiting);
          if (waiting.empty()) continue;
          const mir::LocalId rows = DeclareLocal(
              at, And(block, Union(block, waiting), Of(block, evaluations)));
          ForEachRow(at, rows, [&](const WalkFrame& each, mir::LocalId one) {
            AddEnds(
                comparison,
                ComparedRow{.frame = each, .row = one, .into = into}, place,
                from);
          });
        }
      });
  if (kept.empty()) return SideTicks{.ends = into, .goes_with = into};

  const mir::LocalId from_then_on =
      DeclareTicks(comparison.once, comparison.sets, 0, support::kNoLastTick);
  const mir::LocalId goes_with =
      DeclareLocal(frame, Of(frame.Builder(), from_then_on));
  mir::Block none_kept;
  const WalkFrame at = frame.WithBlock(&none_kept);
  Assign(
      at.Builder(), goes_with,
      Of(at.Builder(), DeclareSum(at, comparison, into, from_then_on)));
  mir::Builder block = frame.Builder();
  block.AppendIfThen(
      BuildConditionNot(*unit_, block, IsAny(block, Of(block, any_kept))),
      std::move(none_kept));
  return SideTicks{.ends = into, .goes_with = goes_with};
}

auto AttemptsTable::MatchedBoth(
    const WalkFrame& frame, const MatchesBoth& both, Rows begin,
    std::vector<mir::ExprId>& arrived) -> diag::Result<Rows> {
  mir::Builder block = frame.Builder();
  const Rows came = InProgressAt(frame, begin, both.waiting);
  if (came.has_value()) arrived.push_back(Of(block, *came));

  const auto matched = [&](const MatchesBoth::Side& side) {
    std::vector<mir::ExprId> among_came;
    auto ends = Matched(frame, side.sequence, begin, among_came);
    if (!ends) return ends;
    if (side.empty) Join(block, side.matched, begin);
    Join(block, side.matched, *ends);
    return ends;
  };
  auto lhs = matched(both.lhs);
  if (!lhs) return lhs;
  auto rhs = matched(both.rhs);
  if (!rhs) return rhs;
  std::vector<mir::ExprId> later;
  const auto ends_with = [&](Rows ends, const MatchesBoth::Side& other) {
    if (!ends.has_value()) return;
    later.push_back(And(block, Of(block, *ends), Kept(block, other.matched)));
  };
  ends_with(*lhs, both.rhs);
  ends_with(*rhs, both.lhs);
  const Rows ends = DeclareUnion(frame, later);

  // One side with no match and none to come leaves none of the whole.
  const Rows left = WaitingIn(frame, both.lhs.sequence);
  const Rows right = WaitingIn(frame, both.rhs.sequence);
  const mir::LocalId waits =
      DeclareLocal(frame, WordOf(block, AnyOf(frame, {left, right})));
  const auto can_match = [&](const MatchesBoth::Side& side, Rows waiting) {
    std::vector<mir::ExprId> has{Kept(block, side.matched)};
    if (waiting.has_value()) has.push_back(Of(block, *waiting));
    return Union(block, has);
  };
  const mir::ExprId left_can = can_match(both.lhs, left);
  const mir::ExprId right_can = can_match(both.rhs, right);
  const mir::LocalId can = DeclareLocal(
      frame, And(block, Of(block, waits), And(block, left_can, right_can)));
  const mir::LocalId over =
      DeclareLocal(frame, Without(block, Of(block, waits), Of(block, can)));
  mir::Block leaves;
  const WalkFrame at = frame.WithBlock(&leaves);
  Withdraw(at, layout_->RegionOf(both.lhs.sequence), over);
  Withdraw(at, layout_->RegionOf(both.rhs.sequence), over);
  block.AppendIfThen(IsAny(block, Of(block, over)), std::move(leaves));
  if (both.waiting.has_value()) Keep(block, *both.waiting, Of(block, can));
  for (const MatchesBoth::Side& side : {both.lhs, both.rhs}) {
    Keep(
        block, side.matched,
        And(block, Kept(block, side.matched), Of(block, can)));
  }
  return ends;
}

auto AttemptsTable::MatchedEvaluated(
    const WalkFrame& frame, const MatchesEvaluated& evaluated, Rows begin,
    std::vector<mir::ExprId>& arrived) -> diag::Result<Rows> {
  mir::Builder block = frame.Builder();
  const BeginsEvaluation& begins = layout_->begins[evaluated.begins.value];
  const LaidTableId inner = begins.table;
  const EvaluatesSequence& told = layout_->SequenceOf(inner);
  auto began = Begin(frame, begins, begin);
  if (!began) return std::unexpected(std::move(began.error()));
  if (begin.has_value()) {
    auto took = TakeBegun(frame, inner);
    if (!took) return std::unexpected(std::move(took.error()));
  }
  const mir::LocalId matched =
      DeclareLocal(frame, Askers(frame, inner, told.matched));
  const mir::LocalId ended =
      DeclareLocal(frame, Askers(frame, inner, told.ended));
  arrived.push_back(Of(block, ended));
  KeepAskersStillWaiting(
      frame, inner, Of(block, ended), *Laid(inner).waiting, told.waits);
  return matched;
}

auto AttemptsTable::Matched(
    const WalkFrame& frame, LaidSequenceId id, Rows begin,
    std::vector<mir::ExprId>& arrived) -> diag::Result<Rows> {
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const MatchesWhere& where) {
            return MatchedWhere(frame, where.condition, begin);
          },
          [&](const Concatenates& parts) {
            return MatchedConcatenation(frame, parts, begin, arrived);
          },
          [&](const MatchesThroughout& throughout) {
            return MatchedThroughout(frame, throughout, begin, arrived);
          },
          [&](const MatchesAtCount& at_count) {
            return MatchedAtCount(frame, at_count, begin, arrived);
          },
          [&](const MatchesEither& either) -> diag::Result<Rows> {
            auto lhs = Matched(frame, either.lhs, begin, arrived);
            if (!lhs) return lhs;
            auto rhs = Matched(frame, either.rhs, begin, arrived);
            if (!rhs) return rhs;
            return AnyOf(frame, {*lhs, *rhs});
          },
          [&](const MatchesTogether& together) {
            return MatchedTogether(frame, id, together, begin, arrived);
          },
          [&](const MatchesBoth& both) {
            return MatchedBoth(frame, both, begin, arrived);
          },
          [&](const MatchesFirst& first) -> diag::Result<Rows> {
            auto matched = Matched(frame, first.sequence, begin, arrived);
            if (!matched || !matched->has_value()) return matched;
            mir::Block leaves;
            Withdraw(
                frame.WithBlock(&leaves), layout_->RegionOf(first.sequence),
                **matched);
            block.AppendIfThen(
                IsAny(block, Of(block, **matched)), std::move(leaves));
            return matched;
          },
          [&](const MatchesRepeatedly& repeats) -> diag::Result<Rows> {
            const Rows from = InProgressAt(frame, begin, repeats.again);
            if (from.has_value()) arrived.push_back(Of(block, *from));
            auto matched = Matched(frame, repeats.body, from, arrived);
            if (!matched) return matched;
            Keep(block, repeats.again, WordOf(block, *matched));
            return matched;
          },
          [&](const MatchesEvaluated& evaluated) {
            return MatchedEvaluated(frame, evaluated, begin, arrived);
          },
          [&](const MatchesRunning& running) {
            return MatchedRunning(frame, running, begin, arrived);
          }},
      layout_->sequences.Get(id));
}

auto AttemptsTable::MatchedRunning(
    const WalkFrame& frame, const MatchesRunning& running, Rows begin,
    std::vector<mir::ExprId>& arrived) -> diag::Result<Rows> {
  auto matched = Matched(frame, running.sequence, begin, arrived);
  if (!matched || !matched->has_value()) return matched;
  diag::Result<void> ran;
  ForEachRow(frame, **matched, [&](const WalkFrame& each, mir::LocalId row) {
    ran = RunAction(each, running.action, row);
  });
  if (!ran) return std::unexpected(std::move(ran.error()));
  return matched;
}

auto AttemptsTable::StillWaiting(
    const WalkFrame& frame, Rows known, Rows waits, Answered answered,
    const KeptRegion& part) const -> Rows {
  if (!waits.has_value() || !known.has_value()) return waits;
  mir::Builder block = frame.Builder();
  switch (answered) {
    case Answered::kLeavesTable:
      break;
    case Answered::kGoesOn: {
      mir::Block leaves;
      Withdraw(frame.WithBlock(&leaves), part, *known);
      block.AppendIfThen(IsAny(block, Of(block, *known)), std::move(leaves));
      break;
    }
  }
  return Except(frame, waits, {known});
}

auto AttemptsTable::Combine(
    const WalkFrame& frame, LaidPropertyId id, const Answers& lhs,
    const Answers& rhs, AnswerKind decides, AnswerKind otherwise,
    Answered answered) const -> Answers {
  const Rows waits = AnyOf(frame, {lhs.waits, rhs.waits});
  const Rows known = AnyOf(frame, {lhs.*decides, rhs.*decides});
  Answers answers;
  answers.*decides = known;
  answers.*otherwise = Except(
      frame, AnyOf(frame, {lhs.*otherwise, rhs.*otherwise}), {known, waits});
  answers.waits =
      StillWaiting(frame, known, waits, answered, layout_->RegionOf(id));
  return answers;
}

auto AttemptsTable::Agreement(
    const WalkFrame& frame, const BothAgree& agree, const Answers& lhs,
    const Answers& rhs) const -> Answers {
  mir::Builder block = frame.Builder();
  const Rows waits = AnyOf(frame, {lhs.waits, rhs.waits});
  const Rows left_came = AnyOf(frame, {lhs.holds, lhs.fails});
  const Rows right_came = AnyOf(frame, {rhs.holds, rhs.fails});
  const auto held = [&](const Answers& side, Rows came) {
    std::vector<mir::ExprId> rows{WordOf(block, side.holds)};
    if (agree.held.has_value()) {
      rows.push_back(
          Without(block, Kept(block, *agree.held), WordOf(block, came)));
    }
    return Union(block, rows);
  };
  const mir::ExprId left = held(lhs, left_came);
  const mir::LocalId differ = DeclareLocal(
      frame, Apply(block, BinaryOp::kBitwiseXor, left, held(rhs, right_came)));
  const Rows answered =
      Except(frame, AnyOf(frame, {left_came, right_came}), {waits});
  if (agree.held.has_value() && waits.has_value()) {
    const std::array holding{
        Kept(block, *agree.held), WordOf(block, lhs.holds),
        WordOf(block, rhs.holds)};
    Keep(
        block, *agree.held,
        And(block, Union(block, holding), Of(block, *waits)));
  }
  return Answers{
      .holds = Except(frame, answered, {differ}),
      .fails = InBoth(frame, answered, differ),
      .waits = waits};
}

auto AttemptsTable::Merge(
    const WalkFrame& frame, std::span<const Answers> parts) const -> Answers {
  const auto all = [&](AnswerKind kind) {
    std::vector<Rows> rows;
    rows.reserve(parts.size());
    for (const Answers& part : parts) rows.push_back(part.*kind);
    return AnyOf(frame, rows);
  };
  return Answers{
      .holds = all(&Answers::holds),
      .fails = all(&Answers::fails),
      .waits = all(&Answers::waits)};
}

auto AttemptsTable::AnswerOfWait(
    const WalkFrame& frame, bool strong,
    std::span<const mir::ExprId> waiting) const -> Answers {
  const Rows rows = DeclareUnion(frame, waiting);
  return strong ? Answers{.fails = rows} : Answers{.holds = rows};
}

auto AttemptsTable::AtTickOf(
    const WalkFrame& frame, hir::AssertionClockId clock, Rows begin,
    const WritesBlock& reads,
    const std::function<void(mir::Builder)>& otherwise) -> diag::Result<void> {
  if (!layout_->steps_without_tick) return reads(frame);
  mir::Builder block = frame.Builder();
  const mir::TypeId bool_type = unit_->builtins.machine_bool;
  std::vector<mir::ExprId> ticked{
      block.ReadLocal(step_.ticks.at(clock), bool_type)};
  const mir::LocalId already = step_.ticked_already.at(clock);
  mir::Block elsewhere;
  mir::Builder in = block.Into(elsewhere);
  const bool at_first = written_.has_value() && written_->first.has_value();
  if (at_first) ticked.push_back(block.ReadLocal(already, bool_type));
  if (at_first || !begin.has_value()) {
    otherwise(in);
  } else {
    mir::Block at_earlier;
    written_->first = begin;
    auto read = reads(frame.WithBlock(&at_earlier));
    written_->first = std::nullopt;
    if (!read) return read;
    mir::Block at_none;
    otherwise(in.Into(at_none));
    in.AppendStmt(
        mir::IfStmt{
            .condition = in.ReadLocal(already, bool_type),
            .then_scope = in.AddScope(std::move(at_earlier)),
            .else_scope = in.AddScope(std::move(at_none))});
  }
  mir::Block at_tick;
  auto read = reads(frame.WithBlock(&at_tick));
  if (!read) return read;
  block.AppendStmt(
      mir::IfStmt{
          .condition = AnyHolds(*unit_, block, ticked),
          .then_scope = block.AddScope(std::move(at_tick)),
          .else_scope = block.AddScope(std::move(elsewhere))});
  return {};
}

// Whoever begins it with nobody ahead of the tick is only there at one, so what
// is over at the tick it begins at needs no test.
auto AttemptsTable::Read(
    const WalkFrame& frame, const ClockedSequence& sequence, Rows begin)
    -> diag::Result<SequenceRows> {
  const auto read = [&](const WalkFrame& at,
                        Rows from) -> diag::Result<SequenceRows> {
    std::vector<mir::ExprId> arrived;
    if (from.has_value()) arrived.push_back(Of(at.Builder(), *from));
    auto matched = Matched(at, sequence.sequence, from, arrived);
    if (!matched) return std::unexpected(std::move(matched.error()));
    return SequenceRows{.came = DeclareUnion(at, arrived), .matched = *matched};
  };
  const std::optional<KeptWordId>& before = sequence.before;
  if (!layout_->steps_without_tick || !sequence.clock.has_value() ||
      (!before.has_value() && EndsAtOnce(*layout_, sequence.sequence))) {
    return read(frame, begin);
  }
  const mir::LocalId came = DeclareNobody(frame);
  const mir::LocalId matched = DeclareNobody(frame);
  auto written = AtTickOf(
      frame, *sequence.clock, begin,
      [&](const WalkFrame& at) -> diag::Result<void> {
        mir::Builder in = at.Builder();
        Rows from = begin;
        if (before.has_value()) {
          from = InProgressAt(at, begin, before);
          Keep(in, *before, Number(in, 0));
        }
        auto rows = read(at, from);
        if (!rows) return std::unexpected(std::move(rows.error()));
        Assign(in, came, WordOf(in, rows->came));
        Assign(in, matched, WordOf(in, rows->matched));
        return {};
      },
      [&](mir::Builder in) {
        if (before.has_value()) Join(in, *before, begin);
      });
  if (!written) return std::unexpected(std::move(written.error()));
  return SequenceRows{.came = came, .matched = matched};
}

auto AttemptsTable::WaitsPastMatch(const ClockedSequence& sequence) const
    -> bool {
  return sequence.before.has_value() ||
         !MatchesAtOneTick(*layout_, sequence.sequence);
}

auto AttemptsTable::AnswerAtNextStep(
    const WalkFrame& frame, const AtNextStep& next, Rows begin,
    Answered answered) -> diag::Result<Answers> {
  mir::Builder block = frame.Builder();
  Rows from;
  if (!written_->first.has_value()) {
    from = DeclareNobody(frame);
    mir::Block comes;
    const mir::Builder in = block.Into(comes);
    Assign(in, *from, Kept(in, next.due));
    Keep(in, next.due, Number(in, 0));
    block.AppendIfThen(
        block.ReadLocal(*step_.moved, unit_->builtins.machine_bool),
        std::move(comes));
  }
  auto operand = Answer(frame, next.operand, from, answered);
  if (!operand) return operand;
  Join(block, next.due, begin);
  if (begin.has_value()) {
    AddTo(block, *step_.due, Of(block, *begin));
  }
  operand->waits = AnyOf(
      frame, {operand->waits, DeclareLocal(frame, Kept(block, next.due))});
  return operand;
}

auto AttemptsTable::AnswerSequence(
    const WalkFrame& frame, const SequenceMatches& matches, Rows begin,
    Answered answered) -> diag::Result<Answers> {
  auto read = Read(frame, matches.matches, begin);
  if (!read) return std::unexpected(std::move(read.error()));
  std::vector<mir::ExprId> waiting;
  AddWaiting(frame, matches.matches, waiting);
  Rows waits = DeclareUnion(frame, waiting);
  const Rows fails = Except(frame, read->came, {read->matched, waits});
  if (WaitsPastMatch(matches.matches)) {
    waits = StillWaiting(
        frame, read->matched, waits, answered,
        RegionOf(*layout_, matches.matches));
  }
  return Answers{.holds = read->matched, .fails = fails, .waits = waits};
}

auto AttemptsTable::AnswerImplication(
    const WalkFrame& frame, const Implies& implies, Rows begin,
    Answered answered) -> diag::Result<Answers> {
  auto read = Read(frame, implies.antecedent, begin);
  if (!read) return std::unexpected(std::move(read.error()));
  auto consequent = Answer(frame, implies.consequent, read->matched, answered);
  if (!consequent) return consequent;
  std::vector<mir::ExprId> waiting;
  AddWaiting(frame, implies.antecedent, waiting);
  Rows waits = AnyOf(frame, {DeclareUnion(frame, waiting), consequent->waits});
  const Rows fails = consequent->fails;
  const Rows holds = Except(
      frame, AnyOf(frame, {read->came, consequent->holds}), {fails, waits});
  if (WaitsPastMatch(implies.antecedent)) {
    waits = StillWaiting(
        frame, fails, waits, answered, RegionOf(*layout_, implies.antecedent));
  }
  return Answers{.holds = holds, .fails = fails, .waits = waits};
}

auto AttemptsTable::AnswerSelection(
    const WalkFrame& frame, const Selects& selects, Rows begin,
    Answered answered) -> diag::Result<Answers> {
  Rows rest;
  if (begin.has_value()) {
    rest = DeclareLocal(frame, Of(frame.Builder(), *begin));
  }
  std::vector<Answers> parts;
  parts.reserve(selects.arms.size() + 1);
  for (const Selects::Arm& arm : selects.arms) {
    Rows selected;
    if (rest.has_value()) {
      const mir::LocalId chosen = DeclareNobody(frame);
      auto wrote = WhereHolds(
          frame, *rest, arm.condition,
          [&](const WalkFrame& at, mir::LocalId rows) -> diag::Result<void> {
            mir::Builder in = at.Builder();
            Assign(in, chosen, Of(in, rows));
            Assign(in, *rest, Without(in, Of(in, *rest), Of(in, chosen)));
            return {};
          },
          nullptr);
      if (!wrote) return std::unexpected(std::move(wrote.error()));
      selected = chosen;
    }
    auto part = Answer(frame, arm.property, selected, answered);
    if (!part) return part;
    parts.push_back(*part);
  }
  if (selects.otherwise.has_value()) {
    auto part = Answer(frame, *selects.otherwise, rest, answered);
    if (!part) return part;
    parts.push_back(*part);
  } else {
    parts.push_back(Answers{.holds = rest});
  }
  return Merge(frame, parts);
}

auto AttemptsTable::AnswerUntil(
    const WalkFrame& frame, const Until& until, Rows begin)
    -> diag::Result<Answers> {
  mir::Builder block = frame.Builder();
  const mir::LocalId from = DeclareNobody(frame);
  auto came = AtTickOf(
      frame, until.clock, begin,
      [&](const WalkFrame& at) -> diag::Result<void> {
        mir::Builder in = at.Builder();
        Assign(in, from, WordOf(in, InProgressAt(at, begin, until.again)));
        Keep(in, until.again, Number(in, 0));
        return {};
      },
      [&](mir::Builder in) { Join(in, until.again, begin); });
  if (!came) return std::unexpected(std::move(came.error()));
  auto lhs = Answer(frame, until.lhs, from, Answered::kGoesOn);
  if (!lhs) return lhs;
  auto rhs = Answer(frame, until.rhs, from, Answered::kGoesOn);
  if (!rhs) return rhs;
  const Rows holds =
      until.overlapping ? InBoth(frame, lhs->holds, rhs->holds) : rhs->holds;
  const Rows fails = Except(frame, lhs->fails, {holds});
  Join(block, until.again, InBoth(frame, lhs->holds, rhs->fails));
  return Answers{
      .holds = holds,
      .fails = fails,
      .waits = DeclareLocal(frame, Kept(block, until.again))};
}

auto AttemptsTable::AnswerAbort(
    const WalkFrame& frame, const Aborts& aborts, Rows begin, Answered answered)
    -> diag::Result<Answers> {
  mir::Builder block = frame.Builder();
  Rows aborted;
  if (!written_->first.has_value()) aborted = TakeAborted(frame, aborts);
  if (begin.has_value()) {
    const mir::LocalId at_first = DeclareNobody(frame);
    const auto read = [&](const WalkFrame& tested) {
      return WhereHolds(
          tested, *begin, aborts.condition,
          [&](const WalkFrame& at, mir::LocalId rows) -> diag::Result<void> {
            Assign(at.Builder(), at_first, Of(at.Builder(), rows));
            return {};
          },
          nullptr);
    };
    auto wrote =
        aborts.only_at.has_value()
            ? AtTickOf(frame, *aborts.only_at, begin, read, [](mir::Builder) {})
            : read(frame);
    if (!wrote) return std::unexpected(std::move(wrote.error()));
    aborted = AnyOf(frame, {aborted, at_first});
  }
  const Rows goes_on = Except(frame, begin, {aborted});
  if (aborts.over_needs && goes_on.has_value()) {
    Do(frame, written_->table, BuiltinFn::kEvaluationTableStandUnder,
       {Of(block, written_->number), Of(block, *goes_on),
        Number(block, aborts.aborted.value),
        BuildMachineBool(*unit_, block, aborts.accept)});
  }
  auto operand = Answer(frame, aborts.operand, goes_on, answered);
  if (!operand) return operand;
  if (aborts.waiting.has_value()) {
    KeepWaiting(block, *aborts.waiting, operand->waits);
  }
  return AnswerFromOperand(frame, aborts, aborted, *operand);
}

auto AttemptsTable::DeclareStandingUnder(
    const WalkFrame& frame, const Aborts& aborts) const -> mir::LocalId {
  mir::Builder block = frame.Builder();
  return DeclareLocal(
      frame, aborts.over_needs ? Call(
                                     frame, written_->table,
                                     BuiltinFn::kEvaluationTableStandingUnder,
                                     {Of(block, written_->number),
                                      Number(block, aborts.aborted.value)},
                                     WordType())
                               : Kept(block, *aborts.waiting));
}

auto AttemptsTable::TakeAborted(
    const WalkFrame& frame, const Aborts& aborts) const -> mir::LocalId {
  mir::Builder block = frame.Builder();
  const mir::LocalId aborted = DeclareLocal(frame, Kept(block, aborts.aborted));
  Keep(block, aborts.aborted, Number(block, 0));
  return aborted;
}

auto AttemptsTable::AnswerFromOperand(
    const WalkFrame& frame, const Aborts& aborts, Rows aborted,
    const Answers& operand) const -> Answers {
  Answers answers = operand;
  const AnswerKind settled = aborts.accept ? &Answers::holds : &Answers::fails;
  answers.*settled = AnyOf(frame, {answers.*settled, aborted});
  return answers;
}

auto AttemptsTable::AnswerEvaluated(
    const WalkFrame& frame, LaidPropertyId id, const Evaluated& evaluated,
    Answered answered) -> diag::Result<Answers> {
  auto took = TakeBegun(frame, evaluated.table);
  if (!took) return std::unexpected(std::move(took.error()));
  Resolve(frame, evaluated.table);
  mir::Builder block = frame.Builder();
  const LaidTableId inner = evaluated.table;
  const KeptWordId waiting = *Laid(inner).waiting;
  const ToldWords& told = *layout_->PropertyOf(inner).told;
  const mir::LocalId fails =
      DeclareLocal(frame, Askers(frame, inner, told.fails));
  const mir::LocalId held =
      DeclareLocal(frame, Askers(frame, inner, told.holds));
  KeepAskersStillWaiting(frame, inner, Of(block, held), waiting, told.waits);

  const mir::LocalId still = DeclareLocal(
      frame, Without(block, Kept(block, waiting), Of(block, fails)));
  Answers answers{
      .holds = Except(frame, held, {fails, still}),
      .fails = fails,
      .waits = still};
  answers.waits = StillWaiting(
      frame, fails, answers.waits, answered, layout_->RegionOf(id));
  return answers;
}

auto AttemptsTable::TakeApart(
    const WalkFrame& frame, const MatchesApart& side, Rows begin)
    -> diag::Result<SideRows> {
  auto leads = Answer(frame, side.leads, begin, Answered::kGoesOn);
  if (!leads) return std::unexpected(std::move(leads.error()));
  auto took = TakeBegun(frame, side.table);
  if (!took) return std::unexpected(std::move(took.error()));

  mir::Builder block = frame.Builder();
  const ToldWords& told = *layout_->PropertyOf(side.table).told;
  std::vector<mir::ExprId> ended;
  std::vector<mir::ExprId> changed{Askers(frame, side.table, told.holds)};
  for (const MatchEndId id : side.ends) {
    const MatchEnd& end = layout_->ends[id.value];
    const mir::LocalId came = DeclareLocal(
        frame,
        Askers(
            frame, side.table, layout_->PlaceOf(end.table, end.place).begins));
    changed.push_back(Of(block, came));
    if (!end.is_empty) ended.push_back(Of(block, came));
  }
  const KeptWordId waiting = *Laid(side.table).waiting;
  KeepAskersStillWaiting(
      frame, side.table, Union(block, changed), waiting, told.waits);

  std::vector<mir::ExprId> kept;
  for (const MatchEndId id : side.ends) {
    const MatchEnd& end = layout_->ends[id.value];
    if (end.kept.has_value()) {
      kept.push_back(Askers(frame, side.table, *end.kept));
    }
  }
  return SideRows{
      .ended = *DeclareUnion(frame, ended),
      .goes_on = *AnyOf(
          frame, {leads->waits, DeclareLocal(frame, Kept(block, waiting))}),
      .kept = DeclareUnion(frame, kept)};
}

auto AttemptsTable::ForEachEnd(
    const WalkFrame& frame, const MatchesApart& side, mir::LocalId row,
    std::optional<mir::LocalId> with_kept, const WritesEnd& write)
    -> diag::Result<void> {
  const WrittenBlock around = *written_;
  diag::Result<void> wrote;
  InEachBlockAskedBy(
      frame, side.table, row,
      [&](const WalkFrame& at, mir::LocalId evaluations) {
        mir::Builder block = at.Builder();
        const WrittenBlock ends_in = *written_;
        for (const MatchEndId id : side.ends) {
          if (!wrote) return;
          written_ = ends_in;
          const MatchEnd& end = layout_->ends[id.value];
          const mir::LocalId now = DeclareLocal(
              at,
              end.is_empty
                  ? Number(block, 0)
                  : Kept(block, layout_->PlaceOf(end.table, end.place).begins));
          std::vector<mir::ExprId> ends{Of(block, now)};
          if (end.kept.has_value()) {
            const mir::ExprId kept = Kept(block, *end.kept);
            ends.push_back(
                with_kept.has_value() ? And(block, kept, Of(block, *with_kept))
                                      : kept);
          }
          const mir::LocalId rows = DeclareLocal(
              at, And(block, Union(block, ends), Of(block, evaluations)));
          ForEachRow(at, rows, [&](const WalkFrame& each, mir::LocalId one) {
            TakeValues(each, end.reads, one, DeclareRowNumber(each, one));
            const mir::LocalId is_new = DeclareLocal(
                each, And(each.Builder(), Of(each.Builder(), now),
                          Of(each.Builder(), one)));
            written_ = around;
            wrote = write(each, is_new);
            written_ = ends_in;
          });
        }
      });
  written_ = around;
  return wrote;
}

auto AttemptsTable::AnswerPairs(
    const WalkFrame& frame, LaidPropertyId id, const PairsMatches& pairs,
    Rows begin, Answered answered) -> diag::Result<Answers> {
  const Rows came = InProgressAt(frame, begin, pairs.waiting);
  auto lhs = TakeApart(frame, pairs.lhs, begin);
  if (!lhs) return std::unexpected(std::move(lhs.error()));
  auto rhs = TakeApart(frame, pairs.rhs, begin);
  if (!rhs) return std::unexpected(std::move(rhs.error()));

  // One of the two ends at this tick, so the other may be one kept from before
  // only beside one that does.
  const BeginsEvaluation& begins = layout_->begins[pairs.begins.value];
  diag::Result<void> began;
  ForEachRow(
      frame, *AnyOf(frame, {lhs->ended, rhs->ended}),
      [&](const WalkFrame& each, mir::LocalId row) {
        began = ForEachEnd(
            each, pairs.lhs, row, std::nullopt,
            [&](const WalkFrame& left, mir::LocalId is_new) {
              mir::Builder in = left.Builder();
              const mir::LocalId with_kept = DeclareNobody(left);
              mir::Block all;
              mir::Builder takes_all = in.Into(all);
              Assign(
                  takes_all, with_kept, Number(takes_all, ~std::uint64_t{0}));
              in.AppendIfThen(IsAny(in, Of(in, is_new)), std::move(all));
              return ForEachEnd(
                  left, pairs.rhs, row, with_kept,
                  [&](const WalkFrame& both, mir::LocalId) {
                    return Begin(both, begins, row);
                  });
            });
      });
  if (!began) return std::unexpected(std::move(began.error()));

  // A match of one side is still to come, and one of the other to go with it.
  const auto with = [&](const SideRows& side, const SideRows& other) {
    return InBoth(
        frame, side.goes_on, AnyOf(frame, {other.goes_on, other.kept}));
  };
  const Rows more = AnyOf(frame, {with(*lhs, *rhs), with(*rhs, *lhs)});
  Rows over = Except(frame, came, {more});
  if (more.has_value() && pairs.compared) {
    const mir::LocalId joined =
        DeclareLocal(frame, WordOf(frame.Builder(), over));
    AddWithNoSharedEnd(
        frame, *more, joined,
        [&](Comparison& comparison, const WalkFrame& each, mir::LocalId row) {
          const SideTicks left = DeclareEnds(comparison, each, row, pairs.lhs);
          const SideTicks right = DeclareEnds(comparison, each, row, pairs.rhs);
          const mir::LocalId made =
              DeclareMade(each, comparison, pairs, left, right);
          const mir::Builder at = each.Builder();
          // A set shares a tick with itself where it has any.
          return OnSets(
              each, comparison.sets, BuiltinFn::kTickSetsShareAny,
              {Of(at, made), Of(at, made)}, unit_->builtins.machine_bool);
        });
    over = joined;
  }
  return AnswerOver(frame, id, pairs.waiting, came, over, answered);
}

auto AttemptsTable::AnswerFirst(
    const WalkFrame& frame, LaidPropertyId id, const TakesFirst& first,
    Rows begin, Answered answered) -> diag::Result<Answers> {
  const Rows came = InProgressAt(frame, begin, first.waiting);
  auto of = TakeApart(frame, first.of, begin);
  if (!of) return std::unexpected(std::move(of.error()));
  const BeginsEvaluation& begins = layout_->begins[first.begins.value];
  diag::Result<void> began;
  ForEachRow(frame, of->ended, [&](const WalkFrame& each, mir::LocalId row) {
    began = ForEachEnd(
        each, first.of, row, std::nullopt,
        [&](const WalkFrame& one, mir::LocalId) {
          return Begin(one, begins, row);
        });
  });
  if (!began) return std::unexpected(std::move(began.error()));
  const Rows more = Except(frame, of->goes_on, {of->ended});
  return AnswerOver(
      frame, id, first.waiting, came, Except(frame, came, {more}), answered);
}

auto AttemptsTable::AnswerOver(
    const WalkFrame& frame, LaidPropertyId id, KeptWordId waiting, Rows came,
    Rows over, Answered answered) const -> Answers {
  const Rows waits =
      StillWaiting(frame, over, came, answered, layout_->RegionOf(id));
  KeepWaiting(frame.Builder(), waiting, waits);
  return Answers{.holds = over, .waits = waits};
}

// Where first ticks are taken, `waits` has only those who begin the property,
// and everybody otherwise.
void AttemptsTable::KeepWaiting(
    mir::Builder block, KeptWordId waiting, Rows waits) const {
  if (written_->first.has_value()) {
    Join(block, waiting, waits);
  } else {
    Keep(block, waiting, WordOf(block, waits));
  }
}

// Each operator says which attempts one of its two answers is known for at this
// tick. The other is that of an attempt that came to the tick, or to an answer
// under the operator at it, and waits for nothing more.
auto AttemptsTable::Answer(
    const WalkFrame& frame, LaidPropertyId id, Rows begin, Answered answered)
    -> diag::Result<Answers> {
  const auto combine = [&](const auto& pair, AnswerKind decides,
                           AnswerKind otherwise) -> diag::Result<Answers> {
    auto lhs = Answer(frame, pair.lhs, begin, Answered::kGoesOn);
    if (!lhs) return lhs;
    auto rhs = Answer(frame, pair.rhs, begin, Answered::kGoesOn);
    if (!rhs) return rhs;
    return Combine(frame, id, *lhs, *rhs, decides, otherwise, answered);
  };
  return std::visit(
      Overloaded{
          [&](const SequenceMatches& matches) {
            return AnswerSequence(frame, matches, begin, answered);
          },
          [&](const Implies& implies) {
            return AnswerImplication(frame, implies, begin, answered);
          },
          [&](const AtNextStep& next) {
            return AnswerAtNextStep(frame, next, begin, answered);
          },
          [&](const Negates& negates) {
            auto operand = Answer(frame, negates.operand, begin, answered);
            if (operand) std::swap(operand->holds, operand->fails);
            return operand;
          },
          [&](const BothHold& both) {
            return combine(both, &Answers::fails, &Answers::holds);
          },
          [&](const EitherHolds& either) {
            return combine(either, &Answers::holds, &Answers::fails);
          },
          [&](const BothAgree& agree) -> diag::Result<Answers> {
            auto lhs = Answer(frame, agree.lhs, begin, Answered::kGoesOn);
            if (!lhs) return lhs;
            auto rhs = Answer(frame, agree.rhs, begin, Answered::kGoesOn);
            if (!rhs) return rhs;
            return Agreement(frame, agree, *lhs, *rhs);
          },
          [&](const Selects& selects) {
            return AnswerSelection(frame, selects, begin, answered);
          },
          [&](const Until& until) { return AnswerUntil(frame, until, begin); },
          [&](const Aborts& aborts) {
            return AnswerAbort(frame, aborts, begin, answered);
          },
          [&](const Evaluated& evaluated) {
            return AnswerEvaluated(frame, id, evaluated, answered);
          },
          [&](const Begins& begins) -> diag::Result<Answers> {
            auto began =
                Begin(frame, layout_->begins[begins.begins.value], begin);
            if (!began) return std::unexpected(std::move(began.error()));
            return Answers{.holds = begin};
          },
          // One that is kept has no answer, so it stays while it is asked for
          // and is none of those still waiting.
          [&](const EndsMatch& ends) -> diag::Result<Answers> {
            const MatchEnd& end = layout_->ends[ends.end.value];
            if (!end.kept.has_value()) return Answers{.holds = begin};
            Join(frame.Builder(), *end.kept, begin);
            return Answers{};
          },
          [&](const PairsMatches& pairs) {
            return AnswerPairs(frame, id, pairs, begin, answered);
          },
          [&](const TakesFirst& first) {
            return AnswerFirst(frame, id, first, begin, answered);
          }},
      layout_->properties.Get(id));
}

// No sequence is read, since a match ends at a tick alone.
auto AttemptsTable::AnswerAsItStands(
    const WalkFrame& frame, LaidPropertyId id) const -> Answers {
  mir::Builder block = frame.Builder();
  const auto wait = [&](bool strong, const auto& of) {
    std::vector<mir::ExprId> waiting;
    AddWaiting(frame, of, waiting);
    return AnswerOfWait(frame, strong, waiting);
  };
  const auto answer = [&](LaidPropertyId operand) {
    return AnswerAsItStands(frame, operand);
  };
  // One may wait both for what leads to `after` and in it, and failing either
  // fails the whole.
  const auto or_in = [&](const Answers& leading, LaidPropertyId after) {
    const std::array parts{leading, answer(after)};
    Answers answers = Merge(frame, parts);
    answers.holds = Except(frame, answers.holds, {answers.fails});
    return answers;
  };
  const auto combine = [&](const auto& pair, AnswerKind decides,
                           AnswerKind otherwise) {
    const Answers lhs = answer(pair.lhs);
    const Answers rhs = answer(pair.rhs);
    return Combine(frame, id, lhs, rhs, decides, otherwise, Answered::kGoesOn);
  };
  return std::visit(
      Overloaded{
          [&](const SequenceMatches& matches) {
            return wait(matches.strong, matches.matches);
          },
          [&](const Implies& implies) {
            return or_in(
                wait(implies.strong, implies.antecedent), implies.consequent);
          },
          [&](const AtNextStep& next) {
            const std::array due{Kept(block, next.due)};
            return or_in(AnswerOfWait(frame, next.strong, due), next.operand);
          },
          [&](const Negates& negates) {
            Answers operand = answer(negates.operand);
            std::swap(operand.holds, operand.fails);
            return operand;
          },
          [&](const BothHold& both) {
            return combine(both, &Answers::fails, &Answers::holds);
          },
          [&](const EitherHolds& either) {
            return combine(either, &Answers::holds, &Answers::fails);
          },
          [&](const BothAgree& agree) {
            const Answers lhs = answer(agree.lhs);
            const Answers rhs = answer(agree.rhs);
            return Agreement(frame, agree, lhs, rhs);
          },
          [&](const Selects& selects) {
            std::vector<Answers> parts;
            parts.reserve(selects.arms.size() + 1);
            for (const Selects::Arm& arm : selects.arms) {
              parts.push_back(answer(arm.property));
            }
            if (selects.otherwise.has_value()) {
              parts.push_back(answer(*selects.otherwise));
            }
            return Merge(frame, parts);
          },
          [&](const Until& until) {
            const std::array again{Kept(block, until.again)};
            return AnswerOfWait(frame, until.strong, again);
          },
          // Whoever a step before aborted was told there.
          [&](const Aborts& aborts) {
            return AnswerFromOperand(
                frame, aborts, std::nullopt, answer(aborts.operand));
          },
          [&](const Evaluated& evaluated) {
            const LaidTableId inner = evaluated.table;
            const ToldWords& told = *layout_->PropertyOf(inner).told;
            const mir::LocalId fails =
                DeclareLocal(frame, Askers(frame, inner, told.would_fail));
            const mir::ExprId held = Askers(frame, inner, told.would_hold);
            return Answers{
                .holds =
                    DeclareLocal(frame, Without(block, held, Of(block, fails))),
                .fails = fails};
          },
          [](const Begins&) { return Answers{}; },
          [](const EndsMatch&) { return Answers{}; },
          [&](const PairsMatches& pairs) { return wait(pairs.strong, id); },
          [&](const TakesFirst& first) { return wait(first.strong, id); }},
      layout_->properties.Get(id));
}

void AttemptsTable::AddWaiting(
    const WalkFrame& frame, const Wait& wait,
    std::vector<mir::ExprId>& waiting) const {
  mir::Builder block = frame.Builder();
  const auto word = [&](KeptWordId kept) {
    waiting.push_back(Kept(block, kept));
  };
  const auto queue = [&](WaitQueueId of) {
    waiting.push_back(Taken(
        block,
        OnQueue(
            frame, BuiltinFn::kEvaluationTableWaiting, of, {}, WordType())));
  };
  std::visit(
      Overloaded{
          [&](const WaitForNext& next) { word(next.word); },
          [&](const WaitFromNext& next) { word(next.word); },
          [&](const WaitFrom& from) {
            queue(from.queue);
            word(from.released);
          },
          [&](const WaitWindow& window) { queue(window.queue); }},
      wait);
}

void AttemptsTable::AddWaiting(
    const WalkFrame& frame, LaidSequenceId id,
    std::vector<mir::ExprId>& waiting) const {
  const auto part = [&](LaidSequenceId of) { AddWaiting(frame, of, waiting); };
  const auto word = [&](std::optional<KeptWordId> of) {
    if (of.has_value()) waiting.push_back(Kept(frame.Builder(), *of));
  };
  const auto ways = [&](std::span<const Way> taken) {
    for (const Way& way : taken) {
      if (way.wait.has_value()) AddWaiting(frame, *way.wait, waiting);
    }
  };
  std::visit(
      Overloaded{
          [](const MatchesWhere&) {},
          [&](const Concatenates& parts) {
            if (parts.head.has_value()) part(*parts.head);
            ways(parts.to_tail);
            if (parts.tail.has_value()) part(*parts.tail);
            ways(parts.to_end);
          },
          [&](const MatchesThroughout& throughout) {
            word(throughout.waiting);
          },
          [&](const MatchesAtCount& at_count) {
            if (at_count.counted.has_value()) {
              AddWaiting(frame, *at_count.counted, waiting);
            }
            word(at_count.between);
          },
          [&](const MatchesEither& either) {
            part(either.lhs);
            part(either.rhs);
          },
          [&](const MatchesTogether& together) { word(together.waiting); },
          [&](const MatchesBoth& both) { word(both.waiting); },
          [&](const MatchesFirst& first) { part(first.sequence); },
          [&](const MatchesRepeatedly& repeats) {
            word(repeats.again);
            part(repeats.body);
          },
          [&](const MatchesEvaluated& evaluated) {
            word(Laid(layout_->TableOf(evaluated.begins)).waiting);
          },
          [&](const MatchesRunning& running) { part(running.sequence); }},
      layout_->sequences.Get(id));
}

void AttemptsTable::AddWaiting(
    const WalkFrame& frame, const ClockedSequence& clocked,
    std::vector<mir::ExprId>& waiting) const {
  if (clocked.before.has_value()) {
    waiting.push_back(Kept(frame.Builder(), *clocked.before));
  }
  AddWaiting(frame, clocked.sequence, waiting);
}

void AttemptsTable::AddWaiting(
    const WalkFrame& frame, LaidPropertyId id,
    std::vector<mir::ExprId>& waiting) const {
  const LaidProperty& property = layout_->properties.Get(id);
  const auto word = [&](std::optional<KeptWordId> of) {
    if (of.has_value()) waiting.push_back(Kept(frame.Builder(), *of));
  };
  const auto operands = [&] {
    for (const LaidPropertyId operand : OperandsOf(property)) {
      AddWaiting(frame, operand, waiting);
    }
  };
  std::visit(
      Overloaded{
          [&](const SequenceMatches& matches) {
            AddWaiting(frame, matches.matches, waiting);
          },
          [&](const Implies& implies) {
            AddWaiting(frame, implies.antecedent, waiting);
            operands();
          },
          [&](const AtNextStep& next) {
            word(next.due);
            operands();
          },
          [&](const Negates&) { operands(); },
          [&](const BothHold&) { operands(); },
          [&](const EitherHolds&) { operands(); },
          [&](const BothAgree&) { operands(); },
          [&](const Selects&) { operands(); },
          // Each operand answers at the tick it is asked at.
          [&](const Until& until) { word(until.again); },
          [&](const Aborts& aborts) {
            word(aborts.aborted);
            word(aborts.waiting);
          },
          [&](const Evaluated& evaluated) {
            word(Laid(evaluated.table).waiting);
          },
          [](const Begins&) {}, [](const EndsMatch&) {},
          [&](const PairsMatches& pairs) { word(pairs.waiting); },
          [&](const TakesFirst& first) { word(first.waiting); }},
      property);
}

auto AttemptsTable::WaitingIn(const WalkFrame& frame, LaidSequenceId id) const
    -> Rows {
  std::vector<mir::ExprId> waiting;
  AddWaiting(frame, id, waiting);
  return DeclareUnion(frame, waiting);
}

void AttemptsTable::Withdraw(
    const WalkFrame& frame, const KeptRegion& part, mir::LocalId rows) const {
  const std::array runs{part.words, part.queues, part.inner};
  // A part over at the tick it begins at keeps nothing.
  if (std::ranges::all_of(
          runs, [](const KeptRun& run) { return run.first == run.end; })) {
    return;
  }
  mir::Builder block = frame.Builder();
  std::vector<mir::ExprId> arguments{
      Of(block, written_->number), Of(block, rows)};
  for (const KeptRun& run : runs) {
    arguments.push_back(Number(block, run.first));
    arguments.push_back(Number(block, run.end));
  }
  Do(frame, written_->table, BuiltinFn::kEvaluationTableWithdraw,
     std::move(arguments));
}

auto AttemptsTable::WhereAllowed(
    mir::Builder block, mir::ExprId rows, std::uint64_t outcome) const
    -> mir::ExprId {
  const auto kept =
      std::ranges::find(layout_->allowed, outcome, &AllowedAttempts::outcome);
  if (kept == layout_->allowed.end()) return rows;
  return And(block, rows, Kept(block, kept->word));
}

// Those of `holds` that may run a statement for it, each for passing vacuously
// or not (LRM 16.14.8).
auto AttemptsTable::WherePassingRuns(
    mir::Builder block, mir::LocalId holds) const -> mir::ExprId {
  std::vector<mir::ExprId> runs;
  const auto add = [&](std::uint64_t outcome, auto rows) {
    if ((layout_->reports & outcome) != 0) {
      runs.push_back(WhereAllowed(block, rows(), outcome));
    }
  };
  add(support::kAssertionPassesNonvacuously, [&] {
    if (!layout_->vacuity.has_value()) return Of(block, holds);
    return And(
        block, Of(block, holds), Kept(block, layout_->vacuity->nonvacuous));
  });
  add(support::kAssertionPassesVacuously, [&] {
    return Without(
        block, Of(block, holds), Kept(block, layout_->vacuity->nonvacuous));
  });
  return Union(block, runs);
}

auto AttemptsTable::RunOutcome(
    const WalkFrame& frame, Rows rows, std::uint64_t outcome,
    const WritesOutcome& run) const -> diag::Result<void> {
  if (!rows.has_value() || (layout_->reports & outcome) == 0) return {};
  mir::Builder block = frame.Builder();
  const bool fails = outcome == support::kAssertionFails;
  const mir::LocalId acting = DeclareLocal(
      frame, fails ? WhereAllowed(block, Of(block, *rows), outcome)
                   : WherePassingRuns(block, *rows));
  const std::vector<ValueUseId>& reads =
      fails ? layout_->read_by_fail : layout_->read_by_pass;
  if (!reads.empty()) {
    diag::Result<void> ran;
    ForEachRow(frame, acting, [&](const WalkFrame& each, mir::LocalId row) {
      TakeValues(each, reads, row, DeclareRowNumber(each, row));
      ran = RunOutcomeForEach(each, row, outcome, run);
    });
    return ran;
  }
  mir::Block runs;
  auto ran = RunOutcomeForEach(frame.WithBlock(&runs), acting, outcome, run);
  if (!ran) return ran;
  block.AppendIfThen(IsAny(block, Of(block, acting)), std::move(runs));
  return {};
}

auto AttemptsTable::RunOutcomeForEach(
    const WalkFrame& frame, mir::LocalId acting, std::uint64_t outcome,
    const WritesOutcome& run) const -> diag::Result<void> {
  mir::Builder block = frame.Builder();
  const mir::LocalId acts = DeclareCountOf(frame, acting);
  mir::Block each;
  const WalkFrame one = frame.WithBlock(&each);
  mir::Builder taken = one.Builder();
  Assign(
      taken, acts,
      Apply(taken, BinaryOp::kSub, Of(taken, acts), Number(taken, 1)));
  auto ran = run(one, outcome);
  if (!ran) return ran;
  const mir::ExprId any_left = IsAny(block, Of(block, acts));
  block.AppendStmt(
      mir::WhileStmt{
          .condition = any_left, .scope = block.AddScope(std::move(each))});
  return {};
}

auto AttemptsTable::Settle(
    const WalkFrame& frame, const Answers& answers,
    const WritesOutcome& run) const -> diag::Result<void> {
  auto failed = RunOutcome(frame, answers.fails, support::kAssertionFails, run);
  if (!failed) return failed;
  auto passed =
      RunOutcome(frame, answers.holds, support::kAssertionPasses, run);
  if (!passed) return passed;
  EndAnswered(frame, answers);
  return {};
}

}  // namespace lyra::lowering::hir_to_mir
