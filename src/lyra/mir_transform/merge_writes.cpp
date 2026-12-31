#include "lyra/mir_transform/merge_writes.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/operand_use.hpp"
#include "lyra/mir/same_expression.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/visit.hpp"
#include "lyra/mir_transform/alias_analysis.hpp"
#include "lyra/mir_transform/block_rebuild.hpp"
#include "lyra/mir_transform/designation.hpp"
#include "lyra/mir_transform/expand_code.hpp"
#include "lyra/mir_transform/node_ref.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::mir_transform {

namespace {

// Bits standing next to each other: the first, and the one past the last.
struct BitRange {
  std::uint64_t first = 0;
  std::uint64_t end = 0;
};

// Bits of the packed value `of`, by selects whose positions are known before
// the program runs.
struct KnownBits {
  NodeRef of;
  BitRange bits;
};

// Which bits of which value `place` names; nothing where a position is not
// known, or lies outside what it selects from.
auto KnownBitsAt(const mir::CompilationUnit& unit, NodeRef place)
    -> std::optional<KnownBits> {
  const mir::Type& named = unit.types.Get(place.Get().type);
  if (!named.IsIntegral()) {
    return std::nullopt;
  }
  const std::uint64_t named_width = named.Integral().bit_width;
  std::uint64_t first = 0;
  std::uint64_t width = named_width;
  while (const auto* slice = std::get_if<mir::SliceExpr>(&place.Get().data)) {
    const NodeRef of = place.At(slice->receiver);
    const mir::Type& type = unit.types.Get(of.Get().type);
    const mir::Type& whole =
        type.IsIntegral() ? type : unit.types.Get(type.ValueType());
    const std::optional<std::uint64_t> start = mir::KnownWordNamedBy(
        unit.constants, place.At(slice->start).Get().data);
    if (slice->required_tag.has_value() || !start.has_value() ||
        !whole.IsIntegral() || *start > whole.Integral().bit_width ||
        width > whole.Integral().bit_width - *start) {
      return std::nullopt;
    }
    first += *start;
    width = whole.Integral().bit_width;
    place = of;
  }
  return KnownBits{
      .of = place, .bits = {.first = first, .end = first + named_width}};
}

// A statement whose whole effect is to give bits of a variable a value: the
// assignment, what designates the part of the variable the bits lie in, and the
// variable.
struct PartWrite {
  mir::StmtId stmt;
  NodeRef assign;
  NodeRef designation;
  NodeRef variable;
  BitRange bits;
  // What each local the statement declares and never writes again holds.
  LocalInits inits;
  // The places read to compute the value, and those read to reach the part.
  std::vector<NodeRef> value_reads;
  std::vector<NodeRef> part_reads;
};

// `node`, a node of `write`'s statement, stated again.
auto Expanded(mir::Builder block, const PartWrite& write, NodeRef node)
    -> mir::ExprId {
  return ExpandCode(
      node, [&](mir::Expr expr) { return block.Add(std::move(expr)); },
      write.inits);
}

// The part of the variable `designation` designates in `write`, as a read of
// the variable reaches it.
auto PartRead(
    const mir::CompilationUnit& unit, mir::Builder block,
    const PartWrite& write, NodeRef designation) -> mir::ExprId {
  const mir::Expr& expr = designation.Get();
  const mir::TypeId part = unit.types.Get(expr.type).ValueType();
  const std::optional<DesignatedBy> by = DesignatedByAt(expr);
  if (!by.has_value()) {
    return block.Add(block.WrapperContents(
        unit.types, Expanded(block, write, write.variable), part));
  }
  const mir::ExprId within =
      PartRead(unit, block, write, designation.At(by->taken_on));
  return block.Add(
      std::visit(
          Overloaded{
              [&](const ElementStep& step) {
                const mir::ExprId coordinate =
                    Expanded(block, write, designation.At(step.coordinate));
                return mir::MakeDerefExpr(
                    block.Add(
                        mir::MakeElementAccess(
                            unit, block,
                            mir::ElementAccess{
                                .entry = support::BuiltinFn::kElement,
                                .coordinate = coordinate,
                                .mutability = support::Mutability::kReadOnly},
                            within, part)),
                    part);
              },
              [&](const mir::FieldRef& field) {
                return mir::MakeFieldAccessExpr(within, field, part);
              }},
          by->step));
}

// Reads one statement as the write of a part it makes, or answers nothing where
// it does anything beside computing the value into locals of its own.
class PartWriteReader {
 public:
  explicit PartWriteReader(const mir::CompilationUnit& unit) : unit_(&unit) {
  }

  auto Read(const mir::Block& block, mir::StmtId stmt)
      -> std::optional<PartWrite> {
    found_.stmt = stmt;
    if (!EndsInTheWrite(block, block.stmts.Get(stmt)) || !ReadTarget()) {
      return std::nullopt;
    }
    return std::move(found_);
  }

 private:
  // Whether `stmt` computes, then makes the write as the last thing it does.
  auto EndsInTheWrite(const mir::Block& block, const mir::Stmt& stmt) -> bool {
    if (const auto* evaluated = std::get_if<mir::ExprStmt>(&stmt.data)) {
      const Chain chain =
          ChainOf(NodeRef{.block = &block, .id = evaluated->expr});
      if (!std::ranges::all_of(chain.steps, [&](const mir::Block* steps) {
            return RunsOnlySteps(*steps, steps->root_stmts);
          })) {
        return false;
      }
      const auto* write = std::get_if<mir::AssignExpr>(&chain.value.Get().data);
      found_.assign = chain.value;
      return write != nullptr && ReadsValue(chain.value.At(write->value));
    }
    const auto* nested = std::get_if<mir::BlockStmt>(&stmt.data);
    if (nested == nullptr || nested->break_label.has_value()) {
      return false;
    }
    const mir::Block& steps = block.child_scopes.Get(nested->scope);
    if (steps.root_stmts.empty()) {
      return false;
    }
    return RunsOnlySteps(
               steps, std::span(steps.root_stmts)
                          .first(steps.root_stmts.size() - 1)) &&
           EndsInTheWrite(steps, steps.stmts.Get(steps.root_stmts.back()));
  }

  auto RunsOnlySteps(
      const mir::Block& block, std::span<const mir::StmtId> stmts) -> bool {
    return std::ranges::all_of(stmts, [&](mir::StmtId id) {
      return IsStep(block, block.stmts.Get(id));
    });
  }

  // Whether `stmt` only computes into locals the write's statement declares.
  auto IsStep(const mir::Block& block, const mir::Stmt& stmt) -> bool {
    if (const auto* decl = std::get_if<mir::LocalDeclStmt>(&stmt.data)) {
      declared_.insert(decl->target);
      if (!decl->init.has_value()) {
        return true;
      }
      const NodeRef init{.block = &block, .id = *decl->init};
      found_.inits.emplace(decl->target, init);
      return ReadsValue(init);
    }
    if (const auto* evaluated = std::get_if<mir::ExprStmt>(&stmt.data)) {
      const NodeRef node{.block = &block, .id = evaluated->expr};
      const auto* write = std::get_if<mir::AssignExpr>(&node.Get().data);
      return write != nullptr && WritesOwnLocal(node.At(write->target)) &&
             ReadsValue(node.At(write->target)) &&
             ReadsValue(node.At(write->value));
    }
    if (const auto* choice = std::get_if<mir::IfStmt>(&stmt.data)) {
      const auto runs_only_steps = [&](mir::BlockId id) {
        const mir::Block& scope = block.child_scopes.Get(id);
        return RunsOnlySteps(scope, scope.root_stmts);
      };
      return ReadsValue(NodeRef{.block = &block, .id = choice->condition}) &&
             runs_only_steps(choice->then_scope) &&
             (!choice->else_scope.has_value() ||
              runs_only_steps(*choice->else_scope));
    }
    if (const auto* nested = std::get_if<mir::BlockStmt>(&stmt.data)) {
      const mir::Block& scope = block.child_scopes.Get(nested->scope);
      return !nested->break_label.has_value() &&
             RunsOnlySteps(scope, scope.root_stmts);
    }
    return std::holds_alternative<mir::EmptyStmt>(stmt.data);
  }

  auto WritesOwnLocal(NodeRef target) -> bool {
    const std::optional<mir::PlaceBase> base =
        mir::BaseOfPlace(unit_->types, *target.block, target.id);
    const auto* local =
        base.has_value() ? std::get_if<mir::LocalId>(&*base) : nullptr;
    if (local == nullptr || !declared_.contains(*local)) {
      return false;
    }
    found_.inits.erase(*local);
    return true;
  }

  // Whether evaluating `node`, on the way to the value written, only computes;
  // what it reads is noted.
  auto ReadsValue(NodeRef node) -> bool {
    const mir::Expr& expr = node.Get();
    if (!OnlyComputes(expr)) {
      return false;
    }
    if (const auto* block = std::get_if<mir::BlockExpr>(&expr.data)) {
      const mir::Block& steps = node.block->child_scopes.Get(block->scope);
      return RunsOnlySteps(steps, steps.root_stmts) &&
             ReadsValue(NodeRef{.block = &steps, .id = block->value});
    }
    if (const auto* read = std::get_if<mir::CopyExpr>(&expr.data)) {
      found_.value_reads.push_back(node.At(read->place));
    }
    bool computes = true;
    mir::ForEachOperand(expr.data, [&](mir::ExprId operand, mir::OperandUse) {
      computes = computes && ReadsValue(node.At(operand));
    });
    return computes;
  }

  // The bits written, and the part they lie in: a component or an element that
  // is there whatever was written before, taken any number of times, of a
  // variable.
  auto ReadTarget() -> bool {
    const NodeRef target = found_.assign.At(
        std::get<mir::AssignExpr>(found_.assign.Get().data).target);
    const std::optional<KnownBits> written = KnownBitsAt(*unit_, target);
    if (!written.has_value() || written->of == target) {
      return false;
    }
    found_.bits = written->bits;
    found_.designation = written->of;
    NodeRef at = written->of;
    while (const std::optional<DesignatedBy> by = DesignatedByAt(at.Get())) {
      const bool reached = std::visit(
          Overloaded{
              [&](const ElementStep& step) {
                return step.entry == support::BuiltinFn::kElementMut &&
                       ReachesPart(at.At(step.coordinate));
              },
              [](const mir::FieldRef& field) {
                return std::holds_alternative<mir::ComponentFieldTarget>(field);
              }},
          by->step);
      if (!reached) {
        return false;
      }
      at = at.At(by->taken_on);
    }
    const mir::CallExpr* whole =
        mir::BuiltinCallOf(at.Get(), support::BuiltinFn::kDesignateWhole);
    return whole != nullptr && ReadVariable(at.At(mir::ReceiverOf(*whole)));
  }

  auto ReadVariable(NodeRef opened) -> bool {
    const mir::CallExpr* opening =
        mir::BuiltinCallOf(opened.Get(), support::BuiltinFn::kOpenForWrite);
    if (opening == nullptr) {
      return false;
    }
    found_.variable = opened.At(mir::ReceiverOf(*opening));
    return unit_->types.Get(found_.variable.Get().type)
               .Defines(support::BuiltinFn::kMayMergeWrites) &&
           ReachesPart(found_.variable);
  }

  // Whether `node`, evaluated to reach the part, can be stated again wherever
  // the part is reached; what it reads is noted.
  auto ReachesPart(NodeRef node) -> bool {
    return IsSafeToExpand(node, found_.inits) && ReadsToReachPart(node);
  }
  auto ReadsToReachPart(NodeRef node) -> bool {
    if (const std::optional<NodeRef> init = InitReadBy(node, found_.inits)) {
      return ReadsToReachPart(*init);
    }
    const mir::ExprData& data = node.Get().data;
    if (const std::optional<mir::LocalId> local = mir::ReferencedLocal(data);
        local.has_value() && declared_.contains(*local)) {
      return false;
    }
    if (const auto* read = std::get_if<mir::CopyExpr>(&data)) {
      found_.part_reads.push_back(node.At(read->place));
    }
    bool computes = OnlyComputes(node.Get());
    mir::ForEachOperand(data, [&](mir::ExprId operand, mir::OperandUse) {
      computes = computes && ReadsToReachPart(node.At(operand));
    });
    return computes;
  }

  const mir::CompilationUnit* unit_;
  PartWrite found_;
  // The locals the statement declares.
  std::set<mir::LocalId> declared_;
};

// Neighbouring writes of parts of one packed value, taken one after another
// while writing them together leaves everything as writing each in turn does.
class WriteGroup {
 public:
  WriteGroup(
      const mir::CompilationUnit& unit, std::optional<mir::LocalId> receiver)
      : unit_(&unit), receiver_(receiver) {
  }

  // Takes `write` after those it holds, or leaves it where it has to stand
  // apart from them.
  auto Take(const PartWrite& write) -> bool {
    mir::Builder stated(stated_, source::SpanId{});
    const mir::ExprId part = Expanded(stated, write, write.designation);
    if (writes_.empty()) {
      part_ = part;
      part_read_ = PartRead(*unit_, stated, write, write.designation);
      bits_ = write.bits;
    } else if (
        !mir::IsSameExpression(stated_, part_, part) || Writes(write.bits) ||
        !LiesNear(write.bits) || !ReadsNothingWritten(write)) {
      return false;
    }
    bits_ = {
        .first = std::min(bits_.first, write.bits.first),
        .end = std::max(bits_.end, write.bits.end)};
    written_.emplace(write.bits.first, write.bits.end);
    writes_.push_back(write);
    return true;
  }

  [[nodiscard]] auto Members() const -> const std::vector<PartWrite>& {
    return writes_;
  }
  // The run of bits from the first any member writes to the last.
  [[nodiscard]] auto Bits() const -> BitRange {
    return bits_;
  }

 private:
  // Whether a member writes any of `bits`. A bit written twice may change and
  // change back, which is an event though it ends as it was.
  [[nodiscard]] auto Writes(const BitRange& bits) const -> bool {
    const auto after = written_.lower_bound(bits.end);
    return after != written_.begin() && std::prev(after)->second > bits.first;
  }

  // Whether `bits` lie near enough to the members' that reading what lies
  // between costs no more than a word.
  [[nodiscard]] auto LiesNear(const BitRange& bits) const -> bool {
    constexpr std::uint64_t kWord = 64;
    return bits.first <= bits_.end + kWord && bits_.first <= bits.end + kWord;
  }

  // Whether `write` reads no bit a member writes. A place reached from a local
  // alone is none, since the members write variables only.
  [[nodiscard]] auto ReadsNothingWritten(const PartWrite& write) -> bool {
    const std::optional<UnderlyingObject> variable =
        UnderlyingObjectOf(*unit_, write.variable);
    const auto is_apart = [&](NodeRef place) {
      if (mir::BaseOfPlace(unit_->types, *place.block, place.id).has_value()) {
        return true;
      }
      const std::optional<UnderlyingObject> read =
          UnderlyingObjectHolding(*unit_, place);
      if (variable.has_value() && read.has_value() &&
          !MayAlias(*read, *variable, receiver_)) {
        return true;
      }
      const std::optional<KnownBits> known = KnownBitsAt(*unit_, place);
      return known.has_value() && !Writes(known->bits) &&
             IsSafeToExpand(known->of, write.inits) &&
             mir::IsSameExpression(
                 stated_, part_read_,
                 Expanded(
                     mir::Builder(stated_, source::SpanId{}), write,
                     known->of));
    };
    return std::ranges::all_of(write.value_reads, is_apart) &&
           std::ranges::all_of(write.part_reads, is_apart);
  }

  const mir::CompilationUnit* unit_;
  std::optional<mir::LocalId> receiver_;
  std::vector<PartWrite> writes_;
  // The end of each member's bits, by their first.
  std::map<std::uint64_t, std::uint64_t> written_;
  BitRange bits_;
  // What a member designates and what it reads, stated in one block so that
  // two can be compared: the part every member writes into, as a write and as
  // a read reaches it.
  mir::Block stated_;
  mir::ExprId part_;
  mir::ExprId part_read_;
};

// The local each assignment being carried over gives its value to instead of
// what it writes, by the assignment.
using ValuesHeld = std::map<const mir::Expr*, mir::LocalId>;

// Builds the statement standing for a group: every value computed and one write
// made where the variable answers it may be, and otherwise the statements as
// they are written.
class MergedWriteBuilder {
 public:
  // The locals the values and the run are held in are declared in `locals`.
  MergedWriteBuilder(
      const mir::CompilationUnit& unit, const WriteGroup& group,
      base::Arena<mir::LocalDecl, mir::LocalId>& locals)
      : unit_(&unit),
        group_(&group),
        locals_(&locals),
        part_(unit.types.Get(First().designation.Get().type).ValueType()),
        whole_part_(
            group.Bits().first == 0 &&
            group.Bits().end == unit.types.Get(part_).Integral().bit_width),
        run_(
            whole_part_ ? part_
                        : mir::PackedVectorOf(
                              unit.types, group.Bits().end - group.Bits().first,
                              unit.types.Get(part_).Integral().state_kind)) {
  }

  auto Build(BlockRebuild& rebuild, ValuesHeld& held) -> mir::StmtData {
    mir::Builder block = rebuild.Builder();
    const mir::ExprId may_merge = block.Add(
        mir::MakeCallExpr(
            mir::Direct{
                .target = support::BuiltinFn::kMayMergeWrites,
                .receiver = Expanded(block, First(), First().variable)},
            {}, unit_->builtins.machine_bool));
    const mir::BlockId together = rebuild.Add(Together(rebuild, held));
    const mir::BlockId in_turn = rebuild.Add(InTurn(rebuild));
    return mir::IfStmt{
        .condition = may_merge, .then_scope = together, .else_scope = in_turn};
  }

 private:
  [[nodiscard]] auto First() const -> const PartWrite& {
    return group_->Members().front();
  }

  // Each statement giving its value to a local, then the one write.
  auto Together(const BlockRebuild& rebuild, ValuesHeld& held) -> mir::Block {
    BlockRebuild block = rebuild.Within(rebuild.From());
    std::vector<mir::StmtId> stmts;
    for (const PartWrite& write : group_->Members()) {
      const auto& assign = std::get<mir::AssignExpr>(write.assign.Get().data);
      const mir::TypeId type = write.assign.At(assign.value).Get().type;
      const mir::LocalId value = locals_->Add(mir::LocalDecl{.type = type});
      held.emplace(&write.assign.Get(), value);
      values_.push_back(value);
      const mir::ExprId zero = Literal(block.Builder(), type, 0);
      stmts.push_back(block.AddInPlaceOf(
          write.stmt, mir::LocalDeclStmt{.target = value, .init = zero}));
      stmts.push_back(Carried(block, write.stmt));
    }
    held.clear();
    mir::Block merged;
    AppendMergedWrite(block.Builder().Into(merged));
    stmts.push_back(
        block.Add(mir::BlockStmt{.scope = block.Add(std::move(merged))}));
    return std::move(block).Finish(std::move(stmts));
  }

  [[nodiscard]] auto InTurn(const BlockRebuild& rebuild) const -> mir::Block {
    BlockRebuild block = rebuild.Within(rebuild.From());
    std::vector<mir::StmtId> stmts;
    for (const PartWrite& write : group_->Members()) {
      stmts.push_back(Carried(block, write.stmt));
    }
    return std::move(block).Finish(std::move(stmts));
  }

  static auto Carried(BlockRebuild& block, mir::StmtId stmt) -> mir::StmtId {
    return block.AddInPlaceOf(
        stmt, block.WithOperandsCarried(block.From().stmts.Get(stmt).data));
  }

  void Assign(mir::Builder block, mir::ExprId target, mir::ExprId value) const {
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeAssignExpr(unit_->builtins, target, value))});
  }

  [[nodiscard]] auto Literal(
      mir::Builder block, mir::TypeId type, std::uint64_t value) const
      -> mir::ExprId {
    return block.Add(
        mir::MakeIntegralLiteral(
            *unit_, type,
            mir::IntegralConstant{.value_words = {value}, .state_words = {}}));
  }

  [[nodiscard]] auto Position(mir::Builder block, std::uint64_t at) const
      -> mir::ExprId {
    return Literal(block, mir::PositionType(unit_->types), at);
  }

  // The run read, the values put in it, and the run written.
  void AppendMergedWrite(mir::Builder block) const {
    const mir::LocalId run = locals_->Add(mir::LocalDecl{.type = run_});
    const std::uint64_t first = group_->Bits().first;
    const mir::ExprId part =
        PartRead(*unit_, block, First(), First().designation);
    block.AppendStmt(
        mir::LocalDeclStmt{
            .target = run,
            .init = block.Read(
                whole_part_
                    ? part
                    : block.Slice(part, Position(block, first), run_))});
    for (std::size_t i = 0; i < values_.size(); ++i) {
      const mir::TypeId bits = locals_->Get(values_[i]).type;
      Assign(
          block,
          block.Slice(
              block.LocalPlace(run, run_),
              Position(block, group_->Members()[i].bits.first - first), bits),
          block.ReadLocal(values_[i], bits));
    }
    const mir::ExprId written = block.ReadLocal(run, run_);
    if (!whole_part_) {
      Assign(
          block,
          block.Slice(
              Expanded(block, First(), First().designation),
              Position(block, first), run_),
          written);
      return;
    }
    // A variable given the whole of its value is set, as an assignment of all
    // of it is.
    const bool whole_variable =
        !DesignatedByAt(First().designation.Get()).has_value();
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target = support::BuiltinFn::kSet,
                        .receiver = Expanded(
                            block, First(),
                            whole_variable ? First().variable
                                           : First().designation)},
                    {written}, unit_->builtins.void_type))});
  }

  const mir::CompilationUnit* unit_;
  const WriteGroup* group_;
  base::Arena<mir::LocalDecl, mir::LocalId>* locals_;
  // The type of the part written into, whether the run is all of its bits, and
  // the type the run is held at.
  mir::TypeId part_;
  bool whole_part_;
  mir::TypeId run_;
  // The local holding each member's value.
  std::vector<mir::LocalId> values_;
};

}  // namespace

auto MergeWritesOnBody(
    const PassContext& context, const mir::CallableCode& code)
    -> std::optional<mir::CallableCode> {
  if (!code.body.has_value()) {
    return std::nullopt;
  }
  const mir::CompilationUnit& unit = *context.unit;
  // Each group by its first statement, and the statements it takes in.
  std::map<const mir::Stmt*, WriteGroup> groups;
  std::set<const mir::Stmt*> taken;
  mir::ForEachBlock(*code.body, [&](const mir::Block& block) {
    WriteGroup group(unit, code.receiver);
    const auto finish_group = [&] {
      WriteGroup finished =
          std::exchange(group, WriteGroup(unit, code.receiver));
      const std::span<const PartWrite> writes = finished.Members();
      if (writes.size() < 2) {
        return;
      }
      for (const PartWrite& write : writes.subspan(1)) {
        taken.insert(&block.stmts.Get(write.stmt));
      }
      const mir::Stmt* first = &block.stmts.Get(writes.front().stmt);
      groups.emplace(first, std::move(finished));
    };
    mir::VisitStmts(block, [&](mir::StmtId id, const mir::Stmt&) {
      const std::optional<PartWrite> write =
          PartWriteReader(unit).Read(block, id);
      if (write.has_value() && group.Take(*write)) {
        return;
      }
      finish_group();
      if (write.has_value()) {
        group.Take(*write);
      }
    });
    finish_group();
  });
  if (groups.empty()) {
    return std::nullopt;
  }
  base::Arena<mir::LocalDecl, mir::LocalId> locals = code.locals;
  ValuesHeld held;
  const RebuildRules rules{
      .expr = [&](BlockRebuild& rebuild,
                  mir::ExprId id) -> std::optional<mir::Expr> {
        const mir::Expr& expr = rebuild.From().exprs.Get(id);
        const auto value = held.find(&expr);
        if (value == held.end()) {
          return std::nullopt;
        }
        const mir::ExprId local = rebuild.Builder().LocalPlace(
            value->second, locals.Get(value->second).type);
        return mir::MakeAssignExpr(
            unit.builtins, local,
            rebuild.Expr(std::get<mir::AssignExpr>(expr.data).value));
      },
      .stmt = [&](BlockRebuild& rebuild,
                  const mir::Stmt& stmt) -> std::optional<mir::StmtData> {
        if (taken.contains(&stmt)) {
          return mir::EmptyStmt{};
        }
        const auto found = groups.find(&stmt);
        if (found == groups.end()) {
          return std::nullopt;
        }
        return MergedWriteBuilder(unit, found->second, locals)
            .Build(rebuild, held);
      }};
  mir::CallableCode rewritten = RebuildCode(unit.types, code, rules);
  rewritten.locals = std::move(locals);
  return rewritten;
}

}  // namespace lyra::mir_transform
