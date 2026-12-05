#include "lyra/mir_transform/evaluation_temporaries.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/diag/source_manager.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/evaluation_order.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/frame_size.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/operand_use.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/verify.hpp"
#include "lyra/mir_transform/block_rebuild.hpp"
#include "lyra/mir_transform/state_caller_locations.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/movability.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::mir_transform {

namespace {

// How the rewrite takes an operand: how its node takes it, and what the node
// then does with it.
enum class TakenAs : std::uint8_t {
  // Read as a value, which one made of a type the rewrite holds in a temporary
  // is made in one for.
  kValue,
  // Bound where it lies for the node's own use -- what a write lands in or an
  // address-of takes, the object a field or a call is reached on -- which such
  // a one is likewise made in a temporary for.
  kInPlace,
  // Built into storage the node or its callee owns -- what a new-expression
  // allocates, from the heap or from its placement, a capture, an argument of
  // a body this program compiles, which takes a large one in a box built where
  // it is handed -- so a large one is made there unless a later operand's step
  // has to follow it, and a small one is read.
  kHandedOver,
  // Formed where its node is, with no temporary of its own: a place a read or
  // a move takes, or the pointer a dereference opens, which is that place's
  // own operand.
  kAsItIs,
  // The call a suspension waits on, which stands under the suspension as it
  // is, since a suspension stands at the top of its statement and none falls
  // among a block expression's steps.
  kSuspendedOn,
  // An arm of a choice, which begins an evaluation of its own.
  kApart,
  // What a borrow refers to. The reference may be carried past the step that
  // forms it -- into a temporary a step declares, which a later step or the
  // evaluation's value then reads -- so what it refers to has to last as long
  // as the evaluation, as rustc makes a borrowed value a local of its
  // statement and clang keeps it to the end of the full-expression.
  kReferredTo,
};

// Every operand a target could run in the other order to another answer is
// taken ahead of what follows it, whatever its size, and every access to a
// member of a tagged union checks the tag as its step, once its operands have
// run.
struct ForEvaluationOrder {
  // What the order of the body's evaluations asks of its nodes.
  mir::EvaluationOrder* order;
  // Where the source a check reports at is found.
  const diag::SourceManager* sources;
  // What the body is the code of, which a check naming no place reports.
  const mir::CodeSource* at;
};

// Every value a frame keeps apart that an expression makes and another node
// reads is given one, which is then held through a box; the plan names each
// temporary among the locals, apart or not.
struct ForValuesKeptApart {
  FramePlan* plan;
};

// Which operands a rewrite gives a temporary of its own, beside the ones every
// rewrite gives to keep the order its steps take.
using TemporaryFor = std::variant<ForEvaluationOrder, ForValuesKeptApart>;

// Where a value made here that a node is entered on is made: where the node
// uses it, or materialized first in a temporary of the evaluation, as clang
// materializes a prvalue a reference binds to, which a node held in a
// temporary itself asks for so that a view it answers into the value lasts as
// long as the node's own temporary does.
enum class InPlaceOperand : std::uint8_t { kFormedWhereUsed, kMaterialized };

// Where a temporary's value is kept: in the frame, or apart from it, in
// storage of its own a box holds.
enum class KeptBy : std::uint8_t { kTheFrame, kStorageOfItsOwn };

// How the rewrite takes `operand` of `node`, which `node` takes as `use`.
auto Taking(
    const mir::CompilationUnit& unit, const mir::Expr& node,
    mir::ExprId operand, mir::OperandUse use) -> TakenAs {
  switch (mir::WhereOperandIsMade(node.data, operand)) {
    case mir::OperandMadeIn::kTheRuntime:
      return TakenAs::kSuspendedOn;
    case mir::OperandMadeIn::kTheOperationsValue:
      return TakenAs::kApart;
    case mir::OperandMadeIn::kTheOperationsAllocation:
      return TakenAs::kHandedOver;
    case mir::OperandMadeIn::kWhereTaken:
      break;
  }
  if (std::holds_alternative<mir::BorrowExpr>(node.data)) {
    return TakenAs::kReferredTo;
  }
  if (std::holds_alternative<mir::ClosureExpr>(node.data)) {
    return TakenAs::kHandedOver;
  }
  if (const auto* call = std::get_if<mir::CallExpr>(&node.data)) {
    if (mir::EntersACompiledBody(unit, *call, node.type) &&
        std::ranges::find(call->arguments, operand) != call->arguments.end()) {
      return TakenAs::kHandedOver;
    }
  }
  switch (use) {
    case mir::OperandUse::kValue:
      return TakenAs::kValue;
    case mir::OperandUse::kStorage:
    case mir::OperandUse::kObject:
      return TakenAs::kInPlace;
    case mir::OperandUse::kPointer:
    case mir::OperandUse::kRead:
      return TakenAs::kAsItIs;
  }
  throw InternalError("mir_transform: an operand is taken in no known way");
}

// Each operand of `node`, in the order `node` evaluates them, with how the
// rewrite takes it.
auto OperandsOf(const mir::CompilationUnit& unit, const mir::Expr& node)
    -> std::vector<std::pair<mir::ExprId, TakenAs>> {
  std::vector<std::pair<mir::ExprId, TakenAs>> operands;
  mir::ForEachOperandAsTaken(
      unit.types, node, [&](mir::ExprId operand, mir::OperandUse use) {
        operands.emplace_back(operand, Taking(unit, node, operand, use));
      });
  return operands;
}

// Whether a temporary can stand in for a value of movability `movability`.
auto IsMovable(support::Movability movability) -> bool {
  switch (movability) {
    case support::Movability::kCopyable:
    case support::Movability::kMovable:
      return true;
    case support::Movability::kImmovable:
      return false;
  }
  throw InternalError("mir_transform: unknown movability");
}

// Whether a value of movability `movability` is read out of its temporary as
// a copy.
auto IsCopyable(support::Movability movability) -> bool {
  switch (movability) {
    case support::Movability::kCopyable:
      return true;
    case support::Movability::kMovable:
    case support::Movability::kImmovable:
      return false;
  }
  throw InternalError("mir_transform: unknown movability");
}

// Whether the operand `operand` of a node of `block`, taken as `taken`, is
// taken whole into a temporary where it has to run before a later operand: a
// value made here that a copy holds entire, which an operation entered on it
// is entered on where the temporary holds it, and a value a borrow refers to
// that the evaluation makes. Any other is formed where its node is, and what
// of it has to run first is taken out of it instead.
auto CanBeTakenWhole(
    const mir::CompilationUnit& unit, const mir::Block& block,
    mir::ExprId operand, TakenAs taken) -> bool {
  const mir::Expr& expr = block.exprs.Get(operand);
  const mir::Type& type = unit.types.Get(expr.type);
  switch (taken) {
    case TakenAs::kValue:
    case TakenAs::kHandedOver:
    case TakenAs::kInPlace:
      return !mir::IsPlace(expr.data) && IsMovable(type.ValueMovability());
    // A pointer a dereference opens is read out of the temporary, never moved
    // out of it, since the dereference reaches what it points to in place.
    case TakenAs::kAsItIs:
      return !mir::IsPlace(expr.data) && IsCopyable(type.ValueMovability());
    // What a borrow refers to that the evaluation makes is made in a temporary
    // the borrow then refers to, as rustc makes a borrowed value a local.
    case TakenAs::kReferredTo:
      return !mir::WholeLiesInStorage(block, operand);
    case TakenAs::kSuspendedOn:
    case TakenAs::kApart:
      return false;
  }
  throw InternalError("mir_transform: an operand is taken in no known way");
}

// What the order of a node's evaluation asks of each of `operands`, the
// operands of the node `node` of `block` in the order it evaluates them, under
// a rewrite giving `given`, with `after` running after the node: whether it
// needs a temporary, which one a target could run in the other order to
// another answer does -- C++ leaves an operator's operands unordered and a
// call's arguments in an order of its own ([intro.execution], [expr.call]) --
// as rustc's builder takes each operand into a temporary in the order it
// runs, so the order the node states is the one every target runs.
auto OperandOrders(
    const mir::Block& block, const mir::Expr& node,
    const std::vector<std::pair<mir::ExprId, TakenAs>>& operands,
    const mir::OperandEffects& after, const TemporaryFor& given)
    -> std::vector<mir::OperandOrder> {
  const auto* ordering = std::get_if<ForEvaluationOrder>(&given);
  if (ordering == nullptr) {
    return std::vector<mir::OperandOrder>(operands.size());
  }
  std::vector<mir::ExprId> ids;
  ids.reserve(operands.size());
  for (const auto& entry : operands) {
    ids.push_back(entry.first);
  }
  return ordering->order->OperandsNeedingTemporaries(
      block, node.data, ids, after);
}

// Whether a rewrite giving `given` gives an operand of `node`, a node of
// `block`, a temporary.
auto NeedsATemporary(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const mir::Expr& node, const TemporaryFor& given) -> bool {
  return std::ranges::any_of(
      OperandOrders(block, node, OperandsOf(unit, node), {}, given),
      &mir::OperandOrder::needs_temporary);
}

// Whether any node of `block`, or of a block nested in it, gives an operand a
// temporary.
auto HasOrderToMakeExplicit(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const ForEvaluationOrder& ordering) -> bool {
  return std::ranges::any_of(
             block.exprs,
             [&](const mir::Expr& expr) {
               return NeedsATemporary(unit, block, expr, ordering);
             }) ||
         std::ranges::any_of(block.child_scopes, [&](const mir::Block& child) {
           return HasOrderToMakeExplicit(unit, child, ordering);
         });
}

// Whether any node of `block`, or of a block nested in it, is of a type too
// large for a frame.
auto MakesALargeValue(const mir::CompilationUnit& unit, const mir::Block& block)
    -> bool {
  return std::ranges::any_of(
             block.exprs,
             [&](const mir::Expr& expr) {
               return mir::IsTooLargeForAFrame(unit, expr.type);
             }) ||
         std::ranges::any_of(block.child_scopes, [&](const mir::Block& child) {
           return MakesALargeValue(unit, child);
         });
}

// The call a suspension standing at the top of `stmt`, a statement of `block`,
// waits on, where one stands there.
auto CallWaitedOnAtTop(const mir::Block& block, const mir::Stmt& stmt)
    -> std::optional<mir::ExprId> {
  std::optional<mir::ExprId> top;
  if (const auto* evaluated = std::get_if<mir::ExprStmt>(&stmt.data)) {
    top = evaluated->expr;
  } else if (
      const auto* declared = std::get_if<mir::LocalDeclStmt>(&stmt.data)) {
    top = declared->init;
  } else if (const auto* returned = std::get_if<mir::ReturnStmt>(&stmt.data)) {
    top = returned->value;
  }
  if (!top.has_value()) {
    return std::nullopt;
  }
  const mir::ExprData& data = block.exprs.Get(*top).data;
  std::optional<mir::ExprId> waited_on;
  if (const auto* await = std::get_if<mir::AwaitExpr>(&data)) {
    waited_on = await->execution;
  } else if (const auto* wait = std::get_if<mir::WaitExpr>(&data)) {
    waited_on = wait->park;
  }
  if (!waited_on.has_value() || !std::holds_alternative<mir::CallExpr>(
                                    block.exprs.Get(*waited_on).data)) {
    return std::nullopt;
  }
  return waited_on;
}

// How the union whose tag a checked access reads is reached from the operand
// the access takes it as: the operand is the union, or a write in progress
// designating it, whose tag is read where the write lands.
enum class UnionReached : std::uint8_t { kAsTheOperand, kThroughADesignation };

// A member of a tagged union the source selects, which the tag the union holds
// when the node reaching it runs has to name (LRM 11.9): a field step, a run of
// bits or a write in progress's designation of a member, each marked as owing
// the check.
struct CheckedMember {
  mir::ExprId union_operand;
  UnionReached reached;
  mir::TagRequirement tag;
};

// How bits are reached from the receiver of type `receiver` they are taken
// on: the receiver is the union's bits, or a write in progress designating
// them, as the bits of a nonblocking assignment's target are (LRM 10.4.2).
auto BitsTakenOn(const mir::CompilationUnit& unit, mir::TypeId receiver)
    -> UnionReached {
  const std::optional<support::DereferenceReaches> reaches =
      unit.types.Get(receiver).DereferenceReaches();
  if (!reaches.has_value()) {
    return UnionReached::kAsTheOperand;
  }
  switch (*reaches) {
    case support::DereferenceReaches::kLanding:
      return UnionReached::kThroughADesignation;
    case support::DereferenceReaches::kStorage:
    case support::DereferenceReaches::kWrittenObject:
      throw InternalError(
          "mir_transform: bits of a tagged union are taken on a reference, "
          "which reaches no member of one (LRM 13.5.2) -- please report this "
          "as a bug");
  }
  throw InternalError("mir_transform: unknown dereference");
}

// The member of a tagged union `node`, a node of `block`, reaches, where its
// access owes the check of the tag.
auto CheckedMemberOf(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const mir::Expr& node) -> std::optional<CheckedMember> {
  if (const auto* field = std::get_if<mir::FieldAccessExpr>(&node.data)) {
    const auto* member =
        std::get_if<mir::TagCheckedMemberTarget>(&field->field);
    if (member == nullptr) {
      return std::nullopt;
    }
    return CheckedMember{
        .union_operand = field->receiver,
        .reached = UnionReached::kAsTheOperand,
        .tag = mir::TagInDiscriminant{.member = member->position}};
  }
  if (const auto* bits = std::get_if<mir::SliceExpr>(&node.data)) {
    if (!bits->required_tag.has_value()) {
      return std::nullopt;
    }
    return CheckedMember{
        .union_operand = bits->receiver,
        .reached = BitsTakenOn(unit, block.exprs.Get(bits->receiver).type),
        .tag = *bits->required_tag};
  }
  const auto* call = std::get_if<mir::CallExpr>(&node.data);
  const auto* direct =
      call != nullptr ? std::get_if<mir::Direct>(&call->callee) : nullptr;
  const auto* member =
      direct != nullptr && direct->part.has_value()
          ? std::get_if<mir::TagCheckedMemberTarget>(&*direct->part)
          : nullptr;
  if (member == nullptr) {
    return std::nullopt;
  }
  // Only a write in progress designates a member of a tagged union; a
  // reference into storage reaches none (LRM 13.5.2).
  return CheckedMember{
      .union_operand = *direct->receiver,
      .reached = UnionReached::kThroughADesignation,
      .tag = mir::TagInDiscriminant{.member = member->position}};
}

// Whether any node of `block`, or of a block nested in it, reaches a member of
// a tagged union.
auto ReachesACheckedMember(
    const mir::CompilationUnit& unit, const mir::Block& block) -> bool {
  return std::ranges::any_of(
             block.exprs,
             [&](const mir::Expr& expr) {
               return CheckedMemberOf(unit, block, expr).has_value();
             }) ||
         std::ranges::any_of(block.child_scopes, [&](const mir::Block& child) {
           return ReachesACheckedMember(unit, child);
         });
}

// How an access takes a tagged union's member, which a mismatch with the tag
// reports (LRM 11.9).
enum class MemberAccess : std::uint8_t { kRead, kWrite };

// What a read or a write of a member the tag does not name raises.
auto MismatchMessage(MemberAccess access) -> std::string {
  switch (access) {
    case MemberAccess::kRead:
      return "read of a tagged union member inconsistent with the current tag";
    case MemberAccess::kWrite:
      return "write to a tagged union member inconsistent with the current "
             "tag";
  }
  throw InternalError("mir_transform: a member is accessed in no known way");
}

// How what a value of `type` refers to is taken through it: written where the
// reference or pointer may write it.
auto AccessThrough(const mir::CompilationUnit& unit, mir::TypeId type)
    -> MemberAccess {
  const mir::Type& through = unit.types.Get(type);
  support::Mutability mutability = support::Mutability::kReadOnly;
  if (const auto* reference = through.As<mir::ReferenceType>()) {
    mutability = reference->mutability;
  } else if (const auto* pointer = through.As<mir::PointerType>()) {
    mutability = pointer->mutability;
  }
  switch (mutability) {
    case support::Mutability::kMutable:
      return MemberAccess::kWrite;
    case support::Mutability::kReadOnly:
      return MemberAccess::kRead;
  }
  throw InternalError("mir_transform: unknown mutability");
}

// The node each node of a block is an operand of, and how that node takes it,
// by the operand's position among the block's nodes.
using Consumers =
    std::vector<std::optional<std::pair<mir::ExprId, mir::OperandUse>>>;

auto ConsumersOf(const mir::CompilationUnit& unit, const mir::Block& block)
    -> Consumers {
  Consumers consumers(block.exprs.size());
  for (const mir::ExprId id : block.exprs.Ids()) {
    mir::ForEachOperandAsTaken(
        unit.types, block.exprs.Get(id),
        [&](mir::ExprId operand, mir::OperandUse use) {
          consumers.at(operand.value) = std::pair{id, use};
        });
  }
  return consumers;
}

// How the node `id` of `block` is taken by what consumes it: written by an
// assignment it is the target of, by a borrow or an address-of that may write
// through what it makes, by a call changing the object it is entered on, and
// by anything else taking it as the storage itself; read otherwise. A step into
// a part of it -- a field, an element, bits -- is taken as what consumes that
// step takes it, as rustc's builder hands a place's mutability down from the
// expression consuming it.
auto AccessBy(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const Consumers& consumers, mir::ExprId id) -> MemberAccess {
  const auto& consumer = consumers.at(id.value);
  if (!consumer.has_value()) {
    return MemberAccess::kRead;
  }
  const auto [by, use] = *consumer;
  const mir::Expr& node = block.exprs.Get(by);
  const auto* field = std::get_if<mir::FieldAccessExpr>(&node.data);
  const auto* element = std::get_if<mir::IndexExpr>(&node.data);
  const auto* bits = std::get_if<mir::SliceExpr>(&node.data);
  if ((field != nullptr && field->receiver == id) ||
      (element != nullptr && element->receiver == id) ||
      (bits != nullptr && bits->receiver == id)) {
    return AccessBy(unit, block, consumers, by);
  }
  if (std::holds_alternative<mir::BorrowExpr>(node.data) ||
      std::holds_alternative<mir::AddressOfExpr>(node.data)) {
    return AccessThrough(unit, node.type);
  }
  if (const auto* call = std::get_if<mir::CallExpr>(&node.data);
      call != nullptr && mir::CalleeReceiver(call->callee) == id) {
    const std::optional<support::BuiltinFn> entry = mir::DirectBuiltinFn(*call);
    return entry.has_value() &&
                   (support::RuntimeEntryOf(*entry).mutates_receiver ||
                    mir::AnswersMutableReferenceIntoReceiver(*call))
               ? MemberAccess::kWrite
               : MemberAccess::kRead;
  }
  switch (use) {
    case mir::OperandUse::kStorage:
      return MemberAccess::kWrite;
    case mir::OperandUse::kValue:
    case mir::OperandUse::kRead:
    case mir::OperandUse::kObject:
    case mir::OperandUse::kPointer:
      return MemberAccess::kRead;
  }
  throw InternalError("mir_transform: an operand is taken in no known way");
}

// The rewrite of one body. It holds what it learns of the body once, and has a
// step for each kind of operand and statement, each handed the block it
// builds.
class BodyTemporaries {
 public:
  BodyTemporaries(
      const mir::CompilationUnit& unit, const mir::CallableCode& code,
      TemporaryFor given)
      : unit_(&unit),
        code_(&code),
        given_(given),
        completes_(unit.types.Get(code.result_type).Is<mir::CoroutineType>()),
        locals_(code.locals),
        rules_{
            .expr = [this](
                        BlockRebuild& rebuild,
                        mir::ExprId id) { return Node(rebuild, id); },
            .stmt =
                [this](BlockRebuild& rebuild, const mir::Stmt& stmt) {
                  return Statement(rebuild, stmt);
                },
            .evaluation =
                [this](BlockRebuild& rebuild, mir::ExprId old) {
                  return Evaluated(
                      rebuild, old, TakenAs::kAsItIs,
                      [old](BlockRebuild& in) { return in.Expr(old); });
                },
            .discarded =
                [this](BlockRebuild& rebuild, mir::ExprId old) {
                  return Discarded(rebuild, old);
                }} {
  }

  BodyTemporaries(const BodyTemporaries&) = delete;
  BodyTemporaries(BodyTemporaries&&) = delete;
  auto operator=(const BodyTemporaries&) -> BodyTemporaries& = delete;
  auto operator=(BodyTemporaries&&) -> BodyTemporaries& = delete;
  ~BodyTemporaries() = default;

  // The code rewritten, with the temporaries its evaluations declared among its
  // locals.
  auto Rewritten() -> mir::CallableCode {
    mir::CallableCode rewritten = RebuildCode(*code_, rules_);
    rewritten.locals = std::move(locals_);
    return rewritten;
  }

 private:
  // An evaluation being built: the block its steps and what they serve are
  // built in, and the steps taken so far, in the order they run.
  struct Evaluation {
    const BlockRebuild* in;
    std::vector<mir::StmtId> steps;
  };

  // Whether the frame keeps apart the value `operand`, a node of `block`,
  // stands for: one too large for a frame wherever it stands, and one the
  // plan finds no room for.
  [[nodiscard]] auto IsKeptApart(
      const mir::Block& block, mir::ExprId operand) const -> bool {
    const auto* apart = std::get_if<ForValuesKeptApart>(&given_);
    return apart != nullptr &&
           (mir::IsTooLargeForAFrame(*unit_, block.exprs.Get(operand).type) ||
            apart->plan->values_apart.contains(std::pair{&block, operand}));
  }

  // Whether `operand`, a node of `block`, makes a value this rewrite holds in
  // a temporary rather than naming one that lies in storage.
  [[nodiscard]] auto MakesAValueItHolds(
      const mir::Block& block, mir::ExprId operand) const -> bool {
    return IsKeptApart(block, operand) &&
           !mir::ValueLiesInStorage(block, operand);
  }

  // Whether `operand`, a node of `block` a borrow refers to, is part of a value
  // made here rather than of storage that is already there.
  [[nodiscard]] static auto PartOfAValueMadeHere(
      const mir::Block& block, mir::ExprId operand) -> bool {
    return !mir::WholeLiesInStorage(block, operand);
  }

  // Whether taking `operand`, a node of `block`, as `taken` takes a step of
  // the evaluation it belongs to: it is made in a temporary, or one of its own
  // operands is.
  [[nodiscard]] auto TakesAStep(
      const mir::Block& block, TakenAs taken, mir::ExprId operand) -> bool {
    switch (taken) {
      case TakenAs::kValue:
      case TakenAs::kInPlace:
        if (MakesAValueItHolds(block, operand)) {
          return true;
        }
        break;
      case TakenAs::kReferredTo:
        if (PartOfAValueMadeHere(block, operand)) {
          return true;
        }
        break;
      // One too large for a frame is made where it is handed over, and any
      // other the rewrite holds is held as a value read is.
      case TakenAs::kHandedOver:
        if (MakesAValueItHolds(block, operand) &&
            !mir::IsTooLargeForAFrame(*unit_, block.exprs.Get(operand).type)) {
          return true;
        }
        break;
      case TakenAs::kAsItIs:
        break;
      case TakenAs::kSuspendedOn:
      case TakenAs::kApart:
        return false;
    }
    return OperandsTakeAStep(block, operand);
  }

  // Whether evaluating the node `id` of `block` takes a step through any of
  // its operands, which a node checking the tag of the union it reaches a
  // member of does once they have run.
  [[nodiscard]] auto OperandsTakeAStep(const mir::Block& block, mir::ExprId id)
      -> bool {
    const std::pair<const mir::Block*, mir::ExprId> key{&block, id};
    if (const auto known = operands_take_a_step_.find(key);
        known != operands_take_a_step_.end()) {
      return known->second;
    }
    const mir::Expr& node = block.exprs.Get(id);
    const std::vector<std::pair<mir::ExprId, TakenAs>> operands =
        OperandsOf(*unit_, node);
    bool takes = CheckedHere(block, node).has_value() ||
                 NeedsATemporary(*unit_, block, node, given_);
    for (const auto& [operand, taken] : operands) {
      takes = takes || TakesAStep(block, taken, operand);
    }
    operands_take_a_step_.emplace(key, takes);
    return takes;
  }

  // A block of its own over the block `rebuild` builds from, in which `build`
  // makes what an evaluation serves: its steps run first, in the order they
  // were taken, then whatever `build` answers it needs run after them. Its
  // temporaries end with the block, as a C++ temporary ends with its
  // full-expression.
  template <typename Build>
  auto InEvaluation(BlockRebuild& rebuild, Build build) -> mir::BlockId {
    BlockRebuild in = rebuild.Within(rebuild.From());
    evaluations_.push_back(Evaluation{.in = &in, .steps = {}});
    const std::optional<mir::StmtId> last = build(in);
    std::vector<mir::StmtId> stmts = std::move(evaluations_.back().steps);
    evaluations_.pop_back();
    if (last.has_value()) {
      stmts.push_back(*last);
    }
    return rebuild.Add(std::move(in).Finish(std::move(stmts)));
  }

  // The node standing for `old`, a node of the block `rebuild` builds from,
  // which an evaluation of its own begins at and takes as `taken`, built by
  // `build`: as it stands where the evaluation takes no step, and otherwise a
  // block expression running the steps, then yielding it where the
  // evaluation's value is made.
  template <typename Build>
  auto Evaluated(
      BlockRebuild& rebuild, mir::ExprId old, TakenAs taken, Build build)
      -> mir::ExprId {
    if (!TakesAStep(rebuild.From(), taken, old)) {
      return build(rebuild);
    }
    mir::ExprId value{};
    mir::TypeId type{};
    const mir::BlockId scope = InEvaluation(
        rebuild, [&](BlockRebuild& in) -> std::optional<mir::StmtId> {
          value = build(in);
          type = in.To().exprs.Get(value).type;
          return std::nullopt;
        });
    return rebuild.Add(
        mir::Expr{
            .data = mir::BlockExpr{.scope = scope, .value = value},
            .type = type});
  }

  // The return of an execution answering `old`, a node of the block `rebuild`
  // builds from. Its answer is read as a value and stored into its
  // completion, so it has no place a block expression could yield it into;
  // where the evaluation takes steps they run in a scope around the return,
  // which then reads the value where it lies.
  auto CompletedWith(BlockRebuild& rebuild, mir::ExprId old) -> mir::StmtData {
    if (!TakesAStep(rebuild.From(), TakenAs::kValue, old)) {
      return mir::ReturnStmt{.value = Value(rebuild, old)};
    }
    return mir::BlockStmt{
        .scope = InEvaluation(
            rebuild, [&](BlockRebuild& in) -> std::optional<mir::StmtId> {
              return in.Add(mir::ReturnStmt{.value = Value(in, old)});
            })};
  }

  // The place of a temporary of `type` built from `value`, a node of the block
  // `rebuild` builds, and declared by a step of the evaluation that block
  // holds; the frame keeps it apart where it holds a value `kept` says the
  // frame keeps apart.
  auto Temporary(
      BlockRebuild& rebuild, mir::TypeId type, mir::ExprId value,
      KeptBy kept = KeptBy::kTheFrame) -> mir::ExprId {
    if (!IsEvaluating(rebuild)) {
      throw InternalError(
          "mir_transform: a temporary was made outside the evaluation it "
          "belongs to");
    }
    const mir::LocalId id = locals_.Add(mir::LocalDecl{.type = type});
    if (auto* apart = std::get_if<ForValuesKeptApart>(&given_)) {
      switch (kept) {
        case KeptBy::kTheFrame:
          apart->plan->locals_apart.push_back(false);
          break;
        case KeptBy::kStorageOfItsOwn:
          apart->plan->locals_apart.push_back(true);
          break;
      }
    }
    evaluations_.back().steps.push_back(
        rebuild.Add(mir::LocalDeclStmt{.target = id, .init = value}));
    return rebuild.Add(mir::MakeLocalRefExpr(id, type));
  }

  // Where the frame keeps the value `operand`, a node of `block`, stands for.
  [[nodiscard]] auto KeptAt(const mir::Block& block, mir::ExprId operand) const
      -> KeptBy {
    return IsKeptApart(block, operand) ? KeptBy::kStorageOfItsOwn
                                       : KeptBy::kTheFrame;
  }

  // `operand`, a node of the block `rebuild` builds from, carried over where
  // it is held: a value it makes that the rewrite holds in a temporary is made
  // in one, and what is carried is the temporary's place.
  auto Held(BlockRebuild& rebuild, mir::ExprId operand) -> mir::ExprId {
    const mir::ExprId carried = rebuild.Expr(operand);
    if (!MakesAValueItHolds(rebuild.From(), operand)) {
      return carried;
    }
    return Temporary(
        rebuild, rebuild.From().exprs.Get(operand).type, carried,
        KeptBy::kStorageOfItsOwn);
  }

  // `operand`, a node of the block `rebuild` builds from that a borrow refers
  // to, carried over where it lasts as long as the evaluation: a value made
  // here is made in a temporary of the evaluation, and a place inside one is
  // held as the value read from it, since nothing else refers into a value the
  // evaluation makes.
  auto Referred(BlockRebuild& rebuild, mir::ExprId operand) -> mir::ExprId {
    const mir::ExprId carried = rebuild.Expr(operand);
    if (!PartOfAValueMadeHere(rebuild.From(), operand)) {
      return carried;
    }
    const mir::Expr& referent = rebuild.From().exprs.Get(operand);
    return Temporary(
        rebuild, referent.type,
        mir::IsPlace(referent.data)
            ? rebuild.Add(mir::MakeCopyExpr(carried, referent.type))
            : carried,
        KeptAt(rebuild.From(), operand));
  }

  // `operand` carried over as a value read: one made in a temporary is read
  // out of it where it lies.
  auto Value(BlockRebuild& rebuild, mir::ExprId operand) -> mir::ExprId {
    const mir::ExprId held = Held(rebuild, operand);
    if (!MakesAValueItHolds(rebuild.From(), operand)) {
      return held;
    }
    return rebuild.Add(
        mir::MakeCopyExpr(held, rebuild.From().exprs.Get(operand).type));
  }

  // Whether `operand`, read as a value, has to be taken into a temporary of
  // its own before a later operand's step runs, so the steps keep the order
  // its node evaluates its operands in: it computes something, and no
  // temporary holds it already.
  [[nodiscard]] auto TakenFirst(
      BlockRebuild& rebuild, mir::ExprId operand) const -> bool {
    return !MakesAValueItHolds(rebuild.From(), operand) &&
           !mir::ValueLiesInStorage(rebuild.From(), operand) &&
           !mir::EvaluatesNothing(*unit_, rebuild.From(), operand);
  }

  // `operand` carried over as `taken` takes it, `before_a_step` where a later
  // operand of the same node takes a step.
  auto Operand(
      BlockRebuild& rebuild, TakenAs taken, mir::ExprId operand,
      bool before_a_step) -> mir::ExprId {
    const mir::TypeId type = rebuild.From().exprs.Get(operand).type;
    switch (taken) {
      case TakenAs::kHandedOver:
        if (!before_a_step &&
            std::holds_alternative<ForValuesKeptApart>(given_) &&
            mir::IsTooLargeForAFrame(*unit_, type)) {
          return rebuild.Expr(operand);
        }
        [[fallthrough]];
      case TakenAs::kValue:
        if (before_a_step && TakenFirst(rebuild, operand)) {
          return rebuild.Add(
              mir::MakeCopyExpr(
                  Temporary(rebuild, type, rebuild.Expr(operand)), type));
        }
        return Value(rebuild, operand);
      // What is bound where it lies is formed where it is used -- a place
      // keeps its own operands there, and the object a call is entered on may
      // be a reference to part of a value, which exists only where it is
      // taken -- so only a value made for it that the rewrite holds is held
      // in a temporary here.
      case TakenAs::kInPlace:
        return Held(rebuild, operand);
      case TakenAs::kReferredTo:
        return Referred(rebuild, operand);
      case TakenAs::kAsItIs:
        return rebuild.Expr(operand);
      case TakenAs::kSuspendedOn:
        return SuspendedOn(rebuild, operand);
      case TakenAs::kApart:
        return rebuild.Evaluation(operand);
    }
    throw InternalError("mir_transform: an operand is taken in no known way");
  }

  // What `read`, a node of the block `rebuild` builds from, makes, held in a
  // temporary the evaluation in progress declares and read out of it, as a
  // copy where a copy holds the whole of it and moved out of it otherwise. A
  // value made here that `read` is entered on is held first, in its turn among
  // `read`'s operands, so a view `read` answers into it -- the C string of a
  // string -- lasts as long as the evaluation's temporaries do, as a C++
  // temporary lasts to the end of its full-expression.
  auto KeptInTemporary(BlockRebuild& rebuild, mir::ExprId read) -> mir::ExprId {
    const mir::TypeId type = rebuild.From().exprs.Get(read).type;
    std::optional<mir::Expr> made =
        Node(rebuild, read, {}, InPlaceOperand::kMaterialized);
    const mir::ExprId kept = Temporary(
        rebuild, type,
        made.has_value() ? rebuild.Add(*std::move(made)) : rebuild.Expr(read));
    if (IsCopyable(unit_->types.Get(type).ValueMovability())) {
      return rebuild.Add(mir::MakeCopyExpr(kept, type));
    }
    return rebuild.Add(
        mir::Expr{.data = mir::MoveExpr{.operand = kept}, .type = type});
  }

  // `operand`, a node of the block `rebuild` builds from taken as `taken`,
  // hoisted ahead of `after`, what runs after it, as LLVM's LICM hoists an
  // instruction ahead of a loop. One taken whole is held in a temporary the
  // evaluation in progress declares -- a value read out of it, or, for a value
  // an operation is entered on, the temporary itself. Any other is formed
  // where its node is, as a closure is made where its captures' references
  // were handed out and a write in progress stands for storage, so its own
  // operands are taken ahead of what runs after it instead. What is left of it
  // still stands beside what runs after it, so whether it is in the form the
  // order needs is what the verification of the unit asks. A conditional and
  // a block expression are left to the rebuild, which begins an evaluation at
  // each arm and at the block's value.
  auto Hoisted(
      BlockRebuild& rebuild, mir::ExprId operand, TakenAs taken,
      const mir::OperandEffects& after) -> mir::ExprId {
    const mir::Expr& node = rebuild.From().exprs.Get(operand);
    if (!CanBeTakenWhole(*unit_, rebuild.From(), operand, taken)) {
      std::optional<mir::Expr> formed = Node(rebuild, operand, after);
      return formed.has_value() ? rebuild.Add(*std::move(formed))
                                : rebuild.Expr(operand);
    }
    switch (taken) {
      case TakenAs::kInPlace:
        return Temporary(rebuild, node.type, rebuild.Expr(operand));
      case TakenAs::kReferredTo:
        return Referred(rebuild, operand);
      case TakenAs::kValue:
      case TakenAs::kHandedOver:
      case TakenAs::kAsItIs:
        return KeptInTemporary(rebuild, operand);
      // Neither is ever taken whole.
      case TakenAs::kSuspendedOn:
      case TakenAs::kApart:
        break;
    }
    throw InternalError("mir_transform: an operand is taken in no known way");
  }

  // Whether an evaluation is being built over the block `rebuild` builds, so a
  // temporary can be declared by one of its steps.
  [[nodiscard]] auto IsEvaluating(const BlockRebuild& rebuild) const -> bool {
    return !evaluations_.empty() && evaluations_.back().in == &rebuild;
  }

  // `expr`, a node of the block `rebuild` builds from, with each operand
  // carried over by `take`, which is told the operand's position among them.
  // A node computing nothing may stand in two positions, and is carried once.
  auto WithOperands(
      BlockRebuild& rebuild, const mir::Expr& expr, const auto& take)
      -> mir::Expr {
    const std::vector<std::pair<mir::ExprId, TakenAs>> operands =
        OperandsOf(*unit_, expr);
    std::map<mir::ExprId, mir::ExprId> carried;
    for (std::size_t at = 0; at < operands.size(); ++at) {
      const auto& [operand, taken] = operands[at];
      if (!carried.contains(operand)) {
        carried.emplace(operand, take(at, operand, taken));
      }
    }
    return mir::Expr{
        .data = rebuild.WithOperandsTaken(
            expr.data,
            [&](mir::ExprId operand) { return carried.at(operand); }),
        .type = expr.type};
  }

  // `call`, the call a suspension waits on, carried over. A suspension stands
  // at the top of its statement and none falls among a block expression's
  // steps, so where an argument has to be taken before a later one runs, or
  // what the call binds where it lies takes a step, the statement is put in an
  // evaluation of its own and the call's operands are taken as any node's are;
  // otherwise each argument is an evaluation of its own, which ends before the
  // call is made. What a suspension waits on that is no call evaluates nothing
  // to take a step for.
  auto SuspendedOn(BlockRebuild& rebuild, mir::ExprId call) -> mir::ExprId {
    const mir::Expr& expr = rebuild.From().exprs.Get(call);
    if (!std::holds_alternative<mir::CallExpr>(expr.data)) {
      return rebuild.Expr(call);
    }
    if (IsEvaluating(rebuild)) {
      return rebuild.Add(*Node(rebuild, call));
    }
    return rebuild.Add(WithOperands(
        rebuild, expr, [&](std::size_t, mir::ExprId operand, TakenAs taken) {
          switch (taken) {
            case TakenAs::kValue:
            case TakenAs::kHandedOver:
              return Evaluated(rebuild, operand, taken, [&](BlockRebuild& in) {
                return Operand(in, taken, operand, false);
              });
            case TakenAs::kInPlace:
            case TakenAs::kReferredTo:
            case TakenAs::kAsItIs:
            case TakenAs::kSuspendedOn:
            case TakenAs::kApart:
              return Operand(rebuild, taken, operand, false);
          }
          throw InternalError(
              "mir_transform: an operand is taken in no known way");
        }));
  }

  // A node carried over with each operand taken as the rewrite takes it. A
  // conditional and a block expression are left to the rebuild, which begins
  // an evaluation at each arm and at the block's value: the arm a conditional
  // chooses is made where the conditional's value is, as clang evaluates each
  // arm of an aggregate conditional into its destination, and only once it is
  // chosen. `after` is what runs after the node, where the node is what is
  // left of an operand that is not taken whole. A node reaching a member of a
  // tagged union checks the tag first.
  auto Node(
      BlockRebuild& rebuild, mir::ExprId id,
      const mir::OperandEffects& after = {},
      InPlaceOperand in_place = InPlaceOperand::kFormedWhereUsed)
      -> std::optional<mir::Expr> {
    const mir::Expr& expr = rebuild.From().exprs.Get(id);
    if (std::holds_alternative<mir::BlockExpr>(expr.data) ||
        std::holds_alternative<mir::ConditionalExpr>(expr.data)) {
      return std::nullopt;
    }
    if (const std::optional<CheckedMember> checked =
            CheckedHere(rebuild.From(), expr)) {
      return Checked(rebuild, id, *checked);
    }
    // One past the last operand taking a step: every operand before it is
    // taken before that step. An operand a target could run in the other
    // order to another answer is taken ahead, which is a step of its own, and
    // so is a value made here that the node is entered on where it is held
    // first.
    std::size_t steps_until = 0;
    const std::vector<std::pair<mir::ExprId, TakenAs>> operands =
        OperandsOf(*unit_, expr);
    const std::vector<mir::OperandOrder> orders =
        OperandOrders(rebuild.From(), expr, operands, after, given_);
    // Whether the operand at `at` is a value made here that the node is
    // entered on, materialized in a temporary of its own in its turn.
    const auto materialized = [&](std::size_t at) {
      switch (in_place) {
        case InPlaceOperand::kFormedWhereUsed:
          return false;
        case InPlaceOperand::kMaterialized:
          break;
      }
      const auto& [operand, taken] = operands[at];
      switch (taken) {
        case TakenAs::kInPlace:
          return CanBeTakenWhole(*unit_, rebuild.From(), operand, taken);
        case TakenAs::kValue:
        case TakenAs::kHandedOver:
        case TakenAs::kAsItIs:
        case TakenAs::kReferredTo:
        case TakenAs::kSuspendedOn:
        case TakenAs::kApart:
          return false;
      }
      throw InternalError("mir_transform: an operand is taken in no known way");
    };
    for (std::size_t at = 0; at < operands.size(); ++at) {
      if (orders[at].needs_temporary || materialized(at) ||
          TakesAStep(rebuild.From(), operands[at].second, operands[at].first)) {
        steps_until = at + 1;
      }
    }
    return WithOperands(
        rebuild, expr, [&](std::size_t at, mir::ExprId operand, TakenAs taken) {
          if (orders[at].needs_temporary) {
            return Hoisted(rebuild, operand, taken, orders[at].after);
          }
          if (materialized(at)) {
            return Temporary(
                rebuild, rebuild.From().exprs.Get(operand).type,
                rebuild.Expr(operand));
          }
          return Operand(rebuild, taken, operand, at + 1 < steps_until);
        });
  }

  // The member of a tagged union `node`, a node of `block`, reaches, where this
  // rewrite states the check its access owes.
  [[nodiscard]] auto CheckedHere(const mir::Block& block, const mir::Expr& node)
      const -> std::optional<CheckedMember> {
    if (!std::holds_alternative<ForEvaluationOrder>(given_)) {
      return std::nullopt;
    }
    return CheckedMemberOf(*unit_, block, node);
  }

  // How the access of the node `id` of `block` takes the member `checked`: a
  // write in progress writes it, and any other access is taken as what
  // consumes it takes it.
  auto AccessOf(
      const mir::Block& block, mir::ExprId id, const CheckedMember& checked)
      -> MemberAccess {
    switch (checked.reached) {
      case UnionReached::kThroughADesignation:
        return MemberAccess::kWrite;
      case UnionReached::kAsTheOperand:
        break;
    }
    auto known = consumers_.find(&block);
    if (known == consumers_.end()) {
      known = consumers_.emplace(&block, ConsumersOf(*unit_, block)).first;
    }
    return AccessBy(*unit_, block, known->second, id);
  }

  // `old`, a node of the block `rebuild` builds from, carried over as a value
  // read that evaluates nothing where it stands: as it is where it evaluates
  // nothing already, and otherwise held in a temporary and read from there.
  auto RestatedValue(BlockRebuild& rebuild, mir::ExprId old) -> mir::ExprId {
    if (mir::EvaluatesNothing(*unit_, rebuild.From(), old)) {
      return rebuild.Expr(old);
    }
    const mir::TypeId type = rebuild.From().exprs.Get(old).type;
    return rebuild.Add(
        mir::MakeCopyExpr(Temporary(rebuild, type, rebuild.Expr(old)), type));
  }

  // `old`, a node of the block `rebuild` builds from that a checked access
  // reaches a member on, carried over so that the check and the access can
  // both name it while it evaluates once: as it is where it evaluates nothing,
  // a value made here held in a temporary, and a place with each value it
  // computes along the way -- an index, where bits start, the pointer it
  // opens -- held first, in the order the place evaluates them, as rustc's
  // builder holds an index in a temporary before the bounds check that guards
  // the place. A member reached along the way is checked in its turn, so the
  // outermost is checked first.
  auto Restated(BlockRebuild& rebuild, mir::ExprId old) -> mir::ExprId {
    const mir::Block& from = rebuild.From();
    const mir::Expr& node = from.exprs.Get(old);
    if (mir::EvaluatesNothing(*unit_, from, old)) {
      return rebuild.Expr(old);
    }
    if (!mir::IsPlace(node.data)) {
      return Temporary(rebuild, node.type, rebuild.Expr(old));
    }
    if (CheckedHere(from, node).has_value()) {
      return rebuild.Expr(old);
    }
    const std::map<mir::ExprId, mir::ExprId> carried =
        RestatedOperands(rebuild, node);
    return rebuild.Add(
        mir::Expr{
            .data = rebuild.WithOperandsTaken(
                node.data,
                [&](mir::ExprId operand) { return carried.at(operand); }),
            .type = node.type});
  }

  // Each operand of `node`, a node of the block `rebuild` builds from, carried
  // over in the order `node` evaluates them so that each evaluates once where
  // it is carried: what `node` takes where it lies -- storage, the object a
  // call is entered on, a pointer a dereference takes as storage -- as a place
  // is, and anything else as a value read.
  auto RestatedOperands(BlockRebuild& rebuild, const mir::Expr& node)
      -> std::map<mir::ExprId, mir::ExprId> {
    std::map<mir::ExprId, mir::ExprId> carried;
    mir::ForEachOperandAsTaken(
        unit_->types, node, [&](mir::ExprId operand, mir::OperandUse use) {
          if (carried.contains(operand)) {
            return;
          }
          const bool where_it_lies = [&] {
            switch (use) {
              case mir::OperandUse::kStorage:
              case mir::OperandUse::kObject:
                return true;
              case mir::OperandUse::kPointer:
                return mir::DereferenceTakesStorage(
                    unit_->types.Get(rebuild.From().exprs.Get(operand).type));
              case mir::OperandUse::kValue:
              case mir::OperandUse::kRead:
                return false;
            }
            throw InternalError(
                "mir_transform: an operand is taken in no known way");
          }();
          carried.emplace(
              operand, where_it_lies ? Restated(rebuild, operand)
                                     : RestatedValue(rebuild, operand));
        });
    return carried;
  }

  // The node `id` of the block `rebuild` builds from, which reaches the
  // member `checked` of a tagged union, carried over behind the check its
  // access owes: each operand of the node is carried in the order the node
  // evaluates them, so that it evaluates once and before the check, a step
  // then raises the mismatch unless the tag the union holds names the member
  // (LRM 11.9), and the node reaches the member on what was carried. The step
  // comes after every operand the node's own consumers evaluated first, since
  // each is taken ahead of a step that follows it.
  auto Checked(
      BlockRebuild& rebuild, mir::ExprId id, const CheckedMember& checked)
      -> mir::Expr {
    if (!IsEvaluating(rebuild)) {
      throw InternalError(
          "mir_transform: a member of a tagged union is reached outside an "
          "evaluation, which has no step to check its tag in");
    }
    const mir::Block& from = rebuild.From();
    const mir::Expr& node = from.exprs.Get(id);
    const std::map<mir::ExprId, mir::ExprId> carried =
        RestatedOperands(rebuild, node);
    const mir::ExprId on = carried.at(checked.union_operand);
    const mir::ExprId tagged = [&] {
      switch (checked.reached) {
        case UnionReached::kAsTheOperand:
          return on;
        case UnionReached::kThroughADesignation:
          return rebuild.Add(
              mir::MakeDerefExpr(
                  on,
                  unit_->types.Get(from.exprs.Get(checked.union_operand).type)
                      .ValueType()));
      }
      throw InternalError("mir_transform: a union is reached in no known way");
    }();
    // A tag in bits is compared as a case item is, so a tag with an unknown
    // bit names no member and the access raises the mismatch.
    const mir::ExprId holds = mir::BuildTagNamesMember(
        *unit_, rebuild.Builder(), tagged, checked.tag,
        support::BuiltinFn::kCaseEqual);
    mir::Expr assertion = mir::MakeAssertExpr(
        holds,
        rebuild.Add(
            mir::MakeStringLiteral(
                unit_->builtins.machine_c_string,
                MismatchMessage(AccessOf(from, id, checked)))),
        unit_->builtins.void_type);
    const ForEvaluationOrder& ordering = std::get<ForEvaluationOrder>(given_);
    auto& check = std::get<mir::CallExpr>(assertion.data);
    const mir::ExprId location = BuildCallLocation(
        *unit_, *ordering.sources, *ordering.at, *code_, check, node.span,
        rebuild);
    check.arguments.push_back(location);
    evaluations_.back().steps.push_back(rebuild.Add(
        mir::StmtData{
            mir::ExprStmt{.expr = rebuild.Add(std::move(assertion))}}));
    // What is left once the check stands is the plain step into the member.
    mir::ExprData left = rebuild.WithOperandsTaken(
        node.data, [&](mir::ExprId operand) { return carried.at(operand); });
    if (auto* field = std::get_if<mir::FieldAccessExpr>(&left)) {
      field->field = mir::ComponentFieldTarget{
          .position =
              std::get<mir::TagCheckedMemberTarget>(field->field).position};
    } else if (auto* bits = std::get_if<mir::SliceExpr>(&left)) {
      bits->required_tag = std::nullopt;
    } else if (auto* designation = std::get_if<mir::CallExpr>(&left)) {
      auto& direct = std::get<mir::Direct>(designation->callee);
      direct.part =
          std::get<mir::TagCheckedMemberTarget>(*direct.part).position;
    }
    return mir::Expr{.data = std::move(left), .type = node.type};
  }

  // `old`, a node of the block `rebuild` builds from whose value its statement
  // discards, carried over: a value the frame keeps apart is made in a box the
  // statement discards with it, and so is one whose evaluation takes steps to
  // hold its operands apart, since the block running them would otherwise
  // yield it into the frame.
  auto Discarded(BlockRebuild& rebuild, mir::ExprId old) -> mir::ExprId {
    const mir::Block& from = rebuild.From();
    const mir::TypeId type = from.exprs.Get(old).type;
    const bool boxed = MakesAValueItHolds(from, old) ||
                       (std::holds_alternative<ForValuesKeptApart>(given_) &&
                        mir::FrameBytesOf(*unit_, type) > 0 &&
                        TakesAStep(from, TakenAs::kAsItIs, old));
    const mir::ExprId evaluated = rebuild.Evaluation(old);
    if (!boxed) {
      return evaluated;
    }
    return rebuild.Add(
        mir::MakeNewExpr(evaluated, mir::BoxOf(unit_->types, type)));
  }

  // Whether the statement making the call `call` of `block`, which a
  // suspension waits on, needs an evaluation of its own, because the call
  // takes a step no evaluation of an argument's own can hold: it takes an
  // operand into a temporary before a later one runs, or what it binds where
  // it lies -- the object it is entered on, a reference it hands -- takes a
  // step, as a check of a tagged union's tag does.
  [[nodiscard]] auto NeedsAnEvaluationOfItsOwn(
      const mir::Block& block, mir::ExprId call) -> bool {
    const mir::Expr& node = block.exprs.Get(call);
    if (NeedsATemporary(*unit_, block, node, given_)) {
      return true;
    }
    return std::ranges::any_of(
        OperandsOf(*unit_, node),
        [&](const std::pair<mir::ExprId, TakenAs>& at) {
          const auto& [operand, taken] = at;
          switch (taken) {
            case TakenAs::kValue:
            case TakenAs::kHandedOver:
            case TakenAs::kSuspendedOn:
            case TakenAs::kApart:
              return false;
            case TakenAs::kInPlace:
            case TakenAs::kReferredTo:
            case TakenAs::kAsItIs:
              return TakesAStep(block, taken, operand);
          }
          throw InternalError(
              "mir_transform: an operand is taken in no known way");
        });
  }

  // A statement a suspension stands at the top of, whose call takes a step no
  // evaluation of an argument's own holds, in an evaluation of its own: the
  // temporaries are declared by its steps and the statement runs after them.
  // An execution's return, whose answer is read into its completion. Every
  // other statement's expressions begin evaluations the rebuild asks for.
  auto Statement(BlockRebuild& rebuild, const mir::Stmt& stmt)
      -> std::optional<mir::StmtData> {
    if (const std::optional<mir::ExprId> call =
            CallWaitedOnAtTop(rebuild.From(), stmt);
        call.has_value() && NeedsAnEvaluationOfItsOwn(rebuild.From(), *call)) {
      // A declaration names its local for the rest of its block, so a block
      // around it would end the name with it: its steps run just before it,
      // in its own block, and its temporaries last as long as that block.
      if (std::holds_alternative<mir::LocalDeclStmt>(stmt.data)) {
        evaluations_.push_back(Evaluation{.in = &rebuild, .steps = {}});
        mir::StmtData declared = rebuild.WithOperandsCarried(stmt.data);
        for (const mir::StmtId step : evaluations_.back().steps) {
          rebuild.Precede(step);
        }
        evaluations_.pop_back();
        return declared;
      }
      return mir::BlockStmt{
          .scope = InEvaluation(
              rebuild, [&](BlockRebuild& in) -> std::optional<mir::StmtId> {
                return in.Add(in.WithOperandsCarried(stmt.data));
              })};
    }
    const auto* returned = std::get_if<mir::ReturnStmt>(&stmt.data);
    if (!completes_ || returned == nullptr || !returned->value.has_value()) {
      return std::nullopt;
    }
    return CompletedWith(rebuild, *returned->value);
  }

  const mir::CompilationUnit* unit_;
  const mir::CallableCode* code_;
  // Which operands the rewrite gives a temporary.
  TemporaryFor given_;
  // Whether the body is an execution, which answers through its completion.
  bool completes_;
  // The body's locals, then the temporaries its evaluations declare.
  base::Arena<mir::LocalDecl, mir::LocalId> locals_;
  RebuildRules rules_;
  // The evaluations being built, innermost last.
  std::vector<Evaluation> evaluations_;
  // Whether a node's operands take a step, asked once per node of a block.
  std::map<std::pair<const mir::Block*, mir::ExprId>, bool>
      operands_take_a_step_;
  // What consumes each node of a block, found once per block a checked
  // access asks it of.
  std::map<const mir::Block*, Consumers> consumers_;
};

}  // namespace

auto OrderEvaluationOnBody(
    const PassContext& context, const mir::CallableCode& code)
    -> std::optional<mir::CallableCode> {
  const mir::CompilationUnit& unit = *context.unit;
  // A foreign body is entered by the convention its declaration states, which
  // nothing here changes.
  if (mir::IsEnteredForeign(unit, *context.at) || !code.body.has_value()) {
    return std::nullopt;
  }
  mir::EvaluationOrder order(unit.types, *code.body);
  const ForEvaluationOrder ordering{
      .order = &order, .sources = context.sources, .at = context.at};
  if (!HasOrderToMakeExplicit(unit, *code.body, ordering) &&
      !ReachesACheckedMember(unit, *code.body)) {
    return std::nullopt;
  }
  BodyTemporaries temporaries(unit, code, ordering);
  return temporaries.Rewritten();
}

auto GiveTemporariesToValuesKeptApart(
    const mir::CompilationUnit& unit, const mir::CallableCode& code,
    FramePlan& plan) -> std::optional<mir::CallableCode> {
  if (!code.body.has_value() ||
      (plan.values_apart.empty() && !MakesALargeValue(unit, *code.body))) {
    return std::nullopt;
  }
  BodyTemporaries temporaries(unit, code, ForValuesKeptApart{.plan = &plan});
  return temporaries.Rewritten();
}

}  // namespace lyra::mir_transform
